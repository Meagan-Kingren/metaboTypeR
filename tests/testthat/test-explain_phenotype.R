# ============================================================
# test-explain_phenotype.R
# metaboTypeR
#
# Tests for the internal explain_phenotype() function.
#
# Uses deterministic longitudinal test data.
# Does not depend on sham_example.
# ============================================================

testthat::test_that(
  "explain_phenotype returns a valid attribution result",
  {

    # ----------------------------------------------------
    # 1. Obtain internal function
    # ----------------------------------------------------

    explain_phenotype_test <- getFromNamespace(
      "explain_phenotype",
      "metaboTypeR"
    )

    # ----------------------------------------------------
    # 2. Generate deterministic test data
    # ----------------------------------------------------

    test_data <- make_attribution_test_data(
      n_subjects = 40L,
      n_days = 10L,
      seed = 20261215L
    )

    # ----------------------------------------------------
    # 3. Run phenotype attribution
    # ----------------------------------------------------

    pheno <- explain_phenotype_test(
      data = test_data,
      outcome = "kcal_hr_M",
      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),
      explanatory_covariates = c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC"
      ),
      analysis_type = "general",
      subject_var = "subject.id",
      day_var = "exp.day"
    )

    # ----------------------------------------------------
    # 4. Verify result class
    # ----------------------------------------------------

    testthat::expect_s3_class(
      pheno,
      "metabo_phenotype"
    )

    # ----------------------------------------------------
    # 5. Verify expected components
    # ----------------------------------------------------

    expected_components <- c(
      "model",
      "analysis_type",
      "adjustment_covariates",
      "explanatory_covariates",
      "variance_partition",
      "stability",
      "interpretation"
    )

    testthat::expect_true(
      all(
        expected_components %in%
          names(pheno)
      )
    )

    # ----------------------------------------------------
    # 6. Verify analysis configuration
    # ----------------------------------------------------

    testthat::expect_identical(
      pheno$analysis_type,
      "general"
    )

    testthat::expect_identical(
      pheno$adjustment_covariates,
      c(
        "sex",
        "exp.day"
      )
    )

    testthat::expect_identical(
      pheno$explanatory_covariates,
      c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # 7. Verify attributed variables
    # ----------------------------------------------------

    actual_variables <-
      pheno$variance_partition$
      partition_table$Variable

    testthat::expect_setequal(
      actual_variables,
      c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # 8. Verify adjustment variables
    # ----------------------------------------------------

    testthat::expect_identical(
      pheno$variance_partition$adjust_vars,
      c(
        "sex",
        "exp.day"
      )
    )

    # ----------------------------------------------------
    # 9. Verify subset enumeration
    # ----------------------------------------------------

    # Three explanatory variables produce:
    # 2^3 = 8 subset models, including the baseline.

    testthat::expect_equal(
      nrow(
        pheno$variance_partition$diagnostics
      ),
      8L
    )

    # ----------------------------------------------------
    # 10. Verify stability structure
    # ----------------------------------------------------

    testthat::expect_type(
      pheno$stability,
      "list"
    )

    testthat::expect_true(
      pheno$stability$stability_level %in%
        c(
          "stable",
          "caution",
          "unstable"
        )
    )

    testthat::expect_true(
      all(
        c(
          "convergence_failures",
          "singular_models",
          "missing_gradients",
          "invalid_shapley_values"
        ) %in%
          names(pheno$stability)
      )
    )

    # ----------------------------------------------------
    # 11. Verify interpretation
    # ----------------------------------------------------

    testthat::expect_type(
      pheno$interpretation,
      "character"
    )

    testthat::expect_length(
      pheno$interpretation,
      1L
    )

    testthat::expect_gt(
      nchar(pheno$interpretation),
      0L
    )

    testthat::expect_match(
      pheno$interpretation,
      "incremental marginal R2"
    )

    testthat::expect_match(
      pheno$interpretation,
      "not causal effects"
    )

    # ----------------------------------------------------
    # 12. Verify Shapley efficiency
    # ----------------------------------------------------

    vp <- pheno$variance_partition

    testthat::expect_equal(
      sum(vp$partition_table$Shapley_R2),
      vp$incremental_r2,
      tolerance = 1e-6
    )

    testthat::expect_lte(
      vp$efficiency_error,
      1e-6
    )
  }
)
