# ============================================================
# test-explain_phenotype.R
# metaboTypeR
#
# Tests for explain_phenotype()
#
# Uses deterministic longitudinal test data.
# Does not depend on sham_example.
# ============================================================

testthat::test_that(
  "explain_phenotype returns a valid attribution result",
  {

    # ----------------------------------------------------
    # 1. Generate test data
    # ----------------------------------------------------

    test_data <- make_attribution_test_data(
      n_subjects = 40L,
      n_days = 10L,
      seed = 20261215L
    )

    # ----------------------------------------------------
    # 2. Run phenotype attribution
    # ----------------------------------------------------

    pheno <- metaboTypeR::explain_phenotype(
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
    # 3. Verify result class
    # ----------------------------------------------------

    testthat::expect_s3_class(
      pheno,
      "metabo_phenotype"
    )

    # ----------------------------------------------------
    # 4. Verify expected components
    # ----------------------------------------------------

    testthat::expect_true(
      all(
        c(
          "model",
          "variance_partition",
          "stability",
          "interpretation",
          "analysis_type",
          "adjustment_covariates",
          "explanatory_covariates"
        ) %in% names(pheno)
      )
    )

    # ----------------------------------------------------
    # 5. Verify explanatory variables
    # ----------------------------------------------------

    expected_variables <- c(
      "housing_temp",
      "Food_QC",
      "BodyMass_QC"
    )

    actual_variables <-
      pheno$variance_partition$
      partition_table$Variable

    testthat::expect_setequal(
      actual_variables,
      expected_variables
    )

    # ----------------------------------------------------
    # 6. Verify adjustment variables
    # ----------------------------------------------------

    testthat::expect_identical(
      pheno$variance_partition$adjust_vars,
      c("sex", "exp.day")
    )

    # ----------------------------------------------------
    # 7. Verify subset count
    # ----------------------------------------------------

    testthat::expect_equal(
      nrow(
        pheno$variance_partition$diagnostics
      ),
      8L
    )

    # ----------------------------------------------------
    # 8. Verify stability structure
    # ----------------------------------------------------

    testthat::expect_type(
      pheno$stability,
      "list"
    )

    testthat::expect_true(
      pheno$stability$stability_level %in%
        c("stable", "caution", "unstable")
    )

    # ----------------------------------------------------
    # 9. Verify interpretation
    # ----------------------------------------------------

    testthat::expect_type(
      pheno$interpretation,
      "character"
    )

    testthat::expect_gt(
      nchar(pheno$interpretation),
      0
    )

    testthat::expect_match(
      pheno$interpretation,
      "incremental marginal R2"
    )

    # ----------------------------------------------------
    # 10. Verify Shapley efficiency
    # ----------------------------------------------------

    vp <- pheno$variance_partition

    testthat::expect_equal(
      sum(vp$partition_table$Shapley_R2),
      vp$incremental_r2,
      tolerance = 1e-6
    )

  }
)
