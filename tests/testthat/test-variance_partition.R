# ============================================================
# test-variance_partition.R
# metaboTypeR
#
# Tests for variance_partition().
# ============================================================

testthat::test_that(
  "variance_partition returns a consistent decomposition",
  {

    # ----------------------------------------------------
    # 1. Obtain package functions
    # ----------------------------------------------------

    build_model_test <- getFromNamespace(
      "build_model",
      "metaboTypeR"
    )

    variance_partition_test <- getFromNamespace(
      "variance_partition",
      "metaboTypeR"
    )

    # ----------------------------------------------------
    # 2. Generate deterministic data
    # ----------------------------------------------------

    test_data <- make_attribution_test_data(
      n_subjects = 40L,
      n_days = 10L,
      seed = 20261215L
    )

    # ----------------------------------------------------
    # 3. Fit full model
    # ----------------------------------------------------

    test_mod <- build_model_test(
      data = test_data,
      outcome = "kcal_hr_M",
      predictors = c(
        "sex",
        "exp.day",
        "housing_temp",
        "Food_QC",
        "BodyMass_QC"
      ),
      subject_var = "subject.id",
      day_var = "exp.day"
    )

    # ----------------------------------------------------
    # 4. Calculate variance partition
    # ----------------------------------------------------

    vp <- variance_partition_test(
      model = test_mod,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    # ----------------------------------------------------
    # 5. Verify class
    # ----------------------------------------------------

    testthat::expect_s3_class(
      vp,
      "variance_partition"
    )

    # ----------------------------------------------------
    # 6. Verify components
    # ----------------------------------------------------

    expected_components <- c(
      "partition_table",
      "diagnostics",
      "total_partitioned_r2",
      "method",
      "adjust_vars",
      "interpretation",
      "baseline_r2",
      "full_r2",
      "incremental_r2",
      "efficiency_error"
    )

    testthat::expect_true(
      all(
        expected_components %in%
          names(vp)
      )
    )

    # ----------------------------------------------------
    # 7. Verify partition table
    # ----------------------------------------------------

    testthat::expect_s3_class(
      vp$partition_table,
      "data.frame"
    )

    testthat::expect_true(
      all(
        c(
          "Variable",
          "Shapley_R2",
          "Percent"
        ) %in%
          names(vp$partition_table)
      )
    )

    testthat::expect_setequal(
      vp$partition_table$Variable,
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # 8. Verify adjustment variables
    # ----------------------------------------------------

    testthat::expect_identical(
      vp$adjust_vars,
      c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    # ----------------------------------------------------
    # 9. Verify subset count
    # ----------------------------------------------------

    # Two explanatory variables produce four models:
    # baseline, each single variable, and the full subset.

    testthat::expect_equal(
      nrow(vp$diagnostics),
      4L
    )

    # ----------------------------------------------------
    # 10. Verify numerical diagnostics
    # ----------------------------------------------------

    testthat::expect_true(
      all(vp$diagnostics$Converged)
    )

    testthat::expect_false(
      any(vp$diagnostics$Singular)
    )

    testthat::expect_true(
      all(
        is.finite(
          vp$diagnostics$Max_Gradient
        )
      )
    )

    # ----------------------------------------------------
    # 11. Verify R2 decomposition
    # ----------------------------------------------------

    testthat::expect_true(
      is.finite(vp$baseline_r2)
    )

    testthat::expect_true(
      is.finite(vp$full_r2)
    )

    testthat::expect_true(
      is.finite(vp$incremental_r2)
    )

    testthat::expect_equal(
      vp$incremental_r2,
      vp$full_r2 -
        vp$baseline_r2,
      tolerance = 1e-6
    )

    # ----------------------------------------------------
    # 12. Verify Shapley efficiency
    # ----------------------------------------------------

    testthat::expect_equal(
      sum(vp$partition_table$Shapley_R2),
      vp$incremental_r2,
      tolerance = 1e-6
    )

    testthat::expect_equal(
      vp$total_partitioned_r2,
      vp$incremental_r2,
      tolerance = 1e-6
    )

    testthat::expect_lte(
      vp$efficiency_error,
      1e-6
    )

    # ----------------------------------------------------
    # 13. Verify percentages
    # ----------------------------------------------------

    if (
      all(
        is.finite(
          vp$partition_table$Percent
        )
      )
    ) {

      testthat::expect_equal(
        sum(vp$partition_table$Percent),
        100,
        tolerance = 1e-6
      )

    } else {

      testthat::expect_true(
        all(
          is.na(
            vp$partition_table$Percent
          )
        )
      )
    }

    # ----------------------------------------------------
    # 14. Verify interpretation
    # ----------------------------------------------------

    testthat::expect_type(
      vp$interpretation,
      "character"
    )

    testthat::expect_length(
      vp$interpretation,
      1L
    )

    testthat::expect_gt(
      nchar(vp$interpretation),
      0L
    )
  }
)
