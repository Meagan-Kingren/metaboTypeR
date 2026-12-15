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
    # Generate data
    # ----------------------------------------------------

    test_data <- make_attribution_test_data()

    # ----------------------------------------------------
    # Fit model
    # ----------------------------------------------------

    test_mod <- metaboTypeR::build_model(
      data = test_data,
      outcome = "kcal_hr_M",
      predictors = c(
        "sex",
        "exp.day",
        "housing_temp",
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # Calculate partition
    # ----------------------------------------------------

    vp <- metaboTypeR::variance_partition(
      model = test_mod,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    # ----------------------------------------------------
    # Verify class
    # ----------------------------------------------------

    testthat::expect_s3_class(
      vp,
      "variance_partition"
    )

    # ----------------------------------------------------
    # Verify components
    # ----------------------------------------------------

    expected_components <- c(
      "partition_table",
      "diagnostics",
      "interpretation",
      "baseline_r2",
      "full_r2",
      "incremental_r2",
      "efficiency_error"
    )

    testthat::expect_true(
      all(
        expected_components %in% names(vp)
      )
    )

    # ----------------------------------------------------
    # Verify partition table
    # ----------------------------------------------------

    testthat::expect_s3_class(
      vp$partition_table,
      "data.frame"
    )

    testthat::expect_setequal(
      vp$partition_table$Variable,
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # Verify subset count
    # ----------------------------------------------------

    testthat::expect_equal(
      nrow(vp$diagnostics),
      4L
    )

    # ----------------------------------------------------
    # Verify Shapley efficiency
    # ----------------------------------------------------

    testthat::expect_equal(
      sum(vp$partition_table$Shapley_R2),
      vp$incremental_r2,
      tolerance = 1e-6
    )

    testthat::expect_lte(
      vp$efficiency_error,
      1e-6
    )

    # ----------------------------------------------------
    # Verify percentages when available
    # ----------------------------------------------------

    if (
      all(is.finite(vp$partition_table$Percent))
    ) {

      testthat::expect_equal(
        sum(vp$partition_table$Percent),
        100,
        tolerance = 1e-6
      )

    } else {

      testthat::expect_true(
        all(is.na(vp$partition_table$Percent))
      )

    }

    # ----------------------------------------------------
    # Verify interpretation
    # ----------------------------------------------------

    testthat::expect_type(
      vp$interpretation,
      "character"
    )

    testthat::expect_gt(
      nchar(vp$interpretation),
      0L
    )

  }
)
