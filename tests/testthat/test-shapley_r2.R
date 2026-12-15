# ============================================================
# test-shapley_r2.R
# metaboTypeR
#
# Structural tests for shapley_r2().
# ============================================================

testthat::test_that(
  "shapley_r2 returns expected structure and finite values",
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
    # Calculate Shapley contributions
    # ----------------------------------------------------

    shp <- metaboTypeR::shapley_r2(
      model = test_mod,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    # ----------------------------------------------------
    # Verify structure
    # ----------------------------------------------------

    testthat::expect_s3_class(
      shp,
      "data.frame"
    )

    testthat::expect_true(
      all(
        c(
          "Variable",
          "Shapley_R2"
        ) %in% names(shp)
      )
    )

    testthat::expect_gt(
      nrow(shp),
      0L
    )

    # ----------------------------------------------------
    # Verify attributed variables
    # ----------------------------------------------------

    testthat::expect_setequal(
      shp$Variable,
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # Verify finite values
    # ----------------------------------------------------

    testthat::expect_true(
      all(
        is.finite(shp$Shapley_R2)
      )
    )

    # ----------------------------------------------------
    # Verify incremental R2
    # ----------------------------------------------------

    testthat::expect_equal(
      sum(shp$Shapley_R2),
      attr(shp, "incremental_r2"),
      tolerance = 1e-6
    )

  }
)
