# ============================================================
# test-shapley_r2.R
# metaboTypeR
#
# Structural and numerical tests for shapley_r2().
# ============================================================

testthat::test_that(
  "shapley_r2 returns expected structure and finite values",
  {

    # ----------------------------------------------------
    # 1. Obtain package functions
    # ----------------------------------------------------

    build_model_test <- getFromNamespace(
      "build_model",
      "metaboTypeR"
    )

    shapley_r2_test <- getFromNamespace(
      "shapley_r2",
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
    # 4. Calculate conditional Shapley contributions
    # ----------------------------------------------------

    shp <- shapley_r2_test(
      model = test_mod,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    # ----------------------------------------------------
    # 5. Verify structure
    # ----------------------------------------------------

    testthat::expect_s3_class(
      shp,
      "data.frame"
    )

    testthat::expect_identical(
      names(shp),
      c(
        "Variable",
        "Shapley_R2"
      )
    )

    testthat::expect_equal(
      nrow(shp),
      2L
    )

    # ----------------------------------------------------
    # 6. Verify attributed variables
    # ----------------------------------------------------

    testthat::expect_setequal(
      shp$Variable,
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

    # ----------------------------------------------------
    # 7. Verify finite values
    # ----------------------------------------------------

    testthat::expect_true(
      all(
        is.finite(
          shp$Shapley_R2
        )
      )
    )

    # ----------------------------------------------------
    # 8. Verify R2 attributes
    # ----------------------------------------------------

    required_attributes <- c(
      "baseline_r2",
      "full_r2",
      "incremental_r2",
      "efficiency_error"
    )

    testthat::expect_true(
      all(
        required_attributes %in%
          names(attributes(shp))
      )
    )

    testthat::expect_true(
      is.finite(
        attr(shp, "baseline_r2")
      )
    )

    testthat::expect_true(
      is.finite(
        attr(shp, "full_r2")
      )
    )

    testthat::expect_true(
      is.finite(
        attr(shp, "incremental_r2")
      )
    )

    # ----------------------------------------------------
    # 9. Verify full-minus-baseline relationship
    # ----------------------------------------------------

    testthat::expect_equal(
      attr(shp, "incremental_r2"),
      attr(shp, "full_r2") -
        attr(shp, "baseline_r2"),
      tolerance = 1e-6
    )

    # ----------------------------------------------------
    # 10. Verify Shapley efficiency
    # ----------------------------------------------------

    testthat::expect_equal(
      sum(shp$Shapley_R2),
      attr(shp, "incremental_r2"),
      tolerance = 1e-6
    )

    testthat::expect_lte(
      attr(shp, "efficiency_error"),
      1e-6
    )
  }
)
