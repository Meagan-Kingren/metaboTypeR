# Tests for mt_add_attribution()

test_that(
  "mt_add_attribution rejects invalid analysis objects",
  {

    expect_error(

      mt_add_attribution(
        analysis = list(),
        outcome = "kcal_hr_M",
        explanatory_covariates = "housing_temp"
      ),

      "metabo_analysis"

    )

  }
)

test_that(
  "mt_add_attribution rejects missing variables",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    expect_error(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        explanatory_covariates = "Missing_Variable"
      ),

      "Missing attribution columns"

    )

  }
)

test_that(
  "mt_add_attribution rejects overlapping covariates",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    expect_error(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        adjustment_covariates = "housing_temp",
        explanatory_covariates = "housing_temp"
      ),

      "both adjustment and explanatory"

    )

  }
)

test_that(
  "mt_add_attribution stores driver results",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    analysis <- suppressWarnings(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        analysis_type = "driver",
        adjustment_covariates = c(
          "sex",
          "exp.day"
        ),
        explanatory_covariates = "housing_temp"
      )

    )

    expect_true(
      "kcal_hr_M__driver" %in%
        names(analysis$attribution)
    )

    result <- analysis$attribution$kcal_hr_M__driver

    expect_true(
      is.list(result$stability)
    )

    expect_true(
      result$stability$stability_level %in%
        c("stable", "caution", "unstable")
    )

    expect_equal(
      result$analysis_type,
      "driver"
    )

  }
)

test_that(
  "mt_add_attribution stores mechanism results",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    analysis <- suppressWarnings(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        analysis_type = "mechanism",
        adjustment_covariates = c(
          "sex",
          "exp.day",
          "housing_temp"
        ),
        explanatory_covariates = c(
          "FoodInA_QC",
          "BodyMass_Mnz_QC",
          "PedMeters_QC"
        )
      )

    )

    expect_true(
      "kcal_hr_M__mechanism" %in%
        names(analysis$attribution)
    )

    result <- analysis$attribution$kcal_hr_M__mechanism

    expect_true(
      is.list(result$stability)
    )

    expect_equal(
      result$analysis_type,
      "mechanism"
    )

  }
)

test_that(
  "mt_add_attribution prevents accidental overwriting",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    analysis <- suppressWarnings(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        analysis_type = "driver",
        adjustment_covariates = c(
          "sex",
          "exp.day"
        ),
        explanatory_covariates = "housing_temp"
      )

    )

    expect_error(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        analysis_type = "driver",
        adjustment_covariates = c(
          "sex",
          "exp.day"
        ),
        explanatory_covariates = "housing_temp"
      ),

      "already exists"

    )

  }
)

test_that(
  "mt_add_attribution preserves original analysis data",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    original_data <- analysis$data

    analysis <- suppressWarnings(

      mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        analysis_type = "driver",
        adjustment_covariates = c(
          "sex",
          "exp.day"
        ),
        explanatory_covariates = "housing_temp"
      )

    )

    expect_identical(
      analysis$data,
      original_data
    )

  }
)
