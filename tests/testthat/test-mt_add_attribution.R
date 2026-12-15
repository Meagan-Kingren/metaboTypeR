# ============================================================
# test-mt_add_attribution.R
# metaboTypeR
#
# Public API integration tests.
#
# Does not depend on sham_example.
# ============================================================


# ------------------------------------------------------------
# 1. Invalid analysis objects
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution rejects invalid analysis objects",
  {

    testthat::expect_error(
      metaboTypeR::mt_add_attribution(
        analysis = list(),
        outcome = "kcal_hr_M",
        explanatory_covariates = "housing_temp"
      ),
      "metabo_analysis"
    )

  }
)


# ------------------------------------------------------------
# 2. Missing variables
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution rejects missing variables",
  {

    test_data <- make_attribution_test_data()

    analysis <- metaboTypeR::mt_analysis(
      test_data
    )

    testthat::expect_error(
      metaboTypeR::mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        explanatory_covariates =
          "Missing_Variable"
      ),
      "Missing attribution columns"
    )

  }
)


# ------------------------------------------------------------
# 3. Overlapping covariates
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution rejects overlapping covariates",
  {

    test_data <- make_attribution_test_data()

    analysis <- metaboTypeR::mt_analysis(
      test_data
    )

    testthat::expect_error(
      metaboTypeR::mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        adjustment_covariates =
          "housing_temp",
        explanatory_covariates =
          "housing_temp"
      ),
      "both adjustment and explanatory"
    )

  }
)


# ------------------------------------------------------------
# 4. Driver attribution storage
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution stores driver results",
  {

    test_data <- make_attribution_test_data()

    analysis <- metaboTypeR::mt_analysis(
      test_data
    )

    analysis <- metaboTypeR::mt_add_attribution(
      analysis = analysis,
      outcome = "kcal_hr_M",
      analysis_type = "driver",
      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),
      explanatory_covariates =
        "housing_temp"
    )

    testthat::expect_true(
      "kcal_hr_M__driver" %in%
        names(analysis$attribution)
    )

    result <- analysis$attribution$
      kcal_hr_M__driver

    testthat::expect_identical(
      result$analysis_type,
      "driver"
    )

    testthat::expect_true(
      is.list(result$stability)
    )

    testthat::expect_true(
      result$stability$stability_level %in%
        c("stable", "caution", "unstable")
    )

    testthat::expect_setequal(
      result$variance_partition$
        partition_table$Variable,
      "housing_temp"
    )

    testthat::expect_equal(
      nrow(result$variance_partition$diagnostics),
      2L
    )

  }
)


# ------------------------------------------------------------
# 5. Mechanistic attribution storage
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution stores mechanism results",
  {

    test_data <- make_attribution_test_data()

    analysis <- metaboTypeR::mt_analysis(
      test_data
    )

    analysis <- metaboTypeR::mt_add_attribution(
      analysis = analysis,
      outcome = "kcal_hr_M",
      analysis_type = "mechanism",
      adjustment_covariates = c(
        "sex",
        "exp.day",
        "housing_temp"
      ),
      explanatory_covariates = c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

    testthat::expect_true(
      "kcal_hr_M__mechanism" %in%
        names(analysis$attribution)
    )

    result <- analysis$attribution$
      kcal_hr_M__mechanism

    testthat::expect_identical(
      result$analysis_type,
      "mechanism"
    )

    testthat::expect_identical(
      result$variance_partition$adjust_vars,
      c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    testthat::expect_setequal(
      result$variance_partition$
        partition_table$Variable,
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

    testthat::expect_equal(
      nrow(result$variance_partition$diagnostics),
      4L
    )

    testthat::expect_true(
      is.list(result$stability)
    )

  }
)


# ------------------------------------------------------------
# 6. Accidental overwriting
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution prevents accidental overwriting",
  {

    test_data <- make_attribution_test_data()

    analysis <- metaboTypeR::mt_analysis(
      test_data
    )

    analysis <- metaboTypeR::mt_add_attribution(
      analysis = analysis,
      outcome = "kcal_hr_M",
      analysis_type = "driver",
      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),
      explanatory_covariates =
        "housing_temp"
    )

    testthat::expect_error(
      metaboTypeR::mt_add_attribution(
        analysis = analysis,
        outcome = "kcal_hr_M",
        analysis_type = "driver",
        adjustment_covariates = c(
          "sex",
          "exp.day"
        ),
        explanatory_covariates =
          "housing_temp"
      ),
      "already exists"
    )

  }
)


# ------------------------------------------------------------
# 7. Preserve original data
# ------------------------------------------------------------

testthat::test_that(
  "mt_add_attribution preserves original analysis data",
  {

    test_data <- make_attribution_test_data()

    analysis <- metaboTypeR::mt_analysis(
      test_data
    )

    original_data <- analysis$data

    analysis <- metaboTypeR::mt_add_attribution(
      analysis = analysis,
      outcome = "kcal_hr_M",
      analysis_type = "driver",
      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),
      explanatory_covariates =
        "housing_temp"
    )

    testthat::expect_identical(
      analysis$data,
      original_data
    )

  }
)
