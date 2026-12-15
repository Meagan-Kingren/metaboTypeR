# ============================================================
# test-attribution-regression.R
# metaboTypeR
#
# Regression tests for conditional Shapley attribution.
#
# Tests:
# 1. Adjustment-variable forwarding
# 2. Conditional predictor selection
# 3. Subset enumeration
# 4. Shapley efficiency
# 5. Single-variable attribution
# 6. Precomputed subset reuse
# 7. Invalid precomputed fits
# 8. Numerical diagnostic availability
# 9. Stability classification
#
# ============================================================


# ------------------------------------------------------------
# 1. Create reproducible longitudinal test data
# ------------------------------------------------------------

set.seed(20261215)

n_subjects <- 40L
n_days <- 10L

test_data <- expand.grid(
  subject.id = seq_len(n_subjects),
  exp.day = seq_len(n_days)
)

test_data$subject.id <- factor(
  test_data$subject.id
)

n <- nrow(test_data)

subject_sex <- sample(
  c("Female", "Male"),
  n_subjects,
  replace = TRUE
)

subject_temp <- sample(
  c("RT", "TN"),
  n_subjects,
  replace = TRUE
)

test_data$sex <- factor(
  subject_sex[
    as.integer(test_data$subject.id)
  ]
)

test_data$housing_temp <- factor(
  subject_temp[
    as.integer(test_data$subject.id)
  ]
)

test_data$Food_QC <- pmax(
  0,
  25 +
    0.8 * test_data$exp.day +
    rnorm(n, 0, 5)
)

test_data$BodyMass_QC <- pmax(
  1,
  25 +
    rnorm(n, 0, 3)
)

# Generate subject-specific random intercepts and slopes.

subject_intercepts <- rnorm(
  n_subjects,
  0,
  0.35
)

subject_slopes <- rnorm(
  n_subjects,
  0,
  0.025
)

subject_index <- as.integer(
  test_data$subject.id
)

test_data$kcal_hr_M <-
  2.0 +
  0.03 * test_data$exp.day +
  0.45 * (test_data$housing_temp == "RT") +
  0.015 * test_data$Food_QC +
  0.025 * test_data$BodyMass_QC +
  subject_intercepts[subject_index] +
  subject_slopes[subject_index] *
  test_data$exp.day +
  rnorm(n, 0, 0.12)


# ------------------------------------------------------------
# 2. Obtain package functions
# ------------------------------------------------------------

get_mt_function <- function(name) {

  getFromNamespace(
    name,
    "metaboTypeR"
  )
}

build_model_test <- get_mt_function(
  "build_model"
)

fit_subsets_test <- get_mt_function(
  "fit_subset_models"
)

shapley_test <- get_mt_function(
  "shapley_r2"
)

partition_test <- get_mt_function(
  "variance_partition"
)

stability_test <- get_mt_function(
  "check_attribution_stability"
)

model_stability_test <- get_mt_function(
  "check_model_stability"
)

phenotype_test <- get_mt_function(
  "explain_phenotype"
)


# ------------------------------------------------------------
# 3. Fit a common test model
# ------------------------------------------------------------

full_model <- build_model_test(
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


# ============================================================
# TEST 1
# Adjustment variables are forwarded correctly
# ============================================================

testthat::test_that(
  "adjustment variables are forwarded correctly",
  {

    result <- phenotype_test(
      data = test_data,
      outcome = "kcal_hr_M",
      adjustment_covariates = c(
        "sex",
        "exp.day",
        "housing_temp"
      ),
      explanatory_covariates = c(
        "Food_QC",
        "BodyMass_QC"
      ),
      analysis_type = "mechanism"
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
  }
)


# ============================================================
# TEST 2
# Correct number of subset models
# ============================================================

testthat::test_that(
  "subset enumeration includes adjustment baseline",
  {

    fits <- fit_subsets_test(
      model = full_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    testthat::expect_length(
      fits,
      4L
    )

    testthat::expect_true(
      ".baseline" %in% names(fits)
    )

    testthat::expect_setequal(
      names(fits),
      c(
        ".baseline",
        "Food_QC",
        "BodyMass_QC",
        "BodyMass_QC+Food_QC"
      )
    )
  }
)


# ============================================================
# TEST 3
# Shapley efficiency
# ============================================================

testthat::test_that(
  "Shapley contributions sum to incremental R2",
  {

    result <- partition_test(
      model = full_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    total_shapley <- sum(
      result$partition_table$Shapley_R2
    )

    testthat::expect_equal(
      total_shapley,
      result$incremental_r2,
      tolerance = 1e-6
    )

    testthat::expect_lte(
      result$efficiency_error,
      1e-6
    )
  }
)


# ============================================================
# TEST 4
# Single-variable attribution
# ============================================================

testthat::test_that(
  "single-variable attribution uses incremental R2",
  {

    single_model <- build_model_test(
      data = test_data,
      outcome = "kcal_hr_M",
      predictors = c(
        "sex",
        "exp.day",
        "housing_temp",
        "Food_QC"
      )
    )

    result <- partition_test(
      model = single_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    testthat::expect_equal(
      nrow(result$partition_table),
      1L
    )

    testthat::expect_identical(
      result$partition_table$Variable,
      "Food_QC"
    )

    testthat::expect_equal(
      result$partition_table$Shapley_R2,
      result$incremental_r2,
      tolerance = 1e-6
    )

    testthat::expect_equal(
      nrow(result$diagnostics),
      2L
    )
  }
)


# ============================================================
# TEST 5
# Precomputed subset reuse
# ============================================================

testthat::test_that(
  "precomputed subsets reproduce direct Shapley results",
  {

    adjustment_vars <- c(
      "sex",
      "exp.day",
      "housing_temp"
    )

    fits <- fit_subsets_test(
      model = full_model,
      adjust_vars = adjustment_vars
    )

    direct <- shapley_test(
      model = full_model,
      adjust_vars = adjustment_vars
    )

    reused <- shapley_test(
      model = full_model,
      adjust_vars = adjustment_vars,
      fits = fits
    )

    testthat::expect_equal(
      direct$Shapley_R2,
      reused$Shapley_R2,
      tolerance = 1e-6
    )

    testthat::expect_equal(
      attr(direct, "incremental_r2"),
      attr(reused, "incremental_r2"),
      tolerance = 1e-6
    )
  }
)


# ============================================================
# TEST 6
# Invalid precomputed subsets are rejected
# ============================================================

testthat::test_that(
  "invalid precomputed subset lists are rejected",
  {

    adjustment_vars <- c(
      "sex",
      "exp.day",
      "housing_temp"
    )

    fits <- fit_subsets_test(
      model = full_model,
      adjust_vars = adjustment_vars
    )

    invalid_fits <- fits[
      names(fits) != ".baseline"
    ]

    testthat::expect_error(
      shapley_test(
        model = full_model,
        adjust_vars = adjustment_vars,
        fits = invalid_fits
      ),
      "Precomputed fits"
    )
  }
)


# ============================================================
# TEST 7
# Numerical diagnostics are populated
# ============================================================

testthat::test_that(
  "subset models provide numerical diagnostics",
  {

    fits <- fit_subsets_test(
      model = full_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    diagnostics <- model_stability_test(
      fits
    )

    testthat::expect_equal(
      nrow(diagnostics),
      4L
    )

    testthat::expect_true(
      all(
        c(
          "Converged",
          "Singular",
          "Max_Gradient"
        ) %in% names(diagnostics)
      )
    )

    testthat::expect_true(
      all(
        is.finite(
          diagnostics$Max_Gradient
        )
      )
    )

    testthat::expect_true(
      all(
        vapply(
          fits,
          function(x) {
            !is.null(
              x@optinfo$derivs$Hessian
            )
          },
          logical(1)
        )
      )
    )
  }
)


# ============================================================
# TEST 8
# Missing gradients trigger caution
# ============================================================

testthat::test_that(
  "missing gradients prevent stable classification",
  {

    result <- partition_test(
      model = full_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    result$diagnostics$Max_Gradient[] <- NA_real_

    phenotype <- list(
      variance_partition = result
    )

    stability <- stability_test(
      phenotype
    )

    testthat::expect_identical(
      stability$stability_level,
      "caution"
    )

    testthat::expect_false(
      stability$stable
    )

    testthat::expect_gt(
      stability$missing_gradients,
      0
    )
  }
)


# ============================================================
# TEST 9
# Convergence failures trigger unstable classification
# ============================================================

testthat::test_that(
  "convergence failures trigger unstable classification",
  {

    result <- partition_test(
      model = full_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    result$diagnostics$Converged[1] <- FALSE

    phenotype <- list(
      variance_partition = result
    )

    stability <- stability_test(
      phenotype
    )

    testthat::expect_identical(
      stability$stability_level,
      "unstable"
    )

    testthat::expect_false(
      stability$stable
    )

    testthat::expect_gt(
      stability$convergence_failures,
      0
    )
  }
)


# ============================================================
# TEST 10
# Singular models trigger unstable classification
# ============================================================

testthat::test_that(
  "singular models trigger unstable classification",
  {

    result <- partition_test(
      model = full_model,
      adjust_vars = c(
        "sex",
        "exp.day",
        "housing_temp"
      )
    )

    result$diagnostics$Singular[1] <- TRUE

    phenotype <- list(
      variance_partition = result
    )

    stability <- stability_test(
      phenotype
    )

    testthat::expect_identical(
      stability$stability_level,
      "unstable"
    )

    testthat::expect_gt(
      stability$singular_models,
      0
    )
  }
)
