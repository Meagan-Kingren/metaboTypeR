# ============================================================
# fit_subset_models.R
# metaboTypeR
#
# Purpose:
# Fit all explanatory-variable subset models required for
# conditional Shapley decomposition.
#
# Features:
# - Adjustment-only baseline
# - All nonempty explanatory subsets
# - Consistent observation set
# - ML estimation
# - Derivative-based numerical diagnostics
# - Optional explanatory-variable standardization
# - Preservation of random-effects structure
#
# ============================================================


fit_subset_models <- function(
    model,
    adjust_vars = c("sex", "exp.day"),
    standardize = FALSE
) {

  # --------------------------------------------------------
  # 1. Validate model
  # --------------------------------------------------------

  if (!inherits(model, "lmerMod")) {

    stop(
      "model must be an lmerMod object.",
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 2. Validate adjustment variables
  # --------------------------------------------------------

  if (
    !is.character(adjust_vars) ||
    anyNA(adjust_vars) ||
    anyDuplicated(adjust_vars)
  ) {

    stop(
      "adjust_vars must be a unique character vector.",
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 3. Validate standardization argument
  # --------------------------------------------------------

  if (
    !is.logical(standardize) ||
    length(standardize) != 1L ||
    is.na(standardize)
  ) {

    stop(
      "standardize must be TRUE or FALSE.",
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 4. Identify explanatory variables
  # --------------------------------------------------------

  partition_vars <- identify_partition_vars(
    model = model,
    adjust_vars = adjust_vars
  )

  if (length(partition_vars) == 0L) {

    stop(
      "No explanatory variables remain after adjustment.",
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 5. Verify adjustment variables exist
  # --------------------------------------------------------

  all_predictors <- extract_predictors(
    model
  )

  missing_adjustments <- setdiff(
    adjust_vars,
    all_predictors
  )

  if (length(missing_adjustments) > 0L) {

    stop(
      paste0(
        "Adjustment variables missing from model: ",
        paste(
          missing_adjustments,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 6. Extract model data
  # --------------------------------------------------------

  # model.frame() preserves the observations used by the
  # original fitted model.

  dat <- stats::model.frame(
    model
  )

  original_n <- nrow(
    dat
  )

  if (original_n == 0L) {

    stop(
      "Model contains no observations.",
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 7. Optional predictor standardization
  # --------------------------------------------------------

  # Standardize numeric explanatory variables only.
  #
  # Adjustment variables are preserved.
  #
  # NOTE:
  # This option does not standardize random-slope variables.
  # Full scaling invariance must be validated separately.

  if (standardize) {

    numeric_vars <- partition_vars[
      vapply(
        dat[partition_vars],
        is.numeric,
        logical(1)
      )
    ]

    for (v in numeric_vars) {

      variable_sd <- stats::sd(
        dat[[v]]
      )

      if (
        !is.finite(variable_sd) ||
        variable_sd <= 0
      ) {

        stop(
          paste0(
            "Cannot standardize variable: ",
            v
          ),
          call. = FALSE
        )
      }

      dat[[v]] <- as.numeric(
        scale(
          dat[[v]]
        )
      )
    }
  }


  # --------------------------------------------------------
  # 8. Generate explanatory subsets
  # --------------------------------------------------------

  # Include the empty explanatory subset.
  #
  # This represents the adjustment-only baseline model.

  subsets <- c(
    list(character(0)),
    generate_submodels(
      partition_vars
    )
  )


  # --------------------------------------------------------
  # 9. Construct subset names
  # --------------------------------------------------------

  subset_names <- vapply(
    subsets,

    function(x) {

      if (length(x) == 0L) {

        ".baseline"

      } else {

        paste(
          sort(x),
          collapse = "+"
        )
      }
    },

    character(1)
  )


  # --------------------------------------------------------
  # 10. Initialize fitted-model list
  # --------------------------------------------------------

  fits <- vector(
    mode = "list",
    length = length(subsets)
  )

  names(fits) <- subset_names


  # --------------------------------------------------------
  # 11. Configure mixed-model optimizer
  # --------------------------------------------------------

  control <- lme4::lmerControl(

    optimizer = "bobyqa",

    optCtrl = list(
      maxfun = 100000
    ),

    calc.derivs = TRUE

  )


  # --------------------------------------------------------
  # 12. Fit every subset model
  # --------------------------------------------------------

  for (i in seq_along(subsets)) {

    current_vars <- subsets[[i]]

    current_name <- subset_names[i]


    # Construct subset formula

    frm <- make_subset_formula(

      model = model,

      predictors = current_vars,

      adjust_vars = adjust_vars

    )


    # Fit using maximum likelihood

    fit <- tryCatch(

      lme4::lmer(

        formula = frm,

        data = dat,

        REML = FALSE,

        control = control

      ),

      error = function(e) {

        stop(

          paste0(
            "Subset model failed [",
            current_name,
            "\\]: ",
            conditionMessage(e)
          ),

          call. = FALSE
        )
      }
    )


    # ----------------------------------------------------
    # 13. Verify observation count
    # ----------------------------------------------------

    fitted_n <- stats::nobs(
      fit
    )

    if (fitted_n != original_n) {

      stop(

        paste0(
          "Observation count changed for subset '",
          current_name,
          "'. Expected ",
          original_n,
          ", obtained ",
          fitted_n,
          "."
        ),

        call. = FALSE
      )
    }


    # ----------------------------------------------------
    # 14. Store fitted model
    # ----------------------------------------------------

    fits[[i]] <- fit
  }


  # --------------------------------------------------------
  # 15. Return fitted subset models
  # --------------------------------------------------------

  fits
}
