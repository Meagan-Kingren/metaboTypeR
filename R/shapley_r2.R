#' Calculate conditional Shapley contributions to marginal R2
#'
#' Calculates exact conditional Shapley contributions for the fixed-effect
#' predictors in a mixed-effects model. Variables listed in `adjust_vars`
#' are included in every subset model but do not receive Shapley
#' contributions.
#'
#' The value function is Nakagawa marginal R2. The adjustment-only model is
#' used as the baseline, so the Shapley contributions sum to the difference
#' between the full-model marginal R2 and the adjustment-only marginal R2.
#'
#' Precomputed subset models may be supplied through `fits`. This allows the
#' same fitted models to be reused for attribution and numerical diagnostics,
#' avoiding duplicate model fitting.
#'
#' @param model An `lmerMod` object containing the adjustment and explanatory
#'   variables to be evaluated.
#' @param adjust_vars A character vector naming variables that should be
#'   included in every subset model but excluded from Shapley attribution.
#'   Defaults to `c("sex", "exp.day")`.
#' @param fits Optional named list of precomputed `lmerMod` subset models,
#'   including the adjustment-only model named `".baseline"`. The remaining
#'   names must correspond to every nonempty combination of the explanatory
#'   variables, with variable names sorted and joined by `"+"`. If `NULL`,
#'   the required subset models are fitted internally.
#'
#' @return A data frame with one row per attributed explanatory variable and
#'   the following columns:
#'
#'   \describe{
#'     \item{Variable}{Name of the attributed explanatory variable.}
#'     \item{Shapley_R2}{Conditional Shapley contribution to incremental
#'       Nakagawa marginal R2.}
#'   }
#'
#'   The returned data frame also contains the following attributes:
#'
#'   \describe{
#'     \item{baseline_r2}{Marginal R2 of the adjustment-only model.}
#'     \item{full_r2}{Marginal R2 of the full model.}
#'     \item{incremental_r2}{Difference between full and baseline marginal R2.}
#'     \item{efficiency_error}{Absolute difference between the sum of the
#'       Shapley contributions and the incremental marginal R2.}
#'   }
#'
#' @details
#' For explanatory variable \eqn{v}, the contribution is calculated across
#' every subset that excludes \eqn{v}. Each marginal contribution is weighted
#' using the exact Shapley weight:
#'
#' \deqn{
#'   \frac{|S|!(p-|S|-1)!}{p!}
#' }
#'
#' where \eqn{S} is a subset of the remaining explanatory variables and
#' \eqn{p} is the total number of explanatory variables.
#'
#' All required subset R2 estimates must be finite. The function also checks
#' the Shapley efficiency property and stops if the absolute efficiency error
#' exceeds `1e-6`.
#'
#' @examples
#' \dontrun{
#' model <- build_model(
#'   data = analysis_data,
#'   outcome = "kcal_hr_M",
#'   predictors = c(
#'     "sex",
#'     "exp.day",
#'     "housing_temp",
#'     "Food_QC",
#'     "BodyMass_QC"
#'   )
#' )
#'
#' contributions <- shapley_r2(
#'   model = model,
#'   adjust_vars = c(
#'     "sex",
#'     "exp.day",
#'     "housing_temp"
#'   )
#' )
#'
#' contributions
#' }
#'
#' @export
shapley_r2 <- function(
    model,
    adjust_vars = c("sex", "exp.day"),
    fits = NULL
) {

  # --------------------------------------------------------
  # 1. Identify attributed variables
  # --------------------------------------------------------

  vars <- identify_partition_vars(
    model = model,
    adjust_vars = adjust_vars
  )

  p <- length(vars)

  if (p == 0L) {

    stop(
      "No explanatory variables available.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 2. Obtain subset models
  # --------------------------------------------------------

  if (is.null(fits)) {

    fits <- fit_subset_models(
      model = model,
      adjust_vars = adjust_vars
    )
  }

  # --------------------------------------------------------
  # 3. Determine required subsets
  # --------------------------------------------------------

  expected_subsets <- c(
    list(character(0)),
    generate_submodels(vars)
  )

  expected_names <- vapply(
    expected_subsets,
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
  # 4. Validate precomputed fits
  # --------------------------------------------------------

  if (
    !is.list(fits) ||
    length(fits) != length(expected_names) ||
    is.null(names(fits)) ||
    anyDuplicated(names(fits)) ||
    !setequal(names(fits), expected_names)
  ) {

    stop(
      "Precomputed fits do not match required subsets.",
      call. = FALSE
    )
  }

  valid_model_classes <- vapply(
    fits,
    inherits,
    logical(1),
    what = "lmerMod"
  )

  if (!all(valid_model_classes)) {

    stop(
      "All subset fits must be lmerMod objects.",
      call. = FALSE
    )
  }

  observation_counts <- vapply(
    fits,
    stats::nobs,
    numeric(1)
  )

  if (length(unique(observation_counts)) != 1L) {

    stop(
      "Subset models use different observation counts.",
      call. = FALSE
    )
  }

  # Place models in the required deterministic order.

  fits <- fits[
    expected_names
  ]

  # --------------------------------------------------------
  # 5. Calculate marginal R2 for each subset
  # --------------------------------------------------------

  r2_values <- vapply(
    fits,
    calculate_model_r2,
    numeric(1)
  )

  if (any(!is.finite(r2_values))) {

    stop(
      "One or more subset models returned invalid R2.",
      call. = FALSE
    )
  }

  baseline_r2 <- unname(
    r2_values[[".baseline"]]
  )

  full_name <- paste(
    sort(vars),
    collapse = "+"
  )

  full_r2 <- unname(
    r2_values[[full_name]]
  )

  # --------------------------------------------------------
  # 6. Calculate exact conditional Shapley contributions
  # --------------------------------------------------------

  contributions <- stats::setNames(
    numeric(p),
    vars
  )

  for (v in vars) {

    remaining <- setdiff(
      vars,
      v
    )

    subsets <- c(
      list(character(0)),
      if (length(remaining) > 0L) {
        generate_submodels(remaining)
      } else {
        list()
      }
    )

    contribution <- 0

    for (S in subsets) {

      k <- length(S)

      weight <- exp(
        lgamma(k + 1) +
          lgamma(p - k) -
          lgamma(p + 1)
      )

      S_name <- if (k == 0L) {

        ".baseline"

      } else {

        paste(
          sort(S),
          collapse = "+"
        )
      }

      Sv_name <- paste(
        sort(
          c(S, v)
        ),
        collapse = "+"
      )

      contribution <-
        contribution +
        weight *
        (
          r2_values[[Sv_name]] -
            r2_values[[S_name]]
        )
    }

    contributions[[v]] <- contribution
  }

  # --------------------------------------------------------
  # 7. Verify Shapley efficiency
  # --------------------------------------------------------

  incremental_r2 <- full_r2 - baseline_r2

  efficiency_error <- abs(
    sum(contributions) -
      incremental_r2
  )

  if (
    !is.finite(efficiency_error) ||
    efficiency_error > 1e-6
  ) {

    stop(
      paste0(
        "Shapley efficiency check failed: ",
        signif(
          efficiency_error,
          6
        )
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 8. Construct result
  # --------------------------------------------------------

  out <- data.frame(
    Variable = names(contributions),
    Shapley_R2 = as.numeric(contributions),
    row.names = NULL
  )

  out <- out[
    order(
      out$Shapley_R2,
      decreasing = TRUE
    ),
    ,
    drop = FALSE
  ]

  rownames(out) <- NULL

  attr(out, "baseline_r2") <- baseline_r2
  attr(out, "full_r2") <- full_r2
  attr(out, "incremental_r2") <- incremental_r2
  attr(out, "efficiency_error") <- efficiency_error

  out
}
