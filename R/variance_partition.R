# ============================================================
# variance_partition.R
# metaboTypeR
#
# Conditional Shapley variance partitioning.
# Reuses subset models for attribution and diagnostics.
# ============================================================

variance_partition <- function(
    model,
    adjust_vars = c("sex", "exp.day"),
    standardize = FALSE
) {

  # --------------------------------------------------------
  # 1. Validate standardization configuration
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

  if (standardize) {
    stop(
      paste(
        "standardize = TRUE is not yet supported",
        "by the validated Shapley workflow."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 2. Fit subsets once
  # --------------------------------------------------------

  fits <- fit_subset_models(
    model = model,
    adjust_vars = adjust_vars,
    standardize = FALSE
  )

  # --------------------------------------------------------
  # 3. Calculate Shapley contributions
  # --------------------------------------------------------

  tab <- shapley_r2(
    model = model,
    adjust_vars = adjust_vars,
    fits = fits
  )

  baseline_r2 <- attr(tab, "baseline_r2")
  full_r2 <- attr(tab, "full_r2")
  incremental_r2 <- attr(tab, "incremental_r2")
  efficiency_error <- attr(tab, "efficiency_error")

  # --------------------------------------------------------
  # 4. Evaluate the same fitted subset models
  # --------------------------------------------------------

  diagnostics <- check_model_stability(
    fits
  )

  total_r2 <- sum(tab$Shapley_R2)

  # --------------------------------------------------------
  # 5. Determine percentage interpretability
  # --------------------------------------------------------

  numerical_ok <-
    all(diagnostics$Converged %in% TRUE) &&
    all(diagnostics$Singular %in% FALSE) &&
    all(is.finite(diagnostics$Max_Gradient))

  variance_ok <-
    is.finite(total_r2) &&
    total_r2 > 0 &&
    all(is.finite(tab$Shapley_R2)) &&
    all(tab$Shapley_R2 >= 0)

  percentages_interpretable <-
    numerical_ok && variance_ok

  if (percentages_interpretable) {

    tab$Percent <- 100 *
      tab$Shapley_R2 /
      total_r2

  } else {

    tab$Percent <- NA_real_

    warning(
      paste(
        "Attribution diagnostics indicate that",
        "percentage contributions require caution."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 6. Construct interpretation
  # --------------------------------------------------------

  interpretation <- if (percentages_interpretable) {

    paste0(
      "Conditional Shapley decomposition of ",
      "Nakagawa marginal R2. ",
      "The explanatory variables contributed ",
      "an incremental marginal R2 of ",
      round(incremental_r2, 4),
      "."
    )

  } else {

    paste(
      "Attribution percentages were withheld",
      "because numerical or variance diagnostics",
      "require further evaluation."
    )
  }

  # --------------------------------------------------------
  # 7. Construct result
  # --------------------------------------------------------

  out <- list(
    partition_table = tab,
    diagnostics = diagnostics,
    total_partitioned_r2 = total_r2,
    method = "Conditional Shapley decomposition",
    adjust_vars = adjust_vars,
    interpretation = interpretation,
    baseline_r2 = baseline_r2,
    full_r2 = full_r2,
    incremental_r2 = incremental_r2,
    efficiency_error = efficiency_error
  )

  class(out) <- "variance_partition"

  out
}
