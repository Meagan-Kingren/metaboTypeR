# ============================================================
# check_attribution_stability.R
# metaboTypeR
#
# Evaluate numerical and attribution stability.
# ============================================================

check_attribution_stability <- function(
    attribution_result
) {

  # --------------------------------------------------------
  # 1. Extract components
  # --------------------------------------------------------

  vp <- attribution_result$variance_partition

  if (is.null(vp)) {
    stop(
      "Attribution result is missing variance_partition.",
      call. = FALSE
    )
  }

  tab <- vp$partition_table
  diagnostics <- vp$diagnostics
  total_r2 <- vp$total_partitioned_r2

  if (!is.data.frame(tab) ||
      nrow(tab) == 0L ||
      !all(c("Variable", "Shapley_R2") %in% names(tab))) {

    stop(
      "Invalid attribution partition table.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 2. Validate total attributed R2
  # --------------------------------------------------------

  unstable_total_variance <-
    length(total_r2) != 1L ||
    !is.numeric(total_r2) ||
    !is.finite(total_r2) ||
    total_r2 <= 0

  # --------------------------------------------------------
  # 3. Evaluate Shapley contributions
  # --------------------------------------------------------

  shapley_values <- tab$Shapley_R2

  invalid_shapley_values <- sum(
    !is.finite(shapley_values)
  )

  negative_shapley_values <- sum(
    shapley_values < -1e-8,
    na.rm = TRUE
  )

  # --------------------------------------------------------
  # 4. Evaluate subset diagnostics
  # --------------------------------------------------------

  required_diagnostics <- c(
    "Converged",
    "Singular",
    "Max_Gradient"
  )

  diagnostics_valid <-
    is.data.frame(diagnostics) &&
    nrow(diagnostics) > 0L &&
    all(
      required_diagnostics %in% names(diagnostics)
    )

  if (diagnostics_valid) {

    convergence_failures <- sum(
      is.na(diagnostics$Converged) |
        !diagnostics$Converged
    )

    singular_models <- sum(
      diagnostics$Singular,
      na.rm = TRUE
    )

    unknown_singularity <- sum(
      is.na(diagnostics$Singular)
    )

    missing_gradients <- sum(
      !is.finite(diagnostics$Max_Gradient)
    )

  } else {

    convergence_failures <- NA_integer_
    singular_models <- NA_integer_
    unknown_singularity <- NA_integer_
    missing_gradients <- NA_integer_
  }

  # --------------------------------------------------------
  # 5. Classify stability
  # --------------------------------------------------------

  hard_failure <-
    unstable_total_variance ||
    invalid_shapley_values > 0L ||
    (
      diagnostics_valid &&
        (
          convergence_failures > 0L ||
            singular_models > 0L
        )
    )

  incomplete_diagnostics <-
    !diagnostics_valid ||
    (
      diagnostics_valid &&
        (
          unknown_singularity > 0L ||
            missing_gradients > 0L
        )
    )

  if (hard_failure) {

    stability_level <- "unstable"

  } else if (
    incomplete_diagnostics ||
    negative_shapley_values > 0L
  ) {

    stability_level <- "caution"

  } else {

    stability_level <- "stable"
  }

  stable <- identical(
    stability_level,
    "stable"
  )

  # --------------------------------------------------------
  # 6. Construct interpretation
  # --------------------------------------------------------

  interpretation <- switch(
    stability_level,

    stable = paste(
      "Attribution diagnostics passed the implemented",
      "stability checks."
    ),

    caution = paste(
      "Attribution requires caution because some",
      "numerical diagnostics are unavailable or",
      "negative Shapley contributions were detected."
    ),

    unstable = paste(
      "Attribution is classified as unstable because",
      "one or more required numerical or variance",
      "diagnostics failed."
    )
  )

  # --------------------------------------------------------
  # 7. Return results
  # --------------------------------------------------------

  list(
    stable = stable,
    stability_level = stability_level,
    total_partitioned_r2 = total_r2,
    negative_shapley_values =
      negative_shapley_values,
    singular_models = singular_models,
    unstable_total_variance =
      unstable_total_variance,
    convergence_failures =
      convergence_failures,
    missing_gradients =
      missing_gradients,
    invalid_shapley_values =
      invalid_shapley_values,
    interpretation = interpretation
  )
}
