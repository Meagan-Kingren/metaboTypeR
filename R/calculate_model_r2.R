# ============================================================
# calculate_model_r2.R
# metaboTypeR
#
# Calculate Nakagawa marginal R2.
#
# Singularity is assessed separately by model diagnostics.
# Invalid or unavailable R2 estimates are rejected.
# ============================================================

calculate_model_r2 <- function(model) {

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
  # 2. Capture R2 warnings
  # --------------------------------------------------------

  nakagawa <- function(tolerance) {

    warning_messages <- character()

    r2 <- tryCatch(

      withCallingHandlers(

        performance::r2_nakagawa(
          model,
          tolerance = tolerance
        ),

        warning = function(w) {

          warning_messages <<- c(
            warning_messages,
            conditionMessage(w)
          )

          invokeRestart(
            "muffleWarning"
          )
        }
      ),

      error = function(e) {

        stop(
          paste0(
            "Marginal R2 calculation failed: ",
            conditionMessage(e)
          ),
          call. = FALSE
        )
      }
    )

    list(r2 = r2, warnings = warning_messages)
  }

  attempt <- nakagawa(1e-5)

  # A variance component estimated as exactly or nearly zero
  # (e.g. a run effect that a driver absorbs) makes performance
  # drop all random effects from the denominator under its
  # default tolerance. Zero components contribute nothing, so
  # recomputing with a tiny tolerance gives the correct value.
  if (length(attempt$warnings) > 0L &&
      all(grepl("variance components equal|random effect variances|r-squared",
                attempt$warnings, ignore.case = TRUE))) {
    attempt <- nakagawa(0)
  }

  r2_result <- attempt$r2
  warning_messages <- attempt$warnings

  # --------------------------------------------------------
  # 3. Reject unreliable variance estimation
  # --------------------------------------------------------

  if (length(warning_messages) > 0L) {

    stop(
      paste0(
        "Marginal R2 calculation generated warnings: ",
        paste(
          unique(warning_messages),
          collapse = " | "
        )
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 4. Validate marginal R2
  # --------------------------------------------------------

  marginal_r2 <- r2_result$R2_marginal

  if (
    !is.numeric(marginal_r2) ||
    length(marginal_r2) != 1L ||
    !is.finite(marginal_r2)
  ) {

    stop(
      "Marginal R2 is unavailable or nonfinite.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 5. Validate conditional R2
  # --------------------------------------------------------

  conditional_r2 <- r2_result$R2_conditional

  if (
    !is.numeric(conditional_r2) ||
    length(conditional_r2) != 1L ||
    !is.finite(conditional_r2)
  ) {

    stop(
      paste(
        "Conditional R2 is unavailable.",
        "Random-effect variance estimation",
        "may be unreliable."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 6. Return marginal R2
  # --------------------------------------------------------

  as.numeric(
    marginal_r2
  )
}
