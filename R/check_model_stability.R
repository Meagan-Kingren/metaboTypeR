# ============================================================
# check_model_stability.R
# ============================================================

check_model_stability <- function(models) {

  if (!is.list(models) ||
      length(models) == 0L) {
    stop(
      "models must be a non-empty list.",
      call. = FALSE
    )
  }

  out <- lapply(
    seq_along(models),
    function(i) {

      mod <- models[[i]]

      if (!inherits(mod, "merMod")) {
        stop(
          paste(
            "Invalid model:",
            names(models)[i]
          ),
          call. = FALSE
        )
      }

      conv <- mod@optinfo$conv

      optimizer_code <- conv$opt

      optimizer_ok <-
        !is.null(optimizer_code) &&
        length(optimizer_code) == 1L &&
        !is.na(optimizer_code) &&
        optimizer_code == 0

      lme4_messages <- conv$lme4$messages

      lme4_ok <-
        is.null(lme4_messages) ||
        length(lme4_messages) == 0L

      converged <- optimizer_ok && lme4_ok

      singular <- lme4::isSingular(
        mod,
        tol = 1e-4
      )

      gradient <- mod@optinfo$derivs$gradient

      max_gradient <- if (
        is.numeric(gradient) &&
        length(gradient) > 0L &&
        all(is.finite(gradient))
      ) {
        max(abs(gradient))
      } else {
        NA_real_
      }

      data.frame(
        Model = names(models)[i],
        Converged = converged,
        Singular = singular,
        Max_Gradient = max_gradient,
        stringsAsFactors = FALSE
      )
    }
  )

  result <- do.call(
    rbind,
    out
  )

  rownames(result) <- NULL

  result
}
