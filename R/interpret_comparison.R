#' Interpret Model Comparison
#'
#' @param comparison metabo_comparison object.
#'
#' @return Character output.
#'
#' @export

interpret_comparison <- function(
    comparison
) {

  best_model <-

    comparison$model_table[
      which.min(
        comparison$model_table$AIC
      ),
      "Model"
    ]

  treatment_survives <-

    all(
      comparison$treatment_summary$
        significant
    )

  msg <- paste(

    "Best-supported model:",

    best_model,

    "\nTreatment remains significant:",

    treatment_survives

  )

  cat(msg)

  invisible(msg)

}
