#' Calculate Variable Importance
#'
#' Uses delta AIC relative to baseline.
#'
#' @param comparison_table Output from summarize_models().
#'
#' @return Importance table.
#'
#' @export

variable_importance <- function(
    comparison_table
) {

  baseline_aic <-

    comparison_table$AIC[
      comparison_table$Model ==
        "baseline"
    ]

  out <-

    comparison_table

  out$AIC_improvement <-

    baseline_aic -
    out$AIC

  out

}
