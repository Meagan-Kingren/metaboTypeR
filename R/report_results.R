#' Report Results
#'
#' Generate a complete report object.
#'
#' @param results metabo_explanation object.
#'
#' @return metabo_report object.
#'
#' @export

report_results <- function(
    results
) {

  report <- list(

    interpretation =
      results$interpretation,

    results_text =
      generate_results_text(
        results
      ),

    model_table =
      results$model_table,

    treatment_attenuation =
      results$treatment_attenuation,

    effect_sizes =
      results$effect_sizes,

    variance_partition =
      results$variance_partition,

    diagnostics =
      results$
      variance_partition$
      diagnostics,

    variance_plot =
      plot_variance_partition(
        results$
          variance_partition
      )

  )

  class(report) <-

    "metabo_report"

  report

}
