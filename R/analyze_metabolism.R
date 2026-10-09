#' Complete Metabolic Analysis
#'
#' @param ts_data Time-series data.
#' @param circadian_data Circadian data.
#' @param config metabo_config object.
#' @param start_time Experiment start.
#'
#' @return List.
#'
#' @export

analyze_metabolism <- function(
    ts_data,
    circadian_data,
    config,
    start_time
) {

  dat <- metabo_process(

    ts_data = ts_data,

    circadian_data = circadian_data,

    config = config,

    start_time = start_time

  )

  dat <- calculate_energy_components(
    dat
  )

  results <- list(

    data = dat,

    qc_log =
      get_qc_log(dat),

    EE_model =
      fit_energy_model(dat),

    RER_model =
      fit_rer_model(dat),

    REE_model =
      fit_ree_model(dat),

    AEE_model =
      fit_aee_model(dat),

    TEE_model =
      fit_tee_model(dat)

  )

  class(results) <-
    "metabo_results"

  results

}
