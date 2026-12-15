#' Complete metaboTypeR Processing Pipeline
#'
#' Align experimental time, assign circadian phase,
#' run QC, and merge circadian outputs.
#'
#' @param ts_data Time-series dataset.
#' @param circadian_data Circadian summary dataset.
#' @param config metabo_config object.
#' @param start_time Experimental start datetime.
#'
#' @return Processed dataframe.
#'
#' @export

metabo_process <- function(
    ts_data,
    circadian_data,
    config,
    start_time
) {

  validate_config(config)

  # Record the file's first timestamp before rows before the
  # start are removed: merge_circadian() counts the macro's
  # circadian days from it.
  if (!"file_start" %in% names(ts_data) &&
      "DateTime" %in% names(ts_data)) {
    ts_data$file_start <- min(
      circadian_parse_time(ts_data$DateTime), na.rm = TRUE)
  }

  ts_data <-

    align_experiment(
      ts_data,
      start_time =
        start_time
    )

  ts_data <-

    assign_circadian(
      ts_data,
      config
    )

  ts_data <-

    run_qc(
      ts_data,
      config
    )

  ts_data <-

    merge_circadian(
      ts_data,
      circadian_data,
      lights_on = config$lights_on,
      lights_off = config$lights_off,
      start_time = start_time
    )

  ts_data

}
