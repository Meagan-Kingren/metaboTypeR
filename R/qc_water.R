#' Quality Control for Water Intake
#'
#' Performs quality control on cumulative water intake
#' measurements exported from Promethion.
#'
#' Steps:
#' - Detect cumulative counter resets
#' - Calculate drinking events
#' - Remove implausible drinking events
#' - Reconstruct cleaned cumulative intake
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param water_col Water intake column.
#' @param subject_col Subject identifier column.
#' @param datetime_col Datetime column.
#'
#' @return Data frame with Water_corrected,
#' Water_event, and Water_QC columns.
#'
#' @export

qc_water <- function(
    data,
    config,
    water_col = "WaterInA_M",
    subject_col = "subject.id",
    datetime_col = "DateTime"
) {

  validate_config(config)

  req <- c(
    water_col,
    subject_col,
    datetime_col
  )

  if (!check_columns(data, req)) {
    return(data)
  }

  max_event <- config$max_water_event

  data <- data |>
    dplyr::arrange(
      .data[[subject_col]],
      .data[[datetime_col]]
    ) |>
    dplyr::group_by(
      .data[[subject_col]]
    ) |>
    dplyr::mutate(

      Water_corrected =
        fix_cumulative_resets(
          .data[[water_col]]
        ),

      Water_event =
        calculate_events(
          Water_corrected
        )

    ) |>
    dplyr::ungroup()

  removed <-

    data$Water_event < 0 |

    data$Water_event > max_event

  removed[is.na(removed)] <- FALSE

  data$Water_event[removed] <- NA

  data <- data |>
    dplyr::group_by(
      .data[[subject_col]]
    ) |>
    dplyr::mutate(

      Water_QC =
        cumsum(
          tidyr::replace_na(
            Water_event,
            0
          )
        )

    ) |>
    dplyr::ungroup()

  append_qc_log(
    data,
    variable = "Water",
    removed = removed
  )

}
