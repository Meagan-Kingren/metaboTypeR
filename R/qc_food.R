#' Quality Control for Food Intake
#'
#' Performs quality control on cumulative food intake
#' measurements exported from Promethion.
#'
#' Steps:
#' - Detect cumulative counter resets
#' - Calculate feeding events
#' - Remove implausible feeding events
#' - Reconstruct cleaned cumulative intake
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param food_col Food intake column.
#' @param subject_col Subject identifier column.
#' @param datetime_col Datetime column.
#'
#' @return Data frame with Food_corrected,
#' Food_event, and Food_QC columns.
#'
#' @export

qc_food <- function(
    data,
    config,
    food_col = "FoodInA_M",
    subject_col = "subject.id",
    datetime_col = "DateTime"
) {

  validate_config(config)

  req <- c(
    food_col,
    subject_col,
    datetime_col
  )

  if (!check_columns(data, req)) {
    return(data)
  }

  max_event <- config$max_food_event

  data <- data |>
    dplyr::arrange(
      .data[[subject_col]],
      .data[[datetime_col]]
    ) |>
    dplyr::group_by(
      .data[[subject_col]]
    ) |>
    dplyr::mutate(

      Food_corrected =
        fix_cumulative_resets(
          .data[[food_col]]
        ),

      Food_event =
        calculate_events(
          Food_corrected
        )

    ) |>
    dplyr::ungroup()

  removed <-

    data$Food_event < 0 |

    data$Food_event > max_event

  removed[is.na(removed)] <- FALSE

  data$Food_event[removed] <- NA

  data <- data |>
    dplyr::group_by(
      .data[[subject_col]]
    ) |>
    dplyr::mutate(

      Food_QC =
        cumsum(
          tidyr::replace_na(
            Food_event,
            0
          )
        )

    ) |>
    dplyr::ungroup()

  append_qc_log(
    data,
    variable = "Food",
    removed = removed
  )

}
