#' Assign Circadian Phase
#'
#' Assign light and dark cycle classifications using
#' settings stored in a metabo_config object.
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param datetime_col Datetime column.
#'
#' @return Data frame with Cycle and LightDark columns.
#'
#' @export

assign_circadian <- function(
    data,
    config,
    datetime_col = "DateTime"
) {

  validate_config(config)

  if (!check_columns(
    data,
    datetime_col
  )) {
    return(data)
  }

  lights_on <- config$lights_on
  lights_off <- config$lights_off

  hrs <- lubridate::hour(
    data[[datetime_col]]
  )

  # Standard lights-on < lights-off design
  if(lights_on < lights_off) {

    light_period <-
      hrs >= lights_on &
      hrs < lights_off

  } else {

    # Handles reverse circadian schedules
    light_period <-
      hrs >= lights_on |
      hrs < lights_off

  }

  data$Cycle <-
    ifelse(
      light_period,
      1,
      0
    )

  data$LightDark <-
    factor(
      ifelse(
        light_period,
        "Light",
        "Dark"
      ),
      levels = c(
        "Light",
        "Dark"
      )
    )

  data

}
