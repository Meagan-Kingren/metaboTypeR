#' Summarize Time-Series Data
#'
#' Generate grouped summaries across time-series channels.
#'
#' Automatically uses QC variables when available.
#'
#' @param data Input dataset.
#' @param variable Variable to summarize.
#' @param group_var Grouping variable.
#' @param time_var Time variable.
#' @param prefer_qc Use QC variables when available.
#'
#' @return Summary data frame.
#'
#' @export

summarize_timeseries <- function(
    data,
    variable,
    group_var = "group",
    time_var = "exp.hour",
    prefer_qc = TRUE
) {

  variable <-

    resolve_qc_variable(
      data,
      variable,
      prefer_qc
    )

  data |>

    dplyr::group_by(

      .data[[group_var]],

      .data[[time_var]]

    ) |>

    dplyr::summarise(

      mean =
        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      sd =
        sd(
          .data[[variable]],
          na.rm = TRUE
        ),

      n =
        sum(
          !is.na(
            .data[[variable]]
          )
        ),

      sem =
        sd / sqrt(n),

      .groups = "drop"

    )

}
