#' Summarize Circadian Variable
#'
#' Summarize a variable by Light/Dark cycle.
#'
#' @param data Input dataset.
#' @param variable Variable to summarize.
#' @param group_var Grouping variable.
#' @param cycle_var Light/Dark variable.
#'
#' @return Data frame.
#'
#' @export

summarize_circadian <- function(
    data,
    variable,
    group_var = "group",
    cycle_var = "LightDark"
) {

  data |>

    dplyr::group_by(

      .data[[group_var]],

      .data[[cycle_var]]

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
