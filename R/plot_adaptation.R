#' Plot Metabolic Adaptation Across Experimental Days
#'
#' Visualize changes in a metabolic variable across
#' experimental days, grouped by experimental condition.
#'
#' @param data Data frame containing metabolic measurements.
#' @param variable Character string identifying the variable to plot.
#' @param group_var Character string identifying the grouping column.
#' @param day_var Character string identifying experimental day.
#' @param prefer_qc Logical. Prefer QC-corrected channels when available.
#' @param interactive Logical. Return an interactive Plotly figure.
#'
#' @return A ggplot or Plotly object.
#'
#' @export

plot_adaptation <- function(

  data,

  variable,

  group_var = "group",

  day_var = "exp.day",

  prefer_qc = TRUE,

  interactive = FALSE

) {

  variable <-

    resolve_qc_variable(
      data,
      variable,
      prefer_qc
    )

  summary_data <-

    data |>

    dplyr::group_by(

      .data[[group_var]],

      .data[[day_var]]

    ) |>

    dplyr::summarise(

      mean =
        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      sem =
        sd(
          .data[[variable]],
          na.rm = TRUE
        ) /
        sqrt(dplyr::n()),

      .groups = "drop"

    )

  p <-

    ggplot2::ggplot(

      summary_data,

      ggplot2::aes(

        x = .data[[day_var]],

        y = mean,

        color = .data[[group_var]],

        text = paste0(

          "Group: ",
          .data[[group_var]],

          "<br>Day: ",
          .data[[day_var]],

          "<br>Value: ",
          round(mean,3)

        )

      )

    ) +

    ggplot2::geom_line() +

    ggplot2::geom_point() +

    ggplot2::theme_bw()

  if(interactive) {

    return(

      plotly::ggplotly(
        p,
        tooltip = "text"
      )

    )

  }

  p

}
