#' Plot Metabolic Time-Series Data
#'
#' Visualize longitudinal metabolic measurements across
#' experimental time.
#'
#' @param data Data frame containing metabolic measurements.
#' @param variable Character string identifying the variable to plot.
#' @param group_var Character string identifying the grouping column.
#' @param time_var Character string identifying experimental time.
#' @param prefer_qc Logical. Prefer QC-corrected channels when available.
#' @param dark_cycle_shading Logical. Display dark-cycle shading.
#' @param interactive Logical. Return an interactive Plotly figure.
#'
#' @return A ggplot or Plotly object.
#'
#' @export

plot_timeseries <- function(

  data,

  variable,

  group_var = "group",

  time_var = "exp.hour",

  prefer_qc = TRUE,

  dark_cycle_shading = TRUE,

  interactive = FALSE

) {

  variable <-

    resolve_qc_variable(
      data,
      variable,
      prefer_qc
    )

  summary_data <-

    summarize_timeseries(

      data = data,

      variable = variable,

      group_var = group_var,

      time_var = time_var,

      prefer_qc = FALSE

    )

  p <-

    ggplot2::ggplot(

      summary_data,

      ggplot2::aes(

        x = .data[[time_var]],

        y = mean,

        color = .data[[group_var]],

        fill = .data[[group_var]],

        text = paste0(

          "Group: ",
          .data[[group_var]],

          "<br>Hour: ",
          .data[[time_var]],

          "<br>Mean: ",
          round(mean, 3)

        )

      )

    ) +

    ggplot2::geom_ribbon(

      ggplot2::aes(

        ymin = mean - sem,

        ymax = mean + sem

      ),

      alpha = 0.20,

      color = NA

    ) +

    ggplot2::geom_line(
      linewidth = 1
    ) +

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
