#' Plot Circadian Summary
#'
#' Compare light and dark cycle physiology.
#'
#' @param data Circadian dataset.
#' @param variable Variable to plot.
#' @param group_var Group variable.
#' @param cycle_var Character string identifying the light/dark cycle column.
#' @param interactive Logical. Return an interactive Plotly figure.
#'
#' @return ggplot object.
#'
#' @export

plot_circadian_summary <- function(
    data,
    variable,
    group_var = "group"
) {

  summary_data <-

    summarize_circadian(

      data = data,

      variable = variable,

      group_var = group_var

    )

  ggplot2::ggplot(

    summary_data,

    ggplot2::aes(

      x = factor(Cycle),

      y = mean,

      fill = .data[[group_var]]

    )

  ) +

    ggplot2::geom_col(

      position =
        ggplot2::position_dodge()

    ) +

    ggplot2::geom_errorbar(

      ggplot2::aes(

        ymin = mean - sem,

        ymax = mean + sem

      ),

      width = 0.2,

      position =
        ggplot2::position_dodge(
          width = 0.9
        )

    ) +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = "Cycle",

      y = variable,

      fill = NULL

    )

}
