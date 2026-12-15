#' Plot Rhythm Metrics
#'
#' Interactive visualization of subject-level rhythm metrics.
#'
#' @param metrics Output from calculate_rhythm_metrics().
#' @param metric Metric to visualize.
#' @param group_var Grouping variable.
#' @param interactive Logical.
#'
#' @return ggplot or plotly object.
#'
#' @export

plot_rhythm_metrics <- function(

  metrics,

  metric = "Amplitude",

  group_var = "group",

  interactive = FALSE

) {

  p <-

    ggplot2::ggplot(

      metrics,

      ggplot2::aes(

        x = .data[[group_var]],

        y = .data[[metric]],

        fill = .data[[group_var]],

        text = paste0(

          "Animal: ",
          .data$subject.id,

          "<br>Group: ",
          .data$group,

          "<br>Sex: ",
          .data$sex,

          "<br>Housing: ",
          .data$housing_temp,

          "<br>Injury: ",
          .data$injury,

          "<br>",

          metric,

          ": ",

          round(
            .data[[metric]],
            3
          )

        )

      )

    ) +

    ggplot2::geom_boxplot(

      alpha = 0.50,

      outlier.shape = NA

    ) +

    ggplot2::geom_jitter(

      width = 0.15,

      alpha = 0.80,

      size = 2

    ) +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = NULL,

      y = metric,

      fill = NULL

    ) +

    ggplot2::theme(

      axis.text.x =

        ggplot2::element_text(

          angle = 45,

          hjust = 1

        )

    )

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
