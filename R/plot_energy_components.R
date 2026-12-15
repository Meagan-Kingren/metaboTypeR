#' Plot Energy Components
#'
#' Visualize subject-level energy partition metrics.
#'
#' @param metrics Output from calculate_energy_components().
#' @param component Energy component.
#' @param group_var Grouping variable.
#' @param interactive Optional plotly output.
#'
#' @return ggplot or plotly object.
#'
#' @export

plot_energy_components <- function(

  metrics,

  component = "TEE",

  group_var = "group",

  interactive = FALSE

) {

  p <-

    ggplot2::ggplot(

      metrics,

      ggplot2::aes(

        x = .data[[group_var]],

        y = .data[[component]],

        fill = .data[[group_var]],

        text = paste0(

          "Animal: ", subject.id,

          "<br>Group: ", group,

          "<br>Injury: ", injury,

          "<br>Sex: ", sex,

          "<br>Housing: ", housing_temp,

          "<br>", component, ": ",

          round(

            .data[[component]],

            3

          )

        )

      )

    ) +

    ggplot2::geom_boxplot(

      outlier.shape = NA,

      alpha = 0.6

    ) +

    ggplot2::geom_jitter(

      width = 0.15,

      size = 2,

      alpha = 0.8

    ) +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = NULL,

      y = component,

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
