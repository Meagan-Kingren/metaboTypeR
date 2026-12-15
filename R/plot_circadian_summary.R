#' Plot Circadian Summary
#'
#' @export

plot_circadian_summary <- function(

  data,

  variable,

  group_var = "group",

  cycle_var = "LightDark",

  interactive = FALSE

) {

  summary_data <-

    summarize_circadian(

      data,

      variable,

      group_var,

      cycle_var

    )

  p <-

    ggplot2::ggplot(

      summary_data,

      ggplot2::aes(

        x = .data[[cycle_var]],

        y = mean,

        fill = .data[[group_var]],

        text = paste0(

          "Group: ",
          .data[[group_var]],

          "<br>Cycle: ",
          .data[[cycle_var]],

          "<br>Mean: ",
          round(mean,3)

        )

      )

    ) +

    ggplot2::geom_col(

      position =
        ggplot2::position_dodge()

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
