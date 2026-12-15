#' Plot Circadian Day Profile
#'
#' Plot average hourly circadian profiles.
#'
#' @param data Input dataset.
#' @param variable Variable.
#' @param group_var Grouping variable.
#' @param prefer_qc Use QC variables when available.
#'
#' @return ggplot object.
#'
#' @export

plot_day_profile <- function(

  data,

  variable,

  group_var = "group",

  prefer_qc = TRUE

) {

  variable <-

    resolve_qc_variable(

      data,

      variable,

      prefer_qc

    )

  profile_data <-

    data |>

    dplyr::mutate(

      clock_hour =

        lubridate::hour(
          DateTime
        )

    ) |>

    dplyr::group_by(

      .data[[group_var]],

      clock_hour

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

        sqrt(

          dplyr::n()

        ),

      .groups = "drop"

    )

  ggplot2::ggplot(

    profile_data,

    ggplot2::aes(

      x = clock_hour,

      y = mean,

      color = .data[[group_var]],

      fill = .data[[group_var]]

    )

  ) +

    ggplot2::annotate(

      "rect",

      xmin = 0,
      xmax = 7,

      ymin = -Inf,
      ymax = Inf,

      fill = "grey90",

      alpha = 0.5

    ) +

    ggplot2::annotate(

      "rect",

      xmin = 19,
      xmax = 24,

      ymin = -Inf,
      ymax = Inf,

      fill = "grey90",

      alpha = 0.5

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

      linewidth = 1.2

    ) +

    ggplot2::theme_bw() +

    ggplot2::scale_x_continuous(

      breaks = seq(
        0,
        23,
        by = 3
      )

    ) +

    ggplot2::labs(

      x = "Clock Hour",

      y = variable,

      color = NULL,

      fill = NULL

    )

}
