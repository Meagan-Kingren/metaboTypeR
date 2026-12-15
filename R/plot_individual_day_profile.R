#' Plot Individual Circadian Profiles
#'
#' Visualize subject-level average 24-hour metabolic profiles
#' with optional group mean overlays.
#'
#' @param data Data frame containing metabolic measurements.
#' @param variable Character string identifying the variable to plot.
#' @param group_var Character string identifying the grouping column.
#' @param prefer_qc Logical. Prefer QC-corrected channels when available.
#' @param alpha Numeric transparency for individual trajectories.
#' @param show_group_mean Logical. Overlay group mean trajectories.
#' @param interactive Logical. Return an interactive Plotly figure.
#'
#' @return A ggplot or Plotly object.
#'
#' @export

plot_individual_day_profile <- function(

  data,

  variable,

  group_var = "group",

  prefer_qc = TRUE,

  alpha = 0.25,

  show_group_mean = TRUE,

  interactive = FALSE

) {

  variable <-

    resolve_qc_variable(

      data,

      variable,

      prefer_qc

    )

  individual_profiles <-

    data |>

    dplyr::mutate(

      clock_hour =

        lubridate::hour(
          DateTime
        )

    ) |>

    dplyr::group_by(

      subject.id,

      group,

      sex,

      housing_temp,

      injury,

      clock_hour

    ) |>

    dplyr::summarise(

      mean_value =

        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      .groups = "drop"

    ) |>

    dplyr::mutate(

      grouping_value =

        .data[[group_var]],

      tooltip = paste0(

        "Animal: ", subject.id,

        "<br>Group: ", group,

        "<br>Injury: ", injury,

        "<br>Sex: ", sex,

        "<br>Housing: ", housing_temp,

        "<br>Hour: ", clock_hour,

        "<br>", variable, ": ",

        round(mean_value, 3)

      )

    )

  p <-

    ggplot2::ggplot(

      individual_profiles,

      ggplot2::aes(

        x = clock_hour,

        y = mean_value,

        group = subject.id,

        color = grouping_value,

        text = tooltip

      )

    ) +

    ggplot2::geom_line(
      alpha = alpha
    )

  if(show_group_mean) {

    group_mean <-

      individual_profiles |>

      dplyr::group_by(

        grouping_value,

        clock_hour

      ) |>

      dplyr::summarise(

        mean_value =

          mean(
            mean_value,
            na.rm = TRUE
          ),

        .groups = "drop"

      )

    p <-

      p +

      ggplot2::geom_line(

        data = group_mean,

        ggplot2::aes(

          x = clock_hour,

          y = mean_value,

          color = grouping_value,

          group = grouping_value

        ),

        linewidth = 2,

        inherit.aes = FALSE

      )

  }

  p <-

    p +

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

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = "Clock Hour",

      y = variable,

      color = NULL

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
