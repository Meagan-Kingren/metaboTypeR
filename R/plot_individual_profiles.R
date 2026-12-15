#' Plot Individual Profiles
#'
#' Display individual animal trajectories.
#'
#' @param data Input dataset.
#' @param variable Variable to visualize.
#' @param group_var Grouping variable.
#' @param subject_var Subject identifier.
#' @param time_var Time variable.
#' @param prefer_qc Use QC variable if available.
#' @param alpha Transparency of individual lines.
#' @param show_group_mean Overlay group mean.
#' @param interactive Interactive plotly output.
#'
#' @return ggplot or plotly object.
#'
#' @export

plot_individual_profiles <- function(

  data,

  variable,

  group_var = "group",

  subject_var = "subject.id",

  time_var = "exp.hour",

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

  plotting_data <-

    data |>

    dplyr::mutate(

      tooltip = paste0(

        "Animal: ",

        .data[[subject_var]],

        "<br>Group: ",

        .data[[group_var]],

        "<br>Time: ",

        .data[[time_var]],

        "<br>",

        variable,

        ": ",

        round(

          .data[[variable]],

          3

        )

      )

    )

  p <-

    ggplot2::ggplot(

      plotting_data,

      ggplot2::aes(

        x = .data[[time_var]],

        y = .data[[variable]],

        group = .data[[subject_var]],

        color = .data[[group_var]],

        text = tooltip

      )

    ) +

    ggplot2::geom_line(

      alpha = alpha

    )

  if(show_group_mean) {

    summary_data <-

      plotting_data |>

      dplyr::group_by(

        .data[[group_var]],

        .data[[time_var]]

      ) |>

      dplyr::summarise(

        mean_value =

          mean(

            .data[[variable]],

            na.rm = TRUE

          ),

        .groups = "drop"

      )

    p <-

      p +

      ggplot2::geom_line(

        data = summary_data,

        ggplot2::aes(

          x = .data[[time_var]],

          y = mean_value,

          group = .data[[group_var]],

          color = .data[[group_var]]

        ),

        linewidth = 1.5,

        inherit.aes = FALSE

      )

  }

  p <-

    p +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = time_var,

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
