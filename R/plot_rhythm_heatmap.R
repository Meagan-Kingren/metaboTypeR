#' Plot Individual Circadian Rhythm Heatmap
#'
#' Visualize average clock-hour profiles across individual subjects.
#'
#' @param data Data frame containing metabolic measurements.
#' @param variable Character string identifying the variable to plot.
#' @param group_var Character string identifying the grouping column.
#' @param prefer_qc Logical. Prefer QC-corrected channels when available.
#' @param order_by_group Logical. Order subjects by experimental group.
#'
#' @return A ggplot object.
#'
#' @export

plot_rhythm_heatmap <- function(

  data,

  variable,

  group_var = "group",

  prefer_qc = TRUE,

  order_by_group = TRUE

) {

  variable <-

    resolve_qc_variable(

      data,

      variable,

      prefer_qc

    )

  heatmap_data <-

    data |>

    dplyr::mutate(

      clock_hour =

        lubridate::hour(
          DateTime
        )

    ) |>

    dplyr::group_by(

      subject.id,

      .data[[group_var]],

      clock_hour

    ) |>

    dplyr::summarise(

      mean_value =

        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      .groups = "drop"

    )

  if(order_by_group) {

    animal_order <-

      heatmap_data |>

      dplyr::distinct(

        .data[[group_var]],

        subject.id

      ) |>

      dplyr::arrange(

        .data[[group_var]],

        subject.id

      ) |>

      dplyr::pull(
        subject.id
      )

    heatmap_data$subject.id <-

      factor(

        heatmap_data$subject.id,

        levels = animal_order

      )

  }

  ggplot2::ggplot(

    heatmap_data,

    ggplot2::aes(

      x = clock_hour,

      y = subject.id,

      fill = mean_value

    )

  ) +

    ggplot2::geom_tile() +

    ggplot2::facet_wrap(

      stats::as.formula(

        paste(
          "~",
          group_var
        )

      ),

      scales = "free_y"

    ) +

    ggplot2::scale_fill_viridis_c(

      option = "C",

      name = variable

    ) +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = "Clock Hour",

      y = "Animal"

    ) +

    ggplot2::theme(

      panel.grid =
        ggplot2::element_blank(),

      axis.text.y =
        ggplot2::element_text(
          size = 6
        )

    )

}
