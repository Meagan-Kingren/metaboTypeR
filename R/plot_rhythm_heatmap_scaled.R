#' Plot Scaled Rhythm Heatmap
#'
#' Visualize circadian organization after scaling
#' values within each animal.
#'
#' @param data Input dataset.
#' @param variable Variable to visualize.
#' @param group_var Grouping variable.
#' @param subject_var Subject identifier.
#' @param prefer_qc Use QC variable if available.
#' @param scaling Scaling method.
#' @param order_by_group Order animals by grouping variable.
#'
#' @return ggplot object.
#'
#' @export

plot_rhythm_heatmap_scaled <- function(

  data,

  variable,

  group_var = "group",

  subject_var = "subject.id",

  prefer_qc = TRUE,

  scaling = c(
    "zscore",
    "none",
    "percent_max",
    "centered"
  ),

  order_by_group = TRUE

) {

  scaling <- match.arg(scaling)

  variable <-

    resolve_qc_variable(

      data,

      variable,

      prefer_qc

    )

  heatmap_data <-

    data |>

    dplyr::mutate(

      circadian_hour =

        exp.hour %% 24

    ) |>

    dplyr::group_by(

      .data[[subject_var]],

      .data[[group_var]],

      circadian_hour

    ) |>

    dplyr::summarise(

      mean_value =

        mean(

          .data[[variable]],

          na.rm = TRUE

        ),

      .groups = "drop"

    )

  #
  # Scaling
  #

  heatmap_data <-

    heatmap_data |>

    dplyr::group_by(

      .data[[subject_var]]

    ) |>

    dplyr::mutate(

      scaled_value =

        dplyr::case_when(

          scaling == "none" ~

            mean_value,

          scaling == "zscore" ~

            as.numeric(
              scale(mean_value)
            ),

          scaling == "percent_max" ~

            mean_value /
            max(
              mean_value,
              na.rm = TRUE
            ),

          scaling == "centered" ~

            mean_value -
            mean(
              mean_value,
              na.rm = TRUE
            )

        )

    ) |>

    dplyr::ungroup()

  #
  # Order animals
  #

  if(order_by_group) {

    animal_order <-

      heatmap_data |>

      dplyr::distinct(

        .data[[group_var]],

        .data[[subject_var]]

      ) |>

      dplyr::arrange(

        .data[[group_var]],

        .data[[subject_var]]

      ) |>

      dplyr::pull(

        .data[[subject_var]]

      )

    heatmap_data[[subject_var]] <-

      factor(

        heatmap_data[[subject_var]],

        levels = animal_order

      )

  }

  #
  # Color scale
  #

  fill_scale <-

    switch(

      scaling,

      zscore =

        ggplot2::scale_fill_gradient2(

          low = "navy",

          mid = "white",

          high = "firebrick",

          midpoint = 0,

          name = "Z-score"

        ),

      centered =

        ggplot2::scale_fill_gradient2(

          low = "navy",

          mid = "white",

          high = "firebrick",

          midpoint = 0,

          name = "Centered"

        ),

      percent_max =

        ggplot2::scale_fill_viridis_c(

          option = "C",

          name = "% Max"

        ),

      none =

        ggplot2::scale_fill_viridis_c(

          option = "C",

          name = variable

        )

    )

  #
  # Plot
  #

  ggplot2::ggplot(

    heatmap_data,

    ggplot2::aes(

      x = circadian_hour,

      y = .data[[subject_var]],

      fill = scaled_value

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

    fill_scale +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = "Circadian Hour",

      y = "Animal"

    ) +

    ggplot2::theme(

      panel.grid =

        ggplot2::element_blank(),

      axis.text.y =

        ggplot2::element_text(

          size = 6

        ),

      strip.background =

        ggplot2::element_rect(

          fill = "grey95"

        )

    )

}
