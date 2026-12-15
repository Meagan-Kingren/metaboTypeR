#' Plot Day-Night Ratio
#'
#' Compare day/night metabolic organization.
#'
#' @param data Circadian dataset.
#' @param variable Variable to summarize.
#' @param group_var Grouping variable.
#'
#' @return ggplot object.
#'
#' @export

plot_day_night_ratio <- function(
    data,
    variable,
    group_var = "group"
) {

  ratio_data <-

    data |>

    tidyr::pivot_wider(

      names_from = Cycle,

      values_from = dplyr::all_of(variable)

    )

  ratio_data$ratio <-

    ratio_data$Dark /
    ratio_data$Light

  ggplot2::ggplot(

    ratio_data,

    ggplot2::aes(

      x = .data[[group_var]],

      y = ratio,

      fill = .data[[group_var]]

    )

  ) +

    ggplot2::geom_boxplot() +

    ggplot2::theme_bw() +

    ggplot2::labs(

      y = "Dark / Light Ratio"

    )

}
