#' Plot Rhythm Summary
#'
#' Visualize rhythm amplitude
#' and day/night ratio.
#'
#' @param rhythm_results Output from analyze_rhythm().
#'
#' @return ggplot object.
#'
#' @export

plot_rhythm_summary <- function(
    rhythm_results
) {

  plot_data <-

    rhythm_results |>

    tidyr::pivot_longer(

      cols = c(

        amplitude,

        day_night_ratio

      ),

      names_to = "Metric",

      values_to = "Value"

    )

  ggplot2::ggplot(

    plot_data,

    ggplot2::aes(

      x = .data[[names(plot_data)[1]]],

      y = Value,

      fill = Metric

    )

  ) +

    ggplot2::geom_col(

      position = "dodge"

    ) +

    ggplot2::theme_bw()

}
