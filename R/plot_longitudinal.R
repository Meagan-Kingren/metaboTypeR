#' Plot Longitudinal Data
#'
#' @param data Data frame.
#' @param variable Column to plot.
#'
#' @return ggplot object.
#'
#' @export

plot_longitudinal <- function(
    data,
    variable
) {

  if(
    !check_columns(
      data,
      variable
    )
  ) {
    return(NULL)
  }

  ggplot2::ggplot(

    data,

    ggplot2::aes(

      x = exp.day,

      y = .data[[variable]],

      color = housing_temp

    )

  ) +

    ggplot2::geom_smooth() +

    ggplot2::facet_wrap(
      ~sex
    )

}
