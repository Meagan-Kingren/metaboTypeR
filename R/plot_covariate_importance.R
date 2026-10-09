#' Plot Covariate Importance
#'
#' @param comparison metabo_comparison object.
#'
#' @return ggplot.
#'
#' @export

plot_covariate_importance <- function(
    comparison
) {

  dat <-

    comparison$importance_summary

  ggplot2::ggplot(

    dat,

    ggplot2::aes(

      x = stats::reorder(
        Model,
        AIC_improvement
      ),

      y =
        AIC_improvement

    )

  ) +

    ggplot2::geom_col() +

    ggplot2::coord_flip() +

    ggplot2::theme_bw() +

    ggplot2::labs(

      x = NULL,

      y =
        "Improvement vs Baseline"

    )

}
