#' Plot Factorial Effects
#'
#' Visualize estimated marginal means.
#'
#' @param model_results Output from
#' analyze_factorial_model().
#'
#' @param effect Effect to visualize.
#'
#' @return ggplot.
#'
#' @export

plot_factorial_effects <- function(

  model_results,

  effect

) {

  emm <-

    emmeans::emmeans(

      model_results$model,

      stats::as.formula(

        paste(
          "~",
          effect
        )

      )

    )

  emm_df <-

    as.data.frame(
      emm
    )

  ggplot2::ggplot(

    emm_df,

    ggplot2::aes(

      x = .data[[effect]],

      y = emmean

    )

  ) +

    ggplot2::geom_point(

      size = 3

    ) +

    ggplot2::geom_errorbar(

      ggplot2::aes(

        ymin = lower.CL,

        ymax = upper.CL

      ),

      width = 0.2

    ) +

    ggplot2::theme_bw() +

    ggplot2::labs(

      y = "Estimated Mean",

      x = effect

    )

}
