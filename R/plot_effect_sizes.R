utils::globalVariables(
  c(
    "Model",
    "Relative_Importance",
    "Label"
  )
)

#' Plot Effect Sizes
#'
#' Visualize relative importance
#' derived from AIC improvement.
#'
#' @param effect_sizes Output from
#'   covariate_effect_sizes().
#'
#' @return ggplot object.
#'
#' @export

plot_effect_sizes <- function(
    effect_sizes
) {

  dat <- effect_sizes

  dat$Label <-

    gsub(
      "^plus_",
      "",
      dat$Model
    )

  ggplot2::ggplot(

    dat,

    ggplot2::aes(

      x = stats::reorder(
        Label,
        Relative_Importance
      ),

      y = Relative_Importance

    )

  ) +

    ggplot2::geom_col(

      fill = "#ED7D31",

      width = 0.8

    ) +

    ggplot2::geom_text(

      ggplot2::aes(

        label = paste0(
          round(
            100 *
              Relative_Importance,
            1
          ),
          "%"
        )

      ),

      hjust = -0.1,

      size = 4

    ) +

    ggplot2::coord_flip() +

    ggplot2::expand_limits(

      y =
        max(
          dat$Relative_Importance,
          na.rm = TRUE
        ) * 1.15

    ) +

    ggplot2::labs(

      title =
        "Relative Covariate Importance",

      subtitle =
        "Based on improvement in model fit",

      x = NULL,

      y =
        "Relative Importance"

    ) +

    theme_metabo()

}
