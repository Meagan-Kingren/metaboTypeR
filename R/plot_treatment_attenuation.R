utils::globalVariables(
  c(
    "Model",
    "Percent_Change"
  )
)

#' Plot Treatment Attenuation
#'
#' Visualize attenuation of the treatment effect
#' across candidate explanatory models.
#'
#' @param attenuation treatment_attenuation table.
#'
#' @return ggplot object.
#'
#' @export

plot_treatment_attenuation <- function(
    attenuation
) {

  dat <- attenuation

  dat <- dat[
    dat$Model != "baseline",
  ]

  ggplot2::ggplot(

    dat,

    ggplot2::aes(

      x = stats::reorder(
        Model,
        Percent_Change
      ),

      y = Percent_Change

    )

  ) +

    ggplot2::geom_col(

      fill = "#70AD47",

      width = 0.8

    ) +

    ggplot2::geom_text(

      ggplot2::aes(

        label =
          paste0(
            round(
              Percent_Change,
              1
            ),
            "%"
          )

      ),

      hjust = -0.1

    ) +

    ggplot2::coord_flip() +

    ggplot2::expand_limits(

      y =
        max(
          dat$Percent_Change,
          na.rm = TRUE
        ) * 1.15

    ) +

    ggplot2::labs(

      title =
        "Treatment Effect Attenuation",

      subtitle =
        "Reduction in treatment coefficient after adjustment",

      x = NULL,

      y =
        "Percent Change (%)"

    ) +

    theme_metabo()

}
