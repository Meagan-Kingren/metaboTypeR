utils::globalVariables(
  c(
    "Variable",
    "Percent"
  )
)

#' Plot Variance Partition
#'
#' Visualize Shapley variance decomposition.
#'
#' @param vp variance_partition object.
#'
#' @return ggplot object.
#'
#' @export

plot_variance_partition <- function(
    vp
) {

  dat <- vp$partition_table

  dat$Variable <-

    factor(

      dat$Variable,

      levels =
        rev(
          dat$Variable
        )

    )

  ggplot2::ggplot(

    dat,

    ggplot2::aes(

      x = Variable,

      y = Percent

    )

  ) +

    ggplot2::geom_col(

      fill = "#4472C4",

      width = 0.8

    ) +

    ggplot2::geom_text(

      ggplot2::aes(

        label = paste0(
          round(
            Percent,
            1
          ),
          "%"
        )

      ),

      hjust = -0.2,

      size = 4

    ) +

    ggplot2::coord_flip() +

    ggplot2::expand_limits(

      y =
        max(
          dat$Percent
        ) * 1.2

    ) +

    ggplot2::labs(

      title =
        "Variance Partition of Phenotype",

      subtitle =
        paste0(
          "Method: ",
          vp$method
        ),

      y =
        "Variance Explained (%)",

      x = NULL

    ) +

    theme_metabo()

}
