utils::globalVariables(
  c(
    "Variable",
    "Percent"
  )
)

#' Plot Variance Partition
#'
#' @param vp variance_partition object.
#'
#' @return ggplot.
#'
#' @export

plot_variance_partition <- function(
    vp
) {

  ggplot2::ggplot(

    vp$partition_table,

    ggplot2::aes(

      x =
        stats::reorder(
          Variable,
          Percent
        ),

      y =
        Percent

    )

  ) +

    ggplot2::geom_col() +

    ggplot2::coord_flip() +

    ggplot2::labs(

      x = NULL,

      y = "Variance Explained (%)"

    )

}
