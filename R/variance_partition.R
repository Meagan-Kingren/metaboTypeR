#' Variance Partitioning
#'
#' Partition explained variance among
#' candidate physiological mechanisms
#' using Shapley decomposition.
#'
#' @param model Full mixed model.
#' @param adjust_vars Variables retained
#'   in every model.
#'
#' @return variance_partition object.
#'
#' @export

variance_partition <- function(

  model,

  adjust_vars = c(
    "sex",
    "exp.day"
  )

) {

  tab <-

    shapley_r2(

      model,

      adjust_vars = adjust_vars

    )

  total_r2 <-

    sum(
      tab$Shapley_R2,
      na.rm = TRUE
    )

  tab$Percent <-

    100 *
    tab$Shapley_R2 /
    total_r2

  tab <-

    tab[
      order(
        tab$Percent,
        decreasing = TRUE
      ),
    ]

  interpretation <-

    paste0(

      tab$Variable[1],

      " contributed the largest share of explained variance (",

      round(
        tab$Percent[1],
        1
      ),

      "%), followed by ",

      tab$Variable[2],

      " (",

      round(
        tab$Percent[2],
        1
      ),

      "%)."

    )

  out <- list(

    partition_table = tab,

    total_partitioned_r2 =
      total_r2,

    adjust_vars =
      adjust_vars,

    method =
      "Shapley decomposition",

    interpretation =
      interpretation

  )

  class(out) <-

    "variance_partition"

  out

}
