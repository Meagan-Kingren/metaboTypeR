#' Variance Partitioning
#'
#' Partition explained variance among candidate
#' physiological mechanisms using Shapley
#' decomposition of marginal mixed-model R².
#'
#' @param model Full mixed model.
#' @param adjust_vars Variables retained in all
#'   models during decomposition.
#' @param standardize Logical.
#'
#' @return variance_partition object.
#'
#' @export

variance_partition <- function(

  model,

  adjust_vars = c(
    "sex",
    "exp.day"
  ),

  standardize = FALSE

) {

  tab <-

    shapley_r2(

      model = model,

      adjust_vars =
        adjust_vars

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

  rownames(tab) <-

    NULL

  fits <-

    fit_subset_models(

      model = model,

      adjust_vars =
        adjust_vars,

      standardize =
        standardize

    )

  diagnostics <-

    check_model_stability(
      fits
    )

  interpretation <-

    paste0(

      tab$Variable[1],

      " contributed the largest share of explained variance (",

      round(
        tab$Percent[1],
        1
      ),

      "%). "

    )

  if(nrow(tab) >= 2) {

    interpretation <-

      paste0(

        interpretation,

        tab$Variable[2],

        " contributed ",

        round(
          tab$Percent[2],
          1
        ),

        "% of explained variance. "

      )

  }

  if(nrow(tab) >= 3) {

    interpretation <-

      paste0(

        interpretation,

        tab$Variable[3],

        " contributed ",

        round(
          tab$Percent[3],
          1
        ),

        "%."

      )

  }

  out <- list(

    partition_table =
      tab,

    diagnostics =
      diagnostics,

    total_partitioned_r2 =
      total_r2,

    method =
      "Shapley decomposition",

    adjust_vars =
      adjust_vars,

    interpretation =
      interpretation

  )

  class(out) <-

    "variance_partition"

  out

}
