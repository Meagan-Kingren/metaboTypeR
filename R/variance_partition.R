#' Variance Partitioning
#'
#' Partition explained variance among
#' candidate explanatory variables using
#' Shapley decomposition.
#'
#' @param model Full mixed model.
#' @param adjust_vars Variables retained in
#' all models.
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

  # ------------------------------------------
  # Single-variable special case
  # ------------------------------------------

  if(nrow(tab) == 1) {

    tab$Percent <- 100

    out <- list(

      partition_table =
        tab,

      diagnostics =
        NULL,

      total_partitioned_r2 =
        tab$Shapley_R2,

      method =
        "Single-variable attribution",

      adjust_vars =
        adjust_vars,

      interpretation =

        paste0(

          tab$Variable,

          " explained 100% of the attributed variance because it was the only explanatory variable provided."

        )

    )

    class(out) <-

      "variance_partition"

    return(out)

  }

  total_r2 <-

    sum(
      tab$Shapley_R2,
      na.rm = TRUE
    )

  # ------------------------------------------
  # Unstable decomposition
  # ------------------------------------------

  if(
    is.na(total_r2) ||
    total_r2 <= 0
  ) {

    warning(

      paste0(

        "Variance partition unstable because total attributed variance is non-positive (",

        round(total_r2, 6),

        "). Percentages are not interpretable."

      )

    )

    tab$Percent <- NA_real_

    diagnostics <-

      check_model_stability(

        fit_subset_models(

          model = model,

          adjust_vars =
            adjust_vars,

          standardize =
            standardize

        )

      )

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

        paste0(

          "Variance attribution was unstable because the total attributed variance was non-positive (",

          round(total_r2, 6),

          "). Interpret raw Shapley values with caution."

        )

    )

    class(out) <-

      "variance_partition"

    return(out)

  }

  # ------------------------------------------
  # Normal case
  # ------------------------------------------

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

  rownames(tab) <- NULL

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
