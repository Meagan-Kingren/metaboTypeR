#' Check Attribution Stability
#'
#' Evaluate the stability and interpretability
#' of Shapley-based attribution analyses.
#'
#' @param attribution_result Output from:
#'   explain_phenotype()
#'   explain_drivers()
#'   explain_mechanisms()
#'
#' @return List.
#'
#' @export

check_attribution_stability <- function(
    attribution_result
) {

  vp <-

    attribution_result$
    variance_partition

  tab <-

    vp$
    partition_table

  diagnostics <-

    vp$
    diagnostics

  total_r2 <-

    vp$
    total_partitioned_r2

  # --------------------------------------------------
  # Single-variable attribution special case
  # --------------------------------------------------

  if(nrow(tab) == 1) {

    single_r2 <-

      if(
        is.na(total_r2) ||
        is.nan(total_r2)
      ) {

        tab$Shapley_R2

      } else {

        total_r2

      }

    return(

      list(

        stable = TRUE,

        stability_level = "stable",

        total_partitioned_r2 = single_r2,

        negative_shapley_values = 0,

        singular_models = NA_integer_,

        unstable_total_variance = FALSE,

        interpretation = paste(

          "Single-variable attribution.",

          "Stability assessment is not required.",

          "The explanatory variable was assigned",

          "100% of the attributed variance."

        )

      )

    )

  }

  # --------------------------------------------------
  # Diagnostics
  # --------------------------------------------------

  negative_shapley_values <-

    sum(
      tab$Shapley_R2 < 0,
      na.rm = TRUE
    )

  singular_models <-

    if(
      is.null(
        diagnostics
      )
    ) {

      NA_integer_

    } else {

      sum(
        diagnostics$Singular,
        na.rm = TRUE
      )

    }

  unstable_total_variance <-

    is.na(total_r2) ||
    is.nan(total_r2) ||
    total_r2 <= 0

  # --------------------------------------------------
  # Stability classification
  # --------------------------------------------------

  stability_level <- "stable"

  if(

    unstable_total_variance ||

    (!is.na(singular_models) &&
     singular_models > 0) ||

    negative_shapley_values > 1

  ) {

    stability_level <- "unstable"

  }

  if(

    stability_level != "unstable" &&

    negative_shapley_values == 1

  ) {

    stability_level <- "caution"

  }

  stable <-

    stability_level == "stable"

  # --------------------------------------------------
  # Interpretation
  # --------------------------------------------------

  interpretation <-

    switch(

      stability_level,

      stable =

        paste(

          "Attribution results appear stable.",

          "No major instability indicators were detected."

        ),

      caution =

        paste(

          "Attribution results should be interpreted with caution.",

          "A small number of negative Shapley values were detected."

        ),

      unstable =

        paste(

          "Attribution results may be unstable.",

          "Negative Shapley values, singular models,",

          "or non-positive total attributed variance",

          "were detected."

        )

    )

  list(

    stable =
      stable,

    stability_level =
      stability_level,

    total_partitioned_r2 =
      total_r2,

    negative_shapley_values =
      negative_shapley_values,

    singular_models =
      singular_models,

    unstable_total_variance =
      unstable_total_variance,

    interpretation =
      interpretation

  )

}
