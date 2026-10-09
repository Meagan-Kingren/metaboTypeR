#' Evaluate Treatment Persistence
#'
#' Determines whether treatment remains
#' significant after adding covariates.
#'
#' @param models metabo_model_set object.
#' @param treatment Variable of interest.
#'
#' @return summary table.
#'
#' @export

treatment_persistence <- function(
    models,
    treatment
) {

  results <- list()

  for(i in seq_along(models)) {

    mod <- models[[i]]

    an <- stats::anova(mod)

    if(
      treatment %in%
      rownames(an)
    ) {

      results[[i]] <-

        data.frame(

          Model =
            names(models)[i],

          p_value =
            an[
              treatment,
              "Pr(>F)"
            ]

        )

    }

  }

  out <-

    do.call(
      rbind,
      results
    )

  out$significant <-

    out$p_value < 0.05

  rownames(out) <- NULL

  out

}
