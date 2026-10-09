#' Evaluate Treatment Attenuation
#'
#' Quantify changes in treatment-effect
#' estimates across candidate models.
#'
#' @param models metabo_model_set object.
#' @param treatment Treatment coefficient.
#'
#' @return Data frame.
#'
#' @export

treatment_attenuation <- function(
    models,
    treatment
) {

  get_effect <- function(mod) {

    cf <-
      lme4::fixef(mod)

    if (
      treatment %in% names(cf)
    ) {

      return(
        unname(
          cf[treatment]
        )
      )

    }

    NA_real_

  }

  out <-

    data.frame(

      Model =
        names(models),

      Treatment_Effect =
        sapply(
          models,
          get_effect
        )

    )

  baseline_effect <-

    out$Treatment_Effect[
      out$Model == "baseline"
    ]

  out$Percent_Change <-

    100 *
    (
      out$Treatment_Effect -
        baseline_effect
    ) /
    abs(
      baseline_effect
    )

  out

}
