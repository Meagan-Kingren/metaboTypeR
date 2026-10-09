#' Evaluate Treatment Attenuation
#'
#' Compare treatment coefficients
#' across candidate models.
#'
#' @param models Model list.
#' @param treatment Treatment variable.
#'
#' @return Data frame.
#'
#' @export

treatment_persistence <- function(
    models,
    treatment
) {

  extract_beta <- function(mod) {

    cf <- stats::coef(
      summary(mod)
    )

    if(
      treatment %in%
      rownames(cf)
    ) {

      return(
        cf[
          treatment,
          "Estimate"
        ]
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
          extract_beta
        )

    )

  baseline <-

    out$Treatment_Effect[
      out$Model == "baseline"
    ]

  out$Percent_Remaining <-

    100 *
    out$Treatment_Effect /
    baseline

  out

}
