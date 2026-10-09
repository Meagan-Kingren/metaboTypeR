#' Summarize Models
#'
#' @param models Model list.
#'
#' @return Data frame.
#'
#' @export

summarize_models <- function(
    models
) {

  out <-

    data.frame(

      Model =
        names(models),

      N =
        sapply(
          models,
          stats::nobs
        ),

      AIC =
        sapply(
          models,
          stats::AIC
        ),

      BIC =
        sapply(
          models,
          stats::BIC
        ),

      logLik =
        sapply(
          models,
          stats::logLik
        )

    )

  out$delta_AIC <-

    out$AIC -
    min(out$AIC)

  out <-

    out[
      order(out$AIC),
    ]

  rownames(out) <- NULL

  out

}
