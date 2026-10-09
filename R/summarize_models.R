#' Summarize Model Comparisons
#'
#' @param models metabo_model_set object.
#'
#' @return comparison table.
#'
#' @export

summarize_models <- function(models) {

  out <-

    data.frame(

      Model =
        names(models),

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
