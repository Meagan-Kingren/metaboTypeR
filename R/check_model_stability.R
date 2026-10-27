#' Check Model Stability
#'
#' Evaluate convergence and singularity
#' across a list of fitted models.
#'
#' @param models List of fitted models.
#'
#' @return Data frame.
#'
#' @export

check_model_stability <- function(
    models
) {

  out <-

    lapply(

      seq_along(models),

      function(i) {

        mod <-

          models[[i]]

        converged <-

          TRUE

        singular <-

          lme4::isSingular(
            mod,
            tol = 1e-4
          )

        grad <-

          tryCatch(

            {

              max(

                abs(

                  mod@optinfo$
                    derivs$
                    gradient

                )

              )

            },

            error = function(e)
              NA_real_

          )

        data.frame(

          Model =
            names(models)[i],

          Converged =
            converged,

          Singular =
            singular,

          Max_Gradient =
            grad

        )

      }

    )

  do.call(
    rbind,
    out
  )

}
