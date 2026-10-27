#' Fit Subset Models
#'
#' @param model Full mixed model.
#' @param adjust_vars Variables retained in all models.
#' @param standardize Logical.
#'
#' @return Named list.
#'
#' @export

fit_subset_models <- function(

  model,

  adjust_vars = c(
    "sex",
    "exp.day"
  ),

  standardize = FALSE

) {

  partition_vars <-

    identify_partition_vars(
      model,
      adjust_vars
    )

  subsets <-

    generate_submodels(
      partition_vars
    )

  dat <-

    stats::model.frame(
      model
    )

  if (standardize) {

    dat[partition_vars] <-

      lapply(

        dat[partition_vars],

        function(x) {

          if(is.numeric(x)) {

            as.numeric(
              scale(x)
            )

          } else {

            x

          }

        }

      )

  }

  fits <-

    lapply(

      subsets,

      function(vars) {

        frm <-

          make_subset_formula(

            model,

            predictors = vars,

            adjust_vars = adjust_vars

          )

        lme4::lmer(

          frm,

          data = dat,

          control =

            lme4::lmerControl(

              optimizer =
                "bobyqa",

              optCtrl =
                list(
                  maxfun =
                    100000
                )

            )

        )

      }

    )

  names(fits) <-

    vapply(

      subsets,

      function(x)

        paste(
          sort(x),
          collapse = "+"
        ),

      character(1)

    )

  fits

}
