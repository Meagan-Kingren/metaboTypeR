#' Fit Subset Models
#'
#' @param model Full model.
#' @param adjust_vars Variables retained in all models.
#'
#' @return Named list.
#'
#' @export

fit_subset_models <- function(

  model,

  adjust_vars = c(
    "sex",
    "exp.day"
  )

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

          data = dat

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
