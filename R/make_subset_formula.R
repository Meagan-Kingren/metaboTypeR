#' Build Subset Formula
#'
#' Construct a formula maintaining
#' the original random-effects structure.
#'
#' @param model Full fitted model.
#' @param predictors Variables to partition.
#' @param adjust_vars Variables retained in all models.
#'
#' @return Formula.
#'
#' @export

make_subset_formula <- function(

  model,

  predictors,

  adjust_vars = c(
    "sex",
    "exp.day"
  )

) {

  response <-

    all.vars(
      stats::formula(model)
    )[1]

  rand <-

    extract_random_effects(
      model
    )

  fixed <-

    unique(

      c(
        adjust_vars,
        predictors
      )

    )

  frm <-

    paste0(

      response,

      " ~ ",

      paste(
        fixed,
        collapse = " + "
      ),

      " + ",

      paste(
        rand,
        collapse = " + "
      )

    )

  stats::as.formula(
    frm
  )

}
