#' Build Mixed Model
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param predictors Fixed effects.
#' @param subject_var Random effect subject.
#' @param day_var Random slope variable.
#'
#' @return lmer model.
#'
#' @export

build_model <- function(
    data,
    outcome,
    predictors,
    subject_var = "subject.id",
    day_var = "exp.day"
) {

  fixed_effects <-
    paste(
      predictors,
      collapse = " + "
    )

  formula_string <-

    paste0(

      outcome,

      " ~ ",

      fixed_effects,

      " + (1 + ",

      day_var,

      " | ",

      subject_var,

      ")"

    )

  lme4::lmer(

    stats::as.formula(
      formula_string
    ),

    data = data,

    control =
      lme4::lmerControl(

        optimizer = "bobyqa",

        optCtrl =
          list(
            maxfun = 1e6
          )

      )

  )

}
