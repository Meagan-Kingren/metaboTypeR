#' Fit Longitudinal Mixed Model
#'
#' @param data Data frame.
#' @param outcome Outcome variable.
#' @param day_var Day variable.
#' @param subject_var Subject identifier.
#'
#' @return Fitted lmer model.
#'
#' @export

fit_longitudinal_model <- function(
    data,
    outcome,
    day_var = "exp.day",
    subject_var = "subject.id"
) {

  formula_string <-

    paste0(

      outcome,

      " ~ sex * housing_temp * ",

      day_var,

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
