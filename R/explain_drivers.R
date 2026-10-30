#' Explain Drivers
#'
#' Driver attribution analysis.
#'
#' @param driver_variables Driver variables evaluated for attribution.
#' @inheritParams explain_phenotype
#'
#' @export

explain_drivers <- function(

  data,

  outcome,

  adjustment_covariates,

  driver_variables,

  subject_var = "subject.id",

  day_var = "exp.day"

) {

  explain_phenotype(

    data = data,

    outcome = outcome,

    adjustment_covariates =
      adjustment_covariates,

    explanatory_covariates =
      driver_variables,

    analysis_type =
      "driver",

    subject_var =
      subject_var,

    day_var =
      day_var

  )

}
