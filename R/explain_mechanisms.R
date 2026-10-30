#' Explain Mechanisms
#'
#' Mechanistic attribution analysis.
#'
#' @inheritParams explain_phenotype
#' @param mechanism_variables Mechanism variables evaluated for attribution.
#'
#' @export

explain_mechanisms <- function(

  data,

  outcome,

  adjustment_covariates,

  mechanism_variables,

  subject_var = "subject.id",

  day_var = "exp.day"

) {

  explain_phenotype(

    data = data,

    outcome = outcome,

    adjustment_covariates =
      adjustment_covariates,

    explanatory_covariates =
      mechanism_variables,

    analysis_type =
      "mechanism",

    subject_var =
      subject_var,

    day_var =
      day_var

  )

}
