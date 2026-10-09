#' Fit AEE Model
#'
#' @param data Data frame.
#'
#' @export

fit_aee_model <- function(data) {

  fit_longitudinal_model(

    data,

    outcome = "QA_EE_15"

  )

}
