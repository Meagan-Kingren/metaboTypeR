#' Fit TEE Model
#'
#' @param data Data frame.
#'
#' @export

fit_tee_model <- function(data) {

  fit_longitudinal_model(

    data,

    outcome = "Tot_EE"

  )

}
