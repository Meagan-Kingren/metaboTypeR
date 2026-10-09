#' Fit RER Model
#'
#' @param data Data frame.
#'
#' @export

fit_rer_model <- function(data) {

  fit_longitudinal_model(

    data,

    outcome = "RER_M"

  )

}
