#' Fit REE Model
#'
#' @param data Data frame.
#'
#' @export

fit_ree_model <- function(data) {

  fit_longitudinal_model(

    data,

    outcome = "QR_EE_30"

  )

}
