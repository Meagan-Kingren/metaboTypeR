#' Fit Energy Expenditure Model
#'
#' @param data Data frame.
#'
#' @export

fit_energy_model <- function(data) {

  fit_longitudinal_model(

    data,

    outcome = "kcal_hr_M"

  )

}
