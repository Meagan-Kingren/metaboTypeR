#' Calculate Energy Fractions
#'
#' @param data Data frame.
#'
#' @return Data frame.
#'
#' @export

calculate_energy_components <- function(
    data
) {

  req <- c(
    "QR_EE_30",
    "QA_EE_15",
    "Tot_EE"
  )

  if(
    !check_columns(
      data,
      req
    )
  ) {
    return(data)
  }

  data |>

    dplyr::mutate(

      REE_fraction =

        QR_EE_30 /
        Tot_EE,

      AEE_fraction =

        QA_EE_15 /
        Tot_EE

    )

}
