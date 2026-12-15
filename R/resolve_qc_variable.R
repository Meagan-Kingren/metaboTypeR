#' Resolve QC Variable
#'
#' Automatically substitutes QC variables when available.
#'
#' Trajectory and visualization functions should generally operate
#' on QC variables rather than raw Promethion outputs whenever
#' a QC equivalent exists.
#'
#' @param data Input dataset.
#' @param variable Variable requested by the user.
#' @param prefer_qc Logical. If TRUE, attempt to use QC channels.
#'
#' @return Character string containing variable name to use.
#'
#' @export

resolve_qc_variable <- function(
    data,
    variable,
    prefer_qc = TRUE
) {

  if (!prefer_qc) {
    return(variable)
  }

  qc_map <- c(

    FoodInA_M =
      "Food_QC",

    WaterInA_M =
      "Water_QC",

    PedMeters_M =
      "PedMeters_QC",

    AllMeters_M =
      "AllMeters_QC",

    BodyMass_Mnz =
      "BodyMass_QC",

    RER_M =
      "RER_QC"

  )

  if (
    variable %in% names(qc_map)
  ) {

    candidate <-
      qc_map[[variable]]

    if (
      candidate %in% names(data)
    ) {

      message(
        paste(
          "Using QC variable:",
          candidate
        )
      )

      return(candidate)

    }

  }

  variable

}
