#' Run Complete QC Pipeline
#'
#' Apply all quality-control modules.
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param rer Run RER QC.
#' @param food Run food QC.
#' @param water Run water QC.
#' @param bodymass Run body mass QC.
#' @param activity Run activity QC.
#'
#' @return QC-processed dataframe.
#'
#' @export

run_qc <- function(
    data,
    config,

    rer = TRUE,
    food = TRUE,
    water = TRUE,
    bodymass = TRUE,
    activity = TRUE
) {

  validate_config(config)

  if (rer) {

    data <- qc_rer(
      data,
      config
    )

  }

  if (food) {

    data <- qc_food(
      data,
      config
    )

  }

  if (water) {

    data <- qc_water(
      data,
      config
    )

  }

  if (bodymass) {

    data <- qc_bodymass(
      data,
      config
    )

  }

  if (activity) {

    data <- qc_activity(
      data,
      config
    )

  }

  data

}
