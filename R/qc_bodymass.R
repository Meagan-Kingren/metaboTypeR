#' Quality Control for Body Mass
#'
#' Performs quality control on body mass measurements.
#'
#' Filters:
#' - zero values
#' - values above configured maximum mass
#' - local spikes exceeding configured deviation threshold
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param bodymass_col Body mass column.
#' @param subject_col Subject ID column.
#'
#' @return Data frame with BodyMass_QC column.
#'
#' @export

qc_bodymass <- function(
    data,
    config,
    bodymass_col = "BodyMass_Mnz",
    subject_col = "subject.id"
) {

  validate_config(config)

  req <- c(
    bodymass_col,
    subject_col
  )

  if (!check_columns(data, req)) {
    return(data)
  }

  max_mass <- config$max_bodymass

  deviation_threshold <-
    config$bodymass_deviation

  data <- data |>
    dplyr::group_by(
      .data[[subject_col]]
    ) |>
    dplyr::mutate(

      local_median =
        zoo::rollapply(

          .data[[bodymass_col]],

          width = 3,

          FUN = stats::median,

          fill = NA,

          align = "center",

          na.rm = TRUE

        )

    ) |>
    dplyr::ungroup()

  removed <-

    data[[bodymass_col]] == 0 |

    data[[bodymass_col]] > max_mass |

    (

      !is.na(data$local_median) &

        abs(
          data[[bodymass_col]] -
            data$local_median
        ) /

        data$local_median >

        deviation_threshold

    )

  removed[is.na(removed)] <- FALSE

  data$BodyMass_QC <-
    data[[bodymass_col]]

  data$BodyMass_QC[removed] <- NA

  data <- data |>
    dplyr::select(
      -local_median
    )

  append_qc_log(

    data,

    variable = "BodyMass",

    removed = removed

  )

}
