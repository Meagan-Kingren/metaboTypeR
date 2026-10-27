#' Harmonize Promethion Column Types
#'
#' Convert metadata variables to character and
#' physiological variables to numeric.
#'
#' @param dat Data frame.
#' @param source_file Source file name.
#'
#' @return List containing:
#' \itemize{
#' \item data
#' \item conversion_log
#' }
#'
#' @export

harmonize_promethion_types <- function(
    dat,
    source_file = NA_character_
) {

  metadata_cols <- c(

    "Animal",
    "subject.id",

    "group",
    "sex",
    "injury",

    "housing_temp",

    "run_id",
    "source_file",

    "LightDark",
    "Cycle"

  )

  numeric_cols <- c(

    "VO2_M",
    "VCO2_M",
    "VH2O_M",

    "kcal_hr_M",

    "RER_M",

    "FoodInA_M",
    "WaterInA_M",

    "BodyMass_Mnz",

    "PedSpeed_Mnz",

    "PedMeters_M",
    "PedMeters_R",

    "AllMeters_M",
    "AllMeters_R",

    "Still_pct_M",
    "Sleep_pct_M",

    "EnviroBP_M",
    "EnviroLightlux_M",
    "EnviroOccupancy_M",
    "EnviroRH_M",
    "EnviroTemp_M",

    "exp.hour",
    "exp.day",
    "exp.min"

  )

  conversion_log <- list()

  # Force metadata to character

  for(col in intersect(
    metadata_cols,
    names(dat)
  )) {

    original_class <-

      class(
        dat[[col]]
      )[1]

    if(
      original_class !=
      "character"
    ) {

      dat[[col]] <-

        as.character(
          dat[[col]]
        )

      conversion_log[[

        paste0(
          source_file,
          "::",
          col
        )

      ]] <-

        paste(
          original_class,
          "-> character"
        )

    }

  }

  # Force physiological measurements to numeric

  for(col in intersect(
    numeric_cols,
    names(dat)
  )) {

    original_class <-

      class(
        dat[[col]]
      )[1]

    if(
      !is.numeric(
        dat[[col]]
      )
    ) {

      suppressWarnings({

        converted <-

          as.numeric(
            dat[[col]]
          )

      })

      if(
        sum(
          !is.na(converted)
        ) > 0
      ) {

        dat[[col]] <-

          converted

        conversion_log[[

          paste0(
            source_file,
            "::",
            col
          )

        ]] <-

          paste(
            original_class,
            "-> numeric"
          )

      }

    }

  }

  list(

    data =
      dat,

    conversion_log =
      conversion_log

  )

}
