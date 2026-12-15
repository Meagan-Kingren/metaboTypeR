#' Validate a metaboTypeR Analysis Object
#'
#' Check the structure and integrity of a
#' metabo_analysis object.
#'
#' @param analysis Object to validate.
#'
#' @return Invisibly returns TRUE if valid.
#'
#' @export

validate_metabo_analysis <- function(
    analysis
) {

  if (!inherits(
    analysis,
    "metabo_analysis"
  )) {

    stop(
      "Object must inherit from metabo_analysis.",
      call. = FALSE
    )

  }

  required_slots <- c(
    "data",
    "metadata",
    "config",
    "qc",
    "timeseries",
    "circadian",
    "rhythm",
    "energy",
    "models",
    "attribution",
    "figures",
    "reports",
    "provenance"
  )

  missing_slots <- setdiff(
    required_slots,
    names(analysis)
  )

  if (length(missing_slots) > 0) {

    stop(
      paste0(
        "Analysis object is missing: ",
        paste(missing_slots, collapse = ", ")
      ),
      call. = FALSE
    )

  }

  if (!is.data.frame(analysis$data)) {

    stop(
      "analysis$data must be a data frame.",
      call. = FALSE
    )

  }

  metadata <- analysis$metadata

  required_metadata <- c(
    "study_name",
    "subject_var",
    "group_var",
    "time_var",
    "day_var",
    "n_subjects",
    "n_observations"
  )

  missing_metadata <- setdiff(
    required_metadata,
    names(metadata)
  )

  if (length(missing_metadata) > 0) {

    stop(
      paste0(
        "Missing metadata fields: ",
        paste(missing_metadata, collapse = ", ")
      ),
      call. = FALSE
    )

  }

  required_columns <- c(
    metadata$subject_var,
    metadata$group_var,
    metadata$time_var,
    metadata$day_var
  )

  missing_columns <- setdiff(
    required_columns,
    names(analysis$data)
  )

  if (length(missing_columns) > 0) {

    stop(
      paste0(
        "Analysis data are missing columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )

  }

  if (nrow(analysis$data) == 0) {

    stop(
      "Analysis object contains no observations.",
      call. = FALSE
    )

  }

  actual_subjects <- length(
    unique(
      as.character(
        analysis$data[[metadata$subject_var]]
      )
    )
  )

  if (metadata$n_subjects != actual_subjects) {

    stop(
      "Subject count does not match metadata.",
      call. = FALSE
    )

  }

  if (metadata$n_observations != nrow(analysis$data)) {

    stop(
      "Observation count does not match metadata.",
      call. = FALSE
    )

  }

  result_slots <- c(
    "timeseries",
    "circadian",
    "rhythm",
    "energy",
    "models",
    "attribution",
    "figures",
    "reports"
  )

  for (slot in result_slots) {

    if (!is.list(analysis[[slot]])) {

      stop(
        paste0(
          "analysis$",
          slot,
          " must be a list."
        ),
        call. = FALSE
      )

    }

  }

  invisible(TRUE)

}
