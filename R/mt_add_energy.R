#' Add Energy Component Analysis
#'
#' Calculate and store subject-level energy expenditure
#' metrics in a unified metaboTypeR analysis object.
#'
#' The function uses the existing
#' calculate_energy_components() implementation.
#'
#' @param analysis A metabo_analysis object.
#' @param name Name used to store the energy analysis.
#' @param overwrite Logical. Replace an existing result.
#'
#' @return Updated metabo_analysis object.
#'
#' @export

mt_add_energy <- function(
    analysis,
    name = "components",
    overwrite = FALSE
) {

  validate_metabo_analysis(analysis)

  if (!is.character(name) ||
      length(name) != 1L ||
      is.na(name) ||
      !nzchar(name)) {

    stop(
      "name must be a single non-empty character string.",
      call. = FALSE
    )
  }

  if (!is.logical(overwrite) ||
      length(overwrite) != 1L ||
      is.na(overwrite)) {

    stop(
      "overwrite must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (name %in% names(analysis$energy) &&
      !overwrite) {

    stop(
      paste0(
        "Energy analysis '",
        name,
        "' already exists. Use overwrite = TRUE to replace it."
      ),
      call. = FALSE
    )
  }

  required_columns <- c(
    "subject.id",
    "group",
    "injury",
    "housing_temp",
    "sex",
    "Tot_EE",
    "QR_EE_30",
    "QA_EE_15",
    "QR_RER_30",
    "QA_RER_15",
    "Rdur_hrs",
    "Adur_hrs"
  )

  missing_columns <- setdiff(
    required_columns,
    names(analysis$data)
  )

  if (length(missing_columns) > 0L) {

    stop(
      paste0(
        "Energy analysis requires missing columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  metrics <- calculate_energy_components(
    analysis$data
  )

  if (!is.data.frame(metrics) ||
      nrow(metrics) == 0L) {

    stop(
      "Energy component calculation returned no results.",
      call. = FALSE
    )
  }

  expected_metrics <- c(
    "TEE",
    "REE",
    "AEE"
  )

  missing_metrics <- setdiff(
    expected_metrics,
    names(metrics)
  )

  if (length(missing_metrics) > 0L) {

    stop(
      paste0(
        "Energy results are missing: ",
        paste(missing_metrics, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  analysis$energy[[name]] <- list(

    metrics = metrics,

    source_columns = c(
      TEE = "Tot_EE",
      REE = "QR_EE_30",
      AEE = "QA_EE_15",
      Rest_RER = "QR_RER_30",
      Active_RER = "QA_RER_15"
    ),

    calculated_at = Sys.time(),

    method = "Promethion circadian energy summaries",

    notes = paste(
      "TEE, REE, and AEE are retained as separate",
      "Promethion-derived measurements.",
      "No additive energy fractions are calculated."
    )
  )

  validate_metabo_analysis(analysis)

  analysis
}
