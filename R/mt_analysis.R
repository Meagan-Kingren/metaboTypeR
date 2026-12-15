#' Create a Unified metaboTypeR Analysis Object
#'
#' Initialize a standardized analysis object for
#' indirect calorimetry studies.
#'
#' The object stores the analysis dataset, experimental
#' metadata, QC configuration, analysis results, figures,
#' reports, and provenance information.
#'
#' This function does not modify the supplied dataset,
#' rerun quality control, or fit statistical models.
#'
#' @param data Data frame containing metabolic phenotyping data.
#' @param subject_var Subject identifier column.
#' @param group_var Experimental grouping column.
#' @param time_var Experimental time column.
#' @param day_var Experimental day column.
#' @param cycle_var Light/dark classification column.
#' @param datetime_var Timestamp column.
#' @param config Optional metabo_config object.
#' @param study_name Optional study name.
#' @param excluded_subjects Character vector of subjects
#'   excluded before analysis.
#' @param day_range Optional numeric vector of length two
#'   specifying the experimental-day window.
#'
#' @return An object of class metabo_analysis.
#'
#' @export

mt_analysis <- function(
    data,
    subject_var = "subject.id",
    group_var = "group",
    time_var = "exp.hour",
    day_var = "exp.day",
    cycle_var = "LightDark",
    datetime_var = "DateTime",
    config = NULL,
    study_name = "Untitled Study",
    excluded_subjects = character(),
    day_range = NULL
) {

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
  }

  required_columns <- c(
    subject_var,
    group_var,
    time_var,
    day_var
  )

  missing_columns <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_columns) > 0) {
    stop(
      paste0(
        "Missing required columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (!is.null(config)) {
    validate_config(config)
  }

  if (!is.character(study_name) ||
      length(study_name) != 1 ||
      is.na(study_name) ||
      !nzchar(study_name)) {

    stop(
      "study_name must be a non-empty character string.",
      call. = FALSE
    )
  }

  if (!is.character(excluded_subjects) ||
      anyNA(excluded_subjects)) {

    stop(
      "excluded_subjects must be a character vector without missing values.",
      call. = FALSE
    )
  }

  if (!is.null(day_range)) {

    if (!is.numeric(day_range) ||
        length(day_range) != 2 ||
        any(!is.finite(day_range)) ||
        day_range[1] > day_range[2]) {

      stop(
        "day_range must contain two finite numeric values in ascending order.",
        call. = FALSE
      )
    }

  }

  if (!is.numeric(data[[time_var]]) ||
      !is.numeric(data[[day_var]])) {

    stop(
      "Experimental time and day columns must be numeric.",
      call. = FALSE
    )
  }

  if (!is.null(day_range)) {

    data <- data[
      !is.na(data[[day_var]]) &
        data[[day_var]] >= day_range[1] &
        data[[day_var]] <= day_range[2],
      ,
      drop = FALSE
    ]

  }

  if (length(excluded_subjects) > 0) {

    data <- data[
      !is.na(data[[subject_var]]) &
        !as.character(data[[subject_var]]) %in%
        excluded_subjects,
      ,
      drop = FALSE
    ]

  }

  if (nrow(data) == 0) {
    stop(
      "No observations remain after filtering.",
      call. = FALSE
    )
  }

  if (anyNA(data[[subject_var]])) {
    stop(
      "Subject identifiers cannot contain missing values.",
      call. = FALSE
    )
  }

  subject_ids <- unique(
    as.character(data[[subject_var]])
  )

  groups <- unique(
    as.character(data[[group_var]])
  )

  metadata_columns <- intersect(
    c(
      subject_var,
      group_var,
      "injury",
      "housing_temp",
      "sex"
    ),
    names(data)
  )

  subject_metadata <- unique(
    data[, metadata_columns, drop = FALSE]
  )

  analysis <- list(

    data = data,

    metadata = list(
      study_name = study_name,
      subject_var = subject_var,
      group_var = group_var,
      time_var = time_var,
      day_var = day_var,
      cycle_var = cycle_var,
      datetime_var = datetime_var,
      subjects = subject_ids,
      groups = groups,
      subject_metadata = subject_metadata,
      n_subjects = length(subject_ids),
      n_observations = nrow(data)
    ),

    config = config,

    qc = list(
      log = attr(data, "qc_log"),
      completed = !is.null(
        attr(data, "qc_log")
      )
    ),

    timeseries = list(),

    circadian = list(),

    rhythm = list(),

    energy = list(),

    models = list(),

    attribution = list(),

    figures = list(),

    reports = list(),

    provenance = list(
      package_version = as.character(
        utils::packageVersion("metaboTypeR")
      ),
      created_at = Sys.time(),
      excluded_subjects = excluded_subjects,
      day_range = day_range,
      original_columns = names(data)
    )

  )

  class(analysis) <- "metabo_analysis"

  validate_metabo_analysis(analysis)

  analysis

}
