#' Add Rhythm Analysis to a Unified metaboTypeR Object
#'
#' Calculate subject-level circadian rhythm metrics and
#' store the results in a metabo_analysis object.
#'
#' QC-corrected variables are preferred when available.
#'
#' @param analysis A metabo_analysis object.
#' @param variable Character string identifying the channel.
#' @param prefer_qc Logical. Prefer QC-corrected channels.
#' @param name Optional name for storing the analysis.
#'
#' @return Updated metabo_analysis object.
#'
#' @export

mt_add_rhythm <- function(
    analysis,
    variable,
    prefer_qc = TRUE,
    name = NULL
) {

  # ------------------------------------------
  # 1. Validate analysis object
  # ------------------------------------------

  validate_metabo_analysis(
    analysis
  )

  if (!is.character(variable) ||
      length(variable) != 1 ||
      is.na(variable) ||
      !nzchar(variable)) {

    stop(
      "variable must be a single non-empty character string.",
      call. = FALSE
    )

  }

  if (!is.logical(prefer_qc) ||
      length(prefer_qc) != 1 ||
      is.na(prefer_qc)) {

    stop(
      "prefer_qc must be TRUE or FALSE.",
      call. = FALSE
    )

  }

  # ------------------------------------------
  # 2. Resolve requested channel
  # ------------------------------------------

  variable_used <- resolve_qc_variable(
    data = analysis$data,
    variable = variable,
    prefer_qc = prefer_qc
  )

  if (!variable_used %in% names(analysis$data)) {

    stop(
      paste0(
        "Variable not found in analysis data: ",
        variable_used
      ),
      call. = FALSE
    )

  }

  # ------------------------------------------
  # 3. Determine storage name
  # ------------------------------------------

  if (is.null(name)) {

    name <- variable

  }

  if (!is.character(name) ||
      length(name) != 1 ||
      is.na(name) ||
      !nzchar(name)) {

    stop(
      "name must be a single non-empty character string.",
      call. = FALSE
    )

  }

  # ------------------------------------------
  # 4. Determine available metadata
  # ------------------------------------------

  group_vars <- intersect(
    c(
      analysis$metadata$group_var,
      "injury",
      "housing_temp",
      "sex"
    ),
    names(analysis$data)
  )

  group_vars <- unique(
    group_vars
  )

  # ------------------------------------------
  # 5. Calculate rhythm metrics
  # ------------------------------------------

  metrics <- calculate_rhythm_metrics(

    data = analysis$data,

    variable = variable_used,

    subject_var =
      analysis$metadata$subject_var,

    group_vars =
      group_vars,

    cycle_var =
      analysis$metadata$cycle_var,

    prefer_qc = FALSE

  )

  # ------------------------------------------
  # 6. Store results
  # ------------------------------------------

  analysis$rhythm[[name]] <- list(

    metrics = metrics,

    variable_requested = variable,

    variable_used = variable_used,

    prefer_qc = prefer_qc,

    calculated_at = Sys.time(),

    group_vars = group_vars

  )

  # ------------------------------------------
  # 7. Validate updated object
  # ------------------------------------------

  validate_metabo_analysis(
    analysis
  )

  analysis

}
