#' Add Trajectory Analysis to a Unified metaboTypeR Object
#'
#' Calculate and store metabolic trajectory analyses
#' within a metabo_analysis object.
#'
#' The function supports experimental time-series
#' summaries, group trajectory comparisons, and
#' optional visualizations.
#'
#' QC-corrected channels are preferred when available.
#'
#' @param analysis A metabo_analysis object.
#' @param variable Character string identifying the
#'   metabolic channel to analyze.
#' @param group_var Grouping variable. Defaults to the
#'   grouping variable stored in the analysis metadata.
#' @param prefer_qc Logical. Prefer QC-corrected channels.
#' @param name Optional name for storing the analysis.
#' @param include_plots Logical. Generate trajectory plots.
#' @param interactive Logical. Generate interactive plots
#'   when include_plots is TRUE.
#' @param overwrite Logical. Replace an existing result.
#'
#' @return Updated metabo_analysis object.
#'
#' @export

mt_add_trajectory <- function(
    analysis,
    variable,
    group_var = NULL,
    prefer_qc = TRUE,
    name = NULL,
    include_plots = FALSE,
    interactive = FALSE,
    overwrite = FALSE
) {

  # --------------------------------------------------
  # 1. Validate analysis object
  # --------------------------------------------------

  validate_metabo_analysis(analysis)

  if (!is.character(variable) ||
      length(variable) != 1L ||
      is.na(variable) ||
      !nzchar(variable)) {

    stop(
      "variable must be a single non-empty character string.",
      call. = FALSE
    )
  }

  if (!is.logical(prefer_qc) ||
      length(prefer_qc) != 1L ||
      is.na(prefer_qc)) {

    stop(
      "prefer_qc must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (!is.logical(include_plots) ||
      length(include_plots) != 1L ||
      is.na(include_plots)) {

    stop(
      "include_plots must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (!is.logical(interactive) ||
      length(interactive) != 1L ||
      is.na(interactive)) {

    stop(
      "interactive must be TRUE or FALSE.",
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

  # --------------------------------------------------
  # 2. Resolve grouping variable
  # --------------------------------------------------

  if (is.null(group_var)) {

    group_var <- analysis$metadata$group_var

  }

  if (!is.character(group_var) ||
      length(group_var) != 1L ||
      is.na(group_var) ||
      !nzchar(group_var)) {

    stop(
      "group_var must be a single non-empty character string.",
      call. = FALSE
    )
  }

  if (!group_var %in% names(analysis$data)) {

    stop(
      paste0(
        "Grouping variable not found: ",
        group_var
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 3. Resolve QC channel
  # --------------------------------------------------

  variable_used <- resolve_qc_variable(
    data = analysis$data,
    variable = variable,
    prefer_qc = prefer_qc
  )

  if (!variable_used %in% names(analysis$data)) {

    stop(
      paste0(
        "Variable not found: ",
        variable_used
      ),
      call. = FALSE
    )
  }

  if (!is.numeric(analysis$data[[variable_used]])) {

    stop(
      "Trajectory variable must be numeric.",
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 4. Determine storage name
  # --------------------------------------------------

  if (is.null(name)) {

    name <- paste(
      variable,
      group_var,
      sep = "__"
    )

  }

  if (!is.character(name) ||
      length(name) != 1L ||
      is.na(name) ||
      !nzchar(name)) {

    stop(
      "name must be a single non-empty character string.",
      call. = FALSE
    )
  }

  if (name %in% names(analysis$timeseries) &&
      !overwrite) {

    stop(
      paste0(
        "Trajectory analysis '",
        name,
        "' already exists. Use overwrite = TRUE."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 5. Experimental time-series summary
  # --------------------------------------------------

  time_var <- analysis$metadata$time_var

  timeseries_summary <- summarize_timeseries(
    data = analysis$data,
    variable = variable_used,
    group_var = group_var,
    time_var = time_var,
    prefer_qc = FALSE
  )

  # --------------------------------------------------
  # 6. Trajectory shape comparison
  # --------------------------------------------------

  comparison_results <- NULL

  n_groups <- length(
    unique(
      stats::na.omit(
        analysis$data[[group_var]]
      )
    )
  )

  if (n_groups >= 2L) {

    comparison_results <- compare_trajectory_shapes(
      data = analysis$data,
      variable = variable_used,
      group_var = group_var,
      prefer_qc = FALSE
    )

  }

  # --------------------------------------------------
  # 7. Optional visualizations
  # --------------------------------------------------

  plots <- list()

  if (include_plots) {

    plots$timeseries <- plot_timeseries(
      data = analysis$data,
      variable = variable_used,
      group_var = group_var,
      time_var = time_var,
      prefer_qc = FALSE,
      interactive = interactive
    )

    plots$adaptation <- plot_adaptation(
      data = analysis$data,
      variable = variable_used,
      group_var = group_var,
      day_var = analysis$metadata$day_var,
      prefer_qc = FALSE,
      interactive = interactive
    )

    plots$day_profile <- plot_day_profile(
      data = analysis$data,
      variable = variable_used,
      group_var = group_var,
      prefer_qc = FALSE
    )

  }

  # --------------------------------------------------
  # 8. Store results
  # --------------------------------------------------

  analysis$timeseries[[name]] <- list(

    summary = timeseries_summary,

    comparisons = comparison_results,

    plots = plots,

    variable_requested = variable,

    variable_used = variable_used,

    group_var = group_var,

    time_var = time_var,

    day_var = analysis$metadata$day_var,

    datetime_var = analysis$metadata$datetime_var,

    prefer_qc = prefer_qc,

    calculated_at = Sys.time()

  )

  # --------------------------------------------------
  # 9. Validate updated object
  # --------------------------------------------------

  validate_metabo_analysis(analysis)

  analysis

}
