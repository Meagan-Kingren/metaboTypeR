#' Add Attribution Analysis to a Unified metaboTypeR Object
#'
#' Calculate and store phenotype, experimental-driver,
#' or physiological-mechanism attribution results within
#' a metabo_analysis object.
#'
#' The function uses the existing metaboTypeR attribution
#' framework and preserves stability diagnostics.
#'
#' @param analysis A metabo_analysis object.
#' @param outcome Character string identifying the outcome variable.
#' @param analysis_type One of "general", "driver", or "mechanism".
#' @param adjustment_covariates Character vector of adjustment variables.
#' @param explanatory_covariates Character vector of variables evaluated
#'   for attribution.
#' @param name Optional name used to store the analysis.
#' @param overwrite Logical. Replace an existing result.
#' @param random_effects Optional extra random-effect terms, e.g.
#'   `"(1 | run_id)"`, added to every model.
#'
#' @return Updated metabo_analysis object.
#'
#' @export

mt_add_attribution <- function(
    analysis,
    outcome,
    analysis_type = c(
      "general",
      "driver",
      "mechanism"
    ),
    adjustment_covariates = character(),
    explanatory_covariates,
    name = NULL,
    overwrite = FALSE,
    random_effects = character()
) {

  # --------------------------------------------------
  # 1. Validate analysis object
  # --------------------------------------------------

  validate_metabo_analysis(
    analysis
  )

  analysis_type <- match.arg(
    analysis_type
  )

  if (!is.character(outcome) ||
      length(outcome) != 1L ||
      is.na(outcome) ||
      !nzchar(outcome)) {

    stop(
      "outcome must be a single non-empty character string.",
      call. = FALSE
    )
  }

  if (!is.character(adjustment_covariates) ||
      anyNA(adjustment_covariates)) {

    stop(
      "adjustment_covariates must be a character vector.",
      call. = FALSE
    )
  }

  if (!is.character(explanatory_covariates) ||
      length(explanatory_covariates) == 0L ||
      anyNA(explanatory_covariates)) {

    stop(
      "explanatory_covariates must contain at least one variable.",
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
  # 2. Validate requested columns
  # --------------------------------------------------

  required_columns <- unique(
    c(
      outcome,
      adjustment_covariates,
      explanatory_covariates,
      analysis$metadata$subject_var,
      analysis$metadata$day_var
    )
  )

  missing_columns <- setdiff(
    required_columns,
    names(analysis$data)
  )

  if (length(missing_columns) > 0L) {

    stop(
      paste0(
        "Missing attribution columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (!is.numeric(analysis$data[[outcome]])) {

    stop(
      "Outcome must be numeric.",
      call. = FALSE
    )
  }

  if (anyDuplicated(explanatory_covariates)) {

    stop(
      "explanatory_covariates contains duplicate variables.",
      call. = FALSE
    )
  }

  overlap <- intersect(
    adjustment_covariates,
    explanatory_covariates
  )

  if (length(overlap) > 0L) {

    stop(
      paste0(
        "Variables cannot appear in both adjustment and ",
        "explanatory covariates: ",
        paste(overlap, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (outcome %in% c(
    adjustment_covariates,
    explanatory_covariates
  )) {

    stop(
      "Outcome cannot also be an explanatory or adjustment variable.",
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 3. Determine storage name
  # --------------------------------------------------

  if (is.null(name)) {

    name <- paste(
      outcome,
      analysis_type,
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

  if (name %in% names(analysis$attribution) &&
      !overwrite) {

    stop(
      paste0(
        "Attribution analysis '",
        name,
        "' already exists. Use overwrite = TRUE."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 4. Run attribution analysis
  # --------------------------------------------------

  subject_var <- analysis$metadata$subject_var

  day_var <- analysis$metadata$day_var

  attribution_result <- switch(

    analysis_type,

    general = explain_phenotype(

      data = analysis$data,

      outcome = outcome,

      adjustment_covariates =
        adjustment_covariates,

      explanatory_covariates =
        explanatory_covariates,

      analysis_type = "general",

      subject_var = subject_var,

      day_var = day_var,

      random_effects = random_effects

    ),

    driver = explain_drivers(

      data = analysis$data,

      outcome = outcome,

      adjustment_covariates =
        adjustment_covariates,

      driver_variables =
        explanatory_covariates,

      subject_var = subject_var,

      day_var = day_var,

      random_effects = random_effects

    ),

    mechanism = explain_mechanisms(

      data = analysis$data,

      outcome = outcome,

      adjustment_covariates =
        adjustment_covariates,

      mechanism_variables =
        explanatory_covariates,

      subject_var = subject_var,

      day_var = day_var,

      random_effects = random_effects

    )

  )

  # --------------------------------------------------
  # 5. Verify attribution structure
  # --------------------------------------------------

  if (!is.list(attribution_result)) {

    stop(
      "Attribution function did not return a list.",
      call. = FALSE
    )
  }

  if (is.null(
    attribution_result$variance_partition
  )) {

    stop(
      "Attribution result is missing variance_partition.",
      call. = FALSE
    )
  }

  if (is.null(
    attribution_result$stability
  )) {

    attribution_result$stability <-
      check_attribution_stability(
        attribution_result
      )
  }

  stability <- attribution_result$stability

  if (is.null(stability$stability_level)) {

    stop(
      "Attribution stability level is missing.",
      call. = FALSE
    )
  }

  if (!stability$stability_level %in%
      c("stable", "caution", "unstable")) {

    stop(
      "Unrecognized attribution stability classification.",
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 6. Determine interpretation status
  # --------------------------------------------------

  percentages_interpretable <-
    stability$stability_level == "stable"

  if (stability$stability_level == "caution") {

    percentages_interpretable <- FALSE

  }

  if (stability$stability_level == "unstable") {

    percentages_interpretable <- FALSE

  }

  # --------------------------------------------------
  # 7. Store results
  # --------------------------------------------------

  analysis$attribution[[name]] <- list(

    result = attribution_result,

    model = attribution_result$model,

    variance_partition =
      attribution_result$variance_partition,

    stability = stability,

    interpretation =
      attribution_result$interpretation,

    outcome = outcome,

    analysis_type = analysis_type,

    adjustment_covariates =
      adjustment_covariates,

    explanatory_covariates =
      explanatory_covariates,

    percentages_interpretable =
      percentages_interpretable,

    subject_var = subject_var,

    day_var = day_var,

    random_effects = random_effects,

    calculated_at = Sys.time()

  )

  # --------------------------------------------------
  # 8. Validate updated object
  # --------------------------------------------------

  validate_metabo_analysis(
    analysis
  )

  analysis

}
