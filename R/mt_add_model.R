#' Add Statistical Model to Unified metaboTypeR Analysis
#'
#' Fit and store longitudinal, phase-based, or factorial models
#' within a metabo_analysis object.
#'
#' Supports subject-level linear models and repeated-measures
#' mixed-effects models with optional subject-specific random slopes.
#'
#' @param analysis A metabo_analysis object.
#' @param outcome Character string identifying the outcome.
#' @param model_type One of "longitudinal", "phase", or "factorial".
#' @param predictors Optional character vector of fixed-effect predictors.
#' @param random_effect Subject identifier column.
#' @param random_slope Optional numeric variable for a random slope.
#' @param data Optional alternative dataset, such as subject-level metrics.
#' @param name Optional storage name.
#' @param overwrite Logical. Replace an existing stored model.
#' @param include_emmeans Logical. Calculate estimated marginal means.
#' @param include_contrasts Logical. Calculate phase-specific contrasts.
#'
#' @return Updated metabo_analysis object.
#'
#' @export

mt_add_model <- function(
    analysis,
    outcome,
    model_type = c(
      "longitudinal",
      "phase",
      "factorial"
    ),
    predictors = NULL,
    random_effect = NULL,
    random_slope = NULL,
    data = NULL,
    name = NULL,
    overwrite = FALSE,
    include_emmeans = TRUE,
    include_contrasts = TRUE
) {

  # --------------------------------------------------
  # 1. Validate unified analysis object
  # --------------------------------------------------

  validate_metabo_analysis(analysis)

  model_type <- match.arg(model_type)

  if (is.null(data)) {
    model_data <- analysis$data
    data_source <- "analysis$data"
  } else {
    model_data <- data
    data_source <- "user_supplied"
  }

  if (!is.data.frame(model_data)) {
    stop(
      "Model data must be a data frame.",
      call. = FALSE
    )
  }

  if (!is.character(outcome) ||
      length(outcome) != 1L ||
      is.na(outcome) ||
      !nzchar(outcome)) {

    stop(
      "outcome must be a single non-empty character string.",
      call. = FALSE
    )
  }

  if (!outcome %in% names(model_data)) {
    stop(
      paste0(
        "Outcome not found: ",
        outcome
      ),
      call. = FALSE
    )
  }

  if (!is.numeric(model_data[[outcome]])) {
    stop(
      "Outcome must be numeric.",
      call. = FALSE
    )
  }

  if (is.null(random_effect)) {
    random_effect <- analysis$metadata$subject_var
  }

  # --------------------------------------------------
  # 2. Define fixed effects
  # --------------------------------------------------

  if (is.null(predictors)) {

    predictors <- switch(

      model_type,

      longitudinal = c(
        "sex",
        "injury",
        analysis$metadata$day_var
      ),

      phase = c(
        "sex",
        "injury",
        "phase"
      ),

      factorial = c(
        "sex",
        "injury",
        "housing_temp"
      )

    )
  }

  predictors <- unique(predictors)

  if (length(predictors) == 0L) {
    stop(
      "At least one predictor is required.",
      call. = FALSE
    )
  }

  if (!is.character(predictors) ||
      anyNA(predictors)) {

    stop(
      "predictors must be a character vector.",
      call. = FALSE
    )
  }

  if (!is.null(random_slope)) {

    if (!is.character(random_slope) ||
        length(random_slope) != 1L ||
        is.na(random_slope) ||
        !nzchar(random_slope)) {

      stop(
        "random_slope must be a single column name.",
        call. = FALSE
      )
    }
  }

  # --------------------------------------------------
  # 3. Validate model columns
  # --------------------------------------------------

  required_columns <- unique(
    c(
      outcome,
      predictors,
      random_effect,
      random_slope
    )
  )

  missing_columns <- setdiff(
    required_columns,
    names(model_data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      paste0(
        "Missing model columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 4. Complete-case filtering
  # --------------------------------------------------

  model_data <- model_data[
    stats::complete.cases(
      model_data[
        ,
        required_columns,
        drop = FALSE
      ]
    ),
    ,
    drop = FALSE
  ]

  if (nrow(model_data) < 2L) {
    stop(
      "Insufficient complete observations.",
      call. = FALSE
    )
  }

  model_data[[random_effect]] <- factor(
    model_data[[random_effect]]
  )

  for (predictor in predictors) {

    if (is.character(model_data[[predictor]])) {
      model_data[[predictor]] <- factor(
        model_data[[predictor]]
      )
    }
  }

  # --------------------------------------------------
  # 5. Determine repeated-measures structure
  # --------------------------------------------------

  subject_counts <- table(
    model_data[[random_effect]]
  )

  n_subjects <- length(subject_counts)

  n_observations <- nrow(model_data)

  repeated_measures <- any(
    subject_counts > 1L
  )

  if (!is.null(random_slope) &&
      !is.numeric(model_data[[random_slope]])) {

    stop(
      "random_slope must identify a numeric variable.",
      call. = FALSE
    )
  }

  if (!is.null(random_slope) &&
      !repeated_measures) {

    stop(
      "Random slopes require repeated observations.",
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 6. Determine model method
  # --------------------------------------------------

  if (repeated_measures) {
    model_method <- "lmer"
  } else {
    model_method <- "lm"
  }

  if (model_type %in% c(
    "longitudinal",
    "phase"
  ) && !repeated_measures) {

    stop(
      paste(
        "Longitudinal and phase models require",
        "repeated observations per subject."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 7. Construct model formula
  # --------------------------------------------------

  fixed_formula <- paste(
    predictors,
    collapse = " * "
  )

  if (model_method == "lmer") {

    if (is.null(random_slope)) {

      random_formula <- paste0(
        "(1 | ",
        random_effect,
        ")"
      )

    } else {

      random_formula <- paste0(
        "(1 + ",
        random_slope,
        " | ",
        random_effect,
        ")"
      )
    }

    formula_text <- paste0(
      outcome,
      " ~ ",
      fixed_formula,
      " + ",
      random_formula
    )

  } else {

    formula_text <- paste0(
      outcome,
      " ~ ",
      fixed_formula
    )
  }

  model_formula <- stats::as.formula(
    formula_text
  )

  # --------------------------------------------------
  # 8. Fit model
  # --------------------------------------------------

  if (model_method == "lmer") {

    fitted_model <- lme4::lmer(
      formula = model_formula,
      data = model_data,
      REML = TRUE
    )

  } else {

    fitted_model <- stats::lm(
      formula = model_formula,
      data = model_data
    )
  }

  # --------------------------------------------------
  # 9. Extract coefficients
  # --------------------------------------------------

  coefficients <- as.data.frame(
    stats::coef(
      summary(fitted_model)
    )
  )

  coefficients$Term <- rownames(
    coefficients
  )

  rownames(coefficients) <- NULL

  coefficients$Outcome <- outcome

  # --------------------------------------------------
  # 10. Diagnostics
  # --------------------------------------------------

  singular <- NA

  converged <- TRUE

  if (inherits(fitted_model, "merMod")) {

    singular <- lme4::isSingular(
      fitted_model
    )

    converged <- is.null(
      fitted_model@optinfo$conv$lme4$messages
    ) &&
      identical(
        fitted_model@optinfo$conv$opt,
        0L
      )
  }

  diagnostics <- list(

    model_method = model_method,

    n_observations = n_observations,

    n_subjects = n_subjects,

    repeated_measures = repeated_measures,

    random_effect = if (
      model_method == "lmer"
    ) random_effect else NULL,

    random_slope = random_slope,

    singular = singular,

    converged = converged

  )

  # --------------------------------------------------
  # 11. Estimated marginal means
  # --------------------------------------------------

  emm_table <- NULL

  injury_contrasts <- NULL

  phase_contrasts <- NULL

  if (include_emmeans &&
      model_type %in% c(
        "phase",
        "factorial"
      )) {

    emm <- emmeans::emmeans(
      fitted_model,
      specs = stats::as.formula(
        paste0(
          "~ ",
          fixed_formula
        )
      )
    )

    emm_table <- as.data.frame(
      emm
    )
  }

  # --------------------------------------------------
  # 12. Phase-specific contrasts
  # --------------------------------------------------

  if (include_contrasts &&
      model_type == "phase") {

    needed <- c(
      "sex",
      "injury",
      "phase"
    )

    if (all(needed %in% predictors)) {

      injury_emm <- emmeans::emmeans(
        fitted_model,
        specs = ~ injury | sex * phase
      )

      injury_contrasts <- as.data.frame(
        emmeans::contrast(
          injury_emm,
          method = "pairwise",
          adjust = "tukey"
        )
      )

      phase_emm <- emmeans::emmeans(
        fitted_model,
        specs = ~ phase | sex * injury
      )

      phase_contrasts <- as.data.frame(
        emmeans::contrast(
          phase_emm,
          method = "pairwise",
          adjust = "tukey"
        )
      )
    }
  }

  # --------------------------------------------------
  # 13. Determine storage name
  # --------------------------------------------------

  if (is.null(name)) {

    name <- paste(
      outcome,
      model_type,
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

  if (name %in% names(analysis$models) &&
      !overwrite) {

    stop(
      paste0(
        "Model '",
        name,
        "' already exists. Use overwrite = TRUE."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------
  # 14. Store model
  # --------------------------------------------------

  analysis$models[[name]] <- list(

    model = fitted_model,

    coefficients = coefficients,

    emmeans = emm_table,

    injury_contrasts = injury_contrasts,

    phase_contrasts = phase_contrasts,

    diagnostics = diagnostics,

    outcome = outcome,

    model_type = model_type,

    predictors = predictors,

    formula = model_formula,

    data_source = data_source,

    calculated_at = Sys.time()

  )

  validate_metabo_analysis(
    analysis
  )

  analysis

}
