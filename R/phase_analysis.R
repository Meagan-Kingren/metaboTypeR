#' Run Phase-Based Mixed-Effects Analysis
#'
#' Fit a factorial mixed-effects model evaluating the effects
#' of sex, injury, and experimental phase on a metabolic outcome.
#'
#' The function returns fixed-effect estimates, estimated
#' marginal means, injury contrasts within sex and phase,
#' and phase contrasts within sex and injury.
#'
#' @param outcome Character string identifying the outcome variable.
#' @param data Data frame containing experimental data.
#'
#' @return A list containing the fitted model, fixed effects,
#'   estimated marginal means, injury contrasts, and phase contrasts.
#'
#' @export

run_phase_analysis <- function(
    outcome,
    data
) {

  # --------------------------------------------------
  # 1. Validate inputs
  # --------------------------------------------------

  if (!is.data.frame(data)) {

    stop(
      "data must be a data frame.",
      call. = FALSE
    )

  }

  if (!is.character(outcome) ||
      length(outcome) != 1 ||
      is.na(outcome) ||
      !nzchar(outcome)) {

    stop(
      "outcome must be a single non-empty character string.",
      call. = FALSE
    )

  }

  required_columns <- c(
    outcome,
    "sex",
    "injury",
    "phase",
    "subject.id"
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

  if (!is.numeric(data[[outcome]])) {

    stop(
      "The outcome variable must be numeric.",
      call. = FALSE
    )

  }

  # --------------------------------------------------
  # 2. Prepare model data
  # --------------------------------------------------

  model_data <- data[
    stats::complete.cases(
      data[, required_columns, drop = FALSE]
    ),
    ,
    drop = FALSE
  ]

  if (nrow(model_data) == 0) {

    stop(
      "No complete observations are available for modeling.",
      call. = FALSE
    )

  }

  model_data$sex <- factor(
    model_data$sex
  )

  model_data$injury <- factor(
    model_data$injury
  )

  model_data$phase <- factor(
    model_data$phase
  )

  model_data$subject.id <- factor(
    model_data$subject.id
  )

  if (nlevels(model_data$sex) < 2 ||
      nlevels(model_data$injury) < 2 ||
      nlevels(model_data$phase) < 2) {

    stop(
      paste(
        "sex, injury, and phase must each contain",
        "at least two observed levels."
      ),
      call. = FALSE
    )

  }

  if (nlevels(model_data$subject.id) >= nrow(model_data)) {

    stop(
      paste(
        "The random-effects model requires repeated",
        "observations for at least some subjects."
      ),
      call. = FALSE
    )

  }

  # --------------------------------------------------
  # 3. Construct model formula
  # --------------------------------------------------

  model_formula <- stats::reformulate(
    termlabels = c(
      "sex * injury * phase",
      "(1 | subject.id)"
    ),
    response = outcome
  )

  # --------------------------------------------------
  # 4. Fit mixed-effects model
  # --------------------------------------------------

  mod <- lme4::lmer(
    formula = model_formula,
    data = model_data,
    REML = TRUE
  )

  # --------------------------------------------------
  # 5. Extract fixed effects
  # --------------------------------------------------

  fixed_effects <- as.data.frame(
    stats::coef(
      summary(mod)
    )
  )

  fixed_effects <- tibble::rownames_to_column(
    fixed_effects,
    var = "Term"
  )

  fixed_effects$Outcome <- outcome

  # --------------------------------------------------
  # 6. Estimated marginal means
  # --------------------------------------------------

  emm <- emmeans::emmeans(
    mod,
    specs = ~ sex * injury * phase
  )

  emm_table <- as.data.frame(
    emm
  )

  emm_table$Outcome <- outcome

  # --------------------------------------------------
  # 7. Injury contrasts within sex and phase
  # --------------------------------------------------

  emm_injury <- emmeans::emmeans(
    mod,
    specs = ~ injury | sex * phase
  )

  injury_contrasts <- as.data.frame(
    emmeans::contrast(
      emm_injury,
      method = "pairwise",
      adjust = "tukey"
    )
  )

  injury_contrasts$Outcome <- outcome

  injury_contrasts$Significant <- (
    !is.na(injury_contrasts$p.value) &
      injury_contrasts$p.value < 0.05
  )

  # --------------------------------------------------
  # 8. Phase contrasts within sex and injury
  # --------------------------------------------------

  emm_phase <- emmeans::emmeans(
    mod,
    specs = ~ phase | sex * injury
  )

  phase_contrasts <- as.data.frame(
    emmeans::contrast(
      emm_phase,
      method = "pairwise",
      adjust = "tukey"
    )
  )

  phase_contrasts$Outcome <- outcome

  phase_contrasts$Significant <- (
    !is.na(phase_contrasts$p.value) &
      phase_contrasts$p.value < 0.05
  )

  # --------------------------------------------------
  # 9. Return results
  # --------------------------------------------------

  results <- list(

    model = mod,

    fixed_effects = fixed_effects,

    emmeans = emm_table,

    injury_contrasts = injury_contrasts,

    phase_contrasts = phase_contrasts

  )

  results

}
