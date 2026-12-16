# ============================================================
# build_model.R
# metaboTypeR
#
# Construct longitudinal mixed-effects models.
# ============================================================

build_model <- function(
    data,
    outcome,
    predictors,
    subject_var = "subject.id",
    day_var = "exp.day",
    random_effects = character()
) {

  # --------------------------------------------------------
  # 1. Validate inputs
  # --------------------------------------------------------

  if (!is.data.frame(data)) {
    stop(
      "data must be a data.frame.",
      call. = FALSE
    )
  }

  if (!is.character(outcome) ||
      length(outcome) != 1L ||
      is.na(outcome) ||
      !nzchar(outcome)) {

    stop(
      "outcome must be a single non-empty string.",
      call. = FALSE
    )
  }

  if (!is.character(predictors) ||
      length(predictors) == 0L ||
      anyNA(predictors)) {

    stop(
      "predictors must be a non-empty character vector.",
      call. = FALSE
    )
  }

  required <- unique(
    c(
      outcome,
      predictors,
      subject_var,
      day_var
    )
  )

  missing <- setdiff(
    required,
    names(data)
  )

  if (length(missing) > 0L) {

    stop(
      paste(
        "Missing model variables:",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 2. Construct formula
  # --------------------------------------------------------

  fixed_effects <- paste(
    unique(predictors),
    collapse = " + "
  )

  # A random_effects term for the subject (e.g. "(1 | subject.id)")
  # replaces the default random intercept and day slope.
  own_subject <- any(grepl(paste0("\\|\\s*", subject_var, "\\s*\\)"),
                           random_effects))

  formula_string <- paste0(
    outcome,
    " ~ ",
    fixed_effects,
    if (!own_subject) paste0(" + (1 + ", day_var, " | ", subject_var, ")"),
    if (length(random_effects)) {
      paste0(" + ", paste(random_effects, collapse = " + "))
    }
  )

  model_formula <- stats::as.formula(
    formula_string
  )

  # --------------------------------------------------------
  # 3. Fit model
  # --------------------------------------------------------

  model <- lme4::lmer(
    formula = model_formula,
    data = data,
    REML = TRUE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(
        maxfun = 1000000
      ),
      calc.derivs = TRUE
    )
  )

  model
}
