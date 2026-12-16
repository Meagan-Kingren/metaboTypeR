# ============================================================
# explain_phenotype.R
# ============================================================

explain_phenotype <- function(
    data,
    outcome,
    adjustment_covariates,
    explanatory_covariates,
    analysis_type = c(
      "general",
      "driver",
      "mechanism"
    ),
    subject_var = "subject.id",
    day_var = "exp.day",
    random_effects = character()
) {

  analysis_type <- match.arg(
    analysis_type
  )

  if (length(explanatory_covariates) == 0L) {
    stop(
      "At least one explanatory variable is required.",
      call. = FALSE
    )
  }

  overlap <- intersect(
    adjustment_covariates,
    explanatory_covariates
  )

  if (length(overlap) > 0L) {
    stop(
      paste(
        "Adjustment and explanatory variables overlap:",
        paste(overlap, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  full_model <- build_model(
    data = data,
    outcome = outcome,
    predictors = c(
      adjustment_covariates,
      explanatory_covariates
    ),
    subject_var = subject_var,
    day_var = day_var,
    random_effects = random_effects
  )

  partition <- variance_partition(
    model = full_model,
    adjust_vars = adjustment_covariates
  )

  phenotype <- list(
    model = full_model,
    analysis_type = analysis_type,
    adjustment_covariates = adjustment_covariates,
    explanatory_covariates = explanatory_covariates,
    variance_partition = partition
  )

  phenotype$stability <- check_attribution_stability(
    phenotype
  )

  phenotype$interpretation <- interpret_phenotype(
    phenotype
  )

  class(phenotype) <- "metabo_phenotype"

  phenotype
}
