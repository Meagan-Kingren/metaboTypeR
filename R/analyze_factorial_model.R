#' Analyze Factorial Mixed Model
#'
#' Evaluate effects of injury,
#' housing temperature,
#' and sex.
#'
#' @param data Input dataset.
#' @param outcome Outcome variable.
#' @param random_effect Random effect.
#'
#' @return Model results.
#'
#' @export

analyze_factorial_model <- function(

  data,

  outcome,

  random_effect = "subject.id"

) {

  formula_text <-

    paste0(

      outcome,

      " ~ injury * housing_temp * sex + (1|",

      random_effect,

      ")"

    )

  model <-

    lmerTest::lmer(

      stats::as.formula(
        formula_text
      ),

      data = data

    )

  anova_table <-

    as.data.frame(

      stats::anova(
        model
      )

    )

  anova_table$Effect <-

    rownames(
      anova_table
    )

  rownames(
    anova_table
  ) <- NULL

  list(

    model = model,

    anova = anova_table

  )

}
