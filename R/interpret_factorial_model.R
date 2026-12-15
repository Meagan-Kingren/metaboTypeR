#' Interpret Factorial Model
#'
#' Create biological interpretation
#' of factorial mixed-effects model.
#'
#' @param model_results Output from
#' analyze_factorial_model().
#'
#' @return Character vector.
#'
#' @export

interpret_factorial_model <- function(
    model_results
) {

  results <-

    model_results$anova

  messages <- c()

  for(i in seq_len(nrow(results))) {

    effect <-

      results$Effect[i]

    p <-

      results$`Pr(>F)`[i]

    if(
      is.na(p)
    ) next

    if(
      p < 0.05
    ) {

      messages <-

        c(

          messages,

          paste0(

            effect,

            " significantly influenced the phenotype (p = ",

            signif(
              p,
              3
            ),

            ")."

          )

        )

    }

  }

  if(
    length(messages) == 0
  ) {

    messages <-

      "No significant main effects or interactions were detected."

  }

  messages

}
