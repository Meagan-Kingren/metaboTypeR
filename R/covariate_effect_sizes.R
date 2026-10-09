#' Covariate Effect Sizes
#'
#' Convert model comparison results
#' into relative explanatory importance.
#'
#' @param explanation metabo_explanation object.
#'
#' @return Data frame.
#'
#' @export

covariate_effect_sizes <- function(
    explanation
) {

  tab <-

    explanation$importance_summary

  tab <-

    subset(
      tab,
      !Model %in%
        c(
          "baseline",
          "full"
        )
    )

  total <-

    sum(
      tab$AIC_improvement
    )

  tab$Relative_Importance <-

    tab$AIC_improvement /
    total

  tab

}
