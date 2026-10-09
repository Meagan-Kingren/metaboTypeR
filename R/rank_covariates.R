#' Rank Covariate Importance
#'
#' @param comparison metabo_comparison object.
#'
#' @return Ranked importance table.
#'
#' @export

rank_covariates <- function(
    comparison
) {

  comparison$importance_summary |>

    dplyr::arrange(
      dplyr::desc(
        AIC_improvement
      )
    )

}
