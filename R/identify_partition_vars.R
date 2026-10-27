#' Identify Partition Variables
#'
#' @param model Full mixed model.
#' @param adjust_vars Variables excluded from decomposition.
#'
#' @return Character vector.
#'
#' @export

identify_partition_vars <- function(

  model,

  adjust_vars = c(
    "sex",
    "exp.day"
  )

) {

  predictors <-

    extract_predictors(
      model
    )

  setdiff(
    predictors,
    adjust_vars
  )

}
