#' Generate Predictor Subsets
#'
#' @param predictors Character vector.
#'
#' @return List.
#'
#' @export

generate_submodels <- function(
    predictors
) {

  n <-

    length(
      predictors
    )

  subsets <-

    unlist(

      lapply(

        seq_len(n),

        function(k)

          utils::combn(
            predictors,
            k,
            simplify = FALSE
          )

      ),

      recursive = FALSE

    )

  subsets

}
