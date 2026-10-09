#' Check Model Inputs
#'
#' Report missing values in candidate
#' predictors before model fitting.
#'
#' @param data Data frame.
#' @param variables Variables to inspect.
#'
#' @return Data frame.
#'
#' @export

check_model_inputs <- function(
    data,
    variables
) {

  data.frame(

    Variable =
      variables,

    Missing =
      sapply(
        variables,
        function(x)
          sum(
            is.na(
              data[[x]]
            )
          )
      )

  )

}
