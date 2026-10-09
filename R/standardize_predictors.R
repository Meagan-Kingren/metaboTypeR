#' Standardize Numeric Predictors
#'
#' @param data Data frame.
#' @param variables Variables to standardize.
#'
#' @return Modified data frame.
#'
#' @export

standardize_predictors <- function(
    data,
    variables
) {

  for(v in variables) {

    if(
      is.numeric(
        data[[v]]
      )
    ) {

      data[[v]] <-

        as.numeric(
          scale(
            data[[v]]
          )
        )

    }

  }

  data

}
