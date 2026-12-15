#' Get Time Variable
#'
#' Determine the appropriate time variable.
#'
#' @param data Input dataset.
#'
#' @return Character string.
#'
#' @export

get_time_variable <- function(
    data
) {

  candidates <- c(

    "exp.hour",

    "hour",

    "Hour"

  )

  found <-

    candidates[
      candidates %in%
        names(data)
    ]

  if(
    length(found) == 0
  ) {

    stop(
      "No valid time variable found."
    )

  }

  found[1]

}
