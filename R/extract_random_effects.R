#' Extract Random Effects Structure
#'
#' @param model Fitted lmer model.
#'
#' @return Character vector.
#'
#' @export

extract_random_effects <- function(
    model
) {

  bars <-

    reformulas::findbars(
      stats::formula(model)
    )

  vapply(

    bars,

    function(x)

      paste0(
        "(",
        deparse(x),
        ")"
      ),

    character(1)

  )

}
