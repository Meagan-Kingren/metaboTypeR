#' Calculate Marginal R2
#'
#' @param model Fitted mixed model.
#'
#' @return Numeric.
#'
#' @export

calculate_model_r2 <- function(
    model
) {

  out <-

    suppressWarnings(

      performance::r2_nakagawa(
        model
      )

    )

  as.numeric(
    out$R2_marginal
  )

}
