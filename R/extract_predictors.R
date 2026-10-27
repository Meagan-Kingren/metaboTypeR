#' Extract Fixed Effect Predictors
#'
#' @param model Fitted mixed model.
#'
#' @return Character vector.
#'
#' @export

extract_predictors <- function(model) {

  trm <-

    attr(
      stats::terms(model),
      "term.labels"
    )

  trm <-

    trm[
      !grepl(
        "\\|",
        trm
      )
    ]

  trm

}
