#' Summarize Mixed Model
#'
#' @param model Fitted model.
#'
#' @return ANOVA table.
#'
#' @export

model_summary <- function(model) {

  stats::anova(
    model
  )

}
