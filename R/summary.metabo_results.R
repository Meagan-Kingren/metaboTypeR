#' @export

summary.metabo_results <-
  function(object, ...) {

    cat(
      "\nmetaboTypeR Analysis\n"
    )

    cat(
      "\nRows:",
      nrow(object$data)
    )

    cat(
      "\nQC Events:",
      nrow(object$qc_log)
    )

    invisible(object)

  }
