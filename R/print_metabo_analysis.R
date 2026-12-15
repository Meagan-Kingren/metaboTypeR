#' Print metaboTypeR Analysis
#'
#' Display a summary of a unified analysis object.
#'
#' @param x A metabo_analysis object.
#' @param ... Additional arguments.
#'
#' @return Invisibly returns x.
#'
#' @export

print.metabo_analysis <- function(
    x,
    ...
) {

  validate_metabo_analysis(x)

  cat(
    "\n========================================\n"
  )

  cat(
    "metaboTypeR Unified Analysis\n"
  )

  cat(
    "========================================\n\n"
  )

  cat(
    "Study:",
    x$metadata$study_name,
    "\n\n"
  )

  cat(
    "Dataset Summary\n"
  )

  cat(
    "---------------\n"
  )

  cat(
    "Observations:",
    x$metadata$n_observations,
    "\n"
  )

  cat(
    "Subjects:",
    x$metadata$n_subjects,
    "\n"
  )

  cat(
    "Experimental Groups:",
    length(x$metadata$groups),
    "\n"
  )

  cat(
    "Time Variable:",
    x$metadata$time_var,
    "\n"
  )

  cat(
    "Day Variable:",
    x$metadata$day_var,
    "\n\n"
  )

  cat(
    "Quality Control\n"
  )

  cat(
    "---------------\n"
  )

  cat(
    "QC Log Available:",
    !is.null(x$qc$log),
    "\n\n"
  )

  cat(
    "Analysis Modules\n"
  )

  cat(
    "----------------\n"
  )

  modules <- c(
    "timeseries",
    "circadian",
    "rhythm",
    "energy",
    "models",
    "attribution",
    "figures",
    "reports"
  )

  for (module in modules) {

    cat(
      sprintf(
        "%-15s %d result(s)\n",
        module,
        length(x[[module]])
      )
    )

  }

  cat(
    "\n"
  )

  invisible(x)

}
