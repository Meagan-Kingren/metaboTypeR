#' Print metabo_report
#'
#' @param x metabo_report object.
#' @param ... Additional arguments.
#'
#' @return Invisible object.
#'
#' @export

print.metabo_report <- function(
    x,
    ...
) {

  cat(
    "\n=================================================\n"
  )

  cat(
    "metaboTypeR Mechanistic Inference Report\n"
  )

  cat(
    "=================================================\n\n"
  )

  cat(
    "INTERPRETATION\n"
  )

  cat(
    "-------------------------------------------------\n"
  )

  cat(
    x$interpretation
  )

  cat(
    "\n\n"
  )

  cat(
    "VARIANCE PARTITION\n"
  )

  cat(
    "-------------------------------------------------\n"
  )

  print(
    x$variance_partition$
      partition_table,
    row.names = FALSE
  )

  cat(
    "\n"
  )

  cat(
    "TREATMENT ATTENUATION\n"
  )

  cat(
    "-------------------------------------------------\n"
  )

  print(
    x$treatment_attenuation,
    row.names = FALSE
  )

  cat(
    "\n"
  )

  cat(
    "EFFECT SIZES\n"
  )

  cat(
    "-------------------------------------------------\n"
  )

  print(
    x$effect_sizes,
    row.names = FALSE
  )

  cat(
    "\n"
  )

  cat(
    "MODEL COMPARISON\n"
  )

  cat(
    "-------------------------------------------------\n"
  )

  print(
    x$model_table,
    row.names = FALSE
  )

  cat(
    "\n"
  )

  invisible(x)

}
