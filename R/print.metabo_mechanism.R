#' @export

print.metabo_mechanism <- function(
    x,
    ...
) {

  cat(
    "\n====================================\n"
  )

  cat(
    "metaboTypeR Mechanistic Attribution\n"
  )

  cat(
    "====================================\n"
  )

  NextMethod("print")

}
