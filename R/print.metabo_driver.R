#' @export

print.metabo_driver <- function(
    x,
    ...
) {

  cat(
    "\n====================================\n"
  )

  cat(
    "metaboTypeR Driver Attribution\n"
  )

  cat(
    "====================================\n"
  )

  NextMethod("print")

}
