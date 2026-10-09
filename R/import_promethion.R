#' Import Promethion Data
#'
#' Import all csv files from a folder.
#'
#' @param folder Folder path
#'
#' @return A named list of data frames
#' @export

import_promethion <- function(folder){

  files <- list.files(
    folder,
    pattern = "\\.csv$",
    full.names = TRUE
  )

  dat <- lapply(
    files,
    readr::read_csv,
    show_col_types = FALSE
  )

  names(dat) <- basename(files)

  dat

}
