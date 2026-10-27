#' Import Multiple Promethion Runs
#'
#' Import and harmonize multiple Promethion
#' time-series exports.
#'
#' @param directory Directory containing files.
#' @param pattern File matching pattern.
#' @param recursive Search subdirectories.
#'
#' @return Combined data frame.
#'
#' @export

import_promethion_runs <- function(

  directory,

  pattern = ".csv",

  recursive = FALSE

) {

  files <-

    list.files(

      path = directory,

      pattern = pattern,

      recursive = recursive,

      full.names = TRUE

    )

  if(length(files) == 0) {

    stop(
      "No files found."
    )

  }

  dat_list <-

    vector(
      "list",
      length(files)
    )

  conversion_log <-

    list()

  for(i in seq_along(files)) {

    dat <-

      readr::read_csv(

        files[i],

        show_col_types = FALSE

      )

    harmonized <-

      harmonize_promethion_types(

        dat,

        source_file =
          basename(
            files[i]
          )

      )

    dat <-

      harmonized$data

    conversion_log <-

      c(

        conversion_log,

        harmonized$
          conversion_log

      )

    dat$run_id <-

      paste0(
        "run",
        i
      )

    dat$source_file <-

      basename(
        files[i]
      )

    dat_list[[i]] <-

      dat

  }

  out <-

    dplyr::bind_rows(
      dat_list
    )

  attr(
    out,
    "n_files"
  ) <-

    length(files)

  attr(
    out,
    "conversion_log"
  ) <-

    conversion_log

  out

}
