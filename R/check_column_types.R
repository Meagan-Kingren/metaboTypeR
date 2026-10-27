#' Check Column Types Across Promethion Runs
#'
#' Inspect data types for every variable across
#' multiple Promethion exports.
#'
#' @param directory Directory containing files.
#' @param pattern File matching pattern.
#' @param recursive Search subdirectories.
#'
#' @return Data frame.
#'
#' @export

check_column_types <- function(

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

    lapply(

      files,

      function(f) {

        dat <-

          readr::read_csv(

            f,

            show_col_types = FALSE

          )

        sapply(
          dat,
          function(x)
            class(x)[1]
        )

      }

    )

  names(dat_list) <-

    basename(files)

  all_vars <-

    sort(

      unique(

        unlist(

          lapply(
            dat_list,
            names
          )

        )

      )

    )

  out <-

    data.frame(
      Variable = all_vars,
      stringsAsFactors = FALSE
    )

  for(i in seq_along(dat_list)) {

    current <-

      dat_list[[i]]

    out[[

      names(dat_list)[i]

    ]] <-

      current[
        match(
          all_vars,
          names(current)
        )
      ]

  }

  out

}
