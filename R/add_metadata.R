#' Add Metadata
#'
#' Merge study metadata into a Promethion
#' timeseries dataset.
#'
#' @param data Timeseries dataset.
#' @param metadata Metadata table.
#' @param animal_col Animal identifier in data.
#' @param metadata_col Animal identifier in metadata.
#'
#' @return Data frame.
#'
#' @export

add_metadata <- function(

  data,

  metadata,

  animal_col = "Animal",

  metadata_col = "Animal"

) {

  if(
    !animal_col %in%
    names(data)
  ) {

    stop(
      "Animal column not found in data."
    )

  }

  if(
    !metadata_col %in%
    names(metadata)
  ) {

    stop(
      "Animal column not found in metadata."
    )

  }

  data[[animal_col]] <-

    as.character(
      data[[animal_col]]
    )

  metadata[[metadata_col]] <-

    as.character(
      metadata[[metadata_col]]
    )

  out <-

    dplyr::left_join(

      data,

      metadata,

      by =
        stats::setNames(
          metadata_col,
          animal_col
        )

    )

  out

}
