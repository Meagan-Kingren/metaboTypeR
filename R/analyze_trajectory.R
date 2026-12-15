#' Analyze Trajectory Shape
#'
#' Quantify trajectory characteristics over time.
#'
#' @param data Input dataset.
#' @param variable Variable to analyze.
#' @param group_var Group variable.
#' @param hour_var Hour variable.
#' @param prefer_qc Use QC channels when available.
#'
#' @return List.
#'
#' @export

analyze_trajectory <- function(
    data,
    variable,
    group_var = "group",
    hour_var = "hour",
    prefer_qc = TRUE
) {

  variable <-

    resolve_qc_variable(
      data,
      variable,
      prefer_qc
    )

  profile <-

    data |>

    dplyr::group_by(

      .data[[group_var]],

      .data[[hour_var]]

    ) |>

    dplyr::summarise(

      mean =
        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      .groups = "drop"

    )

  rhythm <-

    profile |>

    dplyr::group_by(
      .data[[group_var]]
    ) |>

    dplyr::summarise(

      peak =
        max(mean),

      trough =
        min(mean),

      amplitude =
        peak - trough,

      peak_hour =
        .data[[hour_var]][
          which.max(mean)
        ],

      trough_hour =
        .data[[hour_var]][
          which.min(mean)
        ],

      .groups = "drop"

    )

  list(

    profile =
      profile,

    rhythm =
      rhythm

  )

}
