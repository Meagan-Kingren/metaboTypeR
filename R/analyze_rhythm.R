#' Analyze Circadian Rhythm
#'
#' Quantify Light/Dark organization.
#'
#' @param data Input dataset.
#' @param variable Variable to analyze.
#' @param group_var Group variable.
#' @param cycle_var LightDark variable.
#'
#' @return Data frame.
#'
#' @export

analyze_rhythm <- function(
    data,
    variable,
    group_var = "group",
    cycle_var = "LightDark"
) {

  results <-

    data |>

    dplyr::group_by(

      .data[[group_var]]

    ) |>

    dplyr::summarise(

      light_mean =

        mean(

          .data[[variable]][

            .data[[cycle_var]] == "Light"

          ],

          na.rm = TRUE

        ),

      dark_mean =

        mean(

          .data[[variable]][

            .data[[cycle_var]] == "Dark"

          ],

          na.rm = TRUE

        ),

      amplitude =

        abs(
          dark_mean -
            light_mean
        ),

      day_night_ratio =

        dark_mean /
        light_mean,

      .groups = "drop"

    )

  results

}
