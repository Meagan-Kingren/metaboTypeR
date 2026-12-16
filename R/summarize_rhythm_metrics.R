#' Summarize Rhythm Metrics
#'
#' Summarize subject-level rhythm metrics.
#'
#' @param metrics Output from calculate_rhythm_metrics().
#' @param group_var Grouping variable.
#'
#' @return Data frame.
#'
#' @export

summarize_rhythm_metrics <- function(

  metrics,

  group_var = "group"

) {

  metrics |>

    dplyr::group_by(

      .data[[group_var]]

    ) |>

    dplyr::summarise(

      n =
        dplyr::n(),

      Mean_Amplitude =
        mean(
          Amplitude,
          na.rm = TRUE
        ),

      SEM_Amplitude =
        sd(
          Amplitude,
          na.rm = TRUE
        ) /
        sqrt(n),

      # Clock hours wrap at 24: average them on the circle.
      Mean_Peak_Hour =
        circular_mean_hours(
          Peak_Hour
        ),

      Mean_Dark_Light_Ratio =
        mean(
          Dark_Light_Ratio,
          na.rm = TRUE
        ),

      Mean_Rhythm_Strength =
        mean(
          Rhythm_Strength,
          na.rm = TRUE
        ),

      .groups = "drop"

    )

}
