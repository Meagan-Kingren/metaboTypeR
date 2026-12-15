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

      Mean_Peak_Hour =
        mean(
          Peak_Hour,
          na.rm = TRUE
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
