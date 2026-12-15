#' Calculate Rhythm Metrics
#'
#' Calculate subject-level circadian rhythm metrics.
#'
#' @param data Input dataset.
#' @param variable Variable to analyze.
#' @param subject_var Subject identifier.
#' @param group_vars Metadata columns to retain.
#' @param cycle_var Light/Dark variable.
#' @param prefer_qc Use QC channels if available.
#'
#' @return Data frame.
#'
#' @export

calculate_rhythm_metrics <- function(

  data,

  variable,

  subject_var = "subject.id",

  group_vars = c(
    "group",
    "injury",
    "housing_temp",
    "sex"
  ),

  cycle_var = "LightDark",

  prefer_qc = TRUE

) {

  variable <-

    resolve_qc_variable(
      data,
      variable,
      prefer_qc
    )

  profiles <-

    data |>

    dplyr::mutate(

      clock_hour =

        lubridate::hour(
          DateTime
        )

    ) |>

    dplyr::group_by(

      .data[[subject_var]],

      clock_hour

    ) |>

    dplyr::summarise(

      mean_value =

        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      .groups = "drop"

    )

  metadata <-

    data |>

    dplyr::select(

      dplyr::all_of(
        c(
          subject_var,
          group_vars
        )
      )

    ) |>

    dplyr::distinct()

  metrics <-

    profiles |>

    dplyr::group_by(

      .data[[subject_var]]

    ) |>

    dplyr::summarise(

      Peak_Value =
        max(mean_value),

      Trough_Value =
        min(mean_value),

      Amplitude =
        Peak_Value -
        Trough_Value,

      Peak_Hour =
        clock_hour[
          which.max(mean_value)
        ],

      Trough_Hour =
        clock_hour[
          which.min(mean_value)
        ],

      Mean_Value =
        mean(mean_value),

      SD_Value =
        sd(mean_value),

      CV =
        SD_Value /
        Mean_Value,

      Rhythm_Strength =
        Amplitude /
        Mean_Value,

      .groups = "drop"

    )

  light_dark <-

    data |>

    dplyr::group_by(

      .data[[subject_var]],

      .data[[cycle_var]]

    ) |>

    dplyr::summarise(

      Mean_Value =
        mean(
          .data[[variable]],
          na.rm = TRUE
        ),

      .groups = "drop"

    ) |>

    tidyr::pivot_wider(

      names_from =
        .data[[cycle_var]],

      values_from =
        Mean_Value

    )

  names(light_dark) <-

    gsub(
      "Light",
      "Light_Mean",
      names(light_dark)
    )

  names(light_dark) <-

    gsub(
      "Dark",
      "Dark_Mean",
      names(light_dark)
    )

  metrics <-

    dplyr::left_join(

      metrics,

      light_dark,

      by = subject_var

    )

  metrics$Dark_Light_Ratio <-

    metrics$Dark_Mean /
    metrics$Light_Mean

  metrics <-

    dplyr::left_join(

      metrics,

      metadata,

      by = subject_var

    )

  metrics

}
