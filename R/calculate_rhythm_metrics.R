# ============================================================
# calculate_rhythm_metrics.R
# metaboTypeR
#
# Calculate subject-level rhythm metrics from longitudinal
# metabolic time-series data.
# ============================================================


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

  # --------------------------------------------------------
  # 1. Validate inputs
  # --------------------------------------------------------

  if (!is.data.frame(data)) {

    stop(
      "data must be a data.frame.",
      call. = FALSE
    )
  }

  if (
    !is.character(variable) ||
    length(variable) != 1L ||
    is.na(variable) ||
    !nzchar(variable)
  ) {

    stop(
      "variable must be a single non-empty string.",
      call. = FALSE
    )
  }

  if (
    !is.character(subject_var) ||
    length(subject_var) != 1L ||
    is.na(subject_var) ||
    !nzchar(subject_var)
  ) {

    stop(
      "subject_var must be a single non-empty string.",
      call. = FALSE
    )
  }

  if (
    !is.character(cycle_var) ||
    length(cycle_var) != 1L ||
    is.na(cycle_var) ||
    !nzchar(cycle_var)
  ) {

    stop(
      "cycle_var must be a single non-empty string.",
      call. = FALSE
    )
  }

  if (
    !is.character(group_vars) ||
    anyNA(group_vars)
  ) {

    stop(
      "group_vars must be a character vector without missing values.",
      call. = FALSE
    )
  }

  if (
    !is.logical(prefer_qc) ||
    length(prefer_qc) != 1L ||
    is.na(prefer_qc)
  ) {

    stop(
      "prefer_qc must be TRUE or FALSE.",
      call. = FALSE
    )
  }


  # --------------------------------------------------------
  # 2. Resolve preferred analysis variable
  # --------------------------------------------------------

  variable <- resolve_qc_variable(
    data = data,
    variable = variable,
    prefer_qc = prefer_qc
  )


  # --------------------------------------------------------
  # 3. Validate required columns
  # --------------------------------------------------------

  required_columns <- unique(
    c(
      subject_var,
      variable,
      cycle_var,
      "DateTime"
    )
  )

  missing_required <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_required) > 0L) {

    stop(
      paste0(
        "Missing required columns: ",
        paste(
          missing_required,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  available_group_vars <- intersect(
    group_vars,
    names(data)
  )


  # --------------------------------------------------------
  # 4. Calculate subject-by-clock-hour profiles
  # --------------------------------------------------------

  profiles <-
    data |>
    dplyr::mutate(
      clock_hour =
        lubridate::hour(
          .data$DateTime
        )
    ) |>
    dplyr::group_by(
      .data[[subject_var]],
      .data$clock_hour
    ) |>
    dplyr::summarise(
      mean_value =
        mean(
          .data[[variable]],
          na.rm = TRUE
        ),
      .groups = "drop"
    )


  # --------------------------------------------------------
  # 5. Preserve subject-level metadata
  # --------------------------------------------------------

  metadata_columns <- unique(
    c(
      subject_var,
      available_group_vars
    )
  )

  metadata <-
    data |>
    dplyr::select(
      tidyselect::all_of(
        metadata_columns
      )
    ) |>
    dplyr::distinct()


  # --------------------------------------------------------
  # 6. Calculate subject-level rhythm metrics
  # --------------------------------------------------------

  metrics <-
    profiles |>
    dplyr::group_by(
      .data[[subject_var]]
    ) |>
    dplyr::summarise(
      Peak_Value =
        max(
          .data$mean_value,
          na.rm = TRUE
        ),

      Trough_Value =
        min(
          .data$mean_value,
          na.rm = TRUE
        ),

      Amplitude =
        .data$Peak_Value -
        .data$Trough_Value,

      Peak_Hour =
        .data$clock_hour[
          which.max(
            .data$mean_value
          )
        ],

      Trough_Hour =
        .data$clock_hour[
          which.min(
            .data$mean_value
          )
        ],

      Mean_Value =
        mean(
          .data$mean_value,
          na.rm = TRUE
        ),

      SD_Value =
        stats::sd(
          .data$mean_value,
          na.rm = TRUE
        ),

      CV =
        dplyr::if_else(
          is.finite(.data$Mean_Value) &
            .data$Mean_Value != 0,
          .data$SD_Value /
            .data$Mean_Value,
          NA_real_
        ),

      Rhythm_Strength =
        dplyr::if_else(
          is.finite(.data$Mean_Value) &
            .data$Mean_Value != 0,
          .data$Amplitude /
            .data$Mean_Value,
          NA_real_
        ),

      .groups = "drop"
    )


  # --------------------------------------------------------
  # 7. Calculate light-dark means
  # --------------------------------------------------------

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
        tidyselect::all_of(
          cycle_var
        ),
      values_from =
        tidyselect::all_of(
          "Mean_Value"
        )
    )


  # --------------------------------------------------------
  # 8. Standardize light-dark column names
  # --------------------------------------------------------

  names(light_dark) <- sub(
    "^Light$",
    "Light_Mean",
    names(light_dark)
  )

  names(light_dark) <- sub(
    "^Dark$",
    "Dark_Mean",
    names(light_dark)
  )


  # --------------------------------------------------------
  # 9. Join light-dark results
  # --------------------------------------------------------

  metrics <-
    dplyr::left_join(
      metrics,
      light_dark,
      by = subject_var
    )


  # --------------------------------------------------------
  # 10. Calculate dark-to-light ratio
  # --------------------------------------------------------

  if (
    all(
      c(
        "Dark_Mean",
        "Light_Mean"
      ) %in% names(metrics)
    )
  ) {

    metrics$Dark_Light_Ratio <-
      ifelse(
        is.finite(
          metrics$Light_Mean
        ) &
          metrics$Light_Mean != 0,
        metrics$Dark_Mean /
          metrics$Light_Mean,
        NA_real_
      )

  } else {

    metrics$Dark_Light_Ratio <-
      NA_real_
  }


  # --------------------------------------------------------
  # 11. Join subject metadata
  # --------------------------------------------------------

  metrics <-
    dplyr::left_join(
      metrics,
      metadata,
      by = subject_var
    )


  # --------------------------------------------------------
  # 12. Return subject-level metrics
  # --------------------------------------------------------

  metrics
}
