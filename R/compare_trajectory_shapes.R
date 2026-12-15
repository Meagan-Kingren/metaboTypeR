#' Compare Trajectory Shapes
#'
#' Compare circadian trajectory shapes between groups.
#'
#' @param data Input dataset.
#' @param variable Variable to evaluate.
#' @param group_var Grouping variable.
#' @param prefer_qc Use QC variables when available.
#'
#' @return List containing pairwise comparisons and profiles.
#'
#' @export

compare_trajectory_shapes <- function(

  data,

  variable,

  group_var = "group",

  prefer_qc = TRUE

) {

  variable <-

    resolve_qc_variable(

      data,

      variable,

      prefer_qc

    )

  profile_data <-

    data |>

    dplyr::mutate(

      circadian_hour =
        exp.hour %% 24

    ) |>

    dplyr::group_by(

      .data[[group_var]],

      circadian_hour

    ) |>

    dplyr::summarise(

      mean =

        mean(

          .data[[variable]],

          na.rm = TRUE

        ),

      .groups = "drop"

    )

  groups <-

    unique(
      profile_data[[group_var]]
    )

  comparisons <-

    list()

  pair_index <- 1

  for(i in 1:(length(groups)-1)) {

    for(j in (i+1):length(groups)) {

      g1 <- groups[i]

      g2 <- groups[j]

      d1 <-

        profile_data |>

        dplyr::filter(

          .data[[group_var]] == g1

        )

      d2 <-

        profile_data |>

        dplyr::filter(

          .data[[group_var]] == g2

        )

      merged <-

        dplyr::inner_join(

          d1,

          d2,

          by = "circadian_hour",

          suffix = c(
            "_g1",
            "_g2"
          )

        )

      correlation <-

        if(

          nrow(merged) > 1

        ) {

          suppressWarnings(

            cor(

              merged$mean_g1,

              merged$mean_g2,

              use = "complete.obs"

            )

          )

        } else {

          NA_real_

        }

      peak_hour_g1 <-

        merged$circadian_hour[
          which.max(
            merged$mean_g1
          )
        ]

      peak_hour_g2 <-

        merged$circadian_hour[
          which.max(
            merged$mean_g2
          )
        ]

      trough_hour_g1 <-

        merged$circadian_hour[
          which.min(
            merged$mean_g1
          )
        ]

      trough_hour_g2 <-

        merged$circadian_hour[
          which.min(
            merged$mean_g2
          )
        ]

      amplitude_g1 <-

        max(merged$mean_g1) -
        min(merged$mean_g1)

      amplitude_g2 <-

        max(merged$mean_g2) -
        min(merged$mean_g2)

      comparisons[[pair_index]] <-

        dplyr::tibble(

          Group_1 = g1,

          Group_2 = g2,

          Correlation = correlation,

          Phase_Shift =
            peak_hour_g2 -
            peak_hour_g1,

          Amplitude_Difference =
            amplitude_g2 -
            amplitude_g1,

          Peak_Difference =
            max(merged$mean_g2) -
            max(merged$mean_g1),

          Trough_Difference =
            min(merged$mean_g2) -
            min(merged$mean_g1)

        )

      pair_index <- pair_index + 1

    }

  }

  comparison_table <-

    dplyr::bind_rows(
      comparisons
    )

  interpretation_table <-

    interpret_trajectory_shapes(
      comparison_table
    )

  list(

    profile_data =
      profile_data,

    comparison_table =
      comparison_table,

    interpretation_table =
      interpretation_table

  )

}
