#' Compare Rhythm Metrics
#'
#' Statistical comparisons of rhythm metrics between groups.
#'
#' @param metrics Output from calculate_rhythm_metrics().
#' @param group_var Grouping variable.
#' @param test Statistical test.
#'
#' @return Data frame.
#'
#' @export

compare_rhythm_metrics <- function(

  metrics,

  group_var = "group",

  test = c(
    "wilcox",
    "ttest"
  )

) {

  test <- match.arg(test)

  metric_columns <- c(

    "Amplitude",

    "Peak_Hour",

    "Trough_Hour",

    "Dark_Light_Ratio",

    "Rhythm_Strength"

  )

  groups <-

    unique(
      metrics[[group_var]]
    )

  results <- list()

  k <- 1

  for(metric in metric_columns) {

    for(i in 1:(length(groups)-1)) {

      for(j in (i+1):length(groups)) {

        g1 <- groups[i]
        g2 <- groups[j]

        d1 <-

          metrics |>

          dplyr::filter(

            .data[[group_var]] == g1

          ) |>

          dplyr::pull(

            .data[[metric]]

          )

        d2 <-

          metrics |>

          dplyr::filter(

            .data[[group_var]] == g2

          ) |>

          dplyr::pull(

            .data[[metric]]

          )

        d1 <- d1[!is.na(d1)]
        d2 <- d2[!is.na(d2)]

        if(length(d1) < 2 |
           length(d2) < 2) {

          p <- NA

        } else {

          if(test == "wilcox") {

            p <-

              tryCatch(

                stats::wilcox.test(
                  d1,
                  d2
                )$p.value,

                error = function(e)
                  NA

              )

          } else {

            p <-

              tryCatch(

                stats::t.test(
                  d1,
                  d2
                )$p.value,

                error = function(e)
                  NA

              )

          }

        }

        mean1 <-

          mean(
            d1,
            na.rm = TRUE
          )

        mean2 <-

          mean(
            d2,
            na.rm = TRUE
          )

        pooled_sd <-

          sqrt(

            (
              stats::var(d1, na.rm = TRUE) +
                stats::var(d2, na.rm = TRUE)

            ) / 2

          )

        effect_size <-

          (mean2 - mean1) /
          pooled_sd

        results[[k]] <-

          dplyr::tibble(

            Metric = metric,

            Group_1 = g1,

            Group_2 = g2,

            Mean_Group_1 = mean1,

            Mean_Group_2 = mean2,

            Difference =

              mean2 - mean1,

            Effect_Size =

              effect_size,

            P_Value =

              p

          )

        k <- k + 1

      }

    }

  }

  results <-

    dplyr::bind_rows(
      results
    )

  results$FDR <-

    stats::p.adjust(

      results$P_Value,

      method = "fdr"

    )

  results$Significant <-

    ifelse(

      results$FDR < 0.05,

      "Yes",

      "No"

    )

  results

}
