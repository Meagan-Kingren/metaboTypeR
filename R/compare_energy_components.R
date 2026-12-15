#' Compare Energy Components
#'
#' Statistical comparisons of energy partition metrics.
#'
#' @param metrics Output from calculate_energy_components().
#' @param group_var Comparison grouping variable.
#' @param test Statistical test.
#'
#' @return Data frame.
#'
#' @export

compare_energy_components <- function(

  metrics,

  group_var = "group",

  test = c(
    "wilcox",
    "ttest"
  )

) {

  test <- match.arg(test)

  metric_columns <- c(

    "TEE",

    "REE",

    "AEE",

    "Rest_RER",

    "Active_RER",

    "Rest_Duration",

    "Active_Duration"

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

        if(
          length(d1) < 2 ||
          length(d2) < 2
        ) {

          p <- NA

        } else {

          if(test == "wilcox") {

            p <-

              stats::wilcox.test(

                d1,

                d2,

                exact = FALSE

              )$p.value

          } else {

            p <-

              stats::t.test(

                d1,

                d2

              )$p.value

          }

        }

        pooled_sd <-

          sqrt(

            (

              stats::var(d1) +

                stats::var(d2)

            ) / 2

          )

        effect_size <-

          (

            mean(d2) -

              mean(d1)

          ) / pooled_sd

        results[[k]] <-

          dplyr::tibble(

            Metric = metric,

            Group_1 = g1,

            Group_2 = g2,

            Mean_Group_1 = mean(d1),

            Mean_Group_2 = mean(d2),

            Difference =

              mean(d2) -

              mean(d1),

            Effect_Size =

              effect_size,

            P_Value = p

          )

        k <- k + 1

      }

    }

  }

  results <-

    dplyr::bind_rows(results)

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
