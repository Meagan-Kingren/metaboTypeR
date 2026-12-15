#' Interpret Energy Statistics
#'
#' Generate biological interpretations of
#' energy partition analyses.
#'
#' @param comparison_table Output from compare_energy_components().
#'
#' @return Data frame.
#'
#' @export

interpret_energy_statistics <- function(
    comparison_table
) {

  comparison_table$Interpretation <-

    vapply(

      seq_len(
        nrow(comparison_table)
      ),

      function(i) {

        row <- comparison_table[i, ]

        metric <- row$Metric

        g1 <- row$Group_1
        g2 <- row$Group_2

        diff <- row$Difference
        fdr <- row$FDR

        if(metric == "TEE") {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " exhibited greater total energy expenditure than ",
                g1
              ),

              paste0(
                g2,
                " exhibited lower total energy expenditure than ",
                g1
              )

            )

        } else if(metric == "REE") {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " displayed elevated resting energy expenditure relative to ",
                g1
              ),

              paste0(
                g2,
                " displayed reduced resting energy expenditure relative to ",
                g1
              )

            )

        } else if(metric == "AEE") {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " displayed elevated activity energy expenditure relative to ",
                g1
              ),

              paste0(
                g2,
                " displayed reduced activity energy expenditure relative to ",
                g1
              )

            )

        } else {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " had higher ",
                metric,
                " than ",
                g1
              ),

              paste0(
                g2,
                " had lower ",
                metric,
                " than ",
                g1
              )

            )

        }

        significance <-

          if(is.na(fdr)) {

            " Statistical significance could not be evaluated because of insufficient variability or missing data."

          } else if(fdr < 0.05) {

            paste0(
              " This difference was statistically significant (FDR = ",
              signif(fdr, 3),
              ")."
            )

          } else {

            paste0(
              " This difference was not statistically significant (FDR = ",
              signif(fdr, 3),
              ")."
            )

          }

        paste0(
          effect,
          significance
        )

      },

      FUN.VALUE = character(1)

    )

  comparison_table

}
