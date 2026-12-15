#' Interpret Rhythm Statistics
#'
#' Generate biological interpretation of
#' compare_rhythm_metrics() results.
#'
#' @param comparison_table Output from compare_rhythm_metrics().
#'
#' @return Data frame.
#'
#' @export

interpret_rhythm_statistics <- function(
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

        if(metric == "Amplitude") {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " displayed greater circadian amplitude than ",
                g1
              ),

              paste0(
                g2,
                " displayed reduced circadian amplitude relative to ",
                g1
              )

            )

        } else if(metric == "Peak_Hour") {

          if(abs(diff) < 1) {

            effect <-

              "Peak timing was similar between groups"

          } else if(diff > 0) {

            effect <-

              paste0(
                g2,
                " reached peak activity approximately ",
                round(abs(diff), 1),
                " hours later than ",
                g1
              )

          } else {

            effect <-

              paste0(
                g2,
                " reached peak activity approximately ",
                round(abs(diff), 1),
                " hours earlier than ",
                g1
              )

          }

        } else if(metric == "Trough_Hour") {

          if(abs(diff) < 1) {

            effect <-

              "Trough timing was similar between groups"

          } else if(diff > 0) {

            effect <-

              paste0(
                g2,
                " reached minimum values later than ",
                g1
              )

          } else {

            effect <-

              paste0(
                g2,
                " reached minimum values earlier than ",
                g1
              )

          }

        } else if(metric == "Dark_Light_Ratio") {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " exhibited stronger dark-cycle preference than ",
                g1
              ),

              paste0(
                g2,
                " exhibited weaker dark-cycle preference than ",
                g1
              )

            )

        } else {

          effect <-

            ifelse(

              diff > 0,

              paste0(
                g2,
                " showed greater rhythm strength than ",
                g1
              ),

              paste0(
                g2,
                " showed reduced rhythm strength relative to ",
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
