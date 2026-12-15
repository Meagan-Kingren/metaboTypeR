#' Interpret Rhythm Comparisons
#'
#' Generate biological interpretations.
#'
#' @param comparison_table Output from compare_rhythm_metrics().
#'
#' @return Data frame.
#'
#' @export

interpret_rhythm_metrics <- function(
    comparison_table
) {

  comparison_table$Interpretation <-

    vapply(

      seq_len(
        nrow(comparison_table)
      ),

      function(i) {

        row <- comparison_table[i,]

        txt <- c()

        if(row$Amplitude_Difference > 0) {

          txt <-

            c(
              txt,
              paste(
                row$Group_2,
                "shows stronger circadian amplitude than",
                row$Group_1,
                "."
              )
            )

        } else {

          txt <-

            c(
              txt,
              paste(
                row$Group_2,
                "shows reduced circadian amplitude relative to",
                row$Group_1,
                "."
              )
            )

        }

        if(abs(row$Peak_Hour_Difference) > 1) {

          if(row$Peak_Hour_Difference > 0) {

            txt <-

              c(
                txt,
                paste0(
                  "Peak timing is delayed by approximately ",
                  round(row$Peak_Hour_Difference,1),
                  " hours."
                )
              )

          } else {

            txt <-

              c(
                txt,
                paste0(
                  "Peak timing occurs approximately ",
                  abs(round(row$Peak_Hour_Difference,1)),
                  " hours earlier."
                )
              )

          }

        }

        if(row$Ratio_Difference > 0) {

          txt <-

            c(
              txt,
              "Dark-cycle preference is increased."
            )

        } else {

          txt <-

            c(
              txt,
              "Dark-cycle preference is reduced."
            )

        }

        paste(
          txt,
          collapse = " "
        )

      },

      FUN.VALUE = character(1)

    )

  comparison_table

}
