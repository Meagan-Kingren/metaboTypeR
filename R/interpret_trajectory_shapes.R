#' Interpret Trajectory Shape Comparisons
#'
#' Generate biologically meaningful interpretations
#' from trajectory comparisons.
#'
#' @param comparison_table Output from compare_trajectory_shapes().
#'
#' @return Data frame containing interpretations.
#'
#' @export

interpret_trajectory_shapes <- function(
    comparison_table
) {

  comparison_table$Interpretation <-

    vapply(

      seq_len(nrow(comparison_table)),

      function(i) {

        row <- comparison_table[i, ]

        g1 <- row$Group_1
        g2 <- row$Group_2

        corr <- row$Correlation

        phase <- row$Phase_Shift

        amp <- row$Amplitude_Difference

        peak <- row$Peak_Difference

        trough <- row$Trough_Difference

        interpretation <- c()

        #
        # Overall Shape Similarity
        #

        if(is.na(corr)) {

          interpretation <-

            c(
              interpretation,
              "Trajectory similarity could not be determined."
            )

        } else if(corr >= 0.90) {

          interpretation <-

            c(
              interpretation,
              paste0(
                "The trajectories of ",
                g1,
                " and ",
                g2,
                " are nearly identical, indicating very similar temporal patterning."
              )
            )

        } else if(corr >= 0.75) {

          interpretation <-

            c(
              interpretation,
              paste0(
                "The trajectories of ",
                g1,
                " and ",
                g2,
                " are highly similar, with only modest differences in temporal organization."
              )
            )

        } else if(corr >= 0.50) {

          interpretation <-

            c(
              interpretation,
              paste0(
                "Moderate differences in trajectory shape are present between ",
                g1,
                " and ",
                g2,
                "."
              )
            )

        } else {

          interpretation <-

            c(
              interpretation,
              paste0(
                "Substantial disruption of trajectory shape is present between ",
                g1,
                " and ",
                g2,
                ", suggesting markedly different biological behavior over time."
              )
            )

        }

        #
        # Amplitude
        #

        if(!is.na(amp)) {

          if(abs(amp) < 0.1) {

            interpretation <-

              c(
                interpretation,
                "Rhythm amplitude is largely unchanged between groups."
              )

          } else if(amp > 0) {

            interpretation <-

              c(
                interpretation,
                paste0(
                  g2,
                  " exhibits a stronger oscillatory pattern than ",
                  g1,
                  ", with an amplitude increase of ",
                  round(amp, 2),
                  " units."
                )
              )

          } else {

            interpretation <-

              c(
                interpretation,
                paste0(
                  g2,
                  " exhibits a weaker oscillatory pattern than ",
                  g1,
                  ", with an amplitude reduction of ",
                  abs(round(amp, 2)),
                  " units."
                )
              )

          }

        }

        #
        # Phase Shift
        #

        if(!is.na(phase)) {

          if(abs(phase) <= 1) {

            interpretation <-

              c(
                interpretation,
                "There is little evidence of a meaningful shift in peak timing."
              )

          } else if(phase > 1) {

            interpretation <-

              c(
                interpretation,
                paste0(
                  "Peak activity is delayed by approximately ",
                  round(phase, 1),
                  " hours in ",
                  g2,
                  " relative to ",
                  g1,
                  "."
                )
              )

          } else {

            interpretation <-

              c(
                interpretation,
                paste0(
                  "Peak activity occurs approximately ",
                  abs(round(phase, 1)),
                  " hours earlier in ",
                  g2,
                  " relative to ",
                  g1,
                  "."
                )
              )

          }

        }

        #
        # Peak Magnitude
        #

        if(!is.na(peak)) {

          if(abs(peak) < 0.1) {

            interpretation <-

              c(
                interpretation,
                "Peak values are similar between groups."
              )

          } else if(peak > 0) {

            interpretation <-

              c(
                interpretation,
                paste0(
                  g2,
                  " achieves higher maximal values than ",
                  g1,
                  " by approximately ",
                  round(peak, 2),
                  " units."
                )
              )

          } else {

            interpretation <-

              c(
                interpretation,
                paste0(
                  g2,
                  " achieves lower maximal values than ",
                  g1,
                  " by approximately ",
                  abs(round(peak, 2)),
                  " units."
                )
              )

          }

        }

        #
        # Trough Magnitude
        #

        if(!is.na(trough)) {

          if(abs(trough) < 0.1) {

            interpretation <-

              c(
                interpretation,
                "Minimum values are similar between groups."
              )

          } else if(trough > 0) {

            interpretation <-

              c(
                interpretation,
                paste0(
                  g2,
                  " maintains higher minimum values than ",
                  g1,
                  ", suggesting an elevated baseline level."
                )
              )

          } else {

            interpretation <-

              c(
                interpretation,
                paste0(
                  g2,
                  " reaches lower minimum values than ",
                  g1,
                  ", suggesting a reduced baseline level."
                )
              )

          }

        }

        paste(
          interpretation,
          collapse = " "
        )

      },

      FUN.VALUE = character(1)

    )

  comparison_table

}
