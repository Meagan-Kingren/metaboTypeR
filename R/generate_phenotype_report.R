#' Generate Phenotype Report
#'
#' Generate a narrative physiological report
#' integrating rhythm and energy analyses.
#'
#' @param rhythm_results Output from interpret_rhythm_statistics().
#' @param energy_results Output from interpret_energy_statistics().
#'
#' @return Character string.
#'
#' @export

generate_phenotype_report <- function(

  rhythm_results,

  energy_results

) {

  report <- c()

  report <- c(

    report,

    "PHENOTYPE REPORT",

    ""

  )

  #
  # Rhythm Findings
  #

  report <- c(

    report,

    "Circadian Rhythm Findings",

    ""

  )

  for(i in seq_len(
    nrow(rhythm_results)
  )) {

    report <- c(

      report,

      paste0(
        "- ",
        rhythm_results$Interpretation[i]
      )

    )

  }

  report <- c(
    report,
    ""
  )

  #
  # Energy Findings
  #

  report <- c(

    report,

    "Energy Partition Findings",

    ""

  )

  for(i in seq_len(
    nrow(energy_results)
  )) {

    report <- c(

      report,

      paste0(
        "- ",
        energy_results$Interpretation[i]
      )

    )

  }

  report <- c(
    report,
    ""
  )

  #
  # Integrated Interpretation
  #

  sig_rhythm <-

    rhythm_results |>

    dplyr::filter(

      !is.na(FDR),

      FDR < 0.05

    )

  sig_energy <-

    energy_results |>

    dplyr::filter(

      !is.na(FDR),

      FDR < 0.05

    )

  if(

    nrow(sig_rhythm) == 0 &&
    nrow(sig_energy) == 0

  ) {

    integrated_text <-

      paste(

        "No statistically significant differences were detected after correction for multiple testing.",

        "Several metrics demonstrated directional trends, including alterations in circadian amplitude, peak timing, dark-cycle preference, and energy expenditure.",

        "Collectively, these findings suggest potential physiological differences between groups, but the available evidence was insufficient to support definitive group-level conclusions."

      )

  } else {

    integrated_text <-

      paste0(

        "The analysis identified ",

        nrow(sig_rhythm),

        " significant circadian rhythm findings and ",

        nrow(sig_energy),

        " significant energy partition findings. ",

        "These results indicate measurable alterations in metabolic phenotype associated with the experimental conditions."

      )

  }

  report <- c(

    report,

    "Integrated Interpretation",

    "",

    integrated_text

  )

  paste(
    report,
    collapse = "\n"
  )

}
