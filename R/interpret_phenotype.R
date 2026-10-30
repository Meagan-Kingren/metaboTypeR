#' Interpret Phenotype Attribution
#'
#' Generate human-readable interpretations
#' of phenotype attribution analyses.
#'
#' @param phenotype A metabo_phenotype object.
#'
#' @return Character string containing an interpretation.
#'
#' @export

interpret_phenotype <- function(
    phenotype
) {

  vp <-

    phenotype$
    variance_partition$
    partition_table

  type <-

    phenotype$
    analysis_type

  stability <-

    phenotype$
    stability

  header <-

    switch(

      type,

      driver =
        "Driver Attribution Analysis. ",

      mechanism =
        "Mechanistic Attribution Analysis. ",

      general =
        "Phenotype Attribution Analysis. "

    )

  warning_text <- ""

  if(
    !is.null(stability)
  ) {

    if(
      stability$stability_level == "unstable"
    ) {

      warning_text <-

        paste0(

          "Attribution Stability Warning: ",
          "Variance attribution may be unstable due to ",
          "negative Shapley values, singular models, ",
          "or non-positive total attributed variance. "

        )

    }

    if(
      stability$stability_level == "caution"
    ) {

      warning_text <-

        paste0(

          "Attribution Stability Warning: ",
          "Minor instability indicators were detected. ",
          "Interpret attribution results with caution. "

        )

    }

  }

  if(
    nrow(vp) == 1
  ) {

    return(

      paste0(

        header,

        warning_text,

        vp$Variable[1],

        " explained 100% of the attributed variance because it was the only explanatory variable provided."

      )

    )

  }

  if(
    all(
      is.na(
        vp$Percent
      )
    )
  ) {

    return(

      paste0(

        header,

        warning_text,

        "Variance attribution percentages could not be calculated because total attributed variance was non-positive. Inspect raw Shapley values and diagnostics before drawing biological conclusions."

      )

    )

  }

  top_var <-

    vp$Variable[1]

  top_pct <-

    round(
      vp$Percent[1],
      1
    )

  second_var <-

    vp$Variable[2]

  second_pct <-

    round(
      vp$Percent[2],
      1
    )

  txt <- paste0(

    header,

    warning_text,

    top_var,

    " explained the largest proportion of phenotype variance (",

    top_pct,

    "%), followed by ",

    second_var,

    " (",

    second_pct,

    "%). "

  )

  if(
    nrow(vp) >= 3
  ) {

    txt <- paste0(

      txt,

      vp$Variable[3],

      " explained ",

      round(
        vp$Percent[3],
        1
      ),

      "% of phenotype variance. "

    )

  }

  txt <- paste0(

    txt,

    "Variance attribution was estimated using Shapley decomposition."

  )

  txt

}
