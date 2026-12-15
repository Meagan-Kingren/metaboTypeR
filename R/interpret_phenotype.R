# ============================================================
# interpret_phenotype.R
# metaboTypeR
#
# Interpret conditional Shapley attribution.
# ============================================================

interpret_phenotype <- function(
    phenotype
) {

  partition <- phenotype$variance_partition

  tab <- partition$partition_table

  type <- phenotype$analysis_type

  stability <- phenotype$stability

  header <- switch(
    type,

    driver =
      "Driver Attribution Analysis. ",

    mechanism =
      "Mechanistic Attribution Analysis. ",

    general =
      "Phenotype Attribution Analysis. ",

    "Attribution Analysis. "
  )

  # --------------------------------------------------------
  # 1. Stability warning
  # --------------------------------------------------------

  warning_text <- ""

  if (!is.null(stability)) {

    if (stability$stability_level == "unstable") {

      warning_text <- paste(
        "WARNING: Attribution diagnostics indicate",
        "numerical instability."
      )

    } else if (
      stability$stability_level == "caution"
    ) {

      warning_text <- paste(
        "CAUTION: Some attribution diagnostics",
        "require further evaluation."
      )
    }
  }

  # --------------------------------------------------------
  # 2. Check percentage availability
  # --------------------------------------------------------

  if (
    nrow(tab) == 0L ||
    !("Percent" %in% names(tab)) ||
    all(is.na(tab$Percent))
  ) {

    return(
      paste(
        header,
        warning_text,
        "Attribution percentages are unavailable.",
        "Inspect the variance partition and",
        "numerical diagnostics."
      )
    )
  }

  # --------------------------------------------------------
  # 3. Order contributions
  # --------------------------------------------------------

  tab <- tab[
    order(
      tab$Percent,
      decreasing = TRUE,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]

  # --------------------------------------------------------
  # 4. Describe contributions
  # --------------------------------------------------------

  descriptions <- vapply(
    seq_len(nrow(tab)),
    function(i) {

      paste0(
        tab$Variable[i],
        ": ",
        round(tab$Percent[i], 1),
        "%"
      )
    },
    character(1)
  )

  contribution_text <- paste(
    descriptions,
    collapse = "; "
  )

  # --------------------------------------------------------
  # 5. Describe R2 decomposition
  # --------------------------------------------------------

  incremental_r2 <- partition$incremental_r2

  r2_text <- if (
    is.numeric(incremental_r2) &&
    length(incremental_r2) == 1L &&
    is.finite(incremental_r2)
  ) {

    paste0(
      "The explanatory variables collectively ",
      "contributed an incremental marginal R2 of ",
      round(incremental_r2, 4),
      " relative to the adjustment-only model. "
    )

  } else {

    ""
  }

  # --------------------------------------------------------
  # 6. Construct interpretation
  # --------------------------------------------------------

  paste0(
    header,
    if (nzchar(warning_text)) {
      paste0(warning_text, " ")
    } else {
      ""
    },
    r2_text,
    "Shares of incremental marginal R2: ",
    contribution_text,
    ". These are model-based statistical ",
    "attributions, not causal effects."
  )
}
