lines <- c(

  "# Attribution Stability Summary",

  "",

  "| Dataset | Analysis | Stability |",

  "|----------|----------|----------|"

)

for(i in seq_len(nrow(stability_summary))) {

  lines <- c(

    lines,

    paste0(

      "| ",
      stability_summary$Dataset[i],
      " | ",
      stability_summary$Analysis[i],
      " | ",
      stability_summary$Stability[i],
      " |"

    )

  )

}

writeLines(

  lines,

  "validation/attribution_stability/stability_summary.md"

)
