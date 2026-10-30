# ==================================================
# Stability Summary Table
# ==================================================

stability_summary <-

  data.frame(

    Dataset = c(
      "Thermoneutral",
      "Thermoneutral",
      "Burn",
      "Burn"
    ),

    Analysis = c(
      "Driver Attribution",
      "Mechanistic Attribution",
      "Driver Attribution",
      "Mechanistic Attribution"
    ),

    Stability = c(

      thermo_driver$
        stability$
        stability_level,

      thermo_mechanism$
        stability$
        stability_level,

      burn_driver$
        stability$
        stability_level,

      burn_mechanism$
        stability$
        stability_level

    )

  )

print(
  stability_summary
)

write.csv(

  stability_summary,

  "validation/attribution_stability/stability_summary.csv",

  row.names = FALSE

)
