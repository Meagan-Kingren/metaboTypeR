library(metaboTypeR)

results <-

  readRDS(
    "../results/burn_results.rds"
  )

ggplot2::ggsave(

  "../figures/variance_partition.png",

  plot_variance_partition(
    results$variance_partition
  ),

  width = 8,

  height = 5,

  dpi = 600

)

ggplot2::ggsave(

  "../figures/treatment_attenuation.png",

  plot_treatment_attenuation(
    results$treatment_attenuation
  ),

  width = 8,

  height = 5,

  dpi = 600

)

ggplot2::ggsave(

  "../figures/effect_sizes.png",

  plot_effect_sizes(
    results$effect_sizes
  ),

  width = 8,

  height = 5,

  dpi = 600

)

export_report(

  results,

  "../reports/burn_report.html"

)
