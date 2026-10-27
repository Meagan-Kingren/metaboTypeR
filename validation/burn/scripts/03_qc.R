library(metaboTypeR)

cfg <- metabo_config(

  lights_on = 7,

  lights_off = 19

)

burn_master <-

  readRDS(
    "../processed_data/burn_master_dataset.rds"
  )

burn_qc <-

  run_qc(
    burn_master,
    cfg
  )

saveRDS(

  burn_qc,

  "../processed_data/burn_analysis_dataset.rds"

)
