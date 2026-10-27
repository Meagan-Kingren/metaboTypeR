library(metaboTypeR)

burn_TS <-

  readRDS(
    "../processed_data/burn_TS_combined.rds"
  )

burn_circadian <-

  read.csv(
    "../raw_data/burn_circadian.csv"
  )

burn_master <-

  merge_circadian(

    burn_TS,

    burn_circadian

  )

saveRDS(

  burn_master,

  "../processed_data/burn_master_dataset.rds"

)
