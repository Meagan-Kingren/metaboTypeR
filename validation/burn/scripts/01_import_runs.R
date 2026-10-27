library(metaboTypeR)

# Placeholders for raw imports

run1 <- read.csv(
  "../raw_data/run1_TS.csv"
)

run2 <- read.csv(
  "../raw_data/run2_TS.csv"
)

run3 <- read.csv(
  "../raw_data/run3_TS.csv"
)

run4 <- read.csv(
  "../raw_data/run4_TS.csv"
)

run5 <- read.csv(
  "../raw_data/run5_TS.csv"
)

run6 <- read.csv(
  "../raw_data/run6_TS.csv"
)

burn_TS <- dplyr::bind_rows(

  run1,
  run2,
  run3,
  run4,
  run5,
  run6

)

saveRDS(

  burn_TS,

  "../processed_data/burn_TS_combined.rds"

)
