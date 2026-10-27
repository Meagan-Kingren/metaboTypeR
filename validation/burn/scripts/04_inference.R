library(metaboTypeR)

dat <-

  readRDS(
    "../processed_data/burn_analysis_dataset.rds"
  )

results <-

  explain_outcome(

    data = dat,

    outcome = "kcal_hr_M",

    treatment = "injury",

    baseline = c(

      "sex",

      "injury",

      "exp.day"

    ),

    candidate_covariates = c(

      "BodyMass_Mnz_QC",

      "FoodInA_QC",

      "PedMeters_QC"

    )

  )

saveRDS(

  results,

  "../results/burn_results.rds"

)
