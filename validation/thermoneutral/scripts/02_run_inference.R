library(metaboTypeR)

results <-

  explain_outcome(

    data = dat,

    outcome = "kcal_hr_M",

    treatment = "treatment",

    baseline = c(
      "sex",
      "treatment",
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
  "../results/results.rds"
)
