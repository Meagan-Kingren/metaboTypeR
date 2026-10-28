data(
  "sham_example",
  package = "metaboTypeR"
)

# ------------------------------------------
# Treatment explanation object
# ------------------------------------------

test_results <-

  explain_outcome(

    data = sham_example,

    outcome = "kcal_hr_M",

    treatment = "housing_temp",

    baseline = c(
      "sex",
      "housing_temp",
      "exp.day"
    ),

    candidate_covariates = c(
      "BodyMass_Mnz_QC",
      "PedMeters_QC",
      "FoodInA_QC"
    )

  )

# ------------------------------------------
# Full model for variance partition tests
# ------------------------------------------

test_mod <-

  test_results$models$full
