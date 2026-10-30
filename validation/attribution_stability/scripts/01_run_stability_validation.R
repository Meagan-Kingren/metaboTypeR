# ==================================================
# Thermoneutral Validation
# ==================================================

thermo_driver <-

  explain_drivers(

    data = sham_example,

    outcome = "kcal_hr_M",

    adjustment_covariates = c(
      "sex",
      "exp.day"
    ),

    driver_variables = c(
      "housing_temp"
    )

  )

thermo_mechanism <-

  explain_mechanisms(

    data = sham_example,

    outcome = "kcal_hr_M",

    adjustment_covariates = c(
      "sex",
      "exp.day",
      "housing_temp"
    ),

    mechanism_variables = c(
      "FoodInA_QC",
      "BodyMass_Mnz_QC",
      "PedMeters_QC"
    )

  )

# ==================================================
# Burn Validation
# ==================================================

burn_driver <-

  explain_drivers(

    data = burn_qc,

    outcome = "kcal_hr_M",

    adjustment_covariates = c(
      "sex",
      "exp.day"
    ),

    driver_variables = c(
      "injury",
      "housing_temp"
    )

  )

burn_mechanism <-

  explain_mechanisms(

    data = burn_qc,

    outcome = "kcal_hr_M",

    adjustment_covariates = c(
      "sex",
      "exp.day",
      "injury",
      "housing_temp"
    ),

    mechanism_variables = c(
      "Food_QC",
      "BodyMass_QC",
      "PedMeters_QC"
    )

  )

# ==================================================
# Inspect Results
# ==================================================

thermo_driver

thermo_mechanism

burn_driver

burn_mechanism

thermo_driver$stability

thermo_mechanism$stability

burn_driver$stability

burn_mechanism$stability
