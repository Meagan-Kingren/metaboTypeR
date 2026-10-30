# Tests for explain_phenotype()

data(sham_example)

test_data <- sham_example

test_that(
  "explain_phenotype returns correct object class",
  {

    pheno <- suppressWarnings(

      explain_phenotype(

      data = test_data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "FoodInA_QC",
        "BodyMass_Mnz_QC",
        "PedMeters_QC"
      )

    )
    )

    expect_s3_class(
      pheno,
      "metabo_phenotype"
    )

  }

)

test_that(
  "explain_phenotype contains expected elements",
  {

    pheno <- suppressWarnings(
      explain_phenotype(

      data = test_data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "FoodInA_QC",
        "BodyMass_Mnz_QC",
        "PedMeters_QC"
      )

    )
    )

    expect_true(
      "variance_partition" %in%
        names(pheno)
    )

    expect_true(
      "interpretation" %in%
        names(pheno)
    )

    expect_true(
      "stability" %in%
        names(pheno)
    )

  }

)


test_that(
  "variance partition contains explanatory variables",
  {

    pheno <- suppressWarnings(
      explain_phenotype(

      data = test_data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "FoodInA_QC",
        "BodyMass_Mnz_QC",
        "PedMeters_QC"
      )

    )
    )

    vars <-

      pheno$
      variance_partition$
      partition_table$
      Variable

    expect_true(
      "housing_temp" %in% vars
    )

  }

)

test_that(
  "stability object exists",
  {

    pheno <- suppressWarnings(
      explain_phenotype(

      data = test_data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "FoodInA_QC",
        "BodyMass_Mnz_QC",
        "PedMeters_QC"
      )

    )
    )

    expect_true(
      is.list(
        pheno$stability
      )
    )

    expect_true(
      "stability_level" %in%
        names(
          pheno$stability
        )
    )

  }

)

test_that(
  "interpretation is generated",
  {

    pheno <- suppressWarnings(
      explain_phenotype(

      data = test_data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "FoodInA_QC",
        "BodyMass_Mnz_QC",
        "PedMeters_QC"
      )

    )
    )

    expect_type(
      pheno$interpretation,
      "character"
    )

    expect_gt(
      nchar(
        pheno$interpretation
      ),
      0
    )

  }

)
