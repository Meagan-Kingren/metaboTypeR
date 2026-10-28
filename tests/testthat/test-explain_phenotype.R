test_that(
  "explain_phenotype returns correct object class",
  {

    pheno <- explain_phenotype(

      data = test_results$data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC",
        "PedMeters_QC"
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

    pheno <- explain_phenotype(

      data = test_results$data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC",
        "PedMeters_QC"
      )

    )

    expect_true(
      "variance_partition" %in%
        names(pheno)
    )

    expect_true(
      "effect_sizes" %in%
        names(pheno)
    )

    expect_true(
      "interpretation" %in%
        names(pheno)
    )

    expect_true(
      "model_table" %in%
        names(pheno)
    )

  }

)

test_that(
  "variance partition sums to approximately 100 percent",
  {

    pheno <- explain_phenotype(

      data = test_results$data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC",
        "PedMeters_QC"
      )

    )

    expect_equal(

      round(

        sum(
          pheno$
            variance_partition$
            partition_table$
            Percent
        )

      ),

      100

    )

  }

)

test_that(
  "variance partition contains explanatory variables",
  {

    pheno <- explain_phenotype(

      data = test_results$data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC",
        "PedMeters_QC"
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

    expect_true(
      "Food_QC" %in% vars
    )

    expect_true(
      "BodyMass_QC" %in% vars
    )

    expect_true(
      "PedMeters_QC" %in% vars
    )

  }

)

test_that(
  "interpretation is generated",
  {

    pheno <- explain_phenotype(

      data = test_results$data,

      outcome = "kcal_hr_M",

      adjustment_covariates = c(
        "sex",
        "exp.day"
      ),

      explanatory_covariates = c(
        "housing_temp",
        "Food_QC",
        "BodyMass_QC",
        "PedMeters_QC"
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
