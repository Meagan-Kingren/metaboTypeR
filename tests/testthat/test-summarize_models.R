test_that(
  "summarize_models returns table",
  {

    set.seed(123)

    dat <- data.frame(

      subject.id =
        rep(1:20, each = 5),

      exp.day =
        rep(1:5, 20),

      sex =
        sample(
          c("M","F"),
          100,
          TRUE
        ),

      housing_temp =
        sample(
          c("RT","TN"),
          100,
          TRUE
        ),

      BodyMass_QC =
        rnorm(100),

      PedMeters_QC =
        rnorm(100),

      Food_QC =
        rnorm(100),

      kcal_hr_M =
        rnorm(100)

    )

    mods <-

      compare_models(

        data = dat,

        outcome = "kcal_hr_M",

        baseline = c(
          "sex",
          "housing_temp",
          "exp.day"
        ),

        candidate_covariates = c(
          "BodyMass_QC"
        )

      )

    tbl <-

      summarize_models(
        mods
      )

    expect_true(
      is.data.frame(tbl)
    )

    expect_true(
      "AIC" %in%
        names(tbl)
    )

  }

)
