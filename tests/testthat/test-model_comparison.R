test_that(
  "model comparison framework runs",
  {

    set.seed(123)

    dat <- data.frame(

      subject.id =
        rep(
          1:20,
          each = 5
        ),

      exp.day =
        rep(
          1:5,
          20
        ),

      sex =
        sample(
          c(
            "M",
            "F"
          ),
          100,
          TRUE
        ),

      housing_temp =
        sample(
          c(
            "RT",
            "TN"
          ),
          100,
          TRUE
        ),

      BodyMass_QC =
        rnorm(
          100,
          25,
          2
        ),

      PedMeters_QC =
        rnorm(
          100,
          1000,
          200
        ),

      Food_QC =
        rnorm(
          100,
          5,
          1
        ),

      kcal_hr_M =
        rnorm(
          100,
          0.5,
          0.05
        )

    )

    mods <-

      compare_models(

        data = dat,

        outcome =
          "kcal_hr_M",

        baseline = c(

          "sex",

          "housing_temp",

          "exp.day"

        ),

        candidate_covariates = c(

          "BodyMass_QC",

          "PedMeters_QC",

          "Food_QC"

        )

      )

    expect_true(

      "baseline" %in%
        names(mods)

    )

    tbl <-

      summarize_models(
        mods
      )

    expect_true(

      nrow(tbl) > 0

    )

  }
)
