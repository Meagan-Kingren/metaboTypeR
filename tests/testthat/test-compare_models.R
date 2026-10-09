test_that("compare_models builds model set", {

  set.seed(123)

  dat <- data.frame(

    subject.id =
      rep(1:20, each = 5),

    exp.day =
      rep(1:5, 20),

    sex =
      sample(
        c("M", "F"),
        100,
        replace = TRUE
      ),

    housing_temp =
      sample(
        c("RT", "TN"),
        100,
        replace = TRUE
      ),

    BodyMass_QC =
      rnorm(
        100,
        mean = 25,
        sd = 2
      ),

    PedMeters_QC =
      rnorm(
        100,
        mean = 1000,
        sd = 200
      ),

    Food_QC =
      rnorm(
        100,
        mean = 5,
        sd = 1
      ),

    kcal_hr_M =
      rnorm(
        100,
        mean = 0.5,
        sd = 0.05
      )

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
        "BodyMass_QC",
        "PedMeters_QC",
        "Food_QC"
      )

    )

  expect_true(
    "baseline" %in%
      names(mods)
  )

  expect_true(
    "full" %in%
      names(mods)
  )

})
