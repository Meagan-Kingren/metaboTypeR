# Tests for mt_add_model()

make_model_test_data <- function() {

  subjects <- rep(
    paste0("M", 1:12),
    each = 6
  )

  data.frame(

    subject.id = subjects,

    group = rep(
      c("Sham", "LB"),
      each = 36
    ),

    sex = rep(
      c("Female", "Male"),
      each = 18,
      times = 2
    ),

    injury = rep(
      c("Sham", "LB"),
      each = 36
    ),

    housing_temp = rep(
      c("RT", "TN"),
      each = 18,
      times = 2
    ),

    exp.hour = rep(
      seq(0, 120, by = 24),
      times = 12
    ),

    exp.day = rep(
      1:6,
      times = 12
    ),

    phase = factor(
      rep(
        c(
          "Acute",
          "Recovery",
          "Adapted"
        ),
        each = 2,
        times = 12
      ),
      levels = c(
        "Acute",
        "Recovery",
        "Adapted"
      )
    ),

    kcal_hr_M = rep(
      seq(0.25, 0.40, length.out = 6),
      times = 12
    ) + stats::rnorm(72, sd = 0.02)

  )
}

test_that(
  "mt_add_model stores longitudinal model",
  {

    dat <- make_model_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_model(
      analysis,
      outcome = "kcal_hr_M",
      model_type = "longitudinal"
    )

    expect_true(
      "kcal_hr_M__longitudinal" %in%
        names(analysis$models)
    )

    expect_s4_class(
      analysis$models$kcal_hr_M__longitudinal$model,
      "lmerMod"
    )

    expect_true(
      is.list(
        analysis$models$kcal_hr_M__longitudinal$diagnostics
      )
    )

  }
)

test_that(
  "mt_add_model stores phase model",
  {

    dat <- make_model_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_model(
      analysis,
      outcome = "kcal_hr_M",
      model_type = "phase"
    )

    expect_true(
      "kcal_hr_M__phase" %in%
        names(analysis$models)
    )

    expect_s3_class(
      analysis$models$kcal_hr_M__phase$emmeans,
      "data.frame"
    )

  }
)

test_that(
  "mt_add_model rejects missing outcomes",
  {

    dat <- make_model_test_data()

    analysis <- mt_analysis(dat)

    expect_error(
      mt_add_model(
        analysis,
        outcome = "Missing_Outcome"
      ),
      "Outcome not found"
    )

  }
)

test_that(
  "mt_add_model prevents accidental overwriting",
  {

    dat <- make_model_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_model(
      analysis,
      outcome = "kcal_hr_M",
      model_type = "longitudinal"
    )

    expect_error(
      mt_add_model(
        analysis,
        outcome = "kcal_hr_M",
        model_type = "longitudinal"
      ),
      "already exists"
    )

  }
)
