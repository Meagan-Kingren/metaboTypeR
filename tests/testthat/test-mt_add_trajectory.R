# Tests for mt_add_trajectory()

make_trajectory_test_data <- function() {

  subjects <- rep(
    c("M1", "M2", "M3", "M4"),
    each = 48
  )

  hours <- rep(
    0:47,
    times = 4
  )

  groups <- rep(
    c("Sham", "Sham", "LB", "LB"),
    each = 48
  )

  data.frame(

    subject.id = subjects,

    group = groups,

    injury = groups,

    housing_temp = rep("TN", 192),

    sex = rep(
      c("Female", "Male", "Female", "Male"),
      each = 48
    ),

    exp.hour = hours,

    exp.day = floor(hours / 24) + 1,

    DateTime = as.POSIXct(
      "2023-01-01 00:00:00",
      tz = "UTC"
    ) + hours * 3600,

    LightDark = ifelse(
      hours %% 24 >= 7 &
        hours %% 24 < 19,
      "Light",
      "Dark"
    ),

    FoodInA_M = 10 + sin(
      2 * pi * hours / 24
    ),

    Food_QC = 8 + sin(
      2 * pi * hours / 24
    )

  )
}

test_that(
  "mt_add_trajectory stores time-series summaries",
  {

    dat <- make_trajectory_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_trajectory(
      analysis,
      variable = "FoodInA_M",
      group_var = "injury"
    )

    expect_true(
      "FoodInA_M__injury" %in%
        names(analysis$timeseries)
    )

    expect_s3_class(
      analysis$timeseries$FoodInA_M__injury$summary,
      "data.frame"
    )

  }
)

test_that(
  "mt_add_trajectory prefers QC channels",
  {

    dat <- make_trajectory_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_trajectory(
      analysis,
      variable = "FoodInA_M",
      group_var = "injury"
    )

    result <- analysis$timeseries$FoodInA_M__injury

    expect_equal(
      result$variable_used,
      "Food_QC"
    )

  }
)

test_that(
  "mt_add_trajectory supports different grouping variables",
  {

    dat <- make_trajectory_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_trajectory(
      analysis,
      variable = "FoodInA_M",
      group_var = "sex"
    )

    expect_true(
      "FoodInA_M__sex" %in%
        names(analysis$timeseries)
    )

  }
)

test_that(
  "mt_add_trajectory prevents accidental overwriting",
  {

    dat <- make_trajectory_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_trajectory(
      analysis,
      variable = "FoodInA_M",
      group_var = "injury"
    )

    expect_error(
      mt_add_trajectory(
        analysis,
        variable = "FoodInA_M",
        group_var = "injury"
      ),
      "already exists"
    )

    expect_no_error(
      mt_add_trajectory(
        analysis,
        variable = "FoodInA_M",
        group_var = "injury",
        overwrite = TRUE
      )
    )

  }
)

test_that(
  "mt_add_trajectory rejects missing channels",
  {

    dat <- make_trajectory_test_data()

    analysis <- mt_analysis(dat)

    expect_error(
      mt_add_trajectory(
        analysis,
        variable = "Missing_Channel"
      ),
      "Variable not found"
    )

  }
)

test_that(
  "mt_add_trajectory preserves original data",
  {

    dat <- make_trajectory_test_data()

    analysis <- mt_analysis(dat)

    original_data <- analysis$data

    analysis <- mt_add_trajectory(
      analysis,
      variable = "FoodInA_M",
      group_var = "injury"
    )

    expect_identical(
      analysis$data,
      original_data
    )

  }
)
