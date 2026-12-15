# Tests for the unified metabo_analysis object

test_that(
  "mt_analysis creates the correct class",
  {

    dat <- data.frame(
      subject.id = rep(
        c("M1", "M2"),
        each = 4
      ),
      group = rep(
        c("Control", "Treatment"),
        each = 4
      ),
      exp.hour = rep(
        c(0, 24, 48, 72),
        2
      ),
      exp.day = rep(
        1:4,
        2
      )
    )

    analysis <- mt_analysis(
      data = dat,
      study_name = "Test Study"
    )

    expect_s3_class(
      analysis,
      "metabo_analysis"
    )

    expect_equal(
      analysis$metadata$n_subjects,
      2
    )

    expect_equal(
      analysis$metadata$n_observations,
      8
    )

  }
)

test_that(
  "mt_analysis filters experimental days",
  {

    dat <- data.frame(
      subject.id = rep(
        c("M1", "M2"),
        each = 5
      ),
      group = rep(
        c("Control", "Treatment"),
        each = 5
      ),
      exp.hour = rep(
        seq(0, 96, by = 24),
        2
      ),
      exp.day = rep(
        1:5,
        2
      )
    )

    analysis <- mt_analysis(
      data = dat,
      day_range = c(2, 4)
    )

    expect_equal(
      sort(unique(analysis$data$exp.day)),
      2:4
    )

    expect_equal(
      nrow(analysis$data),
      6
    )

  }
)

test_that(
  "mt_analysis excludes selected subjects",
  {

    dat <- data.frame(
      subject.id = rep(
        c("M1", "M2", "M3"),
        each = 3
      ),
      group = rep(
        c("A", "B", "C"),
        each = 3
      ),
      exp.hour = rep(
        0:2,
        3
      ),
      exp.day = rep(
        1:3,
        3
      )
    )

    analysis <- mt_analysis(
      data = dat,
      excluded_subjects = "M2"
    )

    expect_false(
      "M2" %in% analysis$data$subject.id
    )

    expect_equal(
      analysis$metadata$n_subjects,
      2
    )

  }
)

test_that(
  "mt_analysis rejects missing required columns",
  {

    dat <- data.frame(
      subject.id = c("M1", "M2"),
      group = c("A", "B")
    )

    expect_error(
      mt_analysis(dat),
      "Missing required columns"
    )

  }
)

test_that(
  "validate_metabo_analysis detects invalid objects",
  {

    expect_error(
      validate_metabo_analysis(
        list()
      ),
      "metabo_analysis"
    )

  }
)

test_that(
  "print method returns analysis invisibly",
  {

    dat <- data.frame(
      subject.id = c("M1", "M2"),
      group = c("A", "B"),
      exp.hour = c(0, 0),
      exp.day = c(1, 1)
    )

    analysis <- mt_analysis(dat)

    expect_output(
      print(analysis),
      "metaboTypeR Unified Analysis"
    )

  }
)
