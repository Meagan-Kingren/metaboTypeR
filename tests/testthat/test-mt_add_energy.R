# Tests for mt_add_energy()

make_energy_test_data <- function() {

  data.frame(
    subject.id = rep(c("M1", "M2"), each = 4),
    group = rep(c("Control", "Treatment"), each = 4),
    injury = rep(c("Sham", "LB"), each = 4),
    housing_temp = rep("TN", 8),
    sex = rep(c("Female", "Male"), each = 4),

    exp.hour = rep(c(0, 12, 24, 36), 2),
    exp.day = rep(c(1, 1, 2, 2), 2),

    Tot_EE = rep(c(4.2, 4.4), each = 4),
    QR_EE_30 = rep(c(0.30, 0.32), each = 4),
    QA_EE_15 = rep(c(0.43, 0.45), each = 4),

    QR_RER_30 = rep(c(0.82, 0.84), each = 4),
    QA_RER_15 = rep(c(0.88, 0.90), each = 4),

    Rdur_hrs = rep(5, 8),
    Adur_hrs = rep(7, 8)
  )
}

test_that(
  "mt_add_energy stores energy metrics",
  {

    dat <- make_energy_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_energy(analysis)

    expect_true(
      "components" %in% names(analysis$energy)
    )

    expect_s3_class(
      analysis$energy$components$metrics,
      "data.frame"
    )

    expect_true(
      all(
        c("TEE", "REE", "AEE") %in%
          names(analysis$energy$components$metrics)
      )
    )
  }
)

test_that(
  "mt_add_energy preserves Promethion measurements",
  {

    dat <- make_energy_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_energy(analysis)

    metrics <- analysis$energy$components$metrics

    m1 <- metrics[
      metrics$subject.id == "M1",
      ,
      drop = FALSE
    ]

    expect_equal(
      m1$TEE,
      4.2
    )

    expect_equal(
      m1$REE,
      0.30
    )

    expect_equal(
      m1$AEE,
      0.43
    )
  }
)

test_that(
  "mt_add_energy rejects missing energy columns",
  {

    dat <- make_energy_test_data()

    dat$Tot_EE <- NULL

    analysis <- mt_analysis(dat)

    expect_error(
      mt_add_energy(analysis),
      "Tot_EE"
    )
  }
)

test_that(
  "mt_add_energy prevents accidental overwriting",
  {

    dat <- make_energy_test_data()

    analysis <- mt_analysis(dat)

    analysis <- mt_add_energy(analysis)

    expect_error(
      mt_add_energy(analysis),
      "already exists"
    )

    expect_no_error(
      mt_add_energy(
        analysis,
        overwrite = TRUE
      )
    )
  }
)
