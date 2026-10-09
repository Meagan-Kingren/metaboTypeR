cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19,

  rer_min = 0.6,
  rer_max = 1.2

)

test_that("RER values outside range become NA", {

  df <- data.frame(

    RER_M = c(
      0.5,
      0.8,
      1.3
    )

  )

  out <- qc_rer(
    df,
    cfg
  )

  expect_true(
    is.na(out$RER_M[1])
  )

  expect_equal(
    out$RER_M[2],
    0.8
  )

  expect_true(
    is.na(out$RER_M[3])
  )

})

test_that("qc_rer creates QC log", {

  df <- data.frame(
    RER_M = c(0.5, 0.8)
  )

  out <- qc_rer(
    df,
    cfg
  )

  log <- get_qc_log(out)

  expect_equal(
    log$variable,
    "RER"
  )

})
