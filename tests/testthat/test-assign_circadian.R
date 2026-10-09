cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19

)

test_that("assign_circadian creates Cycle", {

  df <- data.frame(

    DateTime = as.POSIXct(c(
      "2024-01-01 06:00:00",
      "2024-01-01 12:00:00",
      "2024-01-01 21:00:00"
    ))

  )

  out <- assign_circadian(
    df,
    cfg
  )

  expect_equal(
    out$Cycle,
    c(0, 1, 0)
  )

})
