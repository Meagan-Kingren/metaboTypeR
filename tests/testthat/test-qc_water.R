cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19,

  max_water_event = 1

)

test_that("water QC runs", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    DateTime =
      seq.POSIXt(
        Sys.time(),
        by = "hour",
        length.out = 5
      ),

    WaterInA_M =
      c(
        0,
        0.1,
        0.2,
        0.3,
        0.4
      )

  )

  out <- qc_water(
    df,
    cfg
  )

  expect_true(
    "Water_event" %in% names(out)
  )

  expect_true(
    "Water_QC" %in% names(out)
  )

})
