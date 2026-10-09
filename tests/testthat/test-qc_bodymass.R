cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19,

  max_bodymass = 50,
  bodymass_deviation = 0.05

)

test_that("zero body mass removed", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    BodyMass_Mnz =
      c(
        25,
        25,
        0,
        25,
        25
      )

  )

  out <- qc_bodymass(
    df,
    cfg
  )

  expect_true(
    is.na(
      out$BodyMass_QC[3]
    )
  )

})

test_that("large body mass removed", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    BodyMass_Mnz =
      c(
        25,
        25,
        60,
        25,
        25
      )

  )

  out <- qc_bodymass(
    df,
    cfg
  )

  expect_true(
    is.na(
      out$BodyMass_QC[3]
    )
  )

})
