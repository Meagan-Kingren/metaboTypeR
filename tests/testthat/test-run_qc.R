cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19,

  rer_min = 0.6,
  rer_max = 1.2,

  max_food_event = 1,
  max_water_event = 1,

  max_bodymass = 50,
  bodymass_deviation = 0.05

)

test_that("complete QC pipeline runs", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    DateTime =
      seq.POSIXt(
        Sys.time(),
        by = "hour",
        length.out = 5
      ),

    RER_M =
      c(
        0.5,
        0.8,
        0.9,
        1.1,
        1.3
      ),

    FoodInA_M =
      cumsum(rep(0.1, 5)),

    WaterInA_M =
      cumsum(rep(0.1, 5)),

    BodyMass_Mnz =
      rep(25, 5),

    PedMeters_M =
      cumsum(rep(1, 5)),

    AllMeters_M =
      cumsum(rep(2, 5))

  )

  out <- run_qc(
    df,
    cfg
  )

  expect_true(
    "Food_QC" %in% names(out)
  )

  expect_true(
    "BodyMass_QC" %in% names(out)
  )

})
