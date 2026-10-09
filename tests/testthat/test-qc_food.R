cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19,

  max_food_event = 1

)

test_that("food events are calculated", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    DateTime =
      seq.POSIXt(
        Sys.time(),
        by = "hour",
        length.out = 5
      ),

    FoodInA_M =
      c(
        0,
        0.2,
        0.4,
        0.6,
        0.8
      )

  )

  out <- qc_food(
    df,
    cfg
  )

  expect_true(
    "Food_event" %in% names(out)
  )

  expect_true(
    "Food_QC" %in% names(out)
  )

})

test_that("large food events filtered", {

  df <- data.frame(

    subject.id =
      rep("A", 4),

    DateTime =
      seq.POSIXt(
        Sys.time(),
        by = "hour",
        length.out = 4
      ),

    FoodInA_M =
      c(
        0,
        0.2,
        5,
        5.2
      )

  )

  out <- qc_food(
    df,
    cfg
  )

  expect_true(
    any(is.na(out$Food_event))
  )

})
