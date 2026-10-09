cfg <- metabo_config(

  lights_on = 7,
  lights_off = 19,

  min_ped_event = 0.1,
  min_all_event = 0.15,

  max_ped_event = 200,
  max_all_event = 300

)

test_that("activity events created", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    DateTime =
      seq.POSIXt(
        Sys.time(),
        by = "hour",
        length.out = 5
      ),

    PedMeters_M =
      cumsum(rep(1, 5)),

    AllMeters_M =
      cumsum(rep(2, 5))

  )

  out <- qc_activity(
    df,
    cfg
  )

  expect_true(
    "PedMeters_QC" %in%
      names(out)
  )

  expect_true(
    "AllMeters_QC" %in%
      names(out)
  )

})

test_that("activity QC log created", {

  df <- data.frame(

    subject.id =
      rep("A", 5),

    DateTime =
      seq.POSIXt(
        Sys.time(),
        by = "hour",
        length.out = 5
      ),

    PedMeters_M =
      cumsum(rep(1, 5)),

    AllMeters_M =
      cumsum(rep(2, 5))

  )

  out <- qc_activity(
    df,
    cfg
  )

  log <- get_qc_log(out)

  expect_gt(
    nrow(log),
    0
  )

})
