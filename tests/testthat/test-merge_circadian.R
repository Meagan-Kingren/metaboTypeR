test_that(
  "circadian datasets merge",
  {

    ts <- data.frame(

      subject.id = "M1",

      exp.day = 1,

      Cycle = 1

    )

    circ <- data.frame(

      Animal = "M1",

      Day = 1.5,

      Cycle = 1,

      QR_EE_30 = 12

    )

    out <- merge_circadian(
      ts,
      circ
    )

    expect_equal(
      out$QR_EE_30,
      12
    )

  }
)
