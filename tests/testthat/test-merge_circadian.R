# Tests for merge_circadian()

test_that(
  "circadian datasets merge",
  {

    ts <- data.frame(

      subject.id = "M1",

      exp.day_merge = 1,

      Cycle = 1

    )

    circ <- data.frame(

      Animal = "M1",

      exp.day = 1,

      Cycle = 1,

      QR_EE_30 = 12

    )

    out <- merge_circadian(
      ts,
      circ,
      method = "day_column"
    )

    expect_equal(
      out$QR_EE_30,
      12
    )

  }

)

test_that(
  "merge preserves row count",
  {

    ts <- data.frame(

      subject.id = c(
        "M1",
        "M2"
      ),

      exp.day_merge = c(
        1,
        1
      ),

      Cycle = c(
        1,
        1
      )

    )

    circ <- data.frame(

      Animal = c(
        "M1",
        "M2"
      ),

      exp.day = c(
        1,
        1
      ),

      Cycle = c(
        1,
        1
      ),

      QR_EE_30 = c(
        10,
        20
      )

    )

    out <- merge_circadian(
      ts,
      circ,
      method = "day_column"
    )

    expect_equal(
      nrow(out),
      nrow(ts)
    )

  }

)
