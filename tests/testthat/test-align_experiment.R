test_that(
  "experimental variables generated",
  {

    df <- data.frame(

      DateTime = as.POSIXct(c(

        "2024-01-01 07:00:00",

        "2024-01-02 07:00:00"

      ))

    )

    out <- align_experiment(

      df,

      start_time =

        as.POSIXct(
          "2024-01-01 07:00:00"
        )

    )

    expect_equal(
      out$exp.hour,
      c(0, 24)
    )

    expect_equal(
      out$exp.day,
      c(1, 2)
    )

    expect_equal(
      out$exp.min,
      c(0, 1440)
    )

  }
)
