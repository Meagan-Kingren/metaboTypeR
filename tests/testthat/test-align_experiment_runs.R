test_that(
  "multi-run alignment works",
  {

    dat <- data.frame(

      run_id = c(
        "run1",
        "run2"
      ),

      DateTime = as.POSIXct(
        c(
          "2024-01-01 09:00:00",
          "2024-01-02 10:00:00"
        )
      )

    )

    meta <- data.frame(

      run_id = c(
        "run1",
        "run2"
      ),

      start_time = c(
        "2024-01-01 08:00:00",
        "2024-01-02 08:00:00"
      )

    )

    out <-

      align_experiment_runs(
        dat,
        meta
      )

    expect_equal(
      out$exp.hour,
      c(
        1,
        2
      )
    )

  }

)
