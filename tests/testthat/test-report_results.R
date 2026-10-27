# Tests for report_results()

test_that(
  "report object builds correctly",
  {

    rep <- report_results(
      test_results
    )

    expect_s3_class(
      rep,
      "metabo_report"
    )

  }

)

test_that(
  "report contains expected elements",
  {

    rep <- report_results(
      test_results
    )

    expect_true(
      "variance_partition" %in%
        names(rep)
    )

    expect_true(
      "variance_plot" %in%
        names(rep)
    )

    expect_true(
      "interpretation" %in%
        names(rep)
    )

  }

)
