# Tests for plot_variance_partition()

test_that(
  "variance partition plot is ggplot",
  {

    p <- plot_variance_partition(
      test_results$variance_partition
    )

    expect_s3_class(
      p,
      "ggplot"
    )

  }

)
