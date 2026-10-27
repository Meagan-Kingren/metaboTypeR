# Tests for plot_effect_sizes()

test_that(
  "effect size plot is ggplot",
  {

    p <- plot_effect_sizes(
      test_results$effect_sizes
    )

    expect_s3_class(
      p,
      "ggplot"
    )

  }

)
