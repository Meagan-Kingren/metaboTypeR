# Tests for plot_treatment_attenuation()

test_that(
  "attenuation plot is ggplot",
  {

    p <- plot_treatment_attenuation(
      test_results$treatment_attenuation
    )

    expect_s3_class(
      p,
      "ggplot"
    )

  }

)
