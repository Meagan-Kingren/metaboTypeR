# ============================================================
# test-plot_effect_sizes.R
# metaboTypeR
#
# Tests effect-size plotting independently of model fitting.
# ============================================================

testthat::test_that(
  "effect size plot returns a ggplot object",
  {

    effect_sizes <- data.frame(
      Model = c(
        "plus_Food_QC",
        "plus_BodyMass_QC"
      ),
      Relative_Importance = c(
        0.65,
        0.35
      ),
      stringsAsFactors = FALSE
    )

    p <- metaboTypeR::plot_effect_sizes(
      effect_sizes
    )

    testthat::expect_s3_class(
      p,
      "ggplot"
    )

    testthat::expect_equal(
      nrow(p$data),
      2L
    )

    testthat::expect_true(
      "Label" %in% names(p$data)
    )

    testthat::expect_setequal(
      p$data$Label,
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

  }
)
