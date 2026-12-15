# ============================================================
# test-plot_treatment_attenuation.R
# metaboTypeR
#
# Tests treatment attenuation plotting.
# ============================================================

testthat::test_that(
  "treatment attenuation plot returns a ggplot object",
  {

    attenuation <- data.frame(
      Model = c(
        "baseline",
        "plus_Food_QC",
        "plus_BodyMass_QC"
      ),
      Percent_Change = c(
        0,
        18.5,
        9.2
      ),
      stringsAsFactors = FALSE
    )

    p <- metaboTypeR::plot_treatment_attenuation(
      attenuation
    )

    testthat::expect_s3_class(
      p,
      "ggplot"
    )

    # Baseline should be excluded from plotted data.

    testthat::expect_equal(
      nrow(p$data),
      2L
    )

    testthat::expect_false(
      "baseline" %in% p$data$Model
    )

    testthat::expect_setequal(
      p$data$Model,
      c(
        "plus_Food_QC",
        "plus_BodyMass_QC"
      )
    )

  }
)
