# ============================================================
# test-plot_variance_partition.R
# metaboTypeR
#
# Tests variance partition plotting.
# ============================================================

testthat::test_that(
  "variance partition plot returns a ggplot object",
  {

    vp <- list(
      partition_table = data.frame(
        Variable = c(
          "Food_QC",
          "BodyMass_QC"
        ),
        Shapley_R2 = c(
          0.065,
          0.035
        ),
        Percent = c(
          65,
          35
        ),
        stringsAsFactors = FALSE
      ),
      method = "Conditional Shapley decomposition"
    )

    class(vp) <- "variance_partition"

    p <- metaboTypeR::plot_variance_partition(
      vp
    )

    testthat::expect_s3_class(
      p,
      "ggplot"
    )

    testthat::expect_equal(
      nrow(p$data),
      2L
    )

    testthat::expect_equal(
      sum(p$data$Percent),
      100
    )

    testthat::expect_setequal(
      as.character(p$data$Variable),
      c(
        "Food_QC",
        "BodyMass_QC"
      )
    )

  }
)
