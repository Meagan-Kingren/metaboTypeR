# ============================================================
# test-report_results.R
# metaboTypeR
#
# Tests report object construction independently of
# mixed-model fitting.
#
# Uses a local mock for generate_results_text().
# ============================================================

testthat::test_that(
  "report_results constructs a complete report",
  {

    # ----------------------------------------------------
    # 1. Mock text generation
    # ----------------------------------------------------

    testthat::local_mocked_bindings(
      generate_results_text = function(results) {
        "Synthetic attribution report for testing."
      },
      .package = "metaboTypeR"
    )

    # ----------------------------------------------------
    # 2. Construct variance partition
    # ----------------------------------------------------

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
      diagnostics = data.frame(
        Model = c(
          ".baseline",
          "Food_QC",
          "BodyMass_QC",
          "BodyMass_QC+Food_QC"
        ),
        Converged = rep(TRUE, 4),
        Singular = rep(FALSE, 4),
        Max_Gradient = rep(0.0001, 4)
      ),
      method = "Conditional Shapley decomposition",
      total_partitioned_r2 = 0.10,
      baseline_r2 = 0.30,
      full_r2 = 0.40,
      incremental_r2 = 0.10,
      efficiency_error = 0
    )

    class(vp) <- "variance_partition"

    # ----------------------------------------------------
    # 3. Construct synthetic explanation object
    # ----------------------------------------------------

    results <- list(
      interpretation =
        "Synthetic attribution interpretation.",

      model_table = data.frame(
        Model = c(
          "baseline",
          "full"
        ),
        Marginal_R2 = c(
          0.30,
          0.40
        )
      ),

      treatment_attenuation = data.frame(
        Model = c(
          "baseline",
          "plus_Food_QC"
        ),
        Percent_Change = c(
          0,
          18.5
        )
      ),

      effect_sizes = data.frame(
        Model = c(
          "plus_Food_QC",
          "plus_BodyMass_QC"
        ),
        Relative_Importance = c(
          0.65,
          0.35
        )
      ),

      variance_partition = vp
    )

    class(results) <- "metabo_explanation"

    # ----------------------------------------------------
    # 4. Generate report
    # ----------------------------------------------------

    rep <- metaboTypeR::report_results(
      results
    )

    # ----------------------------------------------------
    # 5. Verify report class
    # ----------------------------------------------------

    testthat::expect_s3_class(
      rep,
      "metabo_report"
    )

    # ----------------------------------------------------
    # 6. Verify required components
    # ----------------------------------------------------

    expected_components <- c(
      "interpretation",
      "results_text",
      "model_table",
      "treatment_attenuation",
      "effect_sizes",
      "variance_partition",
      "diagnostics",
      "variance_plot"
    )

    testthat::expect_true(
      all(
        expected_components %in% names(rep)
      )
    )

    # ----------------------------------------------------
    # 7. Verify generated text
    # ----------------------------------------------------

    testthat::expect_identical(
      rep$results_text,
      "Synthetic attribution report for testing."
    )

    # ----------------------------------------------------
    # 8. Verify variance partition
    # ----------------------------------------------------

    testthat::expect_equal(
      rep$variance_partition$
        total_partitioned_r2,
      0.10
    )

    # ----------------------------------------------------
    # 9. Verify plot
    # ----------------------------------------------------

    testthat::expect_s3_class(
      rep$variance_plot,
      "ggplot"
    )

    # ----------------------------------------------------
    # 10. Verify diagnostics
    # ----------------------------------------------------

    testthat::expect_equal(
      nrow(rep$diagnostics),
      4L
    )

  }
)
