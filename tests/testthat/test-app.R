# ============================================================
# test-app.R
# metaboTypeR
#
# Tests for the Shiny app helpers and server.
# Uses simulated data only.
# ============================================================


app_test_spec <- function(...) {
  spec <- list(
    outcome = "kcal_hr",
    subject_var = "subject.id",
    group_var = "group",
    day_var = "exp.day",
    time_var = "exp.hour",
    adjustment = c("sex", "exp.day"),
    drivers = c("injury", "housing_temp"),
    mechanisms = c("Food_g", "Activity_m", "BodyMass_g"),
    include_general = FALSE
  )
  utils::modifyList(spec, list(...))
}


testthat::test_that("example data is deterministic and complete", {

  d1 <- metaboTypeR::mt_example_attribution_data()
  d2 <- metaboTypeR::mt_example_attribution_data()

  testthat::expect_identical(d1, d2)
  testthat::expect_equal(nrow(d1), 24 * 5 * 24)
  testthat::expect_false(anyNA(d1))
  testthat::expect_error(
    metaboTypeR::mt_example_attribution_data(n_subjects = 6),
    "multiple of 4"
  )
})


testthat::test_that("spec checks catch common setup mistakes", {

  d <- metaboTypeR::mt_example_attribution_data()
  check <- metaboTypeR:::app_check_spec

  testthat::expect_length(check(d, app_test_spec()), 0L)

  testthat::expect_match(
    check(d, app_test_spec(drivers = c("injury", "sex"))),
    "only one group", all = FALSE
  )
  testthat::expect_match(
    check(d, app_test_spec(adjustment = "sex")),
    "random slope", all = FALSE
  )
  testthat::expect_match(
    check(d, app_test_spec(outcome = "group")),
    "numeric", all = FALSE
  )
  testthat::expect_match(
    check(d, app_test_spec(drivers = character(),
                           mechanisms = character())),
    "at least one", all = FALSE
  )
})


testthat::test_that("common rows drop incomplete observations", {

  d <- metaboTypeR::mt_example_attribution_data()
  d$Food_g[1:10] <- NA
  d$unused <- 1
  d$unused[1:20] <- NA

  kept <- metaboTypeR:::app_common_rows(d, app_test_spec())

  testthat::expect_equal(nrow(kept), nrow(d) - 10)
})


testthat::test_that("upload reader accepts csv, data frame rds and analysis rds", {

  d <- utils::head(metaboTypeR::mt_example_attribution_data(), 50)
  read <- metaboTypeR:::app_read_upload

  csv <- tempfile(fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  testthat::expect_equal(nrow(read(csv, "x.csv")), 50)

  rds <- tempfile(fileext = ".rds")
  saveRDS(d, rds)
  testthat::expect_equal(nrow(read(rds, "x.rds")), 50)

  saveRDS(metaboTypeR::mt_analysis(d), rds)
  testthat::expect_equal(nrow(read(rds, "x.RDS")), 50)

  testthat::expect_error(read(csv, "x.xlsx"), "Unsupported")
})


testthat::test_that("driver workflow nests R2 correctly", {

  d <- metaboTypeR::mt_example_attribution_data()

  r <- metaboTypeR::mt_run_driver_workflow(
    d, app_test_spec(include_general = TRUE)
  )

  att <- r$analysis$attribution
  testthat::expect_setequal(names(att),
                            c("driver", "mechanism", "general"))

  dvp <- att$driver$variance_partition
  mvp <- att$mechanism$variance_partition
  gvp <- att$general$variance_partition

  testthat::expect_equal(dvp$full_r2, mvp$baseline_r2, tolerance = 1e-6)
  testthat::expect_equal(gvp$full_r2, mvp$full_r2, tolerance = 1e-6)
  testthat::expect_equal(
    dvp$incremental_r2 + mvp$incremental_r2,
    gvp$incremental_r2,
    tolerance = 1e-6
  )

  summary <- metaboTypeR:::app_summary_table(r)
  testthat::expect_equal(nrow(summary), 3L)
  testthat::expect_true(all(summary$Stability == "stable"))

  parts <- metaboTypeR:::app_partitions(r)
  testthat::expect_equal(nrow(parts), 2 + 3 + 5)

  ladder <- metaboTypeR:::app_r2_ladder(r)
  testthat::expect_equal(ladder$Step,
                         c("Adjustment only", "+ Drivers", "+ Mechanisms"))

  testthat::expect_s3_class(metaboTypeR:::app_plot_ladder(r), "ggplot")
  testthat::expect_s3_class(
    metaboTypeR:::app_plot_partition(r, "mechanism"), "ggplot")
  testthat::expect_null(metaboTypeR:::app_plot_partition(r, "missing"))
})


testthat::test_that("workflow runs with mechanisms only", {

  d <- metaboTypeR::mt_example_attribution_data()

  r <- metaboTypeR::mt_run_driver_workflow(
    d, app_test_spec(drivers = character(), include_general = TRUE)
  )

  testthat::expect_identical(names(r$analysis$attribution), "mechanism")
  testthat::expect_equal(nrow(metaboTypeR:::app_r2_ladder(r)), 2L)
})


testthat::test_that("workflow stops on an invalid spec", {

  d <- metaboTypeR::mt_example_attribution_data()

  testthat::expect_error(
    metaboTypeR::mt_run_driver_workflow(
      d, app_test_spec(adjustment = "sex")),
    "random slope"
  )
})


testthat::test_that("app object builds", {

  testthat::expect_s3_class(metaboTypeR::mt_app(), "shiny.appobj")
})


testthat::test_that("server runs the demo end to end", {

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      source = "demo",
      subject_var = "subject.id",
      day_var = "exp.day",
      time_var = "exp.hour",
      group_var = "group",
      outcome = "kcal_hr",
      adjustment = c("sex", "exp.day"),
      drivers = c("injury", "housing_temp"),
      mechanisms = c("Food_g", "Activity_m", "BodyMass_g"),
      include_general = FALSE
    )

    testthat::expect_length(spec_problems(), 0L)

    session$setInputs(run = 1)

    testthat::expect_null(run_error())
    testthat::expect_s3_class(result(), "metabo_app_result")
    testthat::expect_equal(result()$n_subjects, 24L)
  })
})
