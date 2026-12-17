# ============================================================
# test-beta.R
# metaboTypeR
#
# Example data and beta / shared-server settings.
# ============================================================


testthat::test_that("example files cover the whole import", {

  dir <- tempfile("demo")
  files <- metaboTypeR::mt_demo_files(dir)

  testthat::expect_true(all(file.exists(files)))
  testthat::expect_setequal(
    names(files), c(paste0("run", 1:4), "start_times", "metadata", "dexa"))

  run1 <- metaboTypeR:::app_read_macro(files[["run1"]])
  testthat::expect_true(all(c("DateTime", "Animal", "kcal_hr_M", "RER_M",
                              "FoodInA_M", "PedMeters_M",
                              "BodyMass_Mnz") %in% names(run1)))
  testthat::expect_equal(length(unique(run1$Animal)), 6)
  # cumulative columns never fall
  one <- run1[run1$Animal == "1_1", ]
  testthat::expect_true(all(diff(one$FoodInA_M) >= 0))

  dexa <- metaboTypeR::mt_read_body_composition(files[["dexa"]])
  testthat::expect_equal(attr(dexa, "timepoints"), c("Pre", "Post"))
  testthat::expect_equal(nrow(dexa), 24)
})


testthat::test_that("the example experiment imports and shows the effects", {

  imp <- metaboTypeR::mt_demo_import(tempfile("demo"))
  d <- imp$data
  testthat::expect_equal(length(unique(d$subject.id)), 24)
  testthat::expect_equal(sort(unique(d$run_id)), paste0("run", 1:4))
  testthat::expect_true(all(c("LeanMass_g", "Diet_kcal_per_g") %in%
                              names(d)))
  testthat::expect_match(imp$notes, "24 of 24 animals", all = FALSE)

  dt <- metaboTypeR::mt_daily_table(
    metaboTypeR::mt_phase_table(d, lights_on = 7, lights_off = 19))
  m <- tapply(dt$TEE_hourly, list(dt$injury, dt$housing_temp), mean)
  testthat::expect_gt(m["Burn", "RT"], m["Sham", "RT"])
  testthat::expect_gt(m["Sham", "RT"], m["Sham", "TN"] * 1.2)
  # plausible mouse values
  testthat::expect_true(all(m > 6 & m < 16))
})


testthat::test_that("beta and hosted settings", {

  old <- options(metaboTypeR.beta = NULL, metaboTypeR.hosted = NULL,
                 metaboTypeR.feedback_url = NULL)
  on.exit(options(old), add = TRUE)

  app <- metaboTypeR::mt_app(beta = TRUE, hosted = TRUE,
                             feedback_url = "https://github.com/me/mt/issues")
  testthat::expect_s3_class(app, "shiny.appobj")
  testthat::expect_true(metaboTypeR:::app_is_beta())
  testthat::expect_equal(metaboTypeR:::app_max_bootstrap("drivers"), 50)

  link <- metaboTypeR:::app_issue_link()
  testthat::expect_match(link, "^https://github.com/me/mt/issues/new\\?title=")
  testthat::expect_match(link, "metaboTypeR%20")

  html <- as.character(metaboTypeR:::app_beta_banner())
  testthat::expect_match(html, "BETA")
  testthat::expect_match(html, "Report a problem")

  ui <- as.character(metaboTypeR:::app_ui())
  testthat::expect_match(ui, "Try with example data")
  testthat::expect_match(ui, "Your data on this server")

  shiny::testServer(metaboTypeR:::app_server, {
    testthat::expect_equal(
      metaboTypeR:::app_cap_bootstrap(500, "drivers", session), 50)
  })

  metaboTypeR::mt_app()
  testthat::expect_false(metaboTypeR:::app_is_beta())
  testthat::expect_equal(metaboTypeR:::app_max_bootstrap("drivers"), Inf)
  testthat::expect_null(metaboTypeR:::app_beta_banner())
})


testthat::test_that("the guide renders with a section for each tab", {

  html <- metaboTypeR:::guide_html()
  for (id in c("getting-started", "files", "import", "outcomes", "rhythms",
               "trajectories", "ee", "drivers", "mediation", "package",
               "troubleshooting")) {
    testthat::expect_match(html, paste0("id=\"guide-", id, "\""))
  }
  testthat::expect_match(html, "<table>")
  testthat::expect_false(grepl("\\{#", html))

  ui <- as.character(metaboTypeR:::app_ui())
  testthat::expect_match(ui, "data-value=\"guide\"")
  testthat::expect_gte(lengths(regmatches(ui, gregexpr("How to use this tab",
                                                       ui))), 8)
})
