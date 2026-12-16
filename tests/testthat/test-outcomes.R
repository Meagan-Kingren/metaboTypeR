# ============================================================
# test-outcomes.R
# metaboTypeR
#
# Outcome catalog, phase and daily tables, body-mass-adjusted
# group comparisons, and the Outcomes tab. Simulated data with
# known effects.
# ============================================================


# Hourly data: 16 animals, 4 days, start 07:30, lights 7-19.
# kcal_hr_M = 0.30 + 0.05 * Burn + 0.004 * (body mass - 25)
#             + 0.03 * dark + animal effect + noise

make_outcome_data <- function(seed = 42) {

  set.seed(seed)

  animals <- data.frame(
    subject.id = sprintf("A%02d", 1:16),
    injury = rep(c("Sham", "Burn"), each = 8),
    sex = rep(c("M", "F"), 8),
    mass = stats::rnorm(16, 25, 3),
    u = stats::rnorm(16, 0, 0.01),
    stringsAsFactors = FALSE
  )

  start <- as.POSIXct("2023-06-27 07:30:00", tz = "UTC")
  times <- start + 3600 * (0:(24 * 4 - 1))

  d <- merge(
    animals,
    data.frame(DateTime = times, stringsAsFactors = FALSE),
    by = NULL
  )
  d <- d[order(d$subject.id, d$DateTime), ]

  h <- as.numeric(format(d$DateTime, "%H", tz = "UTC"))
  dark <- !(h >= 7 & h < 19)

  d$run_id <- "run1"
  d$start_time <- start
  d$file_start <- start
  d$source_file <- "run1.csv"
  d$kcal_hr_M <- 0.30 + 0.05 * (d$injury == "Burn") +
    0.004 * (d$mass - 25) + 0.03 * dark + d$u +
    stats::rnorm(nrow(d), 0, 0.005)
  d$RER_M <- 0.85 + 0.05 * dark
  d$Food_event <- ifelse(dark, 0.3, 0.05)
  d$BodyMass_QC <- d$mass
  d$mass <- NULL
  d$u <- NULL
  rownames(d) <- NULL
  d
}


# Add macro-style circadian columns, constant within each phase.

add_circadian_columns <- function(d, lights_on = 7) {
  pd <- as.numeric(as.Date(d$DateTime - lights_on * 3600, tz = "UTC") -
                     as.Date(d$start_time - lights_on * 3600, tz = "UTC")) + 1
  h <- as.numeric(format(d$DateTime, "%H", tz = "UTC"))
  cyc <- as.integer(h >= 7 & h < 19)
  key <- paste(d$subject.id, pd, cyc)
  ee <- stats::ave(d$kcal_hr_M, key, FUN = mean)
  n <- stats::ave(d$kcal_hr_M, key, FUN = length)
  d$exp.phase_day <- pd
  d$Cycle <- cyc
  d$Avg_EE <- ee
  d$Tot_EE <- ee * n
  d$QR_EE_30 <- ee - 0.05
  d$UptakeA_N <- 20
  d$UptakeA_g <- 0.1
  d$UptakeA_Sum <- 20          # bout count, as in a bad export
  d$PedMeters <- 100
  d$AllMeters <- 160
  d$BodyMass_g <- d$BodyMass_QC * 100
  d
}


testthat::test_that("the catalog is complete and consistent", {

  cat_ <- metaboTypeR::mt_outcome_catalog()

  testthat::expect_false(anyDuplicated(cat_$key) > 0)
  testthat::expect_true(all(cat_$daily %in% c("sum", "mean")))
  testthat::expect_true(all(cat_$source %in%
                                c("circadian", "hourly", "derived")))
  testthat::expect_true(all(c("TEE", "REE", "BEE", "AEE", "RER", "VH2O",
                              "Food", "Water", "PedMeters") %in% cat_$key))
  testthat::expect_equal(cat_$columns[cat_$key == "TEE"], "Tot_EE")
  testthat::expect_equal(cat_$columns[cat_$key == "REE"], "QR_EE_30")
  testthat::expect_equal(cat_$columns[cat_$key == "BEE"], "R_EE_30")
  testthat::expect_equal(cat_$columns[cat_$key == "AEE"], "QA_EE_15")
  testthat::expect_true(all(cat_$body_mass[cat_$domain ==
                                              "Energy expenditure"]))
})


testthat::test_that("hourly data is summarized per light/dark phase", {

  d <- make_outcome_data()

  pt <- metaboTypeR::mt_phase_table(d, lights_on = 7, lights_off = 19)

  # 96 hourly rows from 07:30: days 1-4, light and dark, 12
  # hourly rows each.
  testthat::expect_equal(nrow(pt), 16 * 8)
  testthat::expect_true(all(pt$Full))
  testthat::expect_equal(unique(pt$Hours), 12)

  testthat::expect_setequal(attr(pt, "animal_vars"), c("injury", "sex"))
  testthat::expect_false(any(c("file_start", "source_file") %in%
                               attr(pt, "animal_vars")))

  a1_light <- pt[pt$subject.id == "A01" & pt$exp.phase_day == 1 &
                   pt$Phase == "Light", ]
  testthat::expect_equal(a1_light$Food, 12 * 0.05)
  testthat::expect_equal(a1_light$RER_hourly, 0.85)
  testthat::expect_true(all(c("EE_hourly", "RER_hourly", "Food",
                              "BodyMass_hourly") %in% names(pt)))
})


testthat::test_that("short phases are flagged as not full", {

  d <- make_outcome_data()
  d <- d[d$DateTime >= as.POSIXct("2023-06-27 12:30:00", tz = "UTC"), ]

  pt <- metaboTypeR::mt_phase_table(d, lights_on = 7, lights_off = 19)
  first <- pt[pt$exp.phase_day == 1 & pt$Phase == "Light", ]

  testthat::expect_true(all(first$Hours == 7))
  testthat::expect_false(any(first$Full))
})


testthat::test_that("circadian outcomes are taken per phase and checked", {

  d <- add_circadian_columns(make_outcome_data())

  pt <- metaboTypeR::mt_phase_table(d)

  testthat::expect_true(all(c("TEE", "EE", "REE", "Food_events",
                              "Food_bouts", "FineMeters",
                              "BodyMass") %in% names(pt)))
  testthat::expect_equal(unique(pt$Food_events), 20 * 0.1)
  testthat::expect_equal(unique(pt$FineMeters), 60)

  notes <- attr(pt, "notes")
  testthat::expect_match(notes, "UptakeA_Sum equals the bout count",
                         all = FALSE)
  testthat::expect_match(notes, "BodyMass_g disagrees .* \\(100x\\)",
                         all = FALSE)
})


testthat::test_that("daily table adds amounts and averages rates", {

  d <- add_circadian_columns(make_outcome_data())
  pt <- metaboTypeR::mt_phase_table(d)
  dt <- metaboTypeR::mt_daily_table(pt)

  testthat::expect_equal(nrow(dt), 16 * 4)

  a <- pt[pt$subject.id == "A03" & pt$exp.phase_day == 2, ]
  b <- dt[dt$subject.id == "A03" & dt$exp.phase_day == 2, ]

  testthat::expect_equal(b$TEE, sum(a$TEE))
  testthat::expect_equal(b$Food, sum(a$Food))
  testthat::expect_equal(b$EE, mean(a$EE))
  testthat::expect_equal(b$RER_hourly, mean(a$RER_hourly))

  # A day missing its dark phase is dropped.
  pt2 <- pt[!(pt$exp.phase_day == 2 & pt$Phase == "Dark"), ]
  attributes(pt2)[c("catalog", "animal_vars", "subject_var")] <-
    attributes(pt)[c("catalog", "animal_vars", "subject_var")]
  dt2 <- metaboTypeR::mt_daily_table(pt2)
  testthat::expect_false(any(dt2$exp.phase_day == 2))
})


testthat::test_that("group comparison recovers the injury and body mass effects", {

  d <- add_circadian_columns(make_outcome_data())
  pt <- metaboTypeR::mt_phase_table(d)

  r <- metaboTypeR::mt_compare_outcome(pt, "EE_hourly", "injury")

  testthat::expect_s3_class(r, "metabo_outcome_comparison")
  testthat::expect_equal(r$body_mass$column, "BodyMass_hourly")
  testthat::expect_equal(r$body_mass$slope, 0.004, tolerance = 0.15)
  testthat::expect_equal(r$n_subjects, 16L)
  testthat::expect_true(r$by_phase)

  e <- r$emmeans
  diff_light <- e$Mean[e$injury == "Burn" & e$Phase == "Light"] -
    e$Mean[e$injury == "Sham" & e$Phase == "Light"]
  testthat::expect_equal(diff_light, 0.05, tolerance = 0.2)

  testthat::expect_lt(r$anova$`Pr(>F)`[r$anova$Effect == "injury"], 0.001)
  testthat::expect_true("Body mass" %in% r$anova$Effect)
  testthat::expect_true(all(c("contrast", "estimate", "p.value") %in%
                              names(r$contrasts)))
})


testthat::test_that("comparison options work", {

  d <- add_circadian_columns(make_outcome_data())
  pt <- metaboTypeR::mt_phase_table(d)
  dt <- metaboTypeR::mt_daily_table(pt)

  unadj <- metaboTypeR::mt_compare_outcome(pt, "EE_hourly", "injury",
                                           body_mass = NULL)
  testthat::expect_null(unadj$body_mass$column)
  testthat::expect_false("Body mass" %in% unadj$anova$Effect)

  food <- metaboTypeR::mt_compare_outcome(pt, "Food", "injury")
  testthat::expect_null(food$body_mass$column)

  daily <- metaboTypeR::mt_compare_outcome(dt, "TEE", c("injury", "sex"),
                                           day = "factor")
  testthat::expect_false(daily$by_phase)
  testthat::expect_true("Day" %in% daily$anova$Effect)

  few <- metaboTypeR::mt_compare_outcome(pt, "EE_hourly", "injury",
                                         day = "none", day_range = c(2, 3))
  testthat::expect_equal(sort(unique(few$data$exp.phase_day)), c(2, 3))
  testthat::expect_false("Day" %in% few$anova$Effect)
})


testthat::test_that("comparison errors are clear", {

  d <- make_outcome_data()
  pt <- metaboTypeR::mt_phase_table(d, lights_on = 7, lights_off = 19)

  testthat::expect_error(
    metaboTypeR::mt_compare_outcome(pt, "TEE", "injury"), "not in the table")
  testthat::expect_error(
    metaboTypeR::mt_compare_outcome(pt, "EE_hourly", character()),
    "at least one group")
  testthat::expect_error(
    metaboTypeR::mt_compare_outcome(pt, "EE_hourly", "genotype"),
    "not found")
  one <- pt[pt$injury == "Burn", ]
  attributes(one)[c("catalog", "subject_var")] <-
    attributes(pt)[c("catalog", "subject_var")]
  testthat::expect_error(
    metaboTypeR::mt_compare_outcome(one, "EE_hourly", "injury"),
    "only one level")
  plain <- pt
  attr(plain, "catalog") <- NULL
  testthat::expect_error(
    metaboTypeR::mt_compare_outcome(plain, "EE_hourly", "injury"),
    "must come from")
  testthat::expect_error(
    metaboTypeR::mt_phase_table(d[0, ], lights_on = 7, lights_off = 19),
    "No rows")
  testthat::expect_error(
    metaboTypeR::mt_phase_table(d[, c("subject.id", "kcal_hr_M")]),
    "lights_on and lights_off")
})


testthat::test_that("outcome plots and export build", {

  d <- add_circadian_columns(make_outcome_data())
  pt <- metaboTypeR::mt_phase_table(d)
  r <- metaboTypeR::mt_compare_outcome(pt, "TEE", "injury")

  testthat::expect_s3_class(
    metaboTypeR:::app_plot_outcome_time(pt, "TEE", "injury", "TEE"),
    "ggplot")
  testthat::expect_s3_class(
    metaboTypeR:::app_plot_outcome_animals(pt, "TEE", c("injury", "sex"),
                                           "TEE"),
    "ggplot")
  testthat::expect_s3_class(metaboTypeR:::app_plot_emmeans(r, "TEE"),
                            "ggplot")

  ex <- metaboTypeR:::app_comparison_export(r)
  testthat::expect_setequal(unique(ex$Section),
                            c("Model", "ANOVA", "Estimated mean",
                              "Pairwise difference"))
})


testthat::test_that("Outcomes tab builds tables and fits a comparison", {

  path <- tempfile(fileext = ".rds")
  saveRDS(add_circadian_columns(make_outcome_data()), path)

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      source = "upload",
      file = data.frame(name = "outcomes.rds", size = 1,
                        type = "application/octet-stream",
                        datapath = path, stringsAsFactors = FALSE),
      subject_var = "subject.id", day_var = "exp.phase_day",
      time_var = "exp.phase_day", group_var = "injury",
      lights_on = 7, lights_off = 19,
      oc_domain = "Energy expenditure", oc_outcome = "TEE",
      oc_level = "phase", oc_factors = "injury",
      oc_days = c(1, 4), oc_cov = "BodyMass_hourly", oc_day_model = "linear",
      oc_run_effect = TRUE
    )

    session$setInputs(oc_run = 1)

    out <- output$oc_anova
    testthat::expect_match(out, "injury")
    testthat::expect_match(out, "Body mass")
  })
})
