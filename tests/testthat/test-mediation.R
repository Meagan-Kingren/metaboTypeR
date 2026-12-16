# ============================================================
# test-mediation.R
# metaboTypeR
#
# Mediation, early vs late windows, within/between split and
# the time-window option of the driver workflow.
# ============================================================


# Hourly data, 24 animals over 8 days. Burn raises food intake
# (the mediator) and, from day 5, also raises EE directly.

make_med_data <- function(seed = 11, days = 8) {

  set.seed(seed)
  n <- 24
  animals <- data.frame(
    subject.id = sprintf("A%02d", seq_len(n)),
    injury = rep(c("Sham", "Burn"), n / 2),
    housing_temp = rep(c("RT", "TN"), each = n / 2),
    run_id = paste0("run", rep(1:4, each = 2, length.out = n)),
    appetite = stats::rnorm(n, 0, 0.02),
    offset = stats::rnorm(n, 0, 0.01),
    stringsAsFactors = FALSE
  )
  start <- as.POSIXct("2023-06-27 07:00:00", tz = "UTC")
  times <- start + 3600 * (0:(24 * days - 1))
  d <- merge(animals, data.frame(DateTime = times), by = NULL)
  d <- d[order(d$subject.id, d$DateTime), ]
  d$start_time <- start
  d$file_start <- start
  burn <- d$injury == "Burn"
  day <- floor(as.numeric(d$DateTime - start, units = "days")) + 1
  d$Food_event <- pmax(0, 0.15 + 0.04 * burn + d$appetite +
                         stats::rnorm(nrow(d), 0, 0.03))
  d$PedMeters_event <- stats::rgamma(nrow(d), 2, 0.1)
  d$kcal_hr_M <- 0.30 + 0.5 * d$Food_event + 0.02 * burn * (day >= 5) +
    0.05 * (d$housing_temp == "RT") + d$offset +
    stats::rnorm(nrow(d), 0, 0.01)
  d$BodyMass_QC <- 25
  d$appetite <- NULL
  d$offset <- NULL
  rownames(d) <- NULL
  d
}


med_daily <- function() {
  pt <- metaboTypeR::mt_phase_table(make_med_data(), lights_on = 7,
                                    lights_off = 19)
  metaboTypeR::mt_daily_table(pt)
}


testthat::test_that("mediation splits the total into direct + indirect", {

  dt <- med_daily()
  m <- metaboTypeR::mt_mediation(dt, "EE_hourly", "injury",
                                 mediators = c("Food", "PedMeters_hourly"),
                                 factors = "housing_temp",
                                 day_range = c(1, 4), B = 200)

  testthat::expect_s3_class(m, "metabo_mediation")
  e <- m$effects
  testthat::expect_equal(unique(e$Comparison), "Burn - Sham")
  tot <- e$Estimate[e$Path == "Total"]
  testthat::expect_equal(sum(e$Estimate[e$Path != "Total"]), tot,
                         tolerance = 1e-8)

  # days 1-4: burn acts only through food (~0.04 g/hr x 0.5)
  via_food <- e[e$Path == "Via Food", ]
  testthat::expect_gt(via_food$Proportion, 0.7)
  testthat::expect_gt(via_food$lower, 0)
  testthat::expect_true(all(c("a", "b") %in% names(m$paths)))
  testthat::expect_equal(m$paths$b_unit[m$paths$Mediator == "Food"],
                         "kcal/hr per g")
})


testthat::test_that("mediation windows and subgroups", {

  dt <- med_daily()
  m <- metaboTypeR::mt_mediation(
    dt, "EE_hourly", "injury", "Food", factors = "housing_temp",
    windows = list(Early = c(1, 4), Late = c(5, 8)), B = 100)
  dir <- m$effects[m$effects$Path == "Direct", ]
  testthat::expect_equal(dir$Window, c("Early", "Late"))
  testthat::expect_gt(dir$Estimate[2], dir$Estimate[1] + 0.01)

  by <- metaboTypeR::mt_mediation(dt, "EE_hourly", "injury", "Food",
                                  by = "housing_temp", B = 0)
  testthat::expect_setequal(unique(by$effects$Subgroup),
                            c("housing_temp = RT", "housing_temp = TN"))
  testthat::expect_true(all(is.na(by$effects$lower)))

  testthat::expect_error(
    metaboTypeR::mt_mediation(dt, "EE_hourly", "injury", "EE_hourly"),
    "cannot also be a mediator")
  testthat::expect_error(
    metaboTypeR::mt_mediation(dt, "EE_hourly", "injury", character()),
    "at least one mediator")
})


testthat::test_that("window comparison finds a late-only effect", {

  dt <- med_daily()
  w <- metaboTypeR::mt_compare_windows(
    dt, "Food", factors = "injury",
    windows = list(Early = c(1, 4), Late = c(5, 8)),
    body_mass = NULL, run_effect = FALSE)
  testthat::expect_s3_class(w, "metabo_windows")
  testthat::expect_equal(w$effects$Window, c("Early", "Late"))
  testthat::expect_equal(unique(w$effects$Comparison), "Burn - Sham")

  ee <- metaboTypeR::mt_compare_windows(
    dt, "EE_hourly", factors = "injury",
    windows = list(Early = c(1, 4), Late = c(5, 8)),
    covariates = "Food", run_effect = FALSE)
  testthat::expect_lt(
    ee$anova$`Pr(>F)`[ee$anova$Effect == "injury:Window"], 0.05)

  testthat::expect_error(
    metaboTypeR::mt_compare_windows(dt, "Food", "injury",
                                    windows = list(A = c(1, 2))),
    "at least two")
  testthat::expect_error(
    metaboTypeR::mt_compare_windows(dt, "Food", "injury",
                                    windows = list(c(1, 2), c(3, 4))),
    "need names")
})


testthat::test_that("within/between split adds up", {

  d <- data.frame(id = rep(c("a", "b"), each = 3), x = c(1, 2, 3, 10, 10, 13))
  out <- metaboTypeR::mt_within_between(d, "x", subject_var = "id")
  testthat::expect_equal(out$x_between, rep(c(2, 11), each = 3))
  testthat::expect_equal(out$x_between + out$x_within, d$x)
  testthat::expect_error(metaboTypeR::mt_within_between(d, "zz", "id"),
                         "zz")
})


testthat::test_that("driver attribution in time windows, within/between", {

  d <- make_med_data()
  d$exp.hour <- as.numeric(d$DateTime - d$start_time, units = "hours")
  d$exp.day <- floor(d$exp.hour / 24) + 1
  d$group <- paste(d$injury, d$housing_temp)
  d$exp.hour <- floor(d$exp.hour)
  spec <- list(outcome = "kcal_hr_M", subject_var = "subject.id",
               group_var = "group", day_var = "exp.day",
               time_var = "exp.hour",
               adjustment = c("exp.day", "housing_temp"),
               drivers = "injury", mechanisms = "Food_event",
               include_general = FALSE, within_between = TRUE,
               windows = list(Early = c(1, 4), Late = c(5, 8)))
  r <- metaboTypeR::mt_run_driver_workflow(d, spec)

  testthat::expect_s3_class(r, "metabo_app_split")
  testthat::expect_equal(names(r$results),
                         c("Early (days 1-4)", "Late (days 5-8)"))
  p <- metaboTypeR:::app_partitions(r$results[[1]])
  testthat::expect_setequal(
    p$Label[p$Analysis == "mechanism"],
    c("Food_event (between animals)", "Food_event (within animal)"))
  late <- r$results[[2]]$effects
  early <- r$results[[1]]$effects
  testthat::expect_gt(late$Estimate[late$Variable == "injury"],
                      early$Estimate[early$Variable == "injury"])
})
