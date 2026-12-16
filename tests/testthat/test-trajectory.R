# ============================================================
# test-trajectory.R
# metaboTypeR
#
# Trajectories over days: group x time models, day-by-day
# differences, reference-day scaling, and the Trajectories tab.
# Simulated data with a known dip and recovery.
# ============================================================


# Daily table: 20 animals over 10 days. Sham is flat at 25.
# Burn dips by 3 on days 2-4, then recovers fully by day 7.
# Half the animals are at RT and half at TN (no TN effect).

make_trajectory_table <- function(seed = 11, slope_sd = 0.05) {

  set.seed(seed)
  animals <- data.frame(
    subject.id = sprintf("M%02d", 1:20),
    injury = rep(c("Sham", "Burn"), each = 10),
    housing_temp = rep(c("RT", "TN"), 10),
    u = stats::rnorm(20, 0, 0.6),
    s = stats::rnorm(20, 0, slope_sd),
    stringsAsFactors = FALSE
  )
  dip <- c(0, 3, 3, 3, 2, 1, 0, 0, 0, 0)

  d <- merge(animals, data.frame(exp.phase_day = 1:10), by = NULL)
  burn <- d$injury == "Burn"
  d$BodyMass_hourly <- 25 + d$u + d$s * d$exp.phase_day -
    ifelse(burn, dip[d$exp.phase_day], 0) +
    stats::rnorm(nrow(d), 0, 0.3)
  d$u <- NULL
  d$s <- NULL
  d <- d[order(d$subject.id, d$exp.phase_day), ]
  rownames(d) <- NULL

  catalog <- metaboTypeR::mt_outcome_catalog()
  catalog <- catalog[catalog$key == "BodyMass_hourly", ]
  structure(d, catalog = catalog,
            animal_vars = c("injury", "housing_temp"),
            subject_var = "subject.id",
            class = c("metabo_daily_table", "data.frame"))
}


testthat::test_that("a dip and recovery is detected on the right days", {

  tab <- make_trajectory_table()

  r <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly", "injury",
                                          time = "factor")

  testthat::expect_s3_class(r, "metabo_trajectory")
  testthat::expect_lt(r$anova$`Pr(>F)`[r$anova$Effect == "injury:Day"],
                      0.001)

  ct <- r$contrasts
  p_by_day <- stats::setNames(ct$p.value, ct$Day)
  testthat::expect_true(all(p_by_day[c("2", "3", "4")] < 0.01))
  testthat::expect_true(all(p_by_day[c("8", "9", "10")] > 0.05))

  est <- stats::setNames(ct$estimate, ct$Day)
  # contrast is Burn - Sham
  testthat::expect_equal(unname(est["3"]), -3, tolerance = 0.15)

  dv <- metaboTypeR:::trajectory_divergent_days(r)
  testthat::expect_true(grepl("^2, 3, 4", dv$days))
})


testthat::test_that("spline and linear time shapes fit", {

  tab <- make_trajectory_table()

  sp <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly",
                                           "injury", time = "spline", df = 4)
  testthat::expect_equal(sp$df, 4L)
  testthat::expect_lt(sp$anova$`Pr(>F)`[sp$anova$Effect == "injury:Day"],
                      0.001)
  testthat::expect_equal(sort(unique(sp$emmeans$Day)), 1:10)

  # A straight line cannot follow a dip that recovers.
  ln <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly",
                                           "injury", time = "linear")
  testthat::expect_gt(ln$anova$`Pr(>F)`[ln$anova$Effect == "injury:Day"],
                      sp$anova$`Pr(>F)`[sp$anova$Effect == "injury:Day"])
})


testthat::test_that("the first factor is compared within the others", {

  tab <- make_trajectory_table()

  first <- metaboTypeR::mt_compare_trajectory(
    tab, "BodyMass_hourly", c("injury", "housing_temp"), time = "factor")
  all_pairs <- metaboTypeR::mt_compare_trajectory(
    tab, "BodyMass_hourly", c("injury", "housing_temp"), time = "factor",
    contrasts = "all")

  testthat::expect_equal(nrow(first$contrasts), 10 * 2)
  testthat::expect_equal(nrow(all_pairs$contrasts), 10 * 6)
  testthat::expect_true(all(grepl("housing_temp = (RT|TN)",
                                  first$contrasts$contrast)))
})


testthat::test_that("values can be expressed relative to a reference day", {

  tab <- make_trajectory_table()

  ch <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly", "injury",
                                           time = "factor",
                                           reference_day = 1)
  testthat::expect_equal(ch$scale, "change")
  testthat::expect_false(1 %in% ch$data$exp.phase_day)
  sham3 <- ch$emmeans$Mean[ch$emmeans$injury == "Sham" &
                             ch$emmeans$Day == 3]
  burn3 <- ch$emmeans$Mean[ch$emmeans$injury == "Burn" &
                             ch$emmeans$Day == 3]
  testthat::expect_equal(burn3 - sham3, -3, tolerance = 0.15)

  pc <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly", "injury",
                                           time = "factor",
                                           reference_day = 1,
                                           scale = "percent")
  testthat::expect_equal(pc$scale, "percent")
  testthat::expect_lt(min(pc$emmeans$Mean), -8)   # about -12% at the dip

  short <- tab[!(tab$subject.id == "M01" & tab$exp.phase_day == 1), ]
  attributes(short)[c("catalog", "animal_vars", "subject_var")] <-
    attributes(tab)[c("catalog", "animal_vars", "subject_var")]
  r <- metaboTypeR::mt_compare_trajectory(short, "BodyMass_hourly",
                                          "injury", reference_day = 1)
  testthat::expect_match(r$notes, "1 animal\\(s\\) have no value on day 1",
                         all = FALSE)
})


testthat::test_that("an unneeded random slope is dropped with a note", {

  tab <- make_trajectory_table(slope_sd = 0)

  r <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly",
                                          "injury", time = "factor")

  if (!r$random_slope) {
    testthat::expect_match(r$notes, "random day slope", all = FALSE)
  }
  testthat::expect_false(r$singular)
})


testthat::test_that("phase tables need a phase, and errors are clear", {

  tab <- make_trajectory_table()

  testthat::expect_error(
    metaboTypeR::mt_compare_trajectory(tab, "TEE", "injury"),
    "not in the table")
  testthat::expect_error(
    metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly", character()),
    "at least one group")
  testthat::expect_error(
    metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly", "injury",
                                       day_range = c(1, 2)),
    "At least 3 days")

  phase <- rbind(cbind(tab, Phase = "Light"), cbind(tab, Phase = "Dark"))
  attributes(phase)[c("catalog", "animal_vars", "subject_var")] <-
    attributes(tab)[c("catalog", "animal_vars", "subject_var")]
  testthat::expect_error(
    metaboTypeR::mt_compare_trajectory(phase, "BodyMass_hourly", "injury"),
    "choose one with")
  light <- metaboTypeR::mt_compare_trajectory(phase, "BodyMass_hourly",
                                              "injury", phase = "Light",
                                              time = "factor")
  testthat::expect_equal(light$n_obs, 200L)
})


testthat::test_that("models ignore objects in the calling environment", {

  tab <- make_trajectory_table()
  f <- c("injury", "housing_temp")
  d <- "decoy"
  formula <- "decoy"

  r <- metaboTypeR::mt_compare_trajectory(tab, "BodyMass_hourly", f,
                                          time = "factor")
  testthat::expect_equal(nrow(r$emmeans), 10 * 4)
})


testthat::test_that("trajectory plot and export build", {

  r <- metaboTypeR::mt_compare_trajectory(make_trajectory_table(),
                                          "BodyMass_hourly", "injury")
  testthat::expect_s3_class(metaboTypeR:::app_plot_trajectory(r, "Mass"),
                            "ggplot")
  ex <- metaboTypeR:::trajectory_export(r)
  testthat::expect_setequal(unique(ex$Section),
                            c("Model", "ANOVA", "Estimated mean",
                              "Group difference"))
  testthat::expect_match(
    metaboTypeR:::readable_trajectory_formula(r, "subject.id"),
    "spline\\(day, df = 3\\)")
})


testthat::test_that("Trajectories tab fits outcome and rhythm trajectories", {

  # Hourly data over 6 days with injury affecting energy expenditure.
  set.seed(5)
  start <- as.POSIXct("2023-06-27 07:30:00", tz = "UTC")
  times <- start + 3600 * (0:(24 * 6 - 1))
  hourly <- do.call(rbind, lapply(1:12, function(i) {
    zt <- (as.numeric(format(times, "%H", tz = "UTC")) + 0.5 - 7) %% 24
    data.frame(
      DateTime = times, start_time = start, run_id = "run1",
      subject.id = sprintf("A%02d", i),
      injury = if (i <= 6) "Sham" else "Burn",
      kcal_hr_M = 0.35 + 0.05 * cos(2 * pi * (zt - 18) / 24) +
        stats::rnorm(length(times), 0, 0.01),
      BodyMass_QC = 25 + stats::rnorm(length(times), 0, 0.1),
      stringsAsFactors = FALSE
    )
  }))
  path <- tempfile(fileext = ".rds")
  saveRDS(hourly, path)

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      source = "upload",
      file = data.frame(name = "hourly.rds", size = 1,
                        type = "application/octet-stream",
                        datapath = path, stringsAsFactors = FALSE),
      subject_var = "subject.id", lights_on = 7, lights_off = 19,
      tr_source = "outcome", tr_domain = "Body mass",
      tr_outcome = "BodyMass_hourly", tr_level = "day",
      tr_factors = "injury", tr_days = c(1, 6), tr_scale = "raw",
      tr_ref_day = 1, tr_cov = "", tr_time = "spline", tr_df = 3,
      tr_run_effect = TRUE,
      tr_slope = TRUE, tr_contrasts = "first"
    )

    session$setInputs(tr_run = 1)
    testthat::expect_match(output$tr_anova, "injury:Day")

    session$setInputs(tr_source = "rhythm", tr_rh_variable = "EE",
                      tr_rh_metric = "Amplitude")
    session$setInputs(tr_run = 2)
    testthat::expect_match(output$tr_anova, "injury:Day")
  })
})
