# ============================================================
# test-rhythm.R
# metaboTypeR
#
# Cosinor rhythm metrics, rhythm stability (IS/IV), daily
# profiles, and the Rhythms tab. Simulated rhythms with known
# amplitude and peak time.
# ============================================================


# Hourly data, lights on 7-19, start 07:30. Each animal's value
# is mesor + amp * cos(2 pi (ZT - peak) / 24) + noise, where ZT
# is hours after lights-on.

make_rhythm_data <- function(peaks, amps, mesor = 1, days = 5,
                             noise = 0.01, seed = 7) {

  set.seed(seed)
  n <- length(peaks)
  start <- as.POSIXct("2023-06-27 07:30:00", tz = "UTC")
  times <- start + 3600 * (0:(24 * days - 1))

  do.call(rbind, lapply(seq_len(n), function(i) {
    zt <- (as.numeric(format(times, "%H", tz = "UTC")) +
             as.numeric(format(times, "%M", tz = "UTC")) / 60 - 7) %% 24
    data.frame(
      DateTime = times,
      start_time = start,
      run_id = "run1",
      subject.id = sprintf("A%02d", i),
      injury = if (i <= n / 2) "Sham" else "Burn",
      kcal_hr_M = mesor + amps[i] * cos(2 * pi * (zt - peaks[i]) / 24) +
        stats::rnorm(length(times), 0, noise),
      stringsAsFactors = FALSE
    )
  }))
}


testthat::test_that("cosinor recovers MESOR, amplitude and peak time", {

  d <- make_rhythm_data(peaks = c(18, 18, 18, 18, 20, 20, 20, 20),
                        amps = c(0.2, 0.2, 0.2, 0.2, 0.4, 0.4, 0.4, 0.4))

  rt <- metaboTypeR::mt_rhythm_table(d, "EE", lights_on = 7,
                                     lights_off = 19)

  testthat::expect_s3_class(rt, "metabo_rhythm_table")
  testthat::expect_equal(nrow(rt), 8 * 5)
  testthat::expect_equal(attr(rt, "variable"), "kcal_hr_M")
  testthat::expect_equal(attr(rt, "animal_vars"), "injury")

  sham <- rt[rt$injury == "Sham", ]
  burn <- rt[rt$injury == "Burn", ]

  testthat::expect_equal(mean(sham$MESOR), 1, tolerance = 0.01)
  testthat::expect_equal(mean(sham$Amplitude), 0.2, tolerance = 0.03)
  testthat::expect_equal(mean(burn$Amplitude), 0.4, tolerance = 0.03)
  testthat::expect_equal(mean(sham$Acrophase), 18, tolerance = 0.01)
  testthat::expect_equal(mean(burn$Acrophase), 20, tolerance = 0.01)
  testthat::expect_equal(mean(burn$Relative_amplitude), 0.4,
                         tolerance = 0.03)
  testthat::expect_true(all(rt$Rhythm_R2 > 0.95))

  # Peak in the dark phase: dark mean above light mean.
  testthat::expect_true(all(rt$Dark_light_ratio > 1))
  testthat::expect_true(all(rt$Dark_share > 50))
})


testthat::test_that("peak times either side of lights-on are unwrapped", {

  d <- make_rhythm_data(peaks = c(23.5, 23.5, 0.5, 0.5),
                        amps = rep(0.3, 4))

  rt <- metaboTypeR::mt_rhythm_table(d, "EE", lights_on = 7,
                                     lights_off = 19)

  # Clock-face values are 23.5 and 0.5; unwrapped they are one
  # hour apart around a centre near 0 (= 24).
  testthat::expect_true(all(rt$Acrophase_clock < 1 |
                              rt$Acrophase_clock > 23))
  testthat::expect_lt(diff(range(rt$Acrophase)), 1.2)
  testthat::expect_equal(
    mean(rt$Acrophase[rt$subject.id %in% c("A03", "A04")]) -
      mean(rt$Acrophase[rt$subject.id %in% c("A01", "A02")]),
    1, tolerance = 0.05
  )
})


testthat::test_that("days with too few hours are skipped", {

  d <- make_rhythm_data(peaks = c(18, 18), amps = c(0.2, 0.2))
  drop <- d$subject.id == "A01" &
    d$DateTime < as.POSIXct("2023-06-27 19:30:00", tz = "UTC")
  d <- d[!drop, ]

  rt <- metaboTypeR::mt_rhythm_table(d, "EE", lights_on = 7,
                                     lights_off = 19, min_hours = 20)

  testthat::expect_false(any(rt$subject.id == "A01" &
                               rt$exp.phase_day == 1))
  testthat::expect_true(any(rt$subject.id == "A02" &
                              rt$exp.phase_day == 1))
})


testthat::test_that("stability is high for a repeating rhythm and low for noise", {

  steady <- make_rhythm_data(peaks = c(18, 18), amps = c(0.3, 0.3),
                             noise = 0.001)
  noisy <- make_rhythm_data(peaks = c(18, 18), amps = c(0, 0),
                            noise = 0.2)

  s1 <- metaboTypeR::mt_rhythm_stability(steady, "EE", lights_on = 7,
                                         lights_off = 19)
  s2 <- metaboTypeR::mt_rhythm_stability(noisy, "EE", lights_on = 7,
                                         lights_off = 19)

  testthat::expect_s3_class(s1, "metabo_rhythm_stability")
  testthat::expect_true(all(s1$Interdaily_stability > 0.99))
  testthat::expect_true(all(s1$Intradaily_variability < 0.1))
  testthat::expect_true(all(s2$Interdaily_stability < 0.3))
  testthat::expect_true(all(s2$Intradaily_variability > 1.5))
  testthat::expect_equal(unique(s1$Days), 5)

  short <- metaboTypeR::mt_rhythm_stability(steady, "EE", lights_on = 7,
                                            lights_off = 19,
                                            day_range = c(2, 3))
  testthat::expect_equal(unique(short$Days), 2)
  testthat::expect_error(
    metaboTypeR::mt_rhythm_stability(steady, "EE", lights_on = 7,
                                     lights_off = 19, day_range = c(2, 2)),
    "at least 2 days"
  )
})


testthat::test_that("rhythm tables work with mt_compare_outcome", {

  d <- make_rhythm_data(peaks = rep(18, 8),
                        amps = c(rep(0.2, 4), rep(0.4, 4)), noise = 0.05)
  rt <- metaboTypeR::mt_rhythm_table(d, "EE", lights_on = 7,
                                     lights_off = 19)
  st <- metaboTypeR::mt_rhythm_stability(d, "EE", lights_on = 7,
                                         lights_off = 19)

  r <- metaboTypeR::mt_compare_outcome(rt, "Amplitude", "injury",
                                       body_mass = NULL)
  testthat::expect_true(r$mixed)
  testthat::expect_lt(r$anova$`Pr(>F)`[r$anova$Effect == "injury"], 0.001)

  s <- metaboTypeR::mt_compare_outcome(st, "Interdaily_stability",
                                       "injury", body_mass = NULL)
  testthat::expect_false(s$mixed)
  testthat::expect_equal(s$n_obs, 8L)
  testthat::expect_false("Day" %in% s$anova$Effect)
})


testthat::test_that("type III tests for linear models match drop1 in additive models", {

  set.seed(3)
  d <- data.frame(a = factor(rep(c("x", "y"), 10)),
                  b = factor(rep(c("p", "q"), each = 10)),
                  y = stats::rnorm(20))
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  m <- stats::lm(y ~ a + b, data = d)

  ours <- metaboTypeR:::type3_anova_lm(m)
  ref <- stats::drop1(m, test = "F")

  testthat::expect_equal(ours$`F value`, ref$`F value`[-1])
  testthat::expect_equal(ours$`Pr(>F)`, ref$`Pr(>F)`[-1])
})


testthat::test_that("peak hours are averaged on the clock face", {

  testthat::expect_equal(metaboTypeR:::circular_mean_hours(c(23, 1)) %% 24,
                         0, tolerance = 1e-8)
  testthat::expect_equal(metaboTypeR:::circular_mean_hours(c(5, 7)), 6)

  metrics <- data.frame(group = "A", Amplitude = c(1, 1),
                        Peak_Hour = c(23, 1), Dark_Light_Ratio = 1,
                        Rhythm_Strength = 1)
  s <- metaboTypeR::summarize_rhythm_metrics(metrics, "group")
  testthat::expect_equal(s$Mean_Peak_Hour %% 24, 0, tolerance = 1e-8)
})


testthat::test_that("daily profile averages each hour after lights-on", {

  d <- make_rhythm_data(peaks = c(18, 18, 6, 6), amps = rep(0.3, 4),
                        noise = 0.001)

  p <- metaboTypeR::mt_daily_profile(d, "EE", lights_on = 7,
                                     lights_off = 19)

  testthat::expect_equal(sort(unique(p$ZT)), 0:23)
  a1 <- p[p$subject.id == "A01", ]
  testthat::expect_equal(a1$ZT[which.max(a1$value)], 17)   # bins at :30
  testthat::expect_s3_class(
    metaboTypeR:::app_plot_daily_profile(p, "injury", "subject.id", "EE"),
    "ggplot")
})


testthat::test_that("rhythm input errors are clear", {

  d <- make_rhythm_data(peaks = c(18, 18), amps = c(0.2, 0.2))

  testthat::expect_error(metaboTypeR::mt_rhythm_table(d, "EE"),
                         "lights_on and lights_off")
  testthat::expect_error(
    metaboTypeR::mt_rhythm_table(d, "RER", lights_on = 7, lights_off = 19),
    "No column for 'RER'")
  testthat::expect_error(
    metaboTypeR::mt_rhythm_table(d, "EE", lights_on = 7, lights_off = 19,
                                 min_hours = 30),
    "No animal has a day")
})


testthat::test_that("Rhythms tab builds metrics and fits a comparison", {

  path <- tempfile(fileext = ".rds")
  saveRDS(make_rhythm_data(peaks = rep(18, 8),
                           amps = c(rep(0.2, 4), rep(0.4, 4)),
                           noise = 0.05), path)

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      source = "upload",
      file = data.frame(name = "rhythm.rds", size = 1,
                        type = "application/octet-stream",
                        datapath = path, stringsAsFactors = FALSE),
      subject_var = "subject.id", lights_on = 7, lights_off = 19,
      rh_variable = "EE", rh_metric = "Amplitude",
      rh_factors = "injury", rh_days = c(1, 5),
      rh_day_model = "linear", rh_min_hours = 20
    )

    session$setInputs(rh_run = 1)
    testthat::expect_match(output$rh_anova, "injury")

    session$setInputs(rh_metric = "Interdaily_stability")
    session$setInputs(rh_run = 2)
    testthat::expect_match(output$rh_anova, "injury")
  })
})
