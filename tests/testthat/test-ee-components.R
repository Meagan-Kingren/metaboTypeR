# ============================================================
# test-ee-components.R
# metaboTypeR
#
# Diet input, energy intake and balance, within-animal EE
# decomposition and thermoregulatory cost. Simulated data with
# known effects.
# ============================================================


# Hourly data: 16 animals, 6 days, lights 7-19.
# kcal_hr_M = rest + 0.004 * PedMeters_event
#             + 0.05 * (food this hour + food last hour) + noise
# rest = 0.25, +0.05 for Burn, +0.08 at RT (vs TN).

make_ee_data <- function(seed = 7, days = 6) {

  set.seed(seed)

  animals <- data.frame(
    subject.id = sprintf("A%02d", 1:16),
    injury = rep(c("Sham", "Burn"), 8),
    housing_temp = rep(c("RT", "RT", "TN", "TN"), 4),
    run_id = rep(paste0("run", 1:4), each = 4),
    mass = stats::rnorm(16, 25, 1.5),
    stringsAsFactors = FALSE
  )

  start <- as.POSIXct("2023-06-27 07:00:00", tz = "UTC")
  times <- start + 3600 * (0:(24 * days - 1))

  d <- merge(animals, data.frame(DateTime = times), by = NULL)
  d <- d[order(d$subject.id, d$DateTime), ]
  h <- as.numeric(format(d$DateTime, "%H", tz = "UTC"))
  dark <- !(h >= 7 & h < 19)

  d$start_time <- start
  d$file_start <- start
  d$PedMeters_event <- stats::rgamma(nrow(d), 2, 2 / ifelse(dark, 40, 10))
  d$Food_event <- ifelse(stats::runif(nrow(d)) < ifelse(dark, 0.6, 0.2),
                         stats::runif(nrow(d), 0.05, 0.4), 0)
  prev <- stats::ave(d$Food_event, d$subject.id,
                     FUN = function(x) c(0, x[-length(x)]))
  rest <- 0.25 + 0.05 * (d$injury == "Burn") +
    0.08 * (d$housing_temp == "RT")
  d$kcal_hr_M <- rest + 0.004 * d$PedMeters_event +
    0.05 * (d$Food_event + prev) + stats::rnorm(nrow(d), 0, 0.01)
  d$RER_M <- 0.9
  # body mass rises by 0.2 g/day in every animal
  d$BodyMass_QC <- d$mass + 0.2 * as.numeric(d$DateTime - start,
                                             units = "days")
  d$mass <- NULL
  rownames(d) <- NULL
  d
}


testthat::test_that("mt_add_diet assigns one diet or one per group", {

  d <- make_ee_data(days = 2)

  one <- metaboTypeR::mt_add_diet(d, 3.1)
  testthat::expect_true(all(one$Diet_kcal_per_g == 3.1))

  by <- metaboTypeR::mt_add_diet(d, c(Sham = 3.1, Burn = 4.5),
                                 by = "injury")
  testthat::expect_equal(unique(by$Diet_kcal_per_g[by$injury == "Burn"]),
                         4.5)
  testthat::expect_equal(unique(by$Diet_kcal_per_g[by$injury == "Sham"]),
                         3.1)

  testthat::expect_error(
    metaboTypeR::mt_add_diet(d, c(Sham = 3.1), by = "injury"),
    "Burn"
  )
  testthat::expect_error(metaboTypeR::mt_add_diet(d, c(3.1, 4.5),
                                                  by = "injury"))
  testthat::expect_warning(metaboTypeR::mt_add_diet(d, 31), "kcal")
})


testthat::test_that("energy intake and balance are food x kcal/g - TEE", {

  d <- metaboTypeR::mt_add_diet(make_ee_data(), 3.5)
  pt <- metaboTypeR::mt_phase_table(d, lights_on = 7, lights_off = 19)
  dt <- metaboTypeR::mt_daily_table(pt)

  testthat::expect_true(all(c("EnergyIntake", "EnergyBalance") %in%
                              names(dt)))
  testthat::expect_equal(dt$EnergyIntake, dt$Food * 3.5)
  testthat::expect_equal(dt$EnergyBalance, dt$EnergyIntake - dt$TEE_hourly)
  testthat::expect_true("EnergyBalance" %in% attr(dt, "catalog")$key)

  # without a diet the derived outcomes are absent
  pt0 <- metaboTypeR::mt_phase_table(make_ee_data(days = 3),
                                       lights_on = 7, lights_off = 19)
  testthat::expect_false("EnergyBalance" %in% names(pt0))
  testthat::expect_false("EnergyBalance" %in% attr(pt0, "catalog")$key)

  chk <- metaboTypeR::mt_energy_balance_check(dt)
  testthat::expect_equal(chk$n, 16)
  testthat::expect_equal(mean(chk$animals$MassChange), 0.2,
                         tolerance = 0.02)
})


testthat::test_that("mt_ee_decomposition recovers known components", {

  d <- make_ee_data()
  ec <- metaboTypeR::mt_ee_decomposition(d, unit = "animal",
                                         lights_on = 7, lights_off = 19)

  testthat::expect_s3_class(ec, "metabo_ee_components")
  testthat::expect_equal(nrow(ec), 16)
  testthat::expect_equal(median(ec$Activity_cost), 0.004, tolerance = 0.1)
  # TEF per gram = food coefficient x 2 hours
  testthat::expect_equal(median(ec$TEF), 0.10, tolerance = 0.15)

  rest <- 0.25 + 0.05 * (ec$injury == "Burn") +
    0.08 * (ec$housing_temp == "RT")
  testthat::expect_lt(max(abs(ec$Resting_EE - rest)), 0.01)
  testthat::expect_equal(
    ec$Resting_EE_pct + ec$Activity_EE_pct + ec$TEF_pct,
    rep(100, 16), tolerance = 1e-6
  )
  testthat::expect_true("BodyMass_hourly" %in% names(ec))
  testthat::expect_true(all(c("injury", "housing_temp") %in%
                              attr(ec, "animal_vars")))

  daily <- metaboTypeR::mt_ee_decomposition(d, unit = "day",
                                            lights_on = 7, lights_off = 19)
  testthat::expect_gt(nrow(daily), 16 * 4)

  no_food <- metaboTypeR::mt_ee_decomposition(d, food = NULL,
                                              unit = "animal",
                                              lights_on = 7,
                                              lights_off = 19)
  testthat::expect_true(all(is.na(no_food$TEF)))
  testthat::expect_false("TEF" %in% attr(no_food, "catalog")$key)

  testthat::expect_error(
    metaboTypeR::mt_ee_decomposition(d, activity = "nope"), "nope")
})


testthat::test_that("EE components feed the group comparison", {

  ec <- metaboTypeR::mt_ee_decomposition(make_ee_data(), unit = "animal",
                                         lights_on = 7, lights_off = 19)
  r <- metaboTypeR::mt_compare_outcome(ec, "Resting_EE",
                                       factors = c("injury",
                                                   "housing_temp"),
                                       body_mass = NULL,
                                       run_effect = FALSE)

  a <- r$anova
  testthat::expect_lt(a$`Pr(>F)`[a$Effect == "injury"], 0.001)
  testthat::expect_lt(a$`Pr(>F)`[a$Effect == "housing_temp"], 0.001)
})


testthat::test_that("thermoregulatory cost is cooler minus warmer", {

  d <- make_ee_data()
  dt <- metaboTypeR::mt_daily_table(metaboTypeR::mt_phase_table(d, lights_on = 7, lights_off = 19))

  tc <- metaboTypeR::mt_thermoregulatory_cost(
    dt, "EE_hourly", housing = "housing_temp", warm = "TN",
    by = "injury", body_mass = NULL, run_effect = FALSE
  )

  testthat::expect_equal(nrow(tc$cost), 2)
  testthat::expect_true(all(tc$cost$Comparison == "RT - TN"))
  testthat::expect_equal(tc$cost$Difference, c(0.08, 0.08),
                         tolerance = 0.1)
  testthat::expect_true(all(tc$cost$Percent > 15))

  testthat::expect_error(
    metaboTypeR::mt_thermoregulatory_cost(dt, "EE_hourly", warm = "Hot"),
    "not a level"
  )
})
