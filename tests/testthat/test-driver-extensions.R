# ============================================================
# test-driver-extensions.R
# metaboTypeR
#
# Interactions, run random effect, split analyses, effect sizes
# and bootstrap intervals in the driver workflow.
# ============================================================


# 24 animals, 4 days, hourly. kcal_hr rises with Burn by 0.03
# at RT and 0.02 at TN (an injury x housing interaction); TN
# lowers kcal_hr by 0.12. Animals are in 4 runs.

make_driver_data <- function(seed = 3, slope_sd = 0.006) {

  set.seed(seed)
  animals <- data.frame(
    subject.id = sprintf("M%02d", 1:24),
    injury = rep(c("Sham", "Burn"), 12),
    housing_temp = rep(c("RT", "TN"), each = 12),
    sex = rep(c("Male", "Female"), each = 2, length.out = 24),
    # every run holds both injuries, housings and sexes
    run_id = paste0("run", ((0:23 %/% 2) + (0:23 %/% 8)) %% 4 + 1),
    animal_offset = stats::rnorm(24, 0, 0.02),
    animal_slope = stats::rnorm(24, 0, slope_sd),
    stringsAsFactors = FALSE
  )
  d <- merge(animals, expand.grid(exp.day = 1:4, h = 0:23), by = NULL)
  d$exp.hour <- (d$exp.day - 1) * 24 + d$h
  run_offset <- c(run1 = 0.06, run2 = -0.04, run3 = 0.02, run4 = -0.05)
  d$group <- paste(d$injury, d$housing_temp, sep = "_")
  burn <- d$injury == "Burn"
  tn <- d$housing_temp == "TN"
  d$Activity_m <- stats::rgamma(nrow(d), 2, 0.2)
  d$kcal_hr <- 0.45 - 0.12 * tn + ifelse(tn, 0.02, 0.05) * burn +
    0.002 * d$Activity_m + d$animal_offset +
    d$animal_slope * d$exp.day + run_offset[d$run_id] +
    stats::rnorm(nrow(d), 0, 0.02)
  d$h <- NULL
  d$animal_offset <- NULL
  d$animal_slope <- NULL
  d
}

driver_spec <- function(...) {
  utils::modifyList(list(
    outcome = "kcal_hr", subject_var = "subject.id", group_var = "group",
    day_var = "exp.day", time_var = "exp.hour",
    adjustment = c("sex", "exp.day"),
    drivers = c("injury", "housing_temp"),
    mechanisms = "Activity_m", include_general = FALSE
  ), list(...))
}


testthat::test_that("interaction columns carry only the interaction", {

  d <- data.frame(a = rep(c("x", "y"), each = 4),
                  b = rep(c("p", "q"), 4),
                  n = 1:8, k = rep(c("u", "v", "w", "u"), 2))

  out <- metaboTypeR::mt_add_interactions(d, list(c("a", "b")))
  testthat::expect_true("a_x_b" %in% names(out))
  testthat::expect_type(out$a_x_b, "double")
  testthat::expect_setequal(unique(out$a_x_b), c(-1, 1))
  # orthogonal to both main effects in a balanced design
  testthat::expect_equal(sum(out$a_x_b * ifelse(d$a == "x", 1, -1)), 0)
  testthat::expect_equal(sum(out$a_x_b * ifelse(d$b == "p", 1, -1)), 0)

  three <- metaboTypeR::mt_add_interactions(d, "a:k")
  testthat::expect_equal(ncol(three$a_x_k), 2)

  num <- metaboTypeR::mt_add_interactions(d, "a * n")
  testthat::expect_equal(num$a_x_n, ifelse(d$a == "x", 1, -1) *
                           (d$n - mean(d$n)))

  terms <- attr(three, "interaction_terms")
  testthat::expect_equal(terms$Label, "a \u00d7 k")

  testthat::expect_error(metaboTypeR::mt_add_interactions(d, "a:zz"),
                         "zz")
  testthat::expect_error(metaboTypeR::mt_add_interactions(d, "a:a"),
                         "two different")
})


testthat::test_that("an interaction is attributed as its own driver", {

  d <- make_driver_data()
  r <- metaboTypeR::mt_run_driver_workflow(
    d, driver_spec(interactions = list(c("injury", "housing_temp")),
                   run_var = "run_id"))

  p <- metaboTypeR:::app_partitions(r)
  drv <- p[p$Analysis == "driver", ]
  testthat::expect_setequal(drv$Variable, c("injury", "housing_temp",
                                            "injury_x_housing_temp"))
  testthat::expect_true("injury \u00d7 housing_temp" %in% drv$Label)
  testthat::expect_equal(sum(drv$Shapley_R2),
                         r$analysis$attribution$driver$variance_partition$incremental_r2,
                         tolerance = 1e-6)
  testthat::expect_true(all(c("Remaining_pct") %in% names(p)))

  # mechanisms are adjusted for the interaction as well
  testthat::expect_true("injury_x_housing_temp" %in%
                          r$analysis$attribution$mechanism$adjustment_covariates)

  testthat::expect_equal(r$random_effects, "(1 | run_id)")

  # effects: Burn - Sham overall and within each housing level
  e <- r$effects
  inj <- e[e$Variable == "injury", ]
  testthat::expect_equal(inj$Comparison, "Burn - Sham")
  testthat::expect_equal(inj$Estimate, 0.035, tolerance = 0.25)
  within <- e[e$Variable == "injury \u00d7 housing_temp", ]
  testthat::expect_equal(within$Within, c("housing_temp = RT",
                                          "housing_temp = TN"))
  testthat::expect_gt(within$Estimate[1], within$Estimate[2])
  testthat::expect_true("Per_day" %in% names(e))
  testthat::expect_equal(e$Per_day, e$Estimate * 24)
})


testthat::test_that("zero variance components do not break the R2", {

  # Runs that do not differ: the run variance is estimated as
  # zero, which contributes nothing, so the shares match a model
  # without run.
  d <- make_driver_data()
  d$run_id <- rep(paste0("r", 1:3), length.out = nrow(d))
  spec <- driver_spec(mechanisms = character())
  with_run <- metaboTypeR::mt_run_driver_workflow(
    d, utils::modifyList(spec, list(run_var = "run_id")))
  without <- metaboTypeR::mt_run_driver_workflow(d, spec)
  vp <- function(r) r$analysis$attribution$driver$variance_partition
  testthat::expect_equal(vp(with_run)$incremental_r2,
                         vp(without)$incremental_r2, tolerance = 1e-3)

  # No day-to-day differences between animals
  flat <- metaboTypeR::mt_run_driver_workflow(
    make_driver_data(slope_sd = 0), spec)
  testthat::expect_equal(nrow(flat$effects), 2)
  testthat::expect_gt(vp(flat)$incremental_r2, 0.3)

  two <- d
  two$run_id <- rep(c("a", "b"), length.out = nrow(d))
  r2 <- metaboTypeR::mt_run_driver_workflow(
    two, utils::modifyList(spec, list(run_var = "run_id")))
  testthat::expect_match(r2$notes, "3 or more are needed", all = FALSE)
})


testthat::test_that("R2 is computed when a variance component is zero", {

  d <- make_driver_data(slope_sd = 0)
  m <- suppressMessages(lme4::lmer(
    kcal_hr ~ sex + exp.day + (1 + exp.day | subject.id), d, REML = FALSE))
  m0 <- suppressMessages(lme4::lmer(
    kcal_hr ~ sex + exp.day + (1 | subject.id), d, REML = FALSE))
  testthat::expect_lt(abs(metaboTypeR:::calculate_model_r2(m) -
                            metaboTypeR:::calculate_model_r2(m0)), 0.01)
})


testthat::test_that("interaction variables must be in the model", {

  testthat::expect_error(
    metaboTypeR::mt_run_driver_workflow(
      make_driver_data(),
      driver_spec(drivers = "injury", interactions = "injury:housing_temp")),
    "must be drivers or adjustment"
  )
})


testthat::test_that("adjusting for a factor leaves the others' shares", {

  d <- make_driver_data()
  r <- metaboTypeR::mt_run_driver_workflow(
    d, driver_spec(adjustment = c("sex", "exp.day", "housing_temp"),
                   drivers = "injury",
                   interactions = "injury:housing_temp"))

  p <- metaboTypeR:::app_partitions(r)
  testthat::expect_setequal(p$Variable[p$Analysis == "driver"],
                            c("injury", "injury_x_housing_temp"))
  testthat::expect_false("housing_temp" %in% p$Variable)
})


testthat::test_that("split analyses run within each level", {

  d <- make_driver_data()
  r <- metaboTypeR::mt_run_driver_workflow(
    d, driver_spec(split_by = "housing_temp",
                   interactions = "injury:housing_temp"))

  testthat::expect_s3_class(r, "metabo_app_split")
  testthat::expect_equal(names(r$results),
                         c("housing_temp = RT", "housing_temp = TN"))
  testthat::expect_match(r$notes, "constant within each part")

  rt <- r$results[["housing_temp = RT"]]
  testthat::expect_equal(rt$spec$drivers, "injury")
  testthat::expect_equal(length(rt$spec$interactions), 0)
  testthat::expect_equal(rt$n_subjects, 12)

  inj <- vapply(r$results, function(x) {
    x$effects$Estimate[x$effects$Variable == "injury"]
  }, numeric(1))
  testthat::expect_gt(inj[["housing_temp = RT"]], inj[["housing_temp = TN"]])

  both <- metaboTypeR:::app_driver_export(r, metaboTypeR:::app_partitions)
  testthat::expect_setequal(unique(both$Part),
                            c("housing_temp = RT", "housing_temp = TN"))
})


testthat::test_that("bootstrap gives intervals around the shares", {

  d <- make_driver_data()
  d <- d[d$exp.day <= 2, ]
  r <- metaboTypeR::mt_run_driver_workflow(
    d, driver_spec(mechanisms = character(), bootstrap = 4, seed = 2))

  ci <- r$bootstrap$intervals
  testthat::expect_equal(nrow(ci), 2)
  testthat::expect_true(all(ci$R2_lower <= ci$R2_upper))
  p <- metaboTypeR:::app_partitions(r)
  testthat::expect_true(all(c("Percent_lower", "Percent_upper") %in%
                              names(p)))
})


testthat::test_that("headline flags a dominant driver with others significant", {

  d <- make_driver_data()
  r <- metaboTypeR::mt_run_driver_workflow(d,
                                           driver_spec(run_var = "run_id"))
  h <- metaboTypeR:::app_headline(r)
  testthat::expect_match(h, "not whether its effect is real", all = FALSE)
  testthat::expect_match(h, "move it to 'Adjust for'", all = FALSE)
})
