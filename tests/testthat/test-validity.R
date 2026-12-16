# ============================================================
# test-validity.R
# metaboTypeR
#
# Lean/fat mass covariates (ANCOVA), run as a random effect,
# the equal-slopes check, and body composition import.
# Simulated data with known effects.
# ============================================================


# Phase-level table: 24 animals in 4 runs, light/dark over 4 days.
# EE = 0.30 + 0.02 * Burn + slope * (lean - 20) + run offset + noise.
# Injury is balanced within each run.

make_validity_table <- function(run_sd = 0.05, slopes = c(0.01, 0.01),
                                seed = 21, housing_by_run = FALSE) {

  set.seed(seed)
  animals <- data.frame(
    subject.id = sprintf("S%02d", 1:24),
    run_id = rep(paste0("run", 1:4), each = 6),
    injury = rep(c("Sham", "Burn"), 12),
    LeanMass_g = round(stats::rnorm(24, 20, 2), 2),
    FatMass_g = round(stats::rnorm(24, 3, 0.6), 2),
    stringsAsFactors = FALSE
  )
  animals$housing_temp <- if (housing_by_run) {
    ifelse(animals$run_id %in% c("run1", "run2"), "RT", "TN")
  } else rep(c("RT", "RT", "TN", "TN"), 6)
  run_offset <- stats::setNames(stats::rnorm(4, 0, run_sd),
                                paste0("run", 1:4))
  animals$u <- stats::rnorm(24, 0, 0.01)

  d <- merge(animals, expand.grid(exp.phase_day = 1:4, Cycle = c(1L, 0L)),
             by = NULL)
  burn <- d$injury == "Burn"
  slope <- ifelse(burn, slopes[2], slopes[1])
  d$EE <- 0.30 + 0.02 * burn + slope * (d$LeanMass_g - 20) +
    0.03 * (d$Cycle == 0) + run_offset[d$run_id] + d$u +
    stats::rnorm(nrow(d), 0, 0.005)
  d$Phase <- factor(ifelse(d$Cycle == 1, "Light", "Dark"),
                    levels = c("Light", "Dark"))
  d$Full <- TRUE
  d$Hours <- 12
  d$u <- NULL

  catalog <- metaboTypeR::mt_outcome_catalog()
  catalog <- catalog[catalog$key == "EE", ]
  structure(d, catalog = catalog,
            animal_vars = c("injury", "housing_temp"),
            animal_covariates = c("LeanMass_g", "FatMass_g"),
            subject_var = "subject.id",
            class = c("metabo_phase_table", "data.frame"))
}


testthat::test_that("energy outcomes adjust for lean mass by default", {

  tab <- make_validity_table()

  r <- metaboTypeR::mt_compare_outcome(tab, "EE", "injury")

  testthat::expect_equal(r$covariates$Column, "LeanMass_g")
  testthat::expect_equal(r$covariates$Slope, 0.01, tolerance = 0.1)
  testthat::expect_equal(r$covariates$Mean, mean(tab$LeanMass_g))
  testthat::expect_true("Lean mass" %in% r$anova$Effect)
  testthat::expect_equal(r$body_mass$column, "LeanMass_g")

  both <- metaboTypeR::mt_compare_outcome(
    tab, "EE", "injury", covariates = c("LeanMass_g", "FatMass_g"))
  testthat::expect_equal(both$covariates$Label, c("Lean mass", "Fat mass"))
  testthat::expect_equal(both$covariates$Slope[2], 0, tolerance = 0.01)

  none <- metaboTypeR::mt_compare_outcome(tab, "EE", "injury",
                                          covariates = character())
  testthat::expect_equal(nrow(none$covariates), 0L)
  testthat::expect_null(none$slope_check)

  testthat::expect_error(
    metaboTypeR::mt_compare_outcome(tab, "EE", "injury",
                                    covariates = "DEXA_lean"),
    "Covariate column\\(s\\) not found: DEXA_lean")
})


testthat::test_that("run enters as a random effect and sharpens group effects", {

  tab <- make_validity_table(run_sd = 0.05)

  with_run <- metaboTypeR::mt_compare_outcome(tab, "EE", "injury")
  no_run <- metaboTypeR::mt_compare_outcome(tab, "EE", "injury",
                                            run_effect = FALSE)

  testthat::expect_true(with_run$run_effect)
  testthat::expect_false(no_run$run_effect)
  testthat::expect_match(with_run$formula, "\\(1 \\| \\.run\\)")

  se <- function(r) r$contrasts$SE[r$contrasts$Phase == "Light"]
  testthat::expect_lt(se(with_run), se(no_run))
  testthat::expect_equal(
    with_run$contrasts$estimate[with_run$contrasts$Phase == "Light"],
    0.02, tolerance = 0.25)   # Burn - Sham
})


testthat::test_that("run is dropped when runs do not differ", {

  tab <- make_validity_table(run_sd = 0)

  r <- metaboTypeR::mt_compare_outcome(tab, "EE", "injury")

  testthat::expect_false(r$run_effect)
  testthat::expect_match(r$notes, "Run was dropped", all = FALSE)
})


testthat::test_that("confounding of a factor with run is reported", {

  tab <- make_validity_table(housing_by_run = TRUE)

  r <- metaboTypeR::mt_compare_outcome(tab, "EE", c("injury", "housing_temp"))

  testthat::expect_match(
    r$notes, "Each run contains only one level of 'housing_temp'",
    all = FALSE)

  two <- tab[tab$run_id %in% c("run1", "run3"), ]
  attributes(two)[c("catalog", "animal_vars", "subject_var")] <-
    attributes(tab)[c("catalog", "animal_vars", "subject_var")]
  r2 <- metaboTypeR::mt_compare_outcome(two, "EE", "injury")
  testthat::expect_false(r2$run_effect)
  testthat::expect_match(r2$notes, "Only 2 runs", all = FALSE)
})


testthat::test_that("the equal-slopes check detects different slopes", {

  same <- metaboTypeR::mt_compare_outcome(make_validity_table(), "EE",
                                          "injury")
  testthat::expect_true(all(same$slope_check$Equal_slopes))
  testthat::expect_false(any(grepl("slope of", same$notes)))

  diff <- metaboTypeR::mt_compare_outcome(
    make_validity_table(slopes = c(0, 0.03)), "EE", "injury")
  testthat::expect_false(diff$slope_check$Equal_slopes)
  testthat::expect_lt(diff$slope_check$p, 0.001)
  testthat::expect_match(diff$notes, "slope of Lean mass differs",
                         all = FALSE)
})


testthat::test_that("trajectories use the same covariate and run handling", {

  tab <- make_validity_table()
  daily <- metaboTypeR::mt_daily_table(tab)

  r <- metaboTypeR::mt_compare_trajectory(daily, "EE", "injury",
                                          time = "factor")
  testthat::expect_equal(r$covariates$Column, "LeanMass_g")
  testthat::expect_true(r$run_effect)
  testthat::expect_false(is.null(r$slope_check))
  testthat::expect_match(
    metaboTypeR:::readable_trajectory_formula(r, "subject.id"),
    "LeanMass_g \\+ \\(1 \\+ day \\| subject.id\\) \\+ \\(1 \\| run\\)|LeanMass_g \\+ \\(1 \\| subject.id\\) \\+ \\(1 \\| run\\)")
})


testthat::test_that("column names with dots survive the formula display", {

  tab <- make_validity_table()
  tab$body.mass <- tab$LeanMass_g * 1.2
  attr(tab, "animal_covariates") <- c(attr(tab, "animal_covariates"),
                                      "body.mass")

  r <- metaboTypeR::mt_compare_outcome(tab, "EE", "injury",
                                       covariates = "body.mass")
  f <- metaboTypeR:::readable_formula(r, "subject.id")
  testthat::expect_match(f, "\\+ body.mass \\+")
  testthat::expect_false(grepl("bodybody", f))
  testthat::expect_true("body.mass" %in% r$anova$Effect)
})


testthat::test_that("body composition is matched and checked", {

  data <- data.frame(Animal = rep(c("1_1", "1_2", "1_3"), each = 2),
                     subject.id = rep(c("101", "102", "103"), each = 2),
                     kcal_hr_M = 0.3, stringsAsFactors = FALSE)

  by_cage <- data.frame(Animal = c("1_1", "1_2", "1_3"),
                        `Lean Mass (g)` = c(20, 21, 22),
                        `Fat Mass (g)` = c(3, 4, 5), check.names = FALSE)
  out <- metaboTypeR::mt_add_body_composition(data, by_cage)
  testthat::expect_equal(out$LeanMass_g, rep(c(20, 21, 22), each = 2))
  testthat::expect_equal(out$FatMass_g, rep(c(3, 4, 5), each = 2))

  by_id <- data.frame(mouse = c("101", "102"), lean_g = c(19, 23))
  out2 <- metaboTypeR::mt_add_body_composition(data, by_id, id_col = "mouse")
  testthat::expect_equal(out2$LeanMass_g, c(19, 19, 23, 23, NA, NA))
  testthat::expect_false("FatMass_g" %in% names(out2))
  notes <- attr(out2, "body_composition_notes")
  testthat::expect_match(notes, "matched on subject.id", all = FALSE)
  testthat::expect_match(notes, "1 animal\\(s\\) have no body composition",
                         all = FALSE)

  mg <- data.frame(Animal = c("1_1", "1_2", "1_3"),
                   lean_mass = c(20000, 21000, 22000))
  testthat::expect_match(
    attr(metaboTypeR::mt_add_body_composition(data, mg),
         "body_composition_notes"),
    "outside 5-60 g", all = FALSE)

  testthat::expect_error(
    metaboTypeR::mt_add_body_composition(
      data, rbind(by_cage, by_cage[1, ])), "more than one row")
  testthat::expect_error(
    metaboTypeR::mt_add_body_composition(
      data, data.frame(Animal = "1_1", weight = 25)), "No lean or fat mass")
  # a wrong ID column falls back to the column that matches
  guessed <- metaboTypeR::mt_add_body_composition(data, by_cage,
                                                  id_col = "Mouse")
  testthat::expect_equal(guessed$LeanMass_g, out$LeanMass_g)
  testthat::expect_match(attr(guessed, "body_composition_notes"),
                         "using column 'Animal'", all = FALSE)
  testthat::expect_error(
    metaboTypeR::mt_add_body_composition(
      data, data.frame(Mouse = c("x", "y"), lean_g = 1:2)),
    "matches the animal IDs")
})


testthat::test_that("DEXA exports with two header rows are read", {

  path <- tempfile(fileext = ".csv")
  writeLines(c(
    ",,,Body Mass,,% Fat,,Fat (g),,Lean (g),",
    "Animal #,Sex,Group,Pre,Post,Pre,Post,Pre,Post,Pre,Post",
    "3414,M,Sham,18.8,22.0,16.3,15.9,3.03,3.45,15.5,18.2",
    "3425,M,Sham,26.9,30.5,16.5,16.8,4.37,5.06,22.2,25.1",
    ",,,,,,,,,,"
  ), path)

  bc <- metaboTypeR::mt_read_body_composition(path)
  testthat::expect_equal(nrow(bc), 2)
  testthat::expect_equal(names(bc)[1:5], c("Animal #", "Sex", "Group",
                                           "Body Mass Pre",
                                           "Body Mass Post"))
  testthat::expect_true(all(c("Lean (g) Pre", "Fat (g) Post") %in%
                              names(bc)))
  testthat::expect_equal(attr(bc, "timepoints"), c("Pre", "Post"))
  testthat::expect_type(bc$`Lean (g) Pre`, "double")

  # grams, not percentages, and the baseline timepoint
  g <- metaboTypeR:::guess_body_composition_cols(bc)
  testthat::expect_equal(unname(g), c("Lean (g) Pre", "Fat (g) Pre"))
  g2 <- metaboTypeR:::guess_body_composition_cols(bc, timepoint = "Post")
  testthat::expect_equal(unname(g2), c("Lean (g) Post", "Fat (g) Post"))

  # linked to subject.id through "Animal #"
  data <- data.frame(Animal = c("1_1", "1_1", "1_5"),
                     subject.id = c("3414", "3414", "3425"))
  out <- metaboTypeR::mt_add_body_composition(data, bc,
                                              id_col = "Animal #")
  testthat::expect_equal(out$LeanMass_g, c(15.5, 15.5, 22.2))
  testthat::expect_equal(out$FatMass_g, c(3.03, 3.03, 4.37))

  # a single header row is read as it is
  path2 <- tempfile(fileext = ".csv")
  writeLines(c("Animal,lean_g,fat_g", "1_1,20,3", "1_2,21,4"), path2)
  bc2 <- metaboTypeR::mt_read_body_composition(path2)
  testthat::expect_equal(names(bc2), c("Animal", "lean_g", "fat_g"))
  testthat::expect_equal(bc2$lean_g, c(20, 21))
})


testthat::test_that("phase tables carry numeric per-animal covariates", {

  start <- as.POSIXct("2023-06-27 07:30:00", tz = "UTC")
  times <- start + 3600 * (0:47)
  hourly <- do.call(rbind, lapply(1:6, function(i) {
    data.frame(DateTime = times, start_time = start, run_id = "run1",
               subject.id = paste0("A", i),
               injury = if (i <= 3) "Sham" else "Burn",
               LeanMass_g = 18 + i, organ.mass = 100 + 2 * i,
               kcal_hr_M = 0.3 + stats::rnorm(48, 0, 0.01),
               stringsAsFactors = FALSE)
  }))

  pt <- metaboTypeR::mt_phase_table(hourly, lights_on = 7, lights_off = 19)
  testthat::expect_setequal(attr(pt, "animal_covariates"),
                            c("LeanMass_g", "organ.mass"))
  testthat::expect_equal(pt$LeanMass_g[pt$subject.id == "A2"][1], 20)

  dt <- metaboTypeR::mt_daily_table(pt)
  testthat::expect_true(all(c("LeanMass_g", "organ.mass") %in% names(dt)))

  ch <- metaboTypeR:::covariate_choices(pt)
  testthat::expect_true(all(c("", "LeanMass_g", "organ.mass") %in% ch))
  testthat::expect_equal(metaboTypeR:::default_covariate(pt, TRUE),
                         "LeanMass_g")
  testthat::expect_equal(metaboTypeR:::default_covariate(pt, FALSE), "")
  testthat::expect_equal(
    metaboTypeR:::parse_covariates("LeanMass_g+FatMass_g"),
    c("LeanMass_g", "FatMass_g"))
})


testthat::test_that("Outcomes tab adjusts for lean mass with run effects", {

  path <- tempfile(fileext = ".rds")
  tab <- make_validity_table()
  hourly <- do.call(rbind, lapply(split(tab, tab$subject.id), function(a) {
    start <- as.POSIXct("2023-06-27 07:30:00", tz = "UTC")
    times <- start + 3600 * (0:95)
    data.frame(DateTime = times, start_time = start,
               run_id = a$run_id[1], subject.id = a$subject.id[1],
               injury = a$injury[1], housing_temp = a$housing_temp[1],
               LeanMass_g = a$LeanMass_g[1],
               kcal_hr_M = mean(a$EE) + stats::rnorm(96, 0, 0.005),
               stringsAsFactors = FALSE)
  }))
  saveRDS(hourly, path)

  shiny::testServer(metaboTypeR:::app_server, {
    session$setInputs(
      source = "upload",
      file = data.frame(name = "lean.rds", size = 1,
                        type = "application/octet-stream",
                        datapath = path, stringsAsFactors = FALSE),
      subject_var = "subject.id", lights_on = 7, lights_off = 19,
      oc_domain = "Energy expenditure", oc_outcome = "EE_hourly",
      oc_level = "phase", oc_factors = "injury", oc_days = c(1, 4),
      oc_cov = "LeanMass_g", oc_day_model = "linear",
      oc_run_effect = TRUE
    )
    session$setInputs(oc_run = 1)
    testthat::expect_match(output$oc_anova, "Lean mass")
  })
})
