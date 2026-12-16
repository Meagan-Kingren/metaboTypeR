# ============================================================
# test-app-import.R
# metaboTypeR
#
# Tests for importing and aligning macro files from several
# runs (mt_import_runs) and for the Import & align tab.
# Uses simulated macro output only.
# ============================================================


# Two runs recorded on different dates, hourly bins at :30,
# timestamps in the macro's m/d/yy H:MM format.

make_macro_run <- function(first_time, animals, hours = 60,
                           seed = 1) {

  set.seed(seed)

  times <- as.POSIXct(first_time, tz = "UTC") +
    3600 * (seq_len(hours) - 1)

  do.call(rbind, lapply(animals, function(a) {
    food <- cumsum(stats::runif(hours, 0, 0.3))
    data.frame(
      DateTime = format(times, "%m/%d/%y %H:%M"),
      Animal = a,
      kcal_hr_M = stats::rnorm(hours, 0.45, 0.04),
      RER_M = stats::runif(hours, 0.75, 0.95),
      FoodInA_M = food,
      WaterInA_M = cumsum(stats::runif(hours, 0, 0.3)),
      BodyMass_Mnz = stats::rnorm(hours, 25, 0.1),
      PedMeters_M = cumsum(stats::runif(hours, 0, 40)),
      AllMeters_M = cumsum(stats::runif(hours, 0, 50)),
      stringsAsFactors = FALSE
    )
  }))
}

import_fixture <- function() {
  list(
    "TS_run1.csv" = make_macro_run("2023-06-26 14:30:00",
                                   c("1_1", "1_2", "1_3"), seed = 1),
    "TS_run2.csv" = make_macro_run("2023-08-02 10:30:00",
                                   c("2_1", "2_2", "2_3"), seed = 2)
  )
}

import_runs_table <- function(...) {
  tab <- data.frame(
    file = c("TS_run1.csv", "TS_run2.csv"),
    run_id = c("run1", "run2"),
    datetime_col = c("DateTime", "DateTime"),
    start_time = c("2023-06-27 07:30:00", "2023-08-03 07:30"),
    stringsAsFactors = FALSE
  )
  utils::modifyList(tab, list(...))
}

import_cfg <- metaboTypeR::metabo_config(lights_on = 7, lights_off = 19)

import_metadata <- function() {
  data.frame(
    Animal = c("1_1", "1_2", "1_3", "2_1", "2_2", "2_3"),
    subject.id = c("A1", "A2", "A3", "B1", "B2", "B3"),
    injury = c("Sham", "Burn", "SB", "Sham", "Burn", "SB"),
    sex = c("M", "F", "M", "F", "M", "F"),
    stringsAsFactors = FALSE
  )
}


testthat::test_that("runs recorded on different dates share one timeline", {

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    window_hours = c(0, NA), qc = FALSE, config = import_cfg
  )

  d <- imp$data

  testthat::expect_s3_class(imp, "metabo_import")
  testthat::expect_true(all(c("exp.min", "exp.hour", "exp.day") %in%
                              names(d)))

  # Both runs start at hour 0 although they are six weeks apart.
  first <- tapply(d$exp.hour, d$run_id, min)
  testthat::expect_equal(as.numeric(first), c(0, 0))

  testthat::expect_equal(d$exp.min, d$exp.hour * 60)
  testthat::expect_equal(d$exp.day, floor(d$exp.hour / 24) + 1)

  # 60 hourly rows per animal. Run 1 records from 14:30 the day
  # before its 07:30 start (17 h early, 43 h kept); run 2 from
  # 10:30 the day before (21 h early, 39 h kept).
  testthat::expect_equal(as.numeric(table(d$run_id)), c(43, 39) * 3)

  testthat::expect_equal(imp$runs$Before_window, c(17, 21) * 3)
})


testthat::test_that("start times are accepted in several formats", {

  for (fmt in c("2023-06-27 07:30:00", "2023-06-27 07:30",
                "6/27/23 7:30", "2023/06/27 07:30")) {
    imp <- metaboTypeR::mt_import_runs(
      import_fixture(),
      import_runs_table(start_time = c(fmt, "2023-08-03 07:30")),
      qc = FALSE, config = import_cfg
    )
    testthat::expect_equal(min(imp$data$exp.hour), 0, info = fmt)
  }
})


testthat::test_that("each file can use its own timestamp column", {

  files <- import_fixture()
  names(files[[2]])[names(files[[2]]) == "DateTime"] <- "Date Time"

  imp <- metaboTypeR::mt_import_runs(
    files,
    import_runs_table(datetime_col = c("DateTime", "Date Time")),
    qc = FALSE, config = import_cfg
  )

  testthat::expect_equal(length(unique(imp$data$run_id)), 2L)
  testthat::expect_false(anyNA(imp$data$DateTime))
})


testthat::test_that("window, metadata and exclusions are applied", {

  meta <- import_metadata()[-6, ]

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    window_hours = c(0, 24),
    metadata = meta,
    exclude_col = "injury", exclude_values = "SB",
    exclude_animals = "2_1",
    qc = FALSE, config = import_cfg
  )

  d <- imp$data

  testthat::expect_true(all(d$exp.hour >= 0 & d$exp.hour < 24))
  # 2_3 has no metadata row, so it has no injury value and is
  # not removed by the injury exclusion.
  testthat::expect_setequal(unique(d$Animal),
                            c("1_1", "1_2", "2_2", "2_3"))
  testthat::expect_setequal(imp$excluded_animals, c("1_3", "2_1"))
  testthat::expect_equal(d$subject.id[d$Animal == "1_1"][1], "A1")
  testthat::expect_match(imp$notes, "no metadata row", all = FALSE)
  testthat::expect_equal(
    unname(imp$steps[c("in_window", "after_exclusions")]),
    c(24 * 6, 24 * 4)
  )
})


testthat::test_that("without metadata the animal column identifies subjects", {

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(), qc = FALSE, config = import_cfg
  )

  testthat::expect_identical(imp$data$subject.id, imp$data$Animal)
  testthat::expect_match(imp$notes, "No subject.id", all = FALSE)
})


testthat::test_that("blank and unreadable timestamps are reported", {

  files <- import_fixture()
  files[[1]]$DateTime[c(5, 6)] <- ""
  files[[1]]$DateTime[7] <- "not a time"

  imp <- metaboTypeR::mt_import_runs(
    files, import_runs_table(), qc = FALSE, config = import_cfg
  )

  testthat::expect_match(imp$notes, "2 row\\(s\\) with a blank",
                         all = FALSE)
  testthat::expect_match(imp$notes, "1 timestamp\\(s\\) could not be read",
                         all = FALSE)
  testthat::expect_equal(unname(imp$steps["aligned"]),
                         unname(imp$steps["imported"]) - 3)
})


testthat::test_that("QC matches run_qc() and logs every module", {

  cfg <- metaboTypeR::metabo_config(lights_on = 7, lights_off = 19,
                                    max_food_event = 0.25)

  with_qc <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    metadata = import_metadata(), config = cfg
  )

  without_qc <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    metadata = import_metadata(), qc = FALSE, config = cfg
  )

  reference <- as.data.frame(suppressMessages(
    metaboTypeR::run_qc(without_qc$data, cfg)))
  reference <- reference[order(reference$run_id, reference$Animal,
                               reference$exp.min), names(with_qc$data)]
  rownames(reference) <- NULL

  testthat::expect_equal(reference, with_qc$data,
                         ignore_attr = TRUE)

  testthat::expect_setequal(
    with_qc$qc_log$variable,
    c("RER", "Food", "Water", "BodyMass", "PedMeters", "AllMeters")
  )
  testthat::expect_gt(
    with_qc$qc_log$rows_removed[with_qc$qc_log$variable == "Food"], 0
  )
  testthat::expect_true(all(c("Food_event", "Food_QC", "LightDark") %in%
                              names(with_qc$data)))
})


testthat::test_that("config is required", {

  testthat::expect_error(
    metaboTypeR::mt_import_runs(import_fixture(), import_runs_table()),
    "metabo_config"
  )
})


testthat::test_that("setup errors are clear", {

  files <- import_fixture()
  run_import <- function(runs, ...) {
    metaboTypeR::mt_import_runs(files, runs, qc = FALSE, config = import_cfg, ...)
  }

  testthat::expect_error(
    run_import(import_runs_table()[1, ]), "No start time given"
  )
  testthat::expect_error(
    run_import(import_runs_table(start_time = c("soon", "later"))),
    "Could not read the start time"
  )
  testthat::expect_error(
    run_import(import_runs_table(run_id = c("a", "a"))), "unique"
  )
  testthat::expect_error(
    run_import(import_runs_table(datetime_col = c("Time", "DateTime"))),
    "Column 'Time' not found"
  )
  testthat::expect_error(
    run_import(import_runs_table(), window_hours = c(1000, NA)),
    "No rows fall inside"
  )
  testthat::expect_error(
    run_import(import_runs_table(), animal_col = "Cage"),
    "Animal column 'Cage'"
  )
})


testthat::test_that("timestamp column guessing and file reading work", {

  d <- import_fixture()[[1]]
  testthat::expect_equal(metaboTypeR:::app_guess_datetime_col(d),
                         "DateTime")

  names(d)[1] <- "When"
  testthat::expect_equal(metaboTypeR:::app_guess_datetime_col(d), "When")

  path <- tempfile(fileext = ".csv")
  utils::write.csv(import_fixture()[[1]], path, row.names = FALSE)
  read_back <- metaboTypeR:::app_read_macro(path, "x.csv")
  testthat::expect_equal(nrow(read_back), 180L)
  testthat::expect_true("Animal" %in% names(read_back))
})


testthat::test_that("timeline plot builds", {

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(), qc = FALSE, config = import_cfg
  )

  testthat::expect_s3_class(
    metaboTypeR:::app_plot_timeline(imp$data, "kcal_hr_M", "run_id"),
    "ggplot"
  )
  testthat::expect_null(
    metaboTypeR:::app_plot_timeline(imp$data, "missing", "run_id")
  )
})


testthat::test_that("import tab aligns uploads and hands them to the Data tab", {

  dir <- tempfile()
  dir.create(dir)
  files <- import_fixture()
  paths <- file.path(dir, names(files))
  for (i in seq_along(files)) {
    utils::write.csv(files[[i]], paths[i], row.names = FALSE)
  }

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      macro_files = data.frame(name = names(files), size = 1,
                               type = "text/csv", datapath = paths,
                               stringsAsFactors = FALSE),
      imp_animal_col = "Animal",
      run_label_1 = "run1", run_dt_1 = "DateTime",
      run_start_1 = "2023-06-27 07:30",
      run_label_2 = "run2", run_dt_2 = "DateTime",
      run_start_2 = "2023-08-03 07:30",
      win_start = 0, win_end = NA,
      meta_id_col = "", excl_col = "",
      excl_values = NULL, excl_animals = NULL,
      do_qc = TRUE, lights_on = 7, lights_off = 19,
      rer_min = 0.6, rer_max = 1.2, max_food_event = 1,
      max_water_event = 1, max_bodymass = 50,
      bodymass_deviation = 0.05
    )

    session$setInputs(build = 1)

    testthat::expect_s3_class(imported(), "metabo_import")
    testthat::expect_equal(nrow(imported()$runs), 2L)

    session$setInputs(source = "imported")
    testthat::expect_equal(nrow(current_data()), nrow(imported()$data))
  })
})


# ------------------------------------------------------------
# Circadian summaries
# ------------------------------------------------------------

# Circadian table the macro would write for the fixture files:
# days counted from each file's first lights-on-to-lights-on
# day, N = dark, N.5 = light, Avg_EE = mean of the phase.

import_circadian <- function(lights_on = 7, lights_off = 19) {

  meta <- import_metadata()

  do.call(rbind, lapply(import_fixture(), function(d) {
    t <- as.POSIXct(d$DateTime, format = "%m/%d/%y %H:%M", tz = "UTC")
    h <- as.numeric(format(t, "%H", tz = "UTC"))
    light <- as.integer(h >= lights_on & h < lights_off)
    pdate <- as.Date(t - lights_on * 3600, tz = "UTC")
    day <- as.numeric(pdate - min(pdate)) + 1
    sid <- meta$subject.id[match(d$Animal, meta$Animal)]
    a <- stats::aggregate(d$kcal_hr_M,
                          list(Animal = sid, day = day, Cycle = light),
                          mean)
    data.frame(Day = a$day + 0.5 * a$Cycle, Cycle = a$Cycle,
               Animal = a$Animal, Avg_EE = a$x, Tot_EE = 12 * a$x,
               Sex = "M", stringsAsFactors = FALSE)
  }))
}


testthat::test_that("circadian summaries merge with start-time renumbering", {

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    metadata = import_metadata(), qc = FALSE, config = import_cfg,
    circadian = import_circadian()
  )

  d <- imp$data

  testthat::expect_true(all(c("Avg_EE", "Tot_EE", "exp.phase_day",
                              "Cycle", "file_start") %in% names(d)))

  # Fixture runs start the day after their files begin.
  testthat::expect_equal(imp$circadian_offsets$offset_days, c(1, 1))

  agr <- imp$circadian_agreement
  testthat::expect_equal(agr$Run, c("run1", "run2"))
  testthat::expect_true(all(agr$Agree_pct == 100))
  testthat::expect_true(all(agr$Correlation > 0.99))

  # Phase means of the merged data equal the circadian values.
  full <- stats::ave(d$kcal_hr_M,
                     paste(d$subject.id, d$exp.phase_day, d$Cycle),
                     FUN = length) == 12
  pm <- stats::aggregate(
    cbind(kcal_hr_M, Avg_EE) ~ subject.id + exp.phase_day + Cycle,
    data = d[full, ], FUN = mean
  )
  testthat::expect_equal(pm$Avg_EE, pm$kcal_hr_M, tolerance = 1e-10)
})


testthat::test_that("circadian merge is right after trimming and QC", {

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    window_hours = c(0, 24),
    metadata = import_metadata(), config = import_cfg,
    circadian = import_circadian()
  )

  testthat::expect_equal(imp$circadian_offsets$offset_days, c(1, 1))
  testthat::expect_true(all(imp$circadian_agreement$Agree_pct == 100))
  testthat::expect_true(all(imp$data$exp.phase_day == 1))
})


testthat::test_that("circadian problems are reported clearly", {

  # Without metadata, subject.id is the cage ID and nothing matches.
  testthat::expect_error(
    metaboTypeR::mt_import_runs(
      import_fixture(), import_runs_table(), qc = FALSE,
      config = import_cfg, circadian = import_circadian()
    ),
    "No animal in the circadian file matches"
  )

  circ <- import_circadian()
  names(circ)[names(circ) == "Cycle"] <- "Phase"
  testthat::expect_error(
    metaboTypeR::mt_import_runs(
      import_fixture(), import_runs_table(),
      metadata = import_metadata(), qc = FALSE, config = import_cfg,
      circadian = circ
    ),
    "no column\\(s\\): Cycle"
  )

  # Animals with no circadian rows are listed.
  circ <- import_circadian()
  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    metadata = import_metadata(), qc = FALSE, config = import_cfg,
    circadian = circ[circ$Animal != "B3", ]
  )
  testthat::expect_match(imp$notes, "1 animal\\(s\\) have no rows in the circadian",
                         all = FALSE)
})


testthat::test_that("agreement flags a merge that is a day off", {

  imp <- metaboTypeR::mt_import_runs(
    import_fixture(), import_runs_table(),
    metadata = import_metadata(), qc = FALSE, config = import_cfg,
    circadian = import_circadian()
  )

  shifted <- imp$data
  shifted$Avg_EE <- stats::ave(
    shifted$Avg_EE, shifted$subject.id, shifted$Cycle,
    FUN = function(x) c(x[-(1:24)], rep(NA, min(24, length(x))))
  )
  shifted$kcal_hr_M <- shifted$kcal_hr_M *
    (1 + 0.5 * (shifted$exp.phase_day %% 2))

  agr <- metaboTypeR::mt_circadian_agreement(shifted)
  testthat::expect_true(all(agr$Agree_pct < 90))

  testthat::expect_error(
    metaboTypeR::mt_circadian_agreement(imp$data[, c("run_id", "Avg_EE")]),
    "Run merge_circadian"
  )
})


testthat::test_that("import tab merges an uploaded circadian file", {

  dir <- tempfile()
  dir.create(dir)
  files <- import_fixture()
  paths <- file.path(dir, names(files))
  for (i in seq_along(files)) {
    utils::write.csv(files[[i]], paths[i], row.names = FALSE)
  }
  meta_path <- file.path(dir, "meta.csv")
  utils::write.csv(import_metadata(), meta_path, row.names = FALSE)
  circ_path <- file.path(dir, "circ.csv")
  utils::write.csv(import_circadian(), circ_path, row.names = FALSE)

  upload <- function(path) {
    data.frame(name = basename(path), size = 1, type = "text/csv",
               datapath = path, stringsAsFactors = FALSE)
  }

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      macro_files = data.frame(name = names(files), size = 1,
                               type = "text/csv", datapath = paths,
                               stringsAsFactors = FALSE),
      metadata_file = upload(meta_path),
      circadian_file = upload(circ_path),
      imp_animal_col = "Animal", meta_id_col = "Animal",
      circ_id_col = "Animal", circ_day_col = "Day",
      circ_cycle_col = "Cycle",
      run_label_1 = "run1", run_dt_1 = "DateTime",
      run_start_1 = "2023-06-27 07:30",
      run_label_2 = "run2", run_dt_2 = "DateTime",
      run_start_2 = "2023-08-03 07:30",
      win_start = 0, win_end = NA, excl_col = "",
      excl_values = NULL, excl_animals = NULL,
      do_qc = FALSE, lights_on = 7, lights_off = 19,
      rer_min = 0.6, rer_max = 1.2, max_food_event = 1,
      max_water_event = 1, max_bodymass = 50,
      bodymass_deviation = 0.05
    )

    session$setInputs(build = 1)

    testthat::expect_s3_class(imported(), "metabo_import")
    testthat::expect_true("Avg_EE" %in% names(imported()$data))
    testthat::expect_true(
      all(imported()$circadian_agreement$Agree_pct == 100))
  })
})


# ------------------------------------------------------------
# Diet
# ------------------------------------------------------------

testthat::test_that("diet panel assigns kcal/g per group and is required", {

  dir <- tempfile()
  dir.create(dir)
  files <- import_fixture()
  paths <- file.path(dir, names(files))
  for (i in seq_along(files)) {
    utils::write.csv(files[[i]], paths[i], row.names = FALSE)
  }
  meta_path <- file.path(dir, "meta.csv")
  utils::write.csv(import_metadata(), meta_path, row.names = FALSE)

  shiny::testServer(metaboTypeR:::app_server, {

    session$setInputs(
      macro_files = data.frame(name = names(files), size = 1,
                               type = "text/csv", datapath = paths,
                               stringsAsFactors = FALSE),
      metadata_file = data.frame(name = "meta.csv", size = 1,
                                 type = "text/csv", datapath = meta_path,
                                 stringsAsFactors = FALSE),
      imp_animal_col = "Animal", meta_id_col = "Animal",
      run_label_1 = "run1", run_dt_1 = "DateTime",
      run_start_1 = "2023-06-27 07:30",
      run_label_2 = "run2", run_dt_2 = "DateTime",
      run_start_2 = "2023-08-03 07:30",
      win_start = 0, win_end = NA,
      excl_col = "injury", excl_values = "SB", excl_animals = NULL,
      do_qc = FALSE, lights_on = 7, lights_off = 19,
      rer_min = 0.6, rer_max = 1.2, max_food_event = 1,
      max_water_event = 1, max_bodymass = 50,
      bodymass_deviation = 0.05,
      diet_mode = "by_group", diet_by = "injury"
    )

    # excluded groups get no input
    ui <- paste(as.character(output$diet_levels$html), collapse = "")
    testthat::expect_match(ui, "Burn")
    testthat::expect_match(ui, "Sham")
    testthat::expect_false(grepl(">SB<", ui))

    # a missing value stops the import with a clear message
    session$setInputs(diet_kcal_1 = 4.5, build = 1)
    testthat::expect_null(imported())
    testthat::expect_match(paste(unlist(output$import_results), collapse = " "),
                           "Sham")

    session$setInputs(diet_kcal_2 = 3.1, build = 2)
    d <- imported()$data
    testthat::expect_equal(unique(d$Diet_kcal_per_g[d$injury == "Burn"]),
                           4.5)
    testthat::expect_equal(unique(d$Diet_kcal_per_g[d$injury == "Sham"]),
                           3.1)

    session$setInputs(diet_mode = "one", diet_kcal = 3.4, build = 3)
    testthat::expect_true(all(imported()$data$Diet_kcal_per_g == 3.4))
  })
})
