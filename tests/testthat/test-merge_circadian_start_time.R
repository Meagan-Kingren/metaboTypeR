# ============================================================
# test-merge_circadian_start_time.R
# metaboTypeR
#
# merge_circadian(method = "start_time"): circadian days are
# numbered by the macro from each file's first timestamp
# (N = dark phase, N.5 = light phase of the Nth
# lights-on-to-lights-on day) and renumbered from each run's
# start time.
# ============================================================


# Hourly data for one run plus the circadian table the macro
# would write for it, built from the documented rule.

make_circ_run <- function(run, file_start, start_time, animals,
                          hours = 96, lights_on = 7, lights_off = 19) {

  t <- as.POSIXct(file_start, tz = "UTC") + 3600 * (seq_len(hours) - 1)

  ts <- do.call(rbind, lapply(seq_along(animals), function(i) {
    data.frame(
      DateTime = t,
      subject.id = animals[i],
      run_id = run,
      start_time = as.POSIXct(start_time, tz = "UTC"),
      kcal_hr_M = 0.3 + 0.05 * i + 0.001 * seq_len(hours),
      stringsAsFactors = FALSE
    )
  }))

  h <- as.numeric(format(ts$DateTime, "%H", tz = "UTC"))
  light <- h >= lights_on & h < lights_off
  pdate <- as.Date(ts$DateTime - lights_on * 3600, tz = "UTC")
  macro_day <- as.numeric(pdate - min(pdate)) + 1

  circ <- stats::aggregate(
    kcal_hr_M ~ subject.id + macro_day + light,
    data = data.frame(subject.id = ts$subject.id, macro_day, light,
                      kcal_hr_M = ts$kcal_hr_M),
    FUN = mean
  )

  circ <- data.frame(
    Day = circ$macro_day + 0.5 * circ$light,
    Cycle = as.integer(circ$light),
    Animal = circ$subject.id,
    Avg_EE = circ$kcal_hr_M,
    Tot_EE = circ$kcal_hr_M * 12,
    stringsAsFactors = FALSE
  )

  list(ts = ts, circ = circ)
}

circ_fixture <- function() {
  # run A: file starts in the afternoon, the day before the start
  a <- make_circ_run("A", "2023-06-26 14:30:00", "2023-06-27 07:30:00",
                     c("a1", "a2"))
  # run B: file starts after midnight, inside a dark phase, two
  # lights-on-to-lights-on days before the start
  b <- make_circ_run("B", "2023-09-12 00:21:00", "2023-09-13 07:50:35",
                     c("b1", "b2"))
  list(ts = rbind(a$ts, b$ts), circ = rbind(a$circ, b$circ))
}

phase_means <- function(m) {
  stats::aggregate(
    cbind(kcal_hr_M, Avg_EE) ~ subject.id + exp.phase_day + Cycle,
    data = m, FUN = mean
  )
}


testthat::test_that("each hour gets the circadian values of its own phase", {

  f <- circ_fixture()

  m <- metaboTypeR::merge_circadian(f$ts, f$circ,
                                    lights_on = 7, lights_off = 19)

  testthat::expect_equal(nrow(m), nrow(f$ts))
  testthat::expect_equal(attr(m, "unmatched_rows"), 0L)

  pm <- phase_means(m)
  testthat::expect_equal(pm$Avg_EE, pm$kcal_hr_M, tolerance = 1e-10)
})


testthat::test_that("offsets come from the file start and the run start", {

  f <- circ_fixture()

  m <- metaboTypeR::merge_circadian(f$ts, f$circ,
                                    lights_on = 7, lights_off = 19)

  off <- attr(m, "circadian_offsets")

  testthat::expect_equal(off$run, c("A", "B"))
  testthat::expect_equal(off$offset_days, c(1, 2))
})


testthat::test_that("phase day 1 contains the start time and no rows are dropped", {

  f <- circ_fixture()

  m <- metaboTypeR::merge_circadian(f$ts, f$circ,
                                    lights_on = 7, lights_off = 19)

  at_start <- m$DateTime == as.POSIXct("2023-06-27 07:30:00", tz = "UTC")
  testthat::expect_true(all(m$exp.phase_day[at_start] == 1))
  testthat::expect_true(all(m$Cycle[at_start] == 1))

  # Rows recorded before the start keep day 0 or earlier.
  before <- m$DateTime < m$start_time
  testthat::expect_true(any(before))
  testthat::expect_true(all(m$exp.phase_day[before] <= 1))
  testthat::expect_true(min(m$exp.phase_day[m$run_id == "B"]) == -1)

  # A night crossing midnight keeps the day it started on.
  late <- m$run_id == "A" &
    m$DateTime %in% as.POSIXct(c("2023-06-27 23:30:00",
                                 "2023-06-28 03:30:00"), tz = "UTC")
  testthat::expect_equal(unique(m$exp.phase_day[late]), 1)
  testthat::expect_equal(unique(m$Cycle[late]), 0L)
})


testthat::test_that("file_start keeps the numbering right after trimming", {

  f <- circ_fixture()

  first <- stats::ave(as.numeric(f$ts$DateTime), f$ts$run_id, FUN = min)
  f$ts$file_start <- as.POSIXct(first, origin = "1970-01-01", tz = "UTC")

  trimmed <- f$ts[f$ts$DateTime >= f$ts$start_time, ]

  m <- metaboTypeR::merge_circadian(trimmed, f$circ,
                                    lights_on = 7, lights_off = 19)

  pm <- phase_means(m[m$exp.phase_day >= 2, ])
  testthat::expect_equal(pm$Avg_EE, pm$kcal_hr_M, tolerance = 1e-10)
  testthat::expect_equal(attr(m, "circadian_offsets")$offset_days, c(1, 2))
})


testthat::test_that("a single run works with a start_time argument", {

  f <- circ_fixture()
  a <- f$ts[f$ts$run_id == "A", ]
  a$run_id <- NULL
  a$start_time <- NULL

  m <- metaboTypeR::merge_circadian(
    a, f$circ[f$circ$Animal %in% c("a1", "a2"), ],
    lights_on = 7, lights_off = 19,
    start_time = "2023-06-27 07:30:00"
  )

  pm <- phase_means(m)
  testthat::expect_equal(pm$Avg_EE, pm$kcal_hr_M, tolerance = 1e-10)
})


testthat::test_that("a final light phase labelled with a whole day still matches", {

  # The macro labels a file's last, partial light phase N
  # instead of N.5 (Cycle stays 1).
  f <- circ_fixture()
  last <- which(f$circ$Animal == "a1" & f$circ$Cycle == 1 &
                  f$circ$Day == max(f$circ$Day[f$circ$Animal == "a1" &
                                                 f$circ$Cycle == 1]))
  f$circ$Day[last] <- floor(f$circ$Day[last])

  m <- metaboTypeR::merge_circadian(f$ts, f$circ,
                                    lights_on = 7, lights_off = 19)

  pm <- phase_means(m)
  testthat::expect_equal(pm$Avg_EE, pm$kcal_hr_M, tolerance = 1e-10)
})


testthat::test_that("problems are reported clearly", {

  f <- circ_fixture()

  testthat::expect_error(
    metaboTypeR::merge_circadian(f$ts, f$circ),
    "lights_on and lights_off"
  )

  no_start <- f$ts
  no_start$start_time <- NULL
  testthat::expect_error(
    metaboTypeR::merge_circadian(no_start, f$circ,
                                 lights_on = 7, lights_off = 19),
    "No start time"
  )

  shared <- f$ts
  shared$subject.id[shared$run_id == "B" & shared$subject.id == "b1"] <-
    "a1"
  testthat::expect_error(
    metaboTypeR::merge_circadian(shared, f$circ,
                                 lights_on = 7, lights_off = 19),
    "more than one run"
  )

  dup <- rbind(f$circ, f$circ[1, ])
  testthat::expect_error(
    metaboTypeR::merge_circadian(f$ts, dup,
                                 lights_on = 7, lights_off = 19),
    "same animal, day and cycle"
  )

  early <- f$ts
  early$start_time[early$run_id == "A"] <-
    as.POSIXct("2023-06-20 07:30:00", tz = "UTC")
  testthat::expect_error(
    metaboTypeR::merge_circadian(early, f$circ,
                                 lights_on = 7, lights_off = 19),
    "earlier than its file's first timestamp"
  )
})


testthat::test_that("animals missing from the circadian file are counted", {

  f <- circ_fixture()
  circ <- f$circ[f$circ$Animal != "b2", ]

  m <- metaboTypeR::merge_circadian(f$ts, circ,
                                    lights_on = 7, lights_off = 19)

  testthat::expect_equal(nrow(m), nrow(f$ts))
  testthat::expect_equal(attr(m, "unmatched_rows"),
                         sum(f$ts$subject.id == "b2"))
})
