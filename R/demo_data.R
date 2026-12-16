# ============================================================
# demo_data.R
# metaboTypeR
#
# Simulated example files in the formats the app accepts, so
# beta testers (and examples) can try the whole workflow
# without real data. Nothing here comes from real animals.
# ============================================================


#' Write Simulated Example Files
#'
#' Write a small simulated experiment in the formats the app
#' accepts: hourly macro output files from four Promethion runs
#' (two at room temperature, two at thermoneutrality, three sham
#' and three burned mice each, 10 days), a start-time table, an
#' animal metadata sheet and a DEXA body composition export with
#' "Pre" and "Post" columns. Values are simulated, with burn
#' raising energy expenditure by about 6% and the cooler housing
#' by about 35%; they do not come from real animals.
#'
#' @param dir Folder to write to (created if needed).
#' @param days Days per run.
#' @param seed Random seed.
#'
#' @return Named character vector of file paths: `runs` (four
#'   files), `start_times`, `metadata`, `dexa`.
#'
#' @examples
#' files <- mt_demo_files(tempfile("metabotyper_demo"))
#' basename(files)
#'
#' @export

mt_demo_files <- function(dir = tempfile("metabotyper_demo"), days = 10,
                          seed = 2024) {

  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  set.seed(seed)

  runs <- data.frame(
    run_id = paste0("run", 1:4),
    housing_temp = c("RT", "RT", "TN", "TN"),
    first_row = as.POSIXct(c("2024-03-04 14:30", "2024-03-18 15:30",
                             "2024-04-01 14:30", "2024-04-15 13:30"),
                           tz = "UTC"),
    start_time = c("2024-03-05 07:30:00", "2024-03-19 07:45:00",
                   "2024-04-02 07:20:00", "2024-04-16 07:35:00"),
    stringsAsFactors = FALSE
  )

  meta <- list()
  dexa <- list()
  paths <- character()

  for (r in seq_len(nrow(runs))) {

    n <- 6
    cage <- paste0(r, "_", seq_len(n))
    subject <- as.character(5000 + (r - 1) * 10 + seq_len(n))
    injury <- rep(c("Sham", "Burn"), length.out = n)
    sex <- rep(c("Male", "Male", "Female", "Female", "Male", "Female"),
               length.out = n)
    lean <- ifelse(sex == "Male", 20, 15.5) + stats::rnorm(n, 0, 1)
    fat <- ifelse(sex == "Male", 4.2, 2.9) + stats::rnorm(n, 0, 0.4)
    mass <- lean + fat + 0.35
    animal_offset <- stats::rnorm(n, 0, 0.025)
    rt <- runs$housing_temp[r] == "RT"

    hours <- 24 * (days + 1)
    times <- runs$first_row[r] + 3600 * (0:(hours - 1))
    hod <- as.numeric(format(times, "%H", tz = "UTC")) +
      as.numeric(format(times, "%M", tz = "UTC")) / 60
    dark <- hod < 7 | hod >= 19
    start <- as.POSIXct(runs$start_time[r], tz = "UTC")
    since <- as.numeric(difftime(times, start, units = "days"))

    rows <- lapply(seq_len(n), function(i) {
      burned <- injury[i] == "Burn" & since > 0
      # activity (m per hour), food (g per hour), water (ml per hour)
      act <- stats::rgamma(hours, 2, 2 / ifelse(dark, 90, 18)) *
        ifelse(burned, 0.85, 1)
      food <- pmax(0, stats::rnorm(hours, ifelse(dark, 0.26, 0.07), 0.05)) *
        ifelse(rt, 1.25, 0.95)
      water <- pmax(0, stats::rnorm(hours, ifelse(dark, 0.27, 0.06), 0.05))
      kcal <- (0.13 + 0.0115 * lean[i] + ifelse(rt, 0.14, 0)) *
        ifelse(burned, 1.06 + 0.004 * pmin(since, 10), 1) *
        ifelse(dark, 1.15, 0.92) + 0.00035 * act + animal_offset[i] +
        stats::rnorm(hours, 0, 0.012)
      rer <- pmin(1.05, pmax(0.7, 0.8 + 0.35 * food +
                               stats::rnorm(hours, 0, 0.02)))
      vo2 <- kcal / (3.815 + 1.232 * rer) / 60 * 1000
      bm <- mass[i] + 0.05 * pmax(since, 0) -
        ifelse(burned, 0.6 * pmin(since, 4) / 4, 0) +
        stats::rnorm(hours, 0, 0.15)
      bm[stats::runif(hours) < 0.15] <- 0   # no reading that hour
      data.frame(
        DateTime = format(times, "%m/%d/%y %H:%M", tz = "UTC"),
        Animal = cage[i],
        VO2_M = vo2,
        VCO2_M = vo2 * rer,
        VH2O_M = 0.3 + stats::rnorm(hours, 0, 0.03),
        kcal_hr_M = kcal,
        RER_M = rer,
        FoodInA_M = cumsum(food),
        WaterInA_M = cumsum(water),
        BodyMass_Mnz = bm,
        PedSpeed_Mnz = 0.02 + stats::rnorm(hours, 0, 0.004),
        PedMeters_M = cumsum(act),
        PedMeters_R = act,
        AllMeters_M = cumsum(act * 1.06),
        AllMeters_R = act * 1.06,
        XBreak_R = round(2500 + 15 * act + stats::rnorm(hours, 0, 200)),
        YBreak_R = round(3000 + 17 * act + stats::rnorm(hours, 0, 200)),
        ZBreak_R = round(400 + 3 * act + stats::rnorm(hours, 0, 80)),
        EnviroTemp_M = ifelse(rt, 22.5, 30) + stats::rnorm(hours, 0, 0.1),
        EnviroRH_M = 45 + stats::rnorm(hours, 0, 1),
        EnviroBP_M = 100.5 + stats::rnorm(hours, 0, 0.1),
        EnviroLightlux_M = ifelse(dark, 0, 30),
        EnviroOccupancy_M = 12,
        EnviroSound_M = 30000 + stats::rnorm(hours, 0, 1000),
        Still_pct_M = pmin(100, pmax(0, 60 - 0.3 * act +
                                       stats::rnorm(hours, 0, 5))),
        Sleep_pct_M = pmin(100, pmax(0, ifelse(dark, 20, 55) +
                                       stats::rnorm(hours, 0, 5))),
        stringsAsFactors = FALSE
      )
    })

    run_data <- do.call(rbind, rows)
    run_data <- run_data[order(as.POSIXct(run_data$DateTime,
                                          format = "%m/%d/%y %H:%M",
                                          tz = "UTC"),
                               run_data$Animal), ]
    path <- file.path(dir, paste0("demo_", runs$run_id[r], ".csv"))
    utils::write.csv(run_data, path, row.names = FALSE)
    paths[paste0("run", r)] <- path

    meta[[r]] <- data.frame(
      Animal = cage, subject.id = subject,
      group = paste(runs$housing_temp[r], injury, sex, sep = "_"),
      injury = injury, housing_temp = runs$housing_temp[r], sex = sex,
      body.mass = round(mass + 0.4 + stats::rnorm(n, 0, 0.3), 1),
      stringsAsFactors = FALSE)

    dexa[[r]] <- data.frame(
      id = subject, sex = substr(sex, 1, 1), injury = injury,
      temp = ifelse(rt, 24, 30), mass_pre = mass,
      mass_post = mass + stats::rnorm(n, 1.5, 0.8),
      fat_pre = fat, fat_post = fat + stats::rnorm(n, 0.2, 0.3),
      lean_pre = lean, lean_post = lean + stats::rnorm(n, 1.2, 0.6),
      stringsAsFactors = FALSE)
  }

  start_path <- file.path(dir, "demo_run_start.csv")
  utils::write.csv(data.frame(file = basename(paths), run_id = runs$run_id,
                              start_time = runs$start_time),
                   start_path, row.names = FALSE)

  meta_path <- file.path(dir, "demo_metadata.csv")
  utils::write.csv(do.call(rbind, meta), meta_path, row.names = FALSE)

  # DEXA export with two header rows, like the instrument's
  d <- do.call(rbind, dexa)
  r2 <- function(x) sprintf("%.3f", x)
  body <- paste(d$id, d$sex, d$injury, d$temp, r2(d$mass_pre),
                r2(d$mass_post), r2(d$fat_pre), r2(d$fat_post),
                r2(d$lean_pre), r2(d$lean_post), sep = ",")
  dexa_path <- file.path(dir, "demo_dexa.csv")
  writeLines(c(",,,,Body Mass,,Fat (g),,Lean (g),",
               "Animal #,Sex,Group,Temp,Pre,Post,Pre,Post,Pre,Post",
               body), dexa_path)

  c(paths, start_times = start_path, metadata = meta_path,
    dexa = dexa_path)
}


#' Import the Simulated Example Experiment
#'
#' Run [mt_import_runs()] on the files from [mt_demo_files()]:
#' four runs aligned to their start times, metadata, DEXA lean
#' mass, one diet (3.8 kcal/g) and QC.
#'
#' @param dir Folder for the files.
#'
#' @return The result of [mt_import_runs()].
#'
#' @export

mt_demo_import <- function(dir = tempfile("metabotyper_demo")) {

  files <- mt_demo_files(dir)
  run_paths <- files[grepl("^run", names(files))]
  macro <- stats::setNames(lapply(run_paths, app_read_macro),
                           basename(run_paths))
  starts <- utils::read.csv(files[["start_times"]],
                            stringsAsFactors = FALSE)

  mt_import_runs(
    macro,
    runs = data.frame(file = starts$file, run_id = starts$run_id,
                      datetime_col = "DateTime",
                      start_time = starts$start_time,
                      stringsAsFactors = FALSE),
    window_hours = c(0, 240),
    metadata = utils::read.csv(files[["metadata"]],
                               stringsAsFactors = FALSE),
    config = metabo_config(lights_on = 7, lights_off = 19),
    body_composition = mt_read_body_composition(files[["dexa"]]),
    body_composition_id = "Animal #",
    diet_kcal_per_g = 3.8
  )
}
