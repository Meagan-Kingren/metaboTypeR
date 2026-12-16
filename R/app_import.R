# ============================================================
# app_import.R
# metaboTypeR
#
# Import, align and QC Promethion macro output from several
# runs, each with its own start time. Used by the Shiny app
# and available from code as mt_import_runs().
# ============================================================


# Timestamp formats accepted, matching align_experiment_runs().

app_datetime_orders <- c(
  "mdy HM", "mdy HMS",
  "ymd HM", "ymd HMS",
  "Y/m/d HM", "Y/m/d HMS",
  "mdy IMp", "mdy IMSp"
)


app_parse_datetime <- function(x) {

  if (inherits(x, "POSIXct")) {
    return(lubridate::with_tz(x, "UTC"))
  }

  suppressWarnings(
    lubridate::parse_date_time(
      as.character(x),
      orders = app_datetime_orders,
      tz = "UTC"
    )
  )
}


# ------------------------------------------------------------
# Read one macro csv
# ------------------------------------------------------------

app_read_macro <- function(path, name = basename(path)) {

  data <- readr::read_csv(
    path,
    show_col_types = FALSE,
    progress = FALSE
  )

  harmonized <- harmonize_promethion_types(data, source_file = name)

  out <- as.data.frame(harmonized$data, stringsAsFactors = FALSE)

  # Strip a byte-order mark from the first column name.
  names(out)[1] <- sub("^\ufeff", "", names(out)[1])

  out
}


# ------------------------------------------------------------
# Guess the timestamp column of a file
# ------------------------------------------------------------

app_guess_datetime_col <- function(data) {

  preferred <- c("DateTime", "Date.Time", "Date Time", "Date_Time",
                 "Timestamp", "Time")

  hit <- preferred[preferred %in% names(data)]

  if (length(hit) > 0L) {
    return(hit[1])
  }

  sample_rows <- utils::head(data, 50)

  for (col in names(data)) {
    x <- sample_rows[[col]]
    if (is.numeric(x)) next
    if (mean(!is.na(app_parse_datetime(x))) > 0.9) {
      return(col)
    }
  }

  ""
}


# ------------------------------------------------------------
# Describe one uploaded file
# ------------------------------------------------------------

app_describe_macro <- function(data, datetime_col, animal_col) {

  times <- if (datetime_col %in% names(data)) {
    app_parse_datetime(data[[datetime_col]])
  } else {
    as.POSIXct(NA, tz = "UTC")
  }

  raw <- if (datetime_col %in% names(data)) data[[datetime_col]] else NA
  blank <- is.na(raw) | !nzchar(trimws(as.character(raw)))

  if (is.null(animal_col) || !animal_col %in% names(data)) {
    animal_col <- app_guess_column(names(data),
                                   c("Animal", "animal", "Cage", "cage"))
  }

  list(
    rows = nrow(data),
    animals = if (nzchar(animal_col)) {
      length(unique(data[[animal_col]]))
    } else NA_integer_,
    first = suppressWarnings(min(times, na.rm = TRUE)),
    last = suppressWarnings(max(times, na.rm = TRUE)),
    blank = sum(blank),
    unparsed = sum(is.na(times) & !blank)
  )
}


app_format_time <- function(x) {
  ifelse(is.na(x), "", format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
}


# ------------------------------------------------------------
# Run the QC modules in run_qc() order, keeping every log entry.
#
# Each qc_* function stores its log as an attribute, and later
# dplyr steps drop it, so run_qc() only keeps the last module's
# entries. Running the modules one at a time keeps them all;
# the cleaned data is identical to run_qc().
# ------------------------------------------------------------

app_run_qc_logged <- function(data, config) {

  validate_config(config)

  modules <- list(
    RER = qc_rer,
    Food = qc_food,
    Water = qc_water,
    BodyMass = qc_bodymass,
    Activity = qc_activity
  )

  logs <- list()

  for (nm in names(modules)) {
    attr(data, "qc_log") <- NULL
    data <- suppressMessages(modules[[nm]](data, config))
    log <- attr(data, "qc_log")
    if (!is.null(log)) {
      logs[[nm]] <- log
    }
  }

  attr(data, "qc_log") <- NULL
  data <- as.data.frame(data, stringsAsFactors = FALSE)

  log <- if (length(logs)) do.call(rbind, logs) else NULL
  if (!is.null(log)) rownames(log) <- NULL

  list(data = data, log = log)
}


#' Import and Align Promethion Runs
#'
#' Combine macro-processed Promethion files from several runs,
#' align each run to its own start time, renumber experimental
#' minute, hour and day, and optionally trim to a time window,
#' add metadata, exclude animals, assign light/dark phase and
#' run quality control.
#'
#' Steps, in order:
#' 1. Each file's timestamp column is renamed to `DateTime`.
#' 2. [align_experiment_runs()] creates `exp.min`, `exp.hour`
#'    and `exp.day` from each run's start time.
#' 3. Rows outside `window_hours` are removed.
#' 4. [add_metadata()] joins the metadata table, if given.
#' 5. Excluded groups and animals are removed.
#' 6. [assign_circadian()] and, if `qc = TRUE`, [run_qc()].
#' 5b. Lean and fat mass are added from `body_composition` (or
#'    from lean/fat columns in `metadata`) with
#'    [mt_add_body_composition()].
#' 7. If `circadian` is given, [merge_circadian()] joins the
#'    macro's 12-hour summaries, renumbered from each run's
#'    start time, and [mt_circadian_agreement()] checks the
#'    match per run.
#'
#' QC runs after trimming, so cumulative QC variables (for
#' example `Food_QC`) start at zero at the first hour kept for
#' each animal. The per-bin `_event` variables do not depend on
#' where the window starts.
#'
#' @param files Named list of data frames, one per run, as read
#'   from the macro .csv files. Names are used as file names.
#' @param runs Data frame with one row per file and columns
#'   `file` (matching `names(files)`), `run_id`, `datetime_col`
#'   and `start_time`. Start times may be given with or without
#'   seconds, as `"2023-06-27 07:30"` or `"6/27/23 7:30"`.
#' @param animal_col Animal (cage) identifier column in the
#'   files.
#' @param window_hours Length-2 numeric vector: keep rows with
#'   `window_hours[1] <= exp.hour < window_hours[2]`. Use `NA`
#'   for no limit on either side.
#' @param metadata Optional metadata data frame.
#' @param metadata_col Animal identifier in `metadata`.
#' @param exclude_col Optional column used to exclude groups.
#' @param exclude_values Values of `exclude_col` to remove.
#' @param exclude_animals Animal identifiers to remove.
#' @param qc Run [run_qc()].
#' @param config A [metabo_config()] object. Required: it sets
#'   the light schedule and the QC thresholds.
#' @param body_composition Optional data frame of per-animal
#'   lean and fat mass (e.g. DEXA), matched on `animal_col` or
#'   `subject.id`. Without it, lean/fat mass columns in
#'   `metadata` are used if present.
#' @param body_composition_id Animal identifier in
#'   `body_composition`.
#' @param lean_col,fat_col Lean and fat mass columns in
#'   `body_composition`; guessed from names when `NULL`.
#' @param diet_kcal_per_g Optional diet energy density: one
#'   number for all animals, or a named vector by the levels of
#'   `diet_by`. See [mt_add_diet()].
#' @param diet_by Column defining diet groups, when there is
#'   more than one diet.
#' @param circadian Optional circadian summary data frame from
#'   the macro, with one row per animal, `Day` and `Cycle`.
#' @param circadian_id_col Animal identifier in `circadian`. It
#'   is matched to `subject.id` in the data, so metadata that
#'   supplies `subject.id` is usually needed.
#' @param circadian_day_col Day column in `circadian`.
#' @param circadian_cycle_col Cycle column in `circadian`
#'   (1 = light, 0 = dark).
#' @param agreement_outcome Hourly column compared with
#'   `agreement_circadian_col` in the agreement check.
#' @param agreement_circadian_col Circadian column holding the
#'   12-hour mean of `agreement_outcome`.
#'
#' @return A list with `data` (the aligned data frame),
#'   `runs` (a per-run summary), `qc_log`, `steps` (rows kept
#'   after each step), `circadian_agreement` (per-run check, or
#'   `NULL`), `circadian_offsets` and `notes` (messages for the
#'   user).
#'
#' @export

mt_import_runs <- function(
    files,
    runs,
    animal_col = "Animal",
    window_hours = c(0, NA),
    metadata = NULL,
    metadata_col = "Animal",
    exclude_col = NULL,
    exclude_values = character(),
    exclude_animals = character(),
    qc = TRUE,
    config,
    body_composition = NULL,
    body_composition_id = "Animal",
    lean_col = NULL,
    fat_col = NULL,
    diet_kcal_per_g = NULL,
    diet_by = NULL,
    circadian = NULL,
    circadian_id_col = "Animal",
    circadian_day_col = "Day",
    circadian_cycle_col = "Cycle",
    agreement_outcome = "kcal_hr_M",
    agreement_circadian_col = "Avg_EE"
) {

  if (missing(config) || !inherits(config, "metabo_config")) {
    stop("config must be a metabo_config() object, for example ",
         "metabo_config(lights_on = 7, lights_off = 19).", call. = FALSE)
  }

  if (!is.list(files) || length(files) == 0L || is.null(names(files))) {
    stop("files must be a named, non-empty list of data frames.",
         call. = FALSE)
  }

  required <- c("file", "run_id", "datetime_col", "start_time")

  if (!is.data.frame(runs) || !all(required %in% names(runs))) {
    stop("runs must have columns: ", paste(required, collapse = ", "),
         ".", call. = FALSE)
  }

  runs <- as.data.frame(runs, stringsAsFactors = FALSE)
  runs[] <- lapply(runs, as.character)

  missing_files <- setdiff(names(files), runs$file)

  if (length(missing_files) > 0L) {
    stop("No start time given for: ",
         paste(missing_files, collapse = ", "), ".", call. = FALSE)
  }

  runs <- runs[match(names(files), runs$file), , drop = FALSE]

  if (anyDuplicated(runs$run_id)) {
    stop("Run labels must be unique.", call. = FALSE)
  }

  if (any(!nzchar(trimws(runs$run_id)))) {
    stop("Every file needs a run label.", call. = FALSE)
  }

  notes <- character()
  steps <- list()

  # ----------------------------------------------------------
  # 1. Parse start times
  # ----------------------------------------------------------

  start_parsed <- app_parse_datetime(trimws(runs$start_time))
  bad_start <- runs$file[is.na(start_parsed)]

  if (length(bad_start) > 0L) {
    stop("Could not read the start time for: ",
         paste(bad_start, collapse = ", "),
         ". Use a format like 2023-06-27 07:30:00.", call. = FALSE)
  }

  # ----------------------------------------------------------
  # 2. Standardize each file
  # ----------------------------------------------------------

  pieces <- lapply(seq_along(files), function(i) {

    d <- files[[i]]
    dt_col <- runs$datetime_col[i]

    if (!dt_col %in% names(d)) {
      stop("Column '", dt_col, "' not found in ", names(files)[i], ".",
           call. = FALSE)
    }

    if (!animal_col %in% names(d)) {
      stop("Animal column '", animal_col, "' not found in ",
           names(files)[i], ".", call. = FALSE)
    }

    if (dt_col != "DateTime" && "DateTime" %in% names(d)) {
      names(d)[names(d) == "DateTime"] <- "DateTime_original"
    }

    names(d)[names(d) == dt_col] <- "DateTime"

    # Parse here so all files share one timestamp type.
    blank <- is.na(d$DateTime) | !nzchar(trimws(as.character(d$DateTime)))
    parsed <- app_parse_datetime(d$DateTime)
    bad <- is.na(parsed) & !blank
    if (any(blank)) {
      attr(d, "note") <- c(attr(d, "note"), paste0(
        names(files)[i], ": ", sum(blank),
        " row(s) with a blank timestamp were removed."))
    }
    if (any(bad)) {
      attr(d, "note") <- c(attr(d, "note"), paste0(
        names(files)[i], ": ", sum(bad),
        " timestamp(s) could not be read and were removed, e.g. '",
        as.character(d$DateTime[bad][1]), "'."))
    }
    d$DateTime <- app_format_time(parsed)

    # First timestamp of the file: merge_circadian() needs it to
    # read the macro's day numbers after rows are trimmed.
    d$file_start <- app_format_time(suppressWarnings(
      min(parsed, na.rm = TRUE)))
    d$DateTime[!nzchar(d$DateTime)] <- NA

    d[[animal_col]] <- as.character(d[[animal_col]])
    d$run_id <- runs$run_id[i]
    d$source_file <- names(files)[i]
    d
  })

  notes <- c(notes, unlist(lapply(pieces, attr, "note")))

  combined <- dplyr::bind_rows(pieces)
  steps$imported <- nrow(combined)

  # ----------------------------------------------------------
  # 3. Align with the package function
  # ----------------------------------------------------------

  run_start <- data.frame(
    run_id = runs$run_id,
    start_time = app_format_time(start_parsed),
    stringsAsFactors = FALSE
  )

  aligned <- withCallingHandlers(
    align_experiment_runs(combined, run_start,
                          datetime_col = "DateTime",
                          run_col = "run_id"),
    warning = function(w) {
      if (!grepl("could not be parsed", conditionMessage(w))) {
        notes <<- c(notes, conditionMessage(w))
      }
      invokeRestart("muffleWarning")
    }
  )

  aligned <- as.data.frame(aligned, stringsAsFactors = FALSE)
  steps$aligned <- nrow(aligned)

  # ----------------------------------------------------------
  # 4. Time window
  # ----------------------------------------------------------

  window_hours <- c(window_hours, NA)[1:2]
  lower <- if (is.na(window_hours[1])) -Inf else window_hours[1]
  upper <- if (is.na(window_hours[2])) Inf else window_hours[2]

  before <- aligned$exp.hour < lower
  after <- aligned$exp.hour >= upper

  run_counts <- data.frame(
    run_id = runs$run_id,
    before_window = vapply(runs$run_id, function(r) {
      sum(before[aligned$run_id == r])
    }, integer(1)),
    after_window = vapply(runs$run_id, function(r) {
      sum(after[aligned$run_id == r])
    }, integer(1)),
    stringsAsFactors = FALSE
  )

  aligned <- aligned[!before & !after, , drop = FALSE]
  steps$in_window <- nrow(aligned)

  if (nrow(aligned) == 0L) {
    stop("No rows fall inside the time window. Check the start ",
         "times and the window.", call. = FALSE)
  }

  # ----------------------------------------------------------
  # 5. Metadata
  # ----------------------------------------------------------

  if (!is.null(metadata)) {

    metadata <- as.data.frame(metadata, stringsAsFactors = FALSE)
    metadata <- metadata[, nzchar(names(metadata)) &
                           !grepl("^\\.\\.\\.|^X$", names(metadata)),
                         drop = FALSE]

    unmatched <- setdiff(unique(aligned[[animal_col]]),
                         as.character(metadata[[metadata_col]]))

    clash <- setdiff(intersect(names(metadata), names(aligned)),
                     metadata_col)

    if (length(clash) > 0L) {
      notes <- c(notes, paste0(
        "Metadata columns already in the data were renamed with ",
        "'.meta': ", paste(clash, collapse = ", "), "."))
      names(metadata)[names(metadata) %in% clash] <-
        paste0(names(metadata)[names(metadata) %in% clash], ".meta")
    }

    aligned <- as.data.frame(
      add_metadata(aligned, metadata, animal_col = animal_col,
                   metadata_col = metadata_col),
      stringsAsFactors = FALSE
    )

    if (length(unmatched) > 0L) {
      notes <- c(notes, paste0(
        length(unmatched), " animal(s) have no metadata row: ",
        paste(utils::head(unmatched, 10), collapse = ", "),
        if (length(unmatched) > 10) ", ..." else "", "."))
    }
  }

  if (!"subject.id" %in% names(aligned)) {
    aligned$subject.id <- aligned[[animal_col]]
    notes <- c(notes, paste0(
      "No subject.id column: using ", animal_col,
      " as the animal identifier."))
  }

  # QC groups by subject.id, so it must be unique per run-animal.
  if (any(is.na(aligned$subject.id))) {
    fill <- is.na(aligned$subject.id)
    aligned$subject.id[fill] <- aligned[[animal_col]][fill]
  }

  # ----------------------------------------------------------
  # 6. Exclusions
  # ----------------------------------------------------------

  excluded_rows <- rep(FALSE, nrow(aligned))

  if (!is.null(exclude_col) && nzchar(exclude_col) &&
      length(exclude_values) > 0L) {
    if (!exclude_col %in% names(aligned)) {
      stop("Exclusion column '", exclude_col, "' not found.",
           call. = FALSE)
    }
    excluded_rows <- excluded_rows |
      as.character(aligned[[exclude_col]]) %in% exclude_values
  }

  if (length(exclude_animals) > 0L) {
    excluded_rows <- excluded_rows |
      aligned[[animal_col]] %in% exclude_animals
  }

  excluded_animals <- sort(unique(aligned[[animal_col]][excluded_rows]))
  aligned <- aligned[!excluded_rows, , drop = FALSE]
  steps$after_exclusions <- nrow(aligned)

  if (nrow(aligned) == 0L) {
    stop("Every animal was excluded.", call. = FALSE)
  }

  # ----------------------------------------------------------
  # 6a. Body composition (lean and fat mass), after exclusions
  #     so the match count covers the analysed animals
  # ----------------------------------------------------------

  if (!is.null(body_composition)) {
    aligned <- mt_add_body_composition(
      aligned, body_composition, data_id = animal_col,
      id_col = body_composition_id, lean_col = lean_col, fat_col = fat_col
    )
    notes <- c(notes, attr(aligned, "body_composition_notes"))
    attr(aligned, "body_composition_notes") <- NULL
  } else if (!is.null(metadata) &&
             !any(c("LeanMass_g", "FatMass_g") %in% names(aligned))) {
    guess <- guess_body_composition_cols(metadata)
    if (nzchar(guess[["lean"]]) && guess[["lean"]] %in% names(aligned)) {
      aligned$LeanMass_g <- as.numeric(aligned[[guess[["lean"]]]])
    }
    if (nzchar(guess[["fat"]]) && guess[["fat"]] %in% names(aligned)) {
      aligned$FatMass_g <- as.numeric(aligned[[guess[["fat"]]]])
    }
    used <- guess[nzchar(guess) & guess %in% names(aligned)]
    if (length(used)) {
      notes <- c(notes, paste0(
        "Body composition from metadata: ",
        paste0(names(used), " mass from '", used, "'", collapse = " and "),
        "."))
    }
  }

  # ----------------------------------------------------------
  # 6b. Diet energy density (after exclusions, so excluded
  #     groups need no kcal/g)
  # ----------------------------------------------------------

  if (!is.null(diet_kcal_per_g)) {
    aligned <- mt_add_diet(aligned, diet_kcal_per_g, by = diet_by)
    notes <- c(notes, if (length(diet_kcal_per_g) == 1L) {
      sprintf("Diet: %.2f kcal/g for all animals.", diet_kcal_per_g)
    } else {
      paste0("Diet by ", diet_by, ": ",
             paste0(names(diet_kcal_per_g), " ", diet_kcal_per_g,
                    " kcal/g", collapse = ", "), ".")
    })
  }

  # ----------------------------------------------------------
  # 7. Light/dark and QC
  # ----------------------------------------------------------

  aligned <- as.data.frame(assign_circadian(aligned, config),
                           stringsAsFactors = FALSE)

  qc_log <- NULL

  if (isTRUE(qc)) {
    qc_run <- app_run_qc_logged(aligned, config)
    aligned <- qc_run$data
    qc_log <- qc_run$log
  }

  # ----------------------------------------------------------
  # 8. Circadian summaries
  # ----------------------------------------------------------

  agreement <- NULL
  offsets <- NULL

  if (!is.null(circadian)) {

    circadian <- as.data.frame(circadian, stringsAsFactors = FALSE)
    circadian <- circadian[, nzchar(names(circadian)), drop = FALSE]

    keys <- c(circadian_id_col, circadian_day_col, circadian_cycle_col)
    missing_keys <- setdiff(keys, names(circadian))

    if (length(missing_keys) > 0L) {
      stop("Circadian file has no column(s): ",
           paste(missing_keys, collapse = ", "), ".", call. = FALSE)
    }

    circ_ids <- unique(as.character(circadian[[circadian_id_col]]))
    data_ids <- unique(as.character(aligned$subject.id))

    if (!any(data_ids %in% circ_ids)) {
      stop("No animal in the circadian file matches subject.id in ",
           "the data. The circadian '", circadian_id_col, "' column ",
           "holds values like '", circ_ids[1], "'; the data has '",
           data_ids[1], "'. Upload metadata that maps ", animal_col,
           " to these IDs as subject.id.", call. = FALSE)
    }

    clash <- setdiff(intersect(names(circadian), names(aligned)), keys)

    if (length(clash) > 0L) {
      names(circadian)[names(circadian) %in% clash] <-
        paste0(clash, ".circ")
      notes <- c(notes, paste0(
        "Circadian columns already in the data were renamed with ",
        "'.circ': ", paste(clash, collapse = ", "), "."))
    }

    aligned <- merge_circadian(
      aligned, circadian,
      lights_on = config$lights_on,
      lights_off = config$lights_off,
      ts_id_col = "subject.id",
      circadian_id_col = circadian_id_col,
      circadian_day_col = circadian_day_col,
      cycle_col = circadian_cycle_col
    )

    offsets <- attr(aligned, "circadian_offsets")
    unmatched <- attr(aligned, "unmatched_rows")
    attr(aligned, "circadian_offsets") <- NULL
    attr(aligned, "unmatched_rows") <- NULL
    aligned <- as.data.frame(aligned, stringsAsFactors = FALSE)

    no_circ <- setdiff(data_ids, circ_ids)

    if (length(no_circ) > 0L) {
      notes <- c(notes, paste0(
        length(no_circ), " animal(s) have no rows in the circadian ",
        "file: ", paste(utils::head(no_circ, 10), collapse = ", "),
        if (length(no_circ) > 10) ", ..." else "", "."))
    }

    if (unmatched > 0L) {
      notes <- c(notes, paste0(
        format(unmatched, big.mark = ","), " hourly row(s) have no ",
        "matching circadian row."))
    }

    if (all(c(agreement_outcome, agreement_circadian_col) %in%
            names(aligned))) {
      agreement <- mt_circadian_agreement(
        aligned,
        outcome = agreement_outcome,
        circadian_col = agreement_circadian_col,
        cycle_col = circadian_cycle_col
      )
    }
  }

  aligned <- aligned[order(aligned$run_id, aligned[[animal_col]],
                           aligned$exp.min), , drop = FALSE]
  rownames(aligned) <- NULL

  # ----------------------------------------------------------
  # 9. Per-run summary
  # ----------------------------------------------------------

  summary_rows <- lapply(seq_len(nrow(runs)), function(i) {
    r <- runs$run_id[i]
    d <- aligned[aligned$run_id == r, , drop = FALSE]
    data.frame(
      File = runs$file[i],
      Run = r,
      Start = app_format_time(start_parsed[i]),
      Animals = length(unique(d[[animal_col]])),
      Rows_kept = nrow(d),
      Before_window = run_counts$before_window[i],
      After_window = run_counts$after_window[i],
      First_hour = if (nrow(d)) min(d$exp.hour) else NA_real_,
      Last_hour = if (nrow(d)) max(d$exp.hour) else NA_real_,
      stringsAsFactors = FALSE
    )
  })

  structure(
    list(
      data = aligned,
      runs = do.call(rbind, summary_rows),
      qc_log = qc_log,
      circadian_agreement = agreement,
      circadian_offsets = offsets,
      steps = unlist(steps),
      excluded_animals = excluded_animals,
      notes = notes,
      settings = list(
        animal_col = animal_col,
        window_hours = window_hours,
        exclude_col = exclude_col,
        exclude_values = exclude_values,
        exclude_animals = exclude_animals,
        qc = qc,
        circadian = !is.null(circadian),
        body_composition = any(c("LeanMass_g", "FatMass_g") %in%
                                 names(aligned)),
        diet_kcal_per_g = diet_kcal_per_g,
        diet_by = diet_by,
        config = config,
        run_table = runs
      )
    ),
    class = "metabo_import"
  )
}


#' Check a Circadian Merge Against the Hourly Data
#'
#' The macro's circadian `Avg_EE` is the mean energy expenditure
#' over a 12-hour light or dark phase, so after
#' [merge_circadian()] it should be close to the mean hourly
#' `kcal_hr_M` of the same phase. Large disagreement in many
#' phases of a run points to a wrong day offset; in a few
#' phases, to gaps or exclusions in the macro's minute data.
#'
#' @param data Merged data with `run_id`, `subject.id`,
#'   `exp.phase_day` and the cycle column.
#' @param outcome Hourly column.
#' @param circadian_col Circadian 12-hour mean of `outcome`.
#' @param cycle_col Cycle column (1 = light, 0 = dark).
#' @param tolerance Relative difference counted as agreement.
#' @param min_hours Phases with fewer hourly rows (partial
#'   phases at the start or end of a run) are skipped.
#'
#' @return A data frame with one row per run: phases compared,
#'   the share that agree overall and in light and dark phases,
#'   and the correlation between the two.
#'
#' @export

mt_circadian_agreement <- function(
    data,
    outcome = "kcal_hr_M",
    circadian_col = "Avg_EE",
    cycle_col = "Cycle",
    tolerance = 0.10,
    min_hours = 10
) {

  needed <- c("run_id", "subject.id", "exp.phase_day", cycle_col,
              outcome, circadian_col)
  missing_cols <- setdiff(needed, names(data))

  if (length(missing_cols) > 0L) {
    stop("Column(s) not found: ", paste(missing_cols, collapse = ", "),
         ". Run merge_circadian() first.", call. = FALSE)
  }

  d <- data.frame(
    run = as.character(data$run_id),
    phase = paste(data$run_id, data$subject.id, data$exp.phase_day,
                  data[[cycle_col]]),
    light = data[[cycle_col]] == 1,
    hourly = data[[outcome]],
    circ = data[[circadian_col]],
    stringsAsFactors = FALSE
  )

  d <- d[!is.na(d$hourly) & !is.na(d$circ), , drop = FALSE]

  if (nrow(d) == 0L) {
    return(NULL)
  }

  phases <- do.call(rbind, lapply(split(d, d$phase), function(p) {
    data.frame(run = p$run[1], light = p$light[1],
               hourly = mean(p$hourly), circ = p$circ[1],
               n = nrow(p), stringsAsFactors = FALSE)
  }))

  phases <- phases[phases$n >= min_hours, , drop = FALSE]
  phases$agree <- abs(phases$circ - phases$hourly) /
    abs(phases$hourly) < tolerance

  out <- do.call(rbind, lapply(split(phases, phases$run), function(p) {
    data.frame(
      Run = p$run[1],
      Phases = nrow(p),
      Agree_pct = round(100 * mean(p$agree), 1),
      Light_pct = round(100 * mean(p$agree[p$light]), 1),
      Dark_pct = round(100 * mean(p$agree[!p$light]), 1),
      Correlation = if (nrow(p) > 2) round(stats::cor(p$circ, p$hourly), 3)
                    else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  rownames(out) <- NULL
  out
}
