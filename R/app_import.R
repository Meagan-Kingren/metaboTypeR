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
#'
#' @return A list with `data` (the aligned data frame),
#'   `runs` (a per-run summary), `qc_log`, `steps` (rows kept
#'   after each step) and `notes` (messages for the user).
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
    config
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

  aligned <- aligned[order(aligned$run_id, aligned[[animal_col]],
                           aligned$exp.min), , drop = FALSE]
  rownames(aligned) <- NULL

  # ----------------------------------------------------------
  # 8. Per-run summary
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
        config = config,
        run_table = runs
      )
    ),
    class = "metabo_import"
  )
}
