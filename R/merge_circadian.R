#' Merge Circadian and Time-Series Data
#'
#' Merge time-series Promethion data with the macro's 12-hour
#' circadian summaries.
#'
#' The macro numbers circadian days from the first timestamp of
#' each file, not from the experiment start: `Day = N` is the
#' dark phase and `Day = N.5` the light phase of the Nth
#' lights-on-to-lights-on day of the file. With the default
#' `method = "start_time"`, both datasets are put on one
#' experimental timeline before joining:
#'
#' 1. Each time-series row gets a light/dark `Cycle` (1 = light,
#'    0 = dark) and a phase date: its timestamp shifted back by
#'    `lights_on` hours, so a night that crosses midnight keeps
#'    the date it started on.
#' 2. `exp.phase_day` counts lights-on-to-lights-on days from
#'    each run's start time: day 1 is the day containing the
#'    start time, earlier days are 0, -1, ...
#' 3. Circadian days are renumbered the same way. For each run,
#'    the offset is the number of days between the file's first
#'    day and the start day, so circadian `exp.phase_day =
#'    floor(Day) - offset`.
#' 4. Rows are joined on animal, `exp.phase_day` and `Cycle`.
#'
#' No rows are removed. Rows before the start time keep their
#' (zero or negative) phase days.
#'
#' The file's first timestamp is taken from a `file_start`
#' column if present (as added by [mt_import_runs()]), otherwise
#' from the earliest timestamp of each run in `ts_data`. If rows
#' were already removed from the start of a file, supply
#' `file_start` so the macro's day numbers are read correctly.
#'
#' `method = "day_column"` keeps the original behaviour: a join
#' on a precomputed day column (`ts_day_col`) and `Cycle`.
#'
#' @param ts_data Time-series dataset.
#' @param circadian_data Circadian summary dataset.
#' @param lights_on,lights_off Hours lights turn on and off
#'   (0-23). Required for `method = "start_time"`.
#' @param ts_id_col Subject identifier in TS data.
#' @param circadian_id_col Subject identifier in circadian data.
#' @param circadian_day_col Day column in circadian data.
#'   Defaults to `"Day"` for `method = "start_time"` and
#'   `"exp.day"` for `method = "day_column"`.
#' @param cycle_col Cycle variable (1 = light, 0 = dark).
#' @param datetime_col Timestamp column in TS data.
#' @param run_col Run identifier in TS data. If absent, all rows
#'   are treated as one run.
#' @param start_col Column holding each run's start time, as
#'   added by [align_experiment_runs()].
#' @param start_time Start time to use when `start_col` is not
#'   in the data.
#' @param file_start_col Column holding each file's first
#'   timestamp.
#' @param method `"start_time"` (default) or `"day_column"`.
#' @param ts_day_col Day column in TS data, for
#'   `method = "day_column"` only.
#'
#' @return The time-series data with the circadian columns
#'   added. With `method = "start_time"` it also gains
#'   `phase_date`, `exp.phase_day` and `Cycle`. Attributes:
#'   `unmatched_rows` (rows with no circadian match) and, for
#'   `method = "start_time"`, `circadian_offsets` (one row per
#'   run: file start, start time and day offset).
#'
#' @export

merge_circadian <- function(

  ts_data,

  circadian_data,

  lights_on = NULL,

  lights_off = NULL,

  ts_id_col = "subject.id",

  circadian_id_col = "Animal",

  circadian_day_col = NULL,

  cycle_col = "Cycle",

  datetime_col = "DateTime",

  run_col = "run_id",

  start_col = "start_time",

  start_time = NULL,

  file_start_col = "file_start",

  method = c("start_time", "day_column"),

  ts_day_col = "exp.day_merge"

) {

  method <- match.arg(method)

  if (method == "day_column") {

    return(
      merge_circadian_by_day(
        ts_data = ts_data,
        circadian_data = circadian_data,
        ts_id_col = ts_id_col,
        circadian_id_col = circadian_id_col,
        ts_day_col = ts_day_col,
        circadian_day_col = circadian_day_col %||% "exp.day",
        cycle_col = cycle_col
      )
    )
  }

  circadian_day_col <- circadian_day_col %||% "Day"

  # ------------------------------------------
  # Check inputs
  # ------------------------------------------

  if (is.null(lights_on) || is.null(lights_off)) {
    stop(
      "lights_on and lights_off are required, for example ",
      "merge_circadian(ts, circ, lights_on = 7, lights_off = 19).",
      call. = FALSE
    )
  }

  missing_ts <- setdiff(c(ts_id_col, datetime_col), names(ts_data))

  if (length(missing_ts) > 0L) {
    stop("Column(s) not found in ts_data: ",
         paste(missing_ts, collapse = ", "), ".", call. = FALSE)
  }

  missing_circ <- setdiff(
    c(circadian_id_col, circadian_day_col, cycle_col),
    names(circadian_data)
  )

  if (length(missing_circ) > 0L) {
    stop("Column(s) not found in circadian_data: ",
         paste(missing_circ, collapse = ", "), ".", call. = FALSE)
  }

  if (!start_col %in% names(ts_data) && is.null(start_time)) {
    stop(
      "No start time: ts_data has no '", start_col, "' column. ",
      "Run align_experiment_runs() first or supply start_time.",
      call. = FALSE
    )
  }

  ts_data <- as.data.frame(ts_data, stringsAsFactors = FALSE)
  circadian_data <- as.data.frame(circadian_data,
                                  stringsAsFactors = FALSE)

  # ------------------------------------------
  # Phase of each time-series row
  # ------------------------------------------

  times <- circadian_parse_time(ts_data[[datetime_col]])

  if (anyNA(times)) {
    stop(sum(is.na(times)), " timestamp(s) in '", datetime_col,
         "' could not be read. Remove or fix them first.",
         call. = FALSE)
  }

  shift <- lights_on * 3600

  hour_of_day <-
    as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60 +
    as.numeric(format(times, "%S", tz = "UTC")) / 3600

  is_light <- if (lights_on < lights_off) {
    hour_of_day >= lights_on & hour_of_day < lights_off
  } else {
    hour_of_day >= lights_on | hour_of_day < lights_off
  }

  phase_date <- as.Date(times - shift, tz = "UTC")

  run <- if (run_col %in% names(ts_data)) {
    as.character(ts_data[[run_col]])
  } else {
    rep("all", nrow(ts_data))
  }

  # ------------------------------------------
  # Per-run file start, start time and offset
  # ------------------------------------------

  row_start <- if (start_col %in% names(ts_data)) {
    circadian_parse_time(ts_data[[start_col]])
  } else {
    rep(circadian_parse_time(start_time), nrow(ts_data))
  }

  row_file_start <- if (file_start_col %in% names(ts_data)) {
    circadian_parse_time(ts_data[[file_start_col]])
  } else {
    times
  }

  runs <- unique(run)

  offsets <- data.frame(
    run = runs,
    file_start = do.call(c, lapply(runs, function(r) {
      min(row_file_start[run == r], na.rm = TRUE)
    })),
    start_time = do.call(c, lapply(runs, function(r) {
      s <- unique(row_start[run == r])
      if (length(s) != 1L || is.na(s)) {
        stop("Run '", r, "' needs exactly one start time.",
             call. = FALSE)
      }
      s
    })),
    stringsAsFactors = FALSE
  )

  offsets$file_day1 <- as.Date(offsets$file_start - shift, tz = "UTC")
  offsets$start_day <- as.Date(offsets$start_time - shift, tz = "UTC")
  offsets$offset_days <- as.numeric(offsets$start_day - offsets$file_day1)

  if (any(offsets$offset_days < 0)) {
    stop("A start time is earlier than its file's first timestamp ",
         "for run(s): ",
         paste(offsets$run[offsets$offset_days < 0], collapse = ", "),
         ".", call. = FALSE)
  }

  ts_data$phase_date <- phase_date
  ts_data$exp.phase_day <- as.numeric(
    phase_date - offsets$start_day[match(run, offsets$run)]
  ) + 1
  ts_data[[cycle_col]] <- as.integer(is_light)

  # ------------------------------------------
  # Renumber circadian days per run
  # ------------------------------------------

  subject_run <- unique(data.frame(
    id = as.character(ts_data[[ts_id_col]]),
    run = run,
    stringsAsFactors = FALSE
  ))

  multi <- subject_run$id[duplicated(subject_run$id)]

  if (length(multi) > 0L) {
    stop("Subject(s) appear in more than one run: ",
         paste(utils::head(unique(multi), 5), collapse = ", "),
         ". Use an identifier that is unique across runs.",
         call. = FALSE)
  }

  circ_id <- as.character(circadian_data[[circadian_id_col]])
  circ_run <- subject_run$run[match(circ_id, subject_run$id)]

  circ <- circadian_data
  circ$.merge_id <- circ_id
  circ$exp.phase_day <- floor(circ[[circadian_day_col]]) -
    offsets$offset_days[match(circ_run, offsets$run)]
  circ[[cycle_col]] <- as.integer(circ[[cycle_col]])

  circ <- circ[!is.na(circ$exp.phase_day), , drop = FALSE]
  circ[[circadian_id_col]] <- NULL

  key <- paste(circ$.merge_id, circ$exp.phase_day, circ[[cycle_col]])

  if (anyDuplicated(key)) {
    dup <- circ[duplicated(key) | duplicated(key, fromLast = TRUE), ]
    stop(
      sum(duplicated(key)), " circadian row(s) map to the same ",
      "animal, day and cycle (first: animal ", dup$.merge_id[1],
      ", ", circadian_day_col, " ", dup[[circadian_day_col]][1],
      "). Check the Day and Cycle columns.", call. = FALSE
    )
  }

  # ------------------------------------------
  # Join
  # ------------------------------------------

  ts_data$.merge_id <- as.character(ts_data[[ts_id_col]])
  circ$.matched <- TRUE

  merged <- dplyr::left_join(
    ts_data,
    circ,
    by = c(".merge_id", "exp.phase_day", cycle_col)
  )

  n_unmatched <- sum(is.na(merged$.matched))

  merged$.merge_id <- NULL
  merged$.matched <- NULL

  offsets$file_day1 <- NULL
  offsets$start_day <- NULL

  attr(merged, "unmatched_rows") <- n_unmatched
  attr(merged, "circadian_offsets") <- offsets

  merged
}


# Original behaviour: join on a precomputed day column.

merge_circadian_by_day <- function(
  ts_data,
  circadian_data,
  ts_id_col,
  circadian_id_col,
  ts_day_col,
  circadian_day_col,
  cycle_col
) {

  ts_data <-
    ts_data |>
    dplyr::rename(
      merge_id = dplyr::all_of(ts_id_col),
      merge_day = dplyr::all_of(ts_day_col)
    )

  circadian_data <-
    circadian_data |>
    dplyr::rename(
      merge_id = dplyr::all_of(circadian_id_col),
      merge_day = dplyr::all_of(circadian_day_col)
    )

  ts_data$merge_id <- as.character(ts_data$merge_id)
  circadian_data$merge_id <- as.character(circadian_data$merge_id)

  merged <-
    dplyr::left_join(
      ts_data,
      circadian_data,
      by = c("merge_id", "merge_day", cycle_col)
    )

  attr(merged, "unmatched_rows") <- sum(is.na(merged$Tot_EE))

  merged
}


circadian_parse_time <- function(x) {

  if (inherits(x, "POSIXct")) {
    return(lubridate::with_tz(x, "UTC"))
  }

  suppressWarnings(
    lubridate::parse_date_time(
      as.character(x),
      orders = c("ymd HMS", "ymd HM", "mdy HMS", "mdy HM",
                 "Y/m/d HMS", "Y/m/d HM"),
      tz = "UTC"
    )
  )
}


`%||%` <- function(x, y) if (is.null(x)) y else x
