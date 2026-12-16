# ============================================================
# rhythm.R
# metaboTypeR
#
# Daily rhythm metrics from hourly Promethion data: a 24-hour
# cosinor fit per animal and day, light/dark contrasts, and
# nonparametric rhythm stability over several days.
# ============================================================


#' Rhythm Variables and Metrics
#'
#' `mt_rhythm_variables()` lists the hourly variables whose
#' daily rhythm metaboTypeR can describe. `mt_rhythm_metrics()`
#' lists the metrics calculated for each.
#'
#' @return A data frame.
#'
#' @export

mt_rhythm_variables <- function() {

  data.frame(
    key = c("EE", "RER", "VH2O", "Food", "Water", "PedMeters",
            "AllMeters"),
    label = c("Energy expenditure", "RER", "Water vapor loss",
              "Food intake", "Water intake", "Ambulatory distance",
              "Total distance"),
    unit = c("kcal/hr", "", "g/hr", "g/hr", "g/hr", "m/hr", "m/hr"),
    columns = c("kcal_hr_M", "RER_M", "VH2O_M", "Food_event",
                "Water_event", "PedMeters_event|PedMeters_R",
                "AllMeters_event|AllMeters_R"),
    stringsAsFactors = FALSE
  )
}


#' @rdname mt_rhythm_variables
#' @export

mt_rhythm_metrics <- function() {

  data.frame(
    key = c("MESOR", "Amplitude", "Relative_amplitude", "Acrophase",
            "Rhythm_R2", "Dark_light_ratio", "Dark_share",
            "Interdaily_stability", "Intradaily_variability"),
    label = c("MESOR (rhythm-adjusted mean)", "Amplitude",
              "Relative amplitude", "Acrophase (peak time)",
              "Rhythm fit (R\u00b2)", "Dark/light ratio",
              "Share in dark phase", "Interdaily stability (IS)",
              "Intradaily variability (IV)"),
    unit = c("variable", "variable", "", "hours after lights-on",
             "", "", "%", "", ""),
    level = c(rep("day", 7), "animal", "animal"),
    description = c(
      "Mean of the fitted 24-hour cosine curve.",
      "Half the peak-to-trough difference of the fitted cosine.",
      "Amplitude divided by MESOR: rhythm size relative to the level.",
      paste("Time of the fitted peak, in hours after lights-on (ZT).",
            "Values are unwrapped around the overall mean peak so",
            "times either side of midnight can be averaged."),
      "Share of the day's hourly variation explained by the 24-hour cosine.",
      "Dark-phase mean divided by light-phase mean.",
      "Percentage of the day's total that falls in the dark phase.",
      paste("How similar the daily pattern is from day to day (0-1;",
            "higher = more stable), over the selected days."),
      paste("How fragmented the rhythm is hour to hour (0-2;",
            "higher = more fragmented), over the selected days.")
    ),
    body_mass = FALSE,
    daily = "mean",
    stringsAsFactors = FALSE
  )
}


# Resolve a rhythm variable key (or column name) to a column.

rhythm_column <- function(data, variable) {

  vars <- mt_rhythm_variables()

  if (variable %in% vars$key) {
    spec <- vars$columns[vars$key == variable]
    candidates <- strsplit(spec, "|", fixed = TRUE)[[1]]
    hit <- candidates[candidates %in% names(data)]
    if (!length(hit)) {
      stop("No column for '", variable, "' in the data (looked for ",
           paste(candidates, collapse = ", "), ").", call. = FALSE)
    }
    return(hit[1])
  }

  if (!variable %in% names(data)) {
    stop("Column '", variable, "' not found.", call. = FALSE)
  }

  variable
}


# Hours after lights-on (zeitgeber time) of each timestamp.

zeitgeber_time <- function(times, lights_on) {
  hod <- as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60 +
    as.numeric(format(times, "%S", tz = "UTC")) / 3600
  (hod - lights_on) %% 24
}


# Circular mean of times on a 24-hour clock.

circular_mean_hours <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  a <- 2 * pi * x / 24
  (atan2(mean(sin(a)), mean(cos(a))) * 24 / (2 * pi)) %% 24
}


#' Daily Rhythm Metrics
#'
#' For one hourly variable, fit a 24-hour cosinor
#' (`y = MESOR + b cos(2 pi t / 24) + c sin(2 pi t / 24)`, with
#' `t` in hours after lights-on) to each animal's data for each
#' experimental day, and add light/dark contrasts.
#'
#' Days run from lights-on to lights-on (`exp.phase_day`, as in
#' [merge_circadian()]). Days with fewer than `min_hours` hourly
#' values are skipped.
#'
#' Acrophase is reported in hours after lights-on. Because a
#' peak at 23.5 and one at 0.5 are an hour apart, not 23,
#' acrophases are unwrapped to lie within 12 hours of the
#' overall circular mean, so they can be averaged and modelled.
#'
#' @param data Hourly data with `DateTime`, and either
#'   `exp.phase_day` and `Cycle` or `start_time`.
#' @param variable A key from [mt_rhythm_variables()] (e.g.
#'   `"EE"`) or a column name.
#' @param subject_var Animal identifier.
#' @param lights_on,lights_off Light schedule (hours, 0-23).
#' @param min_hours Hourly values needed for a day to be used.
#'
#' @return A data frame of class `metabo_rhythm_table`, one row
#'   per animal and day, with the metrics of
#'   [mt_rhythm_metrics()] (except the stability metrics) and
#'   the animal-level columns. It can be passed to
#'   [mt_compare_outcome()].
#'
#' @export

mt_rhythm_table <- function(
    data,
    variable,
    subject_var = "subject.id",
    lights_on,
    lights_off,
    min_hours = 20
) {

  if (missing(lights_on) || missing(lights_off)) {
    stop("lights_on and lights_off are required.", call. = FALSE)
  }

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  column <- rhythm_column(data, variable)

  if (!all(c(subject_var, "DateTime") %in% names(data))) {
    stop("The data needs '", subject_var, "' and 'DateTime'.",
         call. = FALSE)
  }

  data <- add_phase_columns(data, lights_on, lights_off)
  times <- circadian_parse_time(data$DateTime)

  d <- data.frame(
    subject = as.character(data[[subject_var]]),
    day = data$exp.phase_day,
    light = data$Cycle == 1,
    zt = zeitgeber_time(times, lights_on),
    y = as.numeric(data[[column]]),
    stringsAsFactors = FALSE
  )

  keep <- !is.na(d$y) & !is.na(d$day) & !is.na(d$zt)
  d <- d[keep, , drop = FALSE]
  data <- data[keep, , drop = FALSE]

  key <- paste(d$subject, d$day, sep = "\r")
  groups <- split(seq_len(nrow(d)), key)

  rows <- lapply(groups, function(i) {
    x <- d[i, , drop = FALSE]
    if (nrow(x) < min_hours) return(NULL)
    w <- 2 * pi * x$zt / 24
    X <- cbind(1, cos(w), sin(w))
    fit <- stats::lm.fit(X, x$y)
    b <- fit$coefficients
    if (anyNA(b)) return(NULL)
    sst <- sum((x$y - mean(x$y))^2)
    light_mean <- mean(x$y[x$light])
    dark_mean <- mean(x$y[!x$light])
    total <- sum(x$y)
    data.frame(
      subject = x$subject[1],
      exp.phase_day = x$day[1],
      Hours = nrow(x),
      MESOR = b[[1]],
      Amplitude = sqrt(b[[2]]^2 + b[[3]]^2),
      Acrophase_clock = (atan2(b[[3]], b[[2]]) * 24 / (2 * pi)) %% 24,
      Rhythm_R2 = if (sst > 0) 1 - sum(fit$residuals^2) / sst else NA_real_,
      Light_mean = light_mean,
      Dark_mean = dark_mean,
      Dark_light_ratio = if (is.finite(light_mean) && light_mean != 0) {
        dark_mean / light_mean
      } else NA_real_,
      Dark_share = if (total != 0) {
        100 * sum(x$y[!x$light]) / total
      } else NA_real_,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)

  if (is.null(out) || nrow(out) == 0L) {
    stop("No animal has a day with at least ", min_hours,
         " hourly values of ", column, ".", call. = FALSE)
  }

  out$Relative_amplitude <- ifelse(out$MESOR != 0,
                                   out$Amplitude / out$MESOR, NA_real_)

  # Unwrap acrophase around the overall circular mean.
  centre <- circular_mean_hours(out$Acrophase_clock)
  out$Acrophase <- centre +
    ((out$Acrophase_clock - centre + 12) %% 24) - 12

  names(out)[names(out) == "subject"] <- subject_var

  animal_vars <- animal_level_vars(data, subject_var, skip = column)
  animal_covariates <- animal_level_numeric(data, subject_var,
                                            skip = column)
  first <- !duplicated(as.character(data[[subject_var]]))
  lookup <- data[first, unique(c(subject_var,
                                 intersect(c("run_id", "Animal", "animal"),
                                           names(data)),
                                 animal_vars, animal_covariates)), drop = FALSE]
  lookup[[subject_var]] <- as.character(lookup[[subject_var]])
  out <- merge(out, lookup, by = subject_var, all.x = TRUE, sort = FALSE)

  out <- out[order(out[[subject_var]], out$exp.phase_day), , drop = FALSE]
  rownames(out) <- NULL

  metrics <- mt_rhythm_metrics()
  catalog <- metrics[metrics$level == "day", , drop = FALSE]
  catalog$domain <- "Rhythm"
  catalog$source <- "hourly"
  catalog$columns <- column
  catalog$column <- catalog$key

  structure(
    out,
    catalog = catalog,
    animal_vars = animal_vars,
    animal_covariates = animal_covariates,
    subject_var = subject_var,
    variable = column,
    acrophase_centre = centre,
    lights = c(on = lights_on, off = lights_off),
    class = c("metabo_rhythm_table", "data.frame")
  )
}


#' Rhythm Stability Over Several Days
#'
#' Nonparametric rhythm measures per animal over the selected
#' days (Van Someren et al., 1999):
#'
#' * Interdaily stability (IS): variance of the average 24-hour
#'   profile relative to total variance; 0-1, higher means the
#'   daily pattern repeats more closely from day to day.
#' * Intradaily variability (IV): mean squared hour-to-hour
#'   change relative to total variance; about 0-2, higher means a
#'   more fragmented rhythm.
#'
#' @inheritParams mt_rhythm_table
#' @param day_range Optional length-2 range of `exp.phase_day`.
#' @param min_days Days with at least `min_hours` values needed.
#'
#' @return A data frame (class `metabo_rhythm_stability`) with
#'   one row per animal: `Interdaily_stability`,
#'   `Intradaily_variability`, `Days`, `Hours` and the
#'   animal-level columns. It can be passed to
#'   [mt_compare_outcome()].
#'
#' @export

mt_rhythm_stability <- function(
    data,
    variable,
    subject_var = "subject.id",
    lights_on,
    lights_off,
    day_range = NULL,
    min_hours = 20,
    min_days = 2
) {

  if (missing(lights_on) || missing(lights_off)) {
    stop("lights_on and lights_off are required.", call. = FALSE)
  }

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  column <- rhythm_column(data, variable)
  data <- add_phase_columns(data, lights_on, lights_off)

  if (!is.null(day_range)) {
    data <- data[data$exp.phase_day >= day_range[1] &
                   data$exp.phase_day <= day_range[2], , drop = FALSE]
  }

  times <- circadian_parse_time(data$DateTime)
  data$.zt_bin <- floor(zeitgeber_time(times, lights_on))
  data$.time <- as.numeric(times)
  data$.y <- as.numeric(data[[column]])

  subjects <- unique(as.character(data[[subject_var]]))

  rows <- lapply(subjects, function(s) {
    x <- data[as.character(data[[subject_var]]) == s &
                !is.na(data$.y), , drop = FALSE]
    per_day <- table(x$exp.phase_day)
    good_days <- as.numeric(names(per_day)[per_day >= min_hours])
    x <- x[x$exp.phase_day %in% good_days, , drop = FALSE]
    if (length(good_days) < min_days) return(NULL)
    x <- x[order(x$.time), , drop = FALSE]

    y <- x$.y
    n <- length(y)
    m <- mean(y)
    total_ss <- sum((y - m)^2)
    if (total_ss == 0) return(NULL)

    profile <- tapply(y, x$.zt_bin, mean)
    p <- length(profile)

    # Hour-to-hour differences only between consecutive hours.
    gap <- diff(x$.time) / 3600
    consecutive <- abs(gap - 1) < 0.25
    dy <- diff(y)[consecutive]

    data.frame(
      subject = s,
      Interdaily_stability = (n * sum((profile - m)^2)) / (p * total_ss),
      Intradaily_variability = if (length(dy)) {
        (n * sum(dy^2)) / (length(dy) * total_ss)
      } else NA_real_,
      Days = length(good_days),
      Hours = n,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)

  if (is.null(out) || nrow(out) == 0L) {
    stop("No animal has at least ", min_days, " days with ", min_hours,
         " hourly values of ", column, ".", call. = FALSE)
  }

  names(out)[names(out) == "subject"] <- subject_var

  animal_vars <- animal_level_vars(data, subject_var,
                                   skip = c(column, ".zt_bin", ".time",
                                            ".y"))
  animal_covariates <- animal_level_numeric(
    data, subject_var, skip = c(column, ".zt_bin", ".time", ".y"))
  first <- !duplicated(as.character(data[[subject_var]]))
  lookup <- data[first, unique(c(subject_var,
                                 intersect(c("run_id", "Animal", "animal"),
                                           names(data)),
                                 animal_vars, animal_covariates)), drop = FALSE]
  lookup[[subject_var]] <- as.character(lookup[[subject_var]])
  out <- merge(out, lookup, by = subject_var, all.x = TRUE, sort = FALSE)

  # mt_compare_outcome() filters on exp.phase_day; one row per
  # animal spans the whole window.
  out$exp.phase_day <- if (is.null(day_range)) 1 else day_range[1]

  metrics <- mt_rhythm_metrics()
  catalog <- metrics[metrics$level == "animal", , drop = FALSE]
  catalog$domain <- "Rhythm"
  catalog$source <- "hourly"
  catalog$columns <- column
  catalog$column <- catalog$key

  rownames(out) <- NULL

  structure(
    out,
    catalog = catalog,
    animal_vars = animal_vars,
    animal_covariates = animal_covariates,
    subject_var = subject_var,
    variable = column,
    class = c("metabo_rhythm_stability", "data.frame")
  )
}


#' Average 24-Hour Profile
#'
#' Mean of an hourly variable at each hour after lights-on, per
#' animal over the selected days, for plotting daily profiles.
#'
#' @inheritParams mt_rhythm_stability
#'
#' @return A data frame with `subject_var`, `ZT` (hour after
#'   lights-on, bin start), `value` and the animal-level
#'   columns.
#'
#' @export

mt_daily_profile <- function(
    data,
    variable,
    subject_var = "subject.id",
    lights_on,
    lights_off,
    day_range = NULL
) {

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  column <- rhythm_column(data, variable)
  data <- add_phase_columns(data, lights_on, lights_off)

  if (!is.null(day_range)) {
    data <- data[data$exp.phase_day >= day_range[1] &
                   data$exp.phase_day <= day_range[2], , drop = FALSE]
  }

  times <- circadian_parse_time(data$DateTime)
  zt <- floor(zeitgeber_time(times, lights_on))
  y <- as.numeric(data[[column]])
  ok <- !is.na(y)

  agg <- stats::aggregate(
    y[ok],
    list(subject = as.character(data[[subject_var]])[ok], ZT = zt[ok]),
    mean
  )
  names(agg) <- c(subject_var, "ZT", "value")

  animal_vars <- animal_level_vars(data, subject_var, skip = column)
  first <- !duplicated(as.character(data[[subject_var]]))
  lookup <- data[first, unique(c(subject_var,
                                 intersect(c("Animal", "animal"),
                                           names(data)),
                                 animal_vars)), drop = FALSE]
  lookup[[subject_var]] <- as.character(lookup[[subject_var]])

  out <- merge(agg, lookup, by = subject_var, all.x = TRUE)
  out[order(out[[subject_var]], out$ZT), , drop = FALSE]
}
