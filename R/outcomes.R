# ============================================================
# outcomes.R
# metaboTypeR
#
# Phase- and day-level outcomes from Promethion data, and
# group comparisons adjusted for body mass. Column definitions
# follow the Sable Systems Data Analysis Guide (CS-008G).
# ============================================================


#' Outcome Catalog
#'
#' The outcomes metaboTypeR summarizes per light/dark phase and
#' per day, with their source columns, units and how they
#' combine across a day.
#'
#' Circadian outcomes come from the macro's 12-hour summaries
#' (merged with [merge_circadian()]); hourly outcomes are
#' aggregated from the time-series data.
#'
#' * `daily = "sum"`: amounts (kcal, g, m, bouts, hours) are
#'   added over the light and dark phase.
#' * `daily = "mean"`: rates, ratios and percentages are
#'   averaged over the two phases.
#' * `body_mass`: whether group comparisons adjust for body
#'   mass by default (energy expenditure outcomes).
#'
#' @return A data frame with one row per outcome.
#'
#' @export

mt_outcome_catalog <- function() {

  row <- function(key, label, domain, unit, source, columns, daily,
                  body_mass = FALSE, description = "") {
    data.frame(key = key, label = label, domain = domain, unit = unit,
               source = source, columns = columns, daily = daily,
               body_mass = body_mass, description = description,
               stringsAsFactors = FALSE)
  }

  rbind(
    row("TEE", "Total energy expenditure (TEE)", "Energy expenditure",
        "kcal", "circadian", "Tot_EE", "sum", TRUE,
        "Sum of energy expenditure over the phase (Tot_EE)."),
    row("EE", "Mean energy expenditure", "Energy expenditure",
        "kcal/hr", "circadian", "Avg_EE", "mean", TRUE,
        "Mean energy expenditure over the phase (Avg_EE)."),
    row("REE", "Resting energy expenditure (REE)", "Energy expenditure",
        "kcal/hr", "circadian", "QR_EE_30", "mean", TRUE,
        "EE during the lowest-activity 30 minutes (QR_EE_30)."),
    row("BEE", "Basal energy expenditure", "Energy expenditure",
        "kcal/hr", "circadian", "R_EE_30", "mean", TRUE,
        "EE during the lowest-EE 30 minutes (R_EE_30)."),
    row("AEE", "Active energy expenditure (AEE)", "Energy expenditure",
        "kcal/hr", "circadian", "QA_EE_15", "mean", TRUE,
        "EE during the most active 15-minute non-quiet period (QA_EE_15)."),
    row("EE_hourly", "Energy expenditure (hourly data)",
        "Energy expenditure", "kcal/hr", "hourly", "kcal_hr_M", "mean",
        TRUE, "Mean of hourly kcal_hr_M over the phase."),
    row("TEE_hourly", "Total energy expenditure (hourly data)",
        "Energy expenditure", "kcal", "hourly", "kcal_hr_M", "sum", TRUE,
        "Sum of hourly kcal_hr_M over the phase (same hours as intake)."),

    row("EnergyIntake", "Energy intake", "Energy balance", "kcal",
        "derived", "Diet_kcal_per_g", "sum", FALSE,
        "QC'd hourly food intake x diet kcal/g."),
    row("EnergyBalance", "Energy balance", "Energy balance", "kcal",
        "derived", "Diet_kcal_per_g", "sum", FALSE,
        "Energy intake minus total energy expenditure (hourly data), over the same hours."),

    row("RER", "Respiratory exchange ratio", "RER", "", "circadian",
        "Avg_RER", "mean", FALSE, "Mean RER over the phase (Avg_RER)."),
    row("RER_rest", "Resting RER", "RER", "", "circadian", "QR_RER_30",
        "mean", FALSE, "RER during the lowest-activity 30 minutes."),
    row("RER_active", "Active RER", "RER", "", "circadian", "QA_RER_15",
        "mean", FALSE, "RER during the most active 15 minutes."),
    row("RER_hourly", "RER (hourly data)", "RER", "", "hourly", "RER_M",
        "mean", FALSE, "Mean of hourly RER_M over the phase."),

    row("VH2O", "Water vapor loss (VH2O)", "Water loss", "g/hr",
        "circadian", "Avg_VH2O", "mean", FALSE,
        "Mean rate of water vapor loss (Avg_VH2O)."),
    row("VH2O_hourly", "Water vapor loss (hourly data)", "Water loss",
        "g/hr", "hourly", "VH2O_M", "mean", FALSE,
        "Mean of hourly VH2O_M over the phase."),

    row("Food", "Food intake", "Feeding", "g", "hourly", "Food_event",
        "sum", FALSE,
        "Sum of QC'd hourly food intake (hopper mass change)."),
    row("Food_events", "Food intake in detected bouts", "Feeding", "g",
        "circadian", "UptakeA_N*UptakeA_g", "sum", FALSE,
        "Feeding bouts x mean bout size, from the macro's intake-event detection."),
    row("Food_bouts", "Feeding bouts", "Feeding", "bouts", "circadian",
        "UptakeA_N", "sum", FALSE, "Number of food intake events."),
    row("Food_bout_size", "Feeding bout size", "Feeding", "g",
        "circadian", "UptakeA_g", "mean", FALSE,
        "Mean food eaten per intake event."),
    row("Food_bout_duration", "Feeding bout duration", "Feeding", "min",
        "circadian", "UptakeA_min", "mean", FALSE,
        "Mean duration of food intake events."),
    row("Food_interbout", "Time between feeding bouts", "Feeding", "min",
        "circadian", "InterUptakeA_min", "mean", FALSE,
        "Mean interval between food intake events."),

    row("Water", "Water intake", "Drinking", "g", "hourly", "Water_event",
        "sum", FALSE,
        "Sum of QC'd hourly water intake (dispenser mass change)."),
    row("Water_events", "Water intake in detected bouts", "Drinking", "g",
        "circadian", "UptakeWA_N*UptakeWA_g|UptakeW_N*UptakeW_g", "sum",
        FALSE,
        "Drinking bouts x mean bout size, from the macro's intake-event detection."),
    row("Water_bouts", "Drinking bouts", "Drinking", "bouts",
        "circadian", "UptakeWA_N|UptakeW_N", "sum", FALSE,
        "Number of water intake events."),
    row("Water_bout_size", "Drinking bout size", "Drinking", "g",
        "circadian", "UptakeWA_g|UptakeW_g", "mean", FALSE,
        "Mean water drunk per intake event."),
    row("Water_bout_duration", "Drinking bout duration", "Drinking",
        "min", "circadian", "UptakeWA_min|UptakeW_min", "mean", FALSE,
        "Mean duration of water intake events."),
    row("Water_interbout", "Time between drinking bouts", "Drinking",
        "min", "circadian", "InterUptakeWA_min|InterUptakeW_min", "mean",
        FALSE, "Mean interval between water intake events."),

    row("PedMeters", "Ambulatory distance", "Movement", "m",
        "circadian", "PedMeters", "sum", FALSE,
        "Directed locomotion (>= 1 cm/s), excluding wheel."),
    row("AllMeters", "Total distance", "Movement", "m", "circadian",
        "AllMeters", "sum", FALSE,
        "All movement in the beam array, including fine movement."),
    row("FineMeters", "Fine movement", "Movement", "m", "circadian",
        "AllMeters-PedMeters", "sum", FALSE,
        "AllMeters minus PedMeters: grooming, scratching and other fine movement."),
    row("PedSpeed", "Walking speed", "Movement", "m/s", "circadian",
        "PedSpeed", "mean", FALSE, "Mean directed locomotion speed."),
    row("Walk_pct", "Time walking", "Movement", "%", "circadian",
        "Walk_pct", "mean", FALSE, "Time in ambulatory locomotion."),
    row("Still_pct", "Time still", "Movement", "%", "circadian",
        "Still_pct", "mean", FALSE,
        "Quiet time: not eating, drinking, grooming or moving."),
    row("Sleep_pct", "Time asleep", "Movement", "%", "circadian",
        "Sleep_pct", "mean", FALSE, "Quiet for more than 40 seconds."),
    row("Sleep_hrs", "Sleep", "Movement", "hours", "circadian",
        "Sleep_hrs", "sum", FALSE, "Hours asleep."),
    row("PedMeters_hourly", "Ambulatory distance (hourly QC data)",
        "Movement", "m", "hourly", "PedMeters_event", "sum", FALSE,
        "Sum of QC'd hourly ambulatory distance."),
    row("AllMeters_hourly", "Total distance (hourly QC data)",
        "Movement", "m", "hourly", "AllMeters_event", "sum", FALSE,
        "Sum of QC'd hourly total distance."),

    row("BodyMass_hourly", "Body mass", "Body mass",
        "g", "hourly", "BodyMass_QC|BodyMass_Mnz", "mean", FALSE,
        "Mean of hourly QC'd body mass over the phase."),
    row("BodyMass", "Body mass (macro circadian file)", "Body mass", "g", "circadian",
        "BodyMass_g", "mean", FALSE, "Mean body mass over the phase.")
  )
}


# Resolve which catalog outcomes a dataset can provide.

outcome_columns <- function(catalog, data_names) {

  vapply(catalog$columns, function(spec) {
    candidates <- strsplit(spec, "|", fixed = TRUE)[[1]]
    ok <- vapply(candidates, function(cand) {
      all(strsplit(cand, "[-*]")[[1]] %in% data_names)
    }, logical(1))
    if (any(ok)) candidates[ok][1] else NA_character_
  }, character(1), USE.NAMES = FALSE)
}


# Phase day and cycle for hourly rows, when merge_circadian()
# has not already added them.

add_phase_columns <- function(data, lights_on, lights_off,
                              datetime_col = "DateTime",
                              start_col = "start_time",
                              run_col = "run_id") {

  if (all(c("exp.phase_day", "Cycle") %in% names(data)) &&
      !anyNA(data$exp.phase_day)) {
    return(data)
  }

  if (is.null(lights_on) || is.null(lights_off)) {
    stop("lights_on and lights_off are needed to assign light/dark ",
         "phases.", call. = FALSE)
  }

  if (!all(c(datetime_col, start_col) %in% names(data))) {
    stop("The data needs '", datetime_col, "' and '", start_col,
         "' columns to assign light/dark phases.", call. = FALSE)
  }

  times <- circadian_parse_time(data[[datetime_col]])
  starts <- circadian_parse_time(data[[start_col]])
  shift <- lights_on * 3600

  hour_of_day <- as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60

  light <- if (lights_on < lights_off) {
    hour_of_day >= lights_on & hour_of_day < lights_off
  } else {
    hour_of_day >= lights_on | hour_of_day < lights_off
  }

  data$exp.phase_day <- as.numeric(
    as.Date(times - shift, tz = "UTC") -
      as.Date(starts - shift, tz = "UTC")
  ) + 1
  data$Cycle <- as.integer(light)

  data
}


#' Phase-Level Outcome Table
#'
#' Summarize hourly data, and any merged circadian summaries,
#' to one row per animal, experimental phase day and light/dark
#' phase.
#'
#' Circadian outcomes take the macro's value for the phase.
#' Hourly outcomes are averaged (rates) or summed (amounts)
#' over the hours of the phase. A phase is `Full` when it has
#' at least `min_hours` hourly rows; partial phases at the start
#' and end of a run are kept but flagged.
#'
#' Animal-level columns (those with one value per animal, such
#' as group, sex or treatment) are carried along for grouping.
#'
#' @param data Hourly data, ideally from [mt_import_runs()]
#'   with a circadian file. Needs `exp.phase_day` and `Cycle`
#'   (from [merge_circadian()]), or `DateTime`, `start_time`
#'   and `lights_on`/`lights_off` to derive them.
#' @param subject_var Animal identifier.
#' @param lights_on,lights_off Light schedule, used only when
#'   `exp.phase_day` and `Cycle` are missing.
#' @param min_hours Hours needed for a full phase.
#'
#' @return A data frame of class `metabo_phase_table`, with
#'   columns `subject_var`, `exp.phase_day`, `Cycle`, `Phase`,
#'   `Hours`, `Full`, the animal-level columns and one column
#'   per available outcome (named by its catalog key).
#'   Attribute `catalog`: the available outcomes.
#'
#' @export

mt_phase_table <- function(
    data,
    subject_var = "subject.id",
    lights_on = NULL,
    lights_off = NULL,
    min_hours = 10
) {

  data <- as.data.frame(data, stringsAsFactors = FALSE)

  if (!subject_var %in% names(data)) {
    stop("Column '", subject_var, "' not found.", call. = FALSE)
  }

  if (nrow(data) == 0L) {
    stop("No rows in the data.", call. = FALSE)
  }

  data <- add_phase_columns(data, lights_on, lights_off)
  data <- data[!is.na(data$exp.phase_day) & !is.na(data$Cycle), ,
               drop = FALSE]

  if (nrow(data) == 0L) {
    stop("No rows with a light/dark phase.", call. = FALSE)
  }

  catalog <- mt_outcome_catalog()
  catalog$column <- outcome_columns(catalog, names(data))
  catalog <- catalog[!is.na(catalog$column), , drop = FALSE]

  if (nrow(catalog) == 0L) {
    stop("No known outcome columns found in the data.", call. = FALSE)
  }

  key <- paste(data[[subject_var]], data$exp.phase_day, data$Cycle,
               sep = "\r")
  group <- match(key, unique(key))
  first <- !duplicated(group)

  out <- data.frame(
    data[[subject_var]][first],
    exp.phase_day = data$exp.phase_day[first],
    Cycle = as.integer(data$Cycle[first]),
    stringsAsFactors = FALSE
  )
  names(out)[1] <- subject_var

  if ("run_id" %in% names(data)) {
    out$run_id <- data$run_id[first]
  }

  out$Phase <- factor(ifelse(out$Cycle == 1, "Light", "Dark"),
                      levels = c("Light", "Dark"))
  out$Hours <- as.numeric(tabulate(group))

  # Animal-level columns: one value per animal.
  animal_vars <- animal_level_vars(
    data, subject_var,
    skip = unlist(strsplit(catalog$columns, "[-|*]"))
  )

  for (col in animal_vars) {
    out[[col]] <- data[[col]][first]
  }

  # A cage/animal label besides the subject ID (e.g. Animal "1_1"
  # for subject.id 3414), kept for tooltips and exports.
  for (col in setdiff(intersect(c("Animal", "animal"), names(data)),
                      c(subject_var, animal_vars))) {
    out[[col]] <- as.character(data[[col]][first])
  }

  # Numeric animal-level covariates (lean mass, fat mass, ...).
  animal_covariates <- animal_level_numeric(
    data, subject_var,
    skip = c("Diet_kcal_per_g", unlist(strsplit(catalog$columns, "[-|*]")))
  )
  if (length(animal_covariates)) {
    lookup <- data[!duplicated(data[[subject_var]]),
                   c(subject_var, animal_covariates), drop = FALSE]
    idx <- match(out[[subject_var]], lookup[[subject_var]])
    for (col in animal_covariates) {
      out[[col]] <- lookup[[col]][idx]
    }
  }

  # Outcomes.
  sums <- function(x) {
    ok <- !is.na(x)
    s <- rowsum(ifelse(ok, x, 0), group, reorder = TRUE)[, 1]
    n <- rowsum(as.numeric(ok), group, reorder = TRUE)[, 1]
    list(sum = ifelse(n > 0, s, NA_real_), n = n)
  }

  first_value <- function(x) {
    ok <- which(!is.na(x))
    idx <- ok[!duplicated(group[ok])]
    v <- rep(NA_real_, max(group))
    v[group[idx]] <- x[idx]
    v
  }

  for (i in seq_len(nrow(catalog))) {

    if (catalog$source[i] == "derived") next

    spec <- catalog$column[i]

    value <- if (grepl("[-*]", spec)) {
      parts <- strsplit(spec, "[-*]")[[1]]
      a <- first_value(as.numeric(data[[parts[1]]]))
      b <- first_value(as.numeric(data[[parts[2]]]))
      if (grepl("*", spec, fixed = TRUE)) a * b else a - b
    } else if (catalog$source[i] == "circadian") {
      first_value(as.numeric(data[[spec]]))
    } else {
      s <- sums(as.numeric(data[[spec]]))
      if (catalog$daily[i] == "sum") s$sum else s$sum / s$n
    }

    out[[catalog$key[i]]] <- value
  }

  # Energy intake and balance, when a diet is recorded.
  derived <- catalog$source == "derived"
  if (any(derived)) {
    if (all(c("Food", "TEE_hourly") %in% names(out))) {
      kcal_g <- first_value(as.numeric(data$Diet_kcal_per_g))
      out$EnergyIntake <- out$Food * kcal_g
      out$EnergyBalance <- out$EnergyIntake - out$TEE_hourly
    } else {
      catalog <- catalog[!derived, , drop = FALSE]
    }
  }

  # Hours the macro covered in each phase, when it reports them.
  circ_hours <- if (all(c("TEE", "EE") %in% names(out))) {
    out$TEE / out$EE
  } else NA_real_

  out$Full <- out$Hours >= min_hours &
    (is.na(circ_hours) | circ_hours >= min_hours)

  out <- out[order(out[[subject_var]], out$exp.phase_day, -out$Cycle), ,
             drop = FALSE]
  rownames(out) <- NULL

  notes <- c(intake_sum_notes(data, key, group, first),
             body_mass_notes(out))

  structure(
    out,
    catalog = catalog,
    animal_vars = animal_vars,
    animal_covariates = animal_covariates,
    subject_var = subject_var,
    notes = notes,
    class = c("metabo_phase_table", "data.frame")
  )
}


#' Daily Outcome Table
#'
#' Combine the light and dark phase of each experimental day:
#' amounts are added and rates averaged, following
#' [mt_outcome_catalog()]. Only days with a full light and a
#' full dark phase are kept.
#'
#' @param phase_table Output of [mt_phase_table()].
#'
#' @return A data frame with one row per animal and day.
#'
#' @export

mt_daily_table <- function(phase_table) {

  catalog <- attr(phase_table, "catalog")
  subject_var <- attr(phase_table, "subject_var")
  animal_vars <- attr(phase_table, "animal_vars")

  if (is.null(catalog)) {
    stop("phase_table must come from mt_phase_table().", call. = FALSE)
  }

  p <- phase_table[phase_table$Full, , drop = FALSE]
  key <- paste(p[[subject_var]], p$exp.phase_day, sep = "\r")

  both <- tapply(p$Cycle, key, function(x) setequal(x, c(0L, 1L)))
  p <- p[both[key], , drop = FALSE]
  key <- paste(p[[subject_var]], p$exp.phase_day, sep = "\r")
  group <- match(key, unique(key))
  first <- !duplicated(group)

  animal_covariates <- attr(phase_table, "animal_covariates")

  keep <- c(subject_var, intersect(c("run_id", "Animal", "animal"),
                                   names(p)), "exp.phase_day",
            animal_vars, animal_covariates)
  out <- p[first, keep, drop = FALSE]

  for (i in seq_len(nrow(catalog))) {
    k <- catalog$key[i]
    x <- p[[k]]
    s <- rowsum(x, group, reorder = TRUE)[, 1]
    out[[k]] <- if (catalog$daily[i] == "sum") s else s / 2
  }

  rownames(out) <- NULL

  structure(
    out,
    catalog = catalog,
    animal_vars = animal_vars,
    animal_covariates = animal_covariates,
    subject_var = subject_var,
    class = c("metabo_daily_table", "data.frame")
  )
}


#' Compare an Outcome Between Groups
#'
#' Fit a linear mixed model of one outcome on the chosen group
#' factors (all interactions), with light/dark phase when the
#' table is phase-level, experimental day, and optionally
#' covariates such as lean mass or body mass (ANCOVA). Random
#' intercepts for animal and, when there are 3 or more runs,
#' for run. Report the ANOVA table (type III, Satterthwaite
#' degrees of freedom), estimated marginal means at the mean
#' covariate values and mean day, and pairwise group contrasts
#' (Tukey adjusted) within each phase.
#'
#' When covariates are used, a second model with group x
#' covariate terms tests whether the covariate slopes are equal
#' across groups, as ANCOVA assumes.
#'
#' @param table Output of [mt_phase_table()] (only full phases
#'   are used), [mt_daily_table()], [mt_rhythm_table()] or
#'   [mt_rhythm_stability()].
#' @param outcome Outcome column.
#' @param factors Group factors, e.g. `c("injury",
#'   "housing_temp")`.
#' @param body_mass Kept for compatibility: a body mass column,
#'   `NULL`, or `"auto"`. Ignored when `covariates` is given.
#'   `"auto"` follows the outcome catalog: energy outcomes are
#'   adjusted for lean mass (`LeanMass_g`) if available,
#'   otherwise hourly QC'd body mass.
#' @param day How experimental day enters the model:
#'   `"linear"` (default), `"factor"` or `"none"`.
#' @param day_range Optional length-2 range of
#'   `exp.phase_day` to analyse.
#' @param covariates Character vector of covariate columns,
#'   e.g. `"LeanMass_g"` or `c("LeanMass_g", "FatMass_g")`;
#'   `character()` for none.
#' @param run_effect Include run (`run_id`) as a random
#'   intercept when there are 3 or more runs.
#' @param check_slopes Test equal covariate slopes across groups.
#'
#' @return A list of class `metabo_outcome_comparison` with
#'   `model`, `anova`, `emmeans`, `contrasts`, `covariates`
#'   (column, mean and slope), `slope_check`, `body_mass` (the
#'   first covariate, for compatibility), `formula`, `run_effect`,
#'   `notes`, `n_subjects`, `n_obs`, `singular`, `mixed` and
#'   `data`.
#'
#' @export

mt_compare_outcome <- function(
    table,
    outcome,
    factors,
    body_mass = "auto",
    day = c("linear", "factor", "none"),
    day_range = NULL,
    covariates = NULL,
    run_effect = TRUE,
    check_slopes = TRUE
) {

  day <- match.arg(day)
  catalog <- attr(table, "catalog")
  subject_var <- attr(table, "subject_var")
  notes <- character()

  if (is.null(catalog) || is.null(subject_var)) {
    stop("table must come from mt_phase_table() or mt_daily_table().",
         call. = FALSE)
  }

  if (!outcome %in% names(table)) {
    stop("Outcome '", outcome, "' is not in the table.", call. = FALSE)
  }

  factors <- as.character(factors)

  if (length(factors) == 0L) {
    stop("Choose at least one group factor.", call. = FALSE)
  }

  missing_factors <- setdiff(factors, names(table))

  if (length(missing_factors) > 0L) {
    stop("Group factor(s) not found: ",
         paste(missing_factors, collapse = ", "), ".", call. = FALSE)
  }

  covariates <- resolve_covariates(covariates, body_mass, catalog,
                                   outcome, table)

  d <- as.data.frame(table, stringsAsFactors = FALSE)

  if ("Full" %in% names(d)) {
    d <- d[d$Full, , drop = FALSE]
  }

  if (!is.null(day_range)) {
    d <- d[d$exp.phase_day >= day_range[1] &
             d$exp.phase_day <= day_range[2], , drop = FALSE]
  }

  needed <- c(outcome, factors, subject_var, "exp.phase_day", covariates)
  d <- d[stats::complete.cases(d[, needed, drop = FALSE]), , drop = FALSE]

  if (nrow(d) == 0L) {
    stop("No complete observations for this outcome and these ",
         "factors.", call. = FALSE)
  }

  for (f in factors) {
    d[[f]] <- factor(d[[f]])
    if (nlevels(d[[f]]) < 2L) {
      stop("Factor '", f, "' has only one level in the data used.",
           call. = FALSE)
    }
  }

  by_phase <- "Phase" %in% names(d) && length(unique(d$Phase)) > 1L

  d$.y <- d[[outcome]]
  d$.subject <- factor(d[[subject_var]])

  terms <- paste(c(factors, if (by_phase) "Phase"), collapse = " * ")

  # A single day (or one value per animal) leaves nothing to model.
  if (length(unique(d$exp.phase_day)) < 2L) {
    day <- "none"
  }

  if (day == "linear") {
    d$.day <- d$exp.phase_day - mean(d$exp.phase_day)
    terms <- paste(terms, "+ .day")
  } else if (day == "factor") {
    d$.day <- factor(d$exp.phase_day)
    if (nlevels(d$.day) > 1L) terms <- paste(terms, "+ .day")
  }

  cov <- model_covariates(d, covariates)
  d <- cov$d
  if (length(cov$terms)) {
    terms <- paste(terms, "+", paste(cov$terms, collapse = " + "))
  }

  run <- model_run_check(d, run_effect, factors)
  notes <- c(notes, run$notes)
  if (run$use) d$.run <- factor(d$run_id)

  # One row per animal (e.g. per-animal rhythm stability): no
  # random intercept per animal.
  repeated <- any(duplicated(d$.subject))
  fixed <- paste(".y ~", terms)

  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old), add = TRUE)

  fit <- fit_metabo_model(fixed, d,
                          subject = if (repeated) "intercept" else "none",
                          run = run$use)
  model <- fit$model
  notes <- c(notes, fit$notes)
  mixed <- inherits(model, "merMod")

  anova_table <- model_anova(model, cov$info)

  spec <- stats::as.formula(paste(
    "~", paste(factors, collapse = " * "),
    if (by_phase) "| Phase" else ""
  ))

  emm <- if (mixed) {
    emmeans::emmeans(model, spec, lmer.df = "satterthwaite")
  } else {
    emmeans::emmeans(model, spec)
  }

  emm_table <- as.data.frame(summary(emm))
  names(emm_table)[names(emm_table) == "emmean"] <- "Mean"

  contrast_table <- as.data.frame(summary(
    emmeans::contrast(emm, method = "pairwise", adjust = "tukey"),
    infer = c(TRUE, TRUE)
  ))

  cov_info <- model_covariate_slopes(model, cov$info)

  slope_check <- if (isTRUE(check_slopes) && nrow(cov_info)) {
    model_slope_check(fixed, d, factors, cov$info, fit$subject, fit$run)
  } else NULL
  notes <- c(notes, slope_check_notes(slope_check))

  structure(
    list(
      model = model,
      anova = anova_table,
      emmeans = emm_table,
      contrasts = contrast_table,
      covariates = cov_info,
      slope_check = slope_check,
      body_mass = list(
        column = if (nrow(cov_info)) cov_info$Column[1] else NULL,
        mean = if (nrow(cov_info)) cov_info$Mean[1] else NA_real_,
        slope = if (nrow(cov_info)) cov_info$Slope[1] else NA_real_
      ),
      formula = paste(deparse(fit$formula), collapse = " "),
      outcome = outcome,
      factors = factors,
      by_phase = by_phase,
      day = day,
      run_effect = fit$run,
      notes = notes,
      n_subjects = nlevels(d$.subject),
      n_obs = nrow(d),
      singular = mixed && lme4::isSingular(model),
      mixed = mixed,
      data = d
    ),
    class = "metabo_outcome_comparison"
  )
}


# Per-animal means over the analysed days, for plotting.

outcome_animal_means <- function(comparison) {

  d <- comparison$data
  by <- c(".subject", comparison$factors,
          if (comparison$by_phase) "Phase")

  agg <- stats::aggregate(d$.y, d[, by, drop = FALSE], mean)
  names(agg)[ncol(agg)] <- "value"
  agg
}


# The macro's UptakeA_Sum should equal bouts x bout size. In some
# exports it holds the bout count instead; report runs where it
# does.

intake_sum_notes <- function(data, key, group, first) {

  notes <- character()
  run <- if ("run_id" %in% names(data)) data$run_id else
    rep("all", nrow(data))

  checks <- list(
    Food = c("UptakeA_Sum", "UptakeA_N"),
    Water = c("UptakeWA_Sum", "UptakeWA_N"),
    Water = c("UptakeW_Sum", "UptakeW_N")
  )

  for (i in seq_along(checks)) {
    cols <- checks[[i]]
    if (!all(cols %in% names(data))) next
    s <- data[[cols[1]]][first]
    n <- data[[cols[2]]][first]
    r <- run[first]
    ok <- !is.na(s) & !is.na(n) & n > 0
    if (!any(ok)) next
    same <- tapply(abs(s[ok] - n[ok]) < 1e-9, r[ok], mean)
    bad <- names(same)[same > 0.5]
    if (length(bad)) {
      notes <- c(notes, paste0(
        cols[1], " equals the bout count ", cols[2], " in ",
        paste(bad, collapse = ", "), ": the macro export reports ",
        "bouts, not grams, there. ", names(checks)[i], " intake in ",
        "detected bouts is computed as bouts x bout size instead."))
    }
  }

  notes
}


# The macro's BodyMass_g should match the hourly body mass. Report
# runs where most phases differ by more than 20%.

body_mass_notes <- function(phase_table) {

  if (!all(c("BodyMass", "BodyMass_hourly") %in% names(phase_table))) {
    return(character())
  }

  run <- if ("run_id" %in% names(phase_table)) phase_table$run_id else
    rep("all", nrow(phase_table))

  ratio <- phase_table$BodyMass / phase_table$BodyMass_hourly
  ok <- is.finite(ratio)

  if (!any(ok)) return(character())

  off <- tapply(abs(ratio[ok] - 1) > 0.2, run[ok], mean)
  bad <- names(off)[off > 0.5]

  if (!length(bad)) return(character())

  med <- tapply(ratio[ok], run[ok], stats::median)[bad]

  paste0(
    "The macro's BodyMass_g disagrees with the hourly body mass in ",
    paste0(bad, " (", signif(med, 3), "x)", collapse = ", "),
    ". Body mass adjustments use the hourly QC'd body mass."
  )
}


# Columns with one value per animal (group, sex, treatment...),
# used as grouping factors. Technical columns are skipped.

animal_level_vars <- function(data, subject_var, skip = character()) {

  skip <- c(subject_var, "run_id", "exp.phase_day", "Cycle", "Phase",
            "file_start", "source_file", "start_time", "DateTime",
            "LightDark", skip)
  subjects <- data[[subject_var]]
  n_subjects <- length(unique(subjects))

  names(data)[vapply(names(data), function(col) {
    if (col %in% skip) return(FALSE)
    x <- data[[col]]
    if (!(is.character(x) || is.factor(x) || is.logical(x))) {
      return(FALSE)
    }
    nrow(unique(data.frame(subjects, x))) == n_subjects &&
      length(unique(x)) > 1L && length(unique(x)) < n_subjects
  }, logical(1))]
}


# Type III F tests for a linear model fitted with sum-to-zero
# contrasts: each term is tested by dropping its columns from the
# model matrix. Columns match anova(lmerModLmerTest, type = 3).

type3_anova_lm <- function(model) {

  X <- stats::model.matrix(model)
  y <- stats::model.response(stats::model.frame(model))
  assign <- attr(X, "assign")
  labels <- attr(stats::terms(model), "term.labels")

  rss_full <- sum(stats::residuals(model)^2)
  df_res <- stats::df.residual(model)

  rows <- lapply(seq_along(labels), function(i) {
    keep <- assign != i
    reduced <- stats::lm.fit(X[, keep, drop = FALSE], y)
    rss <- sum(reduced$residuals^2)
    df_num <- sum(assign == i)
    ss <- rss - rss_full
    f <- (ss / df_num) / (rss_full / df_res)
    data.frame(`Sum Sq` = ss, `Mean Sq` = ss / df_num, NumDF = df_num,
               DenDF = df_res, `F value` = f,
               `Pr(>F)` = stats::pf(f, df_num, df_res, lower.tail = FALSE),
               check.names = FALSE)
  })

  out <- do.call(rbind, rows)
  rownames(out) <- labels
  out
}


# Numeric columns with one value per animal (lean mass, fat mass,
# body mass at injury...), usable as covariates.

animal_level_numeric <- function(data, subject_var, skip = character()) {

  skip <- c(subject_var, "exp.phase_day", "Cycle", "exp.day", "exp.hour",
            "exp.min", skip)
  subjects <- as.character(data[[subject_var]])
  first <- !duplicated(subjects)

  names(data)[vapply(names(data), function(col) {
    if (col %in% skip || startsWith(col, ".")) return(FALSE)
    x <- data[[col]]
    if (!is.numeric(x)) return(FALSE)
    per_subject <- tapply(x, subjects, function(v) {
      v <- v[!is.na(v)]
      length(unique(v)) <= 1L
    })
    all(per_subject) && length(unique(x[first & !is.na(x)])) > 2L
  }, logical(1))]
}
