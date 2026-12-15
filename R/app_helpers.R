# ============================================================
# app_helpers.R
# metaboTypeR
#
# Non-reactive helpers used by the Shiny application.
#
# Everything the app computes goes through these functions so
# the same logic can be tested without a browser.
# ============================================================


#' Simulated Indirect Calorimetry Data for the App Demo
#'
#' Generate a small, deterministic, hourly dataset with the
#' column layout metaboTypeR expects. The values are
#' simulated and carry no biological meaning; they exist so
#' the app and examples can run without real data.
#'
#' @param n_subjects Number of animals (even number).
#' @param n_days Number of experimental days.
#' @param seed Random seed.
#'
#' @return A data frame with one row per animal-hour.
#'
#' @export

mt_example_attribution_data <- function(
    n_subjects = 24L,
    n_days = 5L,
    seed = 20261215L
) {

  if (!is.numeric(n_subjects) || length(n_subjects) != 1L ||
      n_subjects < 8 || n_subjects %% 4 != 0) {
    stop("n_subjects must be a multiple of 4 and at least 8.",
         call. = FALSE)
  }

  if (!is.numeric(n_days) || length(n_days) != 1L || n_days < 3) {
    stop("n_days must be at least 3.", call. = FALSE)
  }

  set.seed(as.integer(seed))

  n_subjects <- as.integer(n_subjects)
  n_days <- as.integer(n_days)

  subjects <- data.frame(
    subject.id = sprintf("M%02d", seq_len(n_subjects)),
    sex = rep(c("Male", "Female"), length.out = n_subjects),
    injury = rep(rep(c("Sham", "Burn"), each = 2),
                 length.out = n_subjects),
    housing_temp = rep(c("RT", "TN"), each = n_subjects / 2),
    subject_effect = stats::rnorm(n_subjects, 0, 0.04),
    slope_effect = stats::rnorm(n_subjects, 0, 0.006),
    base_mass = stats::rnorm(n_subjects, 24, 1.5),
    stringsAsFactors = FALSE
  )

  subjects$group <- paste(subjects$injury, subjects$housing_temp,
                          sep = "_")

  grid <- expand.grid(
    exp.hour = 0:(24L * n_days - 1L),
    subject.id = subjects$subject.id,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  data <- merge(grid, subjects, by = "subject.id", sort = FALSE)
  data <- data[order(data$subject.id, data$exp.hour), ]

  data$exp.day <- data$exp.hour %/% 24 + 1
  hour_of_day <- data$exp.hour %% 24
  dark <- hour_of_day >= 12

  data$LightDark <- ifelse(dark, "Dark", "Light")

  n <- nrow(data)

  data$Food_g <- pmax(
    0,
    0.08 + 0.14 * dark + 0.05 * (data$injury == "Burn") +
      0.04 * (data$housing_temp == "RT") + stats::rnorm(n, 0, 0.05)
  )

  data$Activity_m <- pmax(
    0,
    8 + 25 * dark - 6 * (data$injury == "Burn") +
      stats::rnorm(n, 0, 8)
  )

  data$BodyMass_g <- data$base_mass -
    0.15 * (data$injury == "Burn") * data$exp.day +
    stats::rnorm(n, 0, 0.2)

  data$kcal_hr <- 0.40 +
    0.12 * (data$housing_temp == "RT") +
    0.03 * (data$injury == "Burn") +
    0.35 * data$Food_g +
    0.002 * data$Activity_m +
    0.010 * (data$BodyMass_g - 24) +
    data$subject_effect +
    data$slope_effect * data$exp.day +
    stats::rnorm(n, 0, 0.04)

  data$subject_effect <- NULL
  data$slope_effect <- NULL
  data$base_mass <- NULL

  rownames(data) <- NULL

  data[, c("subject.id", "group", "sex", "injury", "housing_temp",
           "exp.day", "exp.hour", "LightDark", "kcal_hr",
           "Food_g", "Activity_m", "BodyMass_g")]
}


# ------------------------------------------------------------
# Read an uploaded file into a data frame
# ------------------------------------------------------------

app_read_upload <- function(path, name) {

  ext <- tolower(tools::file_ext(name))

  data <- switch(
    ext,
    csv = utils::read.csv(path, check.names = FALSE,
                          stringsAsFactors = FALSE),
    tsv = utils::read.delim(path, check.names = FALSE,
                            stringsAsFactors = FALSE),
    txt = utils::read.delim(path, check.names = FALSE,
                            stringsAsFactors = FALSE),
    rds = readRDS(path),
    stop("Unsupported file type: .", ext,
         ". Upload a .csv, .tsv or .rds file.", call. = FALSE)
  )

  if (inherits(data, "metabo_analysis")) {
    data <- data$data
  }

  if (!is.data.frame(data)) {
    stop("The file must contain a data frame or a metabo_analysis ",
         "object.", call. = FALSE)
  }

  as.data.frame(data, stringsAsFactors = FALSE)
}


# ------------------------------------------------------------
# Guess a default column from common names
# ------------------------------------------------------------

app_guess_column <- function(columns, candidates) {

  hit <- candidates[candidates %in% columns]

  if (length(hit) > 0L) {
    return(hit[1])
  }

  lower <- tolower(columns)
  hit <- columns[lower %in% tolower(candidates)]

  if (length(hit) > 0L) hit[1] else ""
}


# ------------------------------------------------------------
# Describe the columns of a dataset for the variable pickers
# ------------------------------------------------------------

app_column_summary <- function(data) {

  data.frame(
    Column = names(data),
    Type = vapply(data, function(x) {
      if (is.numeric(x)) "numeric" else "categorical"
    }, character(1)),
    Missing_pct = vapply(data, function(x) {
      round(100 * mean(is.na(x)), 1)
    }, numeric(1)),
    Distinct = vapply(data, function(x) {
      length(unique(x[!is.na(x)]))
    }, integer(1)),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# Validate a variable specification
# ------------------------------------------------------------

app_check_spec <- function(data, spec) {

  problems <- character()

  ids <- c(spec$subject_var, spec$day_var, spec$group_var,
           spec$time_var)

  if (any(!nzchar(ids))) {
    problems <- c(problems,
                  "Choose the subject, day, group and hour columns.")
  }

  if (!nzchar(spec$outcome)) {
    problems <- c(problems, "Choose an outcome.")
  }

  if (length(spec$drivers) + length(spec$mechanisms) == 0L) {
    problems <- c(problems,
                  "Choose at least one driver or mechanism variable.")
  }

  groups <- list(
    adjustment = spec$adjustment,
    drivers = spec$drivers,
    mechanisms = spec$mechanisms
  )

  all_vars <- unlist(groups, use.names = FALSE)
  dups <- unique(all_vars[duplicated(all_vars)])

  if (length(dups) > 0L) {
    problems <- c(problems, paste0(
      "Each variable can be in only one group: ",
      paste(dups, collapse = ", "), "."))
  }

  if (nzchar(spec$outcome) && spec$outcome %in% all_vars) {
    problems <- c(problems,
                  "The outcome cannot also be a covariate.")
  }

  if (nzchar(spec$outcome) && spec$outcome %in% names(data) &&
      !is.numeric(data[[spec$outcome]])) {
    problems <- c(problems, "The outcome must be numeric.")
  }

  if (nzchar(spec$day_var) && !spec$day_var %in% spec$adjustment) {
    problems <- c(problems, paste0(
      "The day column (", spec$day_var, ") has a random slope in ",
      "every model, so it must be in 'Adjust for'."))
  }

  for (g in c("drivers", "mechanisms")) {
    if (length(groups[[g]]) > 8L) {
      problems <- c(problems, paste0(
        "Use at most 8 ", g, ": every subset is fitted, so ",
        "9 variables would need 512 models."))
    }
  }

  problems
}


# ------------------------------------------------------------
# Keep the rows that are complete for every model variable
# ------------------------------------------------------------

app_common_rows <- function(data, spec) {

  vars <- unique(c(spec$subject_var, spec$group_var, spec$day_var,
                   spec$time_var, spec$outcome, spec$adjustment,
                   spec$drivers, spec$mechanisms))

  keep <- stats::complete.cases(data[, vars, drop = FALSE])

  data[keep, , drop = FALSE]
}


# ------------------------------------------------------------
# Run one attribution and capture its warnings
# ------------------------------------------------------------

app_run_one <- function(analysis, outcome, type, adjustment,
                        explanatory, name) {

  messages <- character()

  analysis <- withCallingHandlers(
    mt_add_attribution(
      analysis = analysis,
      outcome = outcome,
      analysis_type = type,
      adjustment_covariates = adjustment,
      explanatory_covariates = explanatory,
      name = name,
      overwrite = TRUE
    ),
    warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  list(analysis = analysis, warnings = messages)
}


#' Run the Driver and Mechanism Attribution Workflow
#'
#' Fit the nested attribution analyses used by the app:
#' experimental drivers adjusted for the adjustment
#' covariates, physiological mechanisms adjusted for the
#' adjustment covariates and the drivers, and optionally a
#' general attribution of all variables together.
#'
#' All analyses use the same observations: rows with any
#' missing model variable are dropped first.
#'
#' @param data Data frame.
#' @param spec List with elements outcome, subject_var,
#'   group_var, day_var, time_var, adjustment, drivers,
#'   mechanisms and include_general.
#' @param progress Optional function called with a step
#'   message before each analysis.
#'
#' @return A list of class metabo_app_result.
#'
#' @export

mt_run_driver_workflow <- function(data, spec, progress = NULL) {

  spec$adjustment <- as.character(spec$adjustment)
  spec$drivers <- as.character(spec$drivers)
  spec$mechanisms <- as.character(spec$mechanisms)
  spec$include_general <- isTRUE(spec$include_general)

  problems <- app_check_spec(data, spec)

  if (length(problems) > 0L) {
    stop(paste(problems, collapse = "\n"), call. = FALSE)
  }

  common <- app_common_rows(data, spec)

  if (nrow(common) == 0L) {
    stop("No rows are complete for the chosen variables.",
         call. = FALSE)
  }

  analysis <- mt_analysis(
    common,
    subject_var = spec$subject_var,
    group_var = spec$group_var,
    time_var = spec$time_var,
    day_var = spec$day_var
  )

  steps <- list()

  if (length(spec$drivers) > 0L) {
    steps$driver <- list(
      type = "driver",
      adjustment = spec$adjustment,
      explanatory = spec$drivers
    )
  }

  if (length(spec$mechanisms) > 0L) {
    steps$mechanism <- list(
      type = "mechanism",
      adjustment = c(spec$adjustment, spec$drivers),
      explanatory = spec$mechanisms
    )
  }

  if (spec$include_general &&
      length(spec$drivers) > 0L && length(spec$mechanisms) > 0L) {
    steps$general <- list(
      type = "general",
      adjustment = spec$adjustment,
      explanatory = c(spec$drivers, spec$mechanisms)
    )
  }

  labels <- c(driver = "experimental drivers",
              mechanism = "physiological mechanisms",
              general = "all variables together")

  warnings <- list()
  timings <- numeric()

  for (step_name in names(steps)) {

    step <- steps[[step_name]]

    if (is.function(progress)) {
      progress(paste0("Attributing ", labels[[step_name]], " (",
                      2^length(step$explanatory), " models)"))
    }

    started <- Sys.time()

    run <- app_run_one(
      analysis = analysis,
      outcome = spec$outcome,
      type = step$type,
      adjustment = step$adjustment,
      explanatory = step$explanatory,
      name = step_name
    )

    timings[[step_name]] <- as.numeric(
      difftime(Sys.time(), started, units = "secs"))

    analysis <- run$analysis
    warnings[[step_name]] <- run$warnings
  }

  structure(
    list(
      analysis = analysis,
      spec = spec,
      n_obs = nrow(common),
      n_subjects = length(unique(common[[spec$subject_var]])),
      n_dropped = nrow(data) - nrow(common),
      warnings = warnings,
      timings = timings
    ),
    class = "metabo_app_result"
  )
}


# ------------------------------------------------------------
# Summaries of a workflow result
# ------------------------------------------------------------

app_partitions <- function(result) {

  att <- result$analysis$attribution

  rows <- lapply(names(att), function(nm) {
    tab <- att[[nm]]$variance_partition$partition_table
    data.frame(
      Analysis = nm,
      Variable = tab$Variable,
      Shapley_R2 = tab$Shapley_R2,
      Percent = tab$Percent,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}


app_summary_table <- function(result) {

  att <- result$analysis$attribution

  rows <- lapply(names(att), function(nm) {
    a <- att[[nm]]
    vp <- a$variance_partition
    st <- a$stability
    data.frame(
      Analysis = nm,
      Adjusted_for = paste(a$adjustment_covariates, collapse = ", "),
      Attributed = paste(a$explanatory_covariates, collapse = ", "),
      Baseline_R2 = vp$baseline_r2,
      Full_R2 = vp$full_r2,
      Incremental_R2 = vp$incremental_r2,
      Stability = st$stability_level,
      Convergence_failures = st$convergence_failures,
      Singular_models = st$singular_models,
      Models_fitted = nrow(vp$diagnostics),
      Seconds = unname(result$timings[nm]),
      Warnings = length(result$warnings[[nm]]),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}


# R2 ladder: baseline -> + drivers -> + mechanisms

app_r2_ladder <- function(result) {

  att <- result$analysis$attribution

  steps <- data.frame(
    Step = character(), R2 = numeric(), Gain = numeric(),
    stringsAsFactors = FALSE
  )

  first <- if (!is.null(att$driver)) att$driver else att$mechanism

  steps[1, ] <- list("Adjustment only", first$variance_partition$baseline_r2,
                     first$variance_partition$baseline_r2)

  if (!is.null(att$driver)) {
    vp <- att$driver$variance_partition
    steps[nrow(steps) + 1, ] <- list("+ Drivers", vp$full_r2,
                                     vp$incremental_r2)
  }

  if (!is.null(att$mechanism)) {
    vp <- att$mechanism$variance_partition
    steps[nrow(steps) + 1, ] <- list("+ Mechanisms", vp$full_r2,
                                     vp$incremental_r2)
  }

  steps
}


# Plain-language headline for the results page

app_headline <- function(result) {

  att <- result$analysis$attribution
  out <- character()

  describe <- function(a, what) {
    tab <- a$variance_partition$partition_table
    top <- tab[which.max(tab$Shapley_R2), ]
    paste0(
      what, " explain an extra ",
      sprintf("%.1f%%", 100 * a$variance_partition$incremental_r2),
      " of the variance in ", a$outcome,
      " (marginal R\u00b2). The largest share comes from ",
      top$Variable,
      if (isTRUE(a$percentages_interpretable)) {
        sprintf(" (%.0f%% of that gain)", top$Percent)
      } else "",
      "."
    )
  }

  if (!is.null(att$driver)) {
    out <- c(out, describe(att$driver, "Experimental drivers"))
  }

  if (!is.null(att$mechanism)) {
    out <- c(out, describe(
      att$mechanism,
      if (!is.null(att$driver)) {
        "Beyond the drivers, physiological mechanisms"
      } else "Physiological mechanisms"
    ))
  }

  unstable <- vapply(att, function(a) {
    a$stability$stability_level != "stable"
  }, logical(1))

  if (any(unstable)) {
    out <- c(out, paste0(
      "Diagnostics flagged ", paste(names(att)[unstable], collapse = ", "),
      ": treat those percentages with caution."))
  }

  out
}
