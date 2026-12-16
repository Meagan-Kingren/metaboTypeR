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

app_common_rows <- function(data, spec, extra = character()) {

  vars <- unique(c(spec$subject_var, spec$group_var, spec$day_var,
                   spec$time_var, spec$outcome, spec$adjustment,
                   spec$drivers, spec$mechanisms, extra))

  keep <- stats::complete.cases(data[, vars, drop = FALSE])

  data[keep, , drop = FALSE]
}


# ------------------------------------------------------------
# Run one attribution and capture its warnings
# ------------------------------------------------------------

app_run_one <- function(analysis, outcome, type, adjustment,
                        explanatory, name, random_effects = character()) {

  messages <- character()

  analysis <- withCallingHandlers(
    mt_add_attribution(
      analysis = analysis,
      outcome = outcome,
      analysis_type = type,
      adjustment_covariates = adjustment,
      explanatory_covariates = explanatory,
      name = name,
      overwrite = TRUE,
      random_effects = random_effects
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
#' R2 shares say how much of the variation in the outcome a
#' variable accounts for. A factor with a large effect (such as
#' housing temperature) can take most of the share even when
#' another (such as injury) has a smaller but consistent,
#' significant effect. To ask what drives the phenotype beyond a
#' factor, put that factor in `adjustment`: the remaining shares
#' (`Remaining_pct`) are then of the variance left after it. The
#' result also carries effect sizes in outcome units.
#'
#' @param data Data frame.
#' @param spec List with elements outcome, subject_var,
#'   group_var, day_var, time_var, adjustment, drivers,
#'   mechanisms and include_general, and optionally:
#'   \describe{
#'     \item{interactions}{Pairs of variables whose interaction is
#'       attributed as its own driver, e.g.
#'       `list(c("injury", "housing_temp"))` or
#'       `"diet:injury"`. Each variable must be a driver or an
#'       adjustment variable. See [mt_add_interactions()].}
#'     \item{run_var}{Run column. With 3 or more runs, every model
#'       gets a random intercept per run.}
#'     \item{split_by}{Run the whole attribution separately within
#'       each level of this column (e.g. at each housing
#'       temperature).}
#'     \item{windows}{Named list of day ranges, e.g.
#'       `list(Acute = c(1, 3), Chronic = c(7, 13))`: the
#'       attribution is run separately in each window (and each
#'       level of `split_by`), using the day column.}
#'     \item{within_between}{If `TRUE`, each mechanism is split
#'       into its between-animal part (the animal's mean) and its
#'       within-animal part (hour-to-hour deviation from that
#'       mean), attributed separately. See [mt_within_between()].}
#'     \item{bootstrap}{Number of bootstrap resamples of animals
#'       for confidence intervals on the shares (0 = none).}
#'     \item{seed}{Random seed for the bootstrap.}
#'   }
#' @param progress Optional function called with a step
#'   message before each analysis.
#'
#' @return A list of class metabo_app_result, or with
#'   `split_by`, a list of class metabo_app_split holding one
#'   result per level.
#'
#' @export

mt_run_driver_workflow <- function(data, spec, progress = NULL) {

  split_by <- spec$split_by %||% ""

  if (nzchar(split_by) || !is.null(parse_windows(spec$windows))) {
    return(driver_workflow_split(data, spec, progress))
  }

  driver_workflow_core(data, spec, progress)
}


driver_workflow_split <- function(data, spec, progress) {

  split_by <- spec$split_by %||% ""
  windows <- parse_windows(spec$windows)

  if (nzchar(split_by) && !split_by %in% names(data)) {
    stop("Split column '", split_by, "' not found.", call. = FALSE)
  }

  inner <- spec
  inner$split_by <- ""
  inner$windows <- NULL
  notes <- character()

  if (nzchar(split_by)) {
    dropped <- intersect(split_by, c(spec$adjustment, spec$drivers,
                                     spec$mechanisms))
    inner$adjustment <- setdiff(spec$adjustment, split_by)
    inner$drivers <- setdiff(spec$drivers, split_by)
    inner$mechanisms <- setdiff(spec$mechanisms, split_by)
    pairs <- parse_interactions(spec$interactions)
    keep <- !vapply(pairs, function(p) split_by %in% p, logical(1))
    inner$interactions <- pairs[keep]

    if (length(dropped) || any(!keep)) {
      notes <- c(notes, paste0(
        "'", split_by, "' is constant within each part, so it was taken ",
        "out of the model", if (any(!keep)) " (with its interactions)",
        "."))
    }

    if (!length(inner$drivers) && !length(inner$mechanisms)) {
      stop("Nothing is left to attribute once '", split_by,
           "' is removed.", call. = FALSE)
    }
  }

  # Parts: every level of split_by x every window.
  split_levels <- if (nzchar(split_by)) {
    sort(unique(as.character(stats::na.omit(data[[split_by]]))))
  } else NA_character_
  window_names <- if (is.null(windows)) NA_character_ else names(windows)

  parts <- expand.grid(Split = split_levels, Window = window_names,
                       stringsAsFactors = FALSE)
  parts$Name <- apply(parts, 1, function(r) {
    paste(stats::na.omit(c(
      if (!is.na(r[["Split"]])) paste0(split_by, " = ", r[["Split"]]),
      if (!is.na(r[["Window"]])) {
        w <- windows[[r[["Window"]]]]
        paste0(r[["Window"]], " (days ", w[1], "-", w[2], ")")
      })), collapse = " \u00b7 ")
  })

  results <- list()

  for (i in seq_len(nrow(parts))) {
    keep_rows <- rep(TRUE, nrow(data))
    if (!is.na(parts$Split[i])) {
      keep_rows <- keep_rows & !is.na(data[[split_by]]) &
        as.character(data[[split_by]]) == parts$Split[i]
    }
    if (!is.na(parts$Window[i])) {
      w <- windows[[parts$Window[i]]]
      day <- floor(data[[spec$day_var]])
      keep_rows <- keep_rows & !is.na(day) & day >= w[1] & day <= w[2]
    }
    part <- data[keep_rows, , drop = FALSE]
    nm <- parts$Name[i]
    n_animals <- length(unique(part[[spec$subject_var]]))
    if (n_animals < 6) {
      notes <- c(notes, paste0(nm, ": only ", n_animals,
                               " animals, skipped."))
      next
    }
    step_progress <- if (is.function(progress)) {
      function(msg) progress(paste0(nm, ": ", msg))
    }
    results[[nm]] <- tryCatch(
      driver_workflow_core(part, inner, step_progress),
      error = function(e) {
        notes <<- c(notes, paste0(nm, ": ", conditionMessage(e)))
        NULL
      }
    )
  }

  results <- results[!vapply(results, is.null, logical(1))]

  if (!length(results)) {
    stop(paste(c("No part could be analysed.", notes), collapse = " "),
         call. = FALSE)
  }

  structure(list(results = results, split_by = split_by,
                 windows = windows, parts = parts[parts$Name %in%
                                                    names(results), ],
                 spec = spec, notes = notes),
            class = "metabo_app_split")
}


driver_workflow_core <- function(data, spec, progress = NULL) {

  spec$adjustment <- as.character(spec$adjustment)
  spec$drivers <- as.character(spec$drivers)
  spec$mechanisms <- as.character(spec$mechanisms)
  spec$include_general <- isTRUE(spec$include_general)
  spec$interactions <- parse_interactions(spec$interactions)
  spec$run_var <- spec$run_var %||% ""
  spec$bootstrap <- as.integer(spec$bootstrap %||% 0L)

  problems <- app_check_spec(data, spec)

  if (length(problems) > 0L) {
    stop(paste(problems, collapse = "\n"), call. = FALSE)
  }

  notes <- character()
  extra <- unique(c(unlist(spec$interactions),
                    if (nzchar(spec$run_var)) spec$run_var))
  common <- app_common_rows(data, spec, extra = extra)

  if (nrow(common) == 0L) {
    stop("No rows are complete for the chosen variables.",
         call. = FALSE)
  }

  # Run as a random effect
  random_effects <- character()

  if (nzchar(spec$run_var)) {
    n_runs <- length(unique(common[[spec$run_var]]))
    if (n_runs >= 3L) {
      random_effects <- paste0("(1 | ", spec$run_var, ")")
      confounded <- vapply(c(spec$adjustment, spec$drivers), function(v) {
        all(tapply(as.character(common[[v]]), common[[spec$run_var]],
                   function(x) length(unique(x)) == 1L))
      }, logical(1))
      confounded <- names(confounded)[confounded & !vapply(
        common[names(confounded)], is.numeric, logical(1))]
      if (length(confounded)) {
        notes <- c(notes, paste0(
          "Each run has a single level of ",
          paste0("'", confounded, "'", collapse = ", "),
          ", so its share also contains differences between runs."))
      }
    } else {
      notes <- c(notes, paste0(
        "Only ", n_runs, " run(s): run is not used as a random effect ",
        "(3 or more are needed)."))
    }
  }

  # Interactions
  terms <- NULL

  if (length(spec$interactions)) {
    allowed <- c(spec$adjustment, spec$drivers)
    for (p in spec$interactions) {
      if (!all(p %in% allowed)) {
        stop("Interaction ", interaction_label(p), ": both variables ",
             "must be drivers or adjustment variables.", call. = FALSE)
      }
    }
    common <- mt_add_interactions(common, spec$interactions)
    terms <- attr(common, "interaction_terms")
  }

  driver_vars <- c(spec$drivers, terms$Column)

  # Mechanisms split into between- and within-animal parts
  mechanism_labels <- NULL

  if (isTRUE(spec$within_between) && length(spec$mechanisms)) {
    common <- mt_within_between(common, spec$mechanisms, spec$subject_var)
    new_mech <- as.vector(rbind(paste0(spec$mechanisms, "_between"),
                                paste0(spec$mechanisms, "_within")))
    mechanism_labels <- data.frame(
      Column = new_mech,
      Label = paste(rep(spec$mechanisms, each = 2),
                    c("(between animals)", "(within animal)")),
      stringsAsFactors = FALSE)
    spec$mechanisms_original <- spec$mechanisms
    spec$mechanisms <- new_mech
  }

  analysis <- mt_analysis(
    common,
    subject_var = spec$subject_var,
    group_var = spec$group_var,
    time_var = spec$time_var,
    day_var = spec$day_var
  )

  steps <- list()

  if (length(driver_vars) > 0L) {
    steps$driver <- list(
      type = "driver",
      adjustment = spec$adjustment,
      explanatory = driver_vars
    )
  }

  if (length(spec$mechanisms) > 0L) {
    steps$mechanism <- list(
      type = "mechanism",
      adjustment = c(spec$adjustment, driver_vars),
      explanatory = spec$mechanisms
    )
  }

  if (spec$include_general &&
      length(driver_vars) > 0L && length(spec$mechanisms) > 0L) {
    steps$general <- list(
      type = "general",
      adjustment = spec$adjustment,
      explanatory = c(driver_vars, spec$mechanisms)
    )
  }

  labels <- c(driver = "experimental drivers",
              mechanism = "physiological mechanisms",
              general = "all variables together")

  fit_steps <- function(analysis, random_effects) {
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
        name = step_name,
        random_effects = random_effects
      )
      timings[[step_name]] <- as.numeric(
        difftime(Sys.time(), started, units = "secs"))
      analysis <- run$analysis
      warnings[[step_name]] <- run$warnings
    }
    list(analysis = analysis, warnings = warnings, timings = timings)
  }

  # A variance component estimated as zero makes the R2 fail.
  # Simplify the random effects step by step: first drop run,
  # then the per-animal day slope.
  singular <- function(e) {
    grepl("singular|variance components|random effect variances|r-squared",
          conditionMessage(e), ignore.case = TRUE)
  }
  try_fit <- function(re) {
    tryCatch(fit_steps(analysis, re), error = function(e) {
      if (singular(e)) return(e)
      stop(e)
    })
  }

  fitted <- try_fit(random_effects)

  if (inherits(fitted, "error")) {
    # Find which component is (near) zero in the full model.
    first <- steps[[1]]
    probe <- tryCatch(suppressWarnings(suppressMessages(build_model(
      common, spec$outcome, c(first$adjustment, first$explanatory),
      subject_var = spec$subject_var, day_var = spec$day_var,
      random_effects = random_effects))), error = function(e) NULL)
    vc <- if (!is.null(probe)) as.data.frame(lme4::VarCorr(probe)) else NULL
    tiny <- function(grp, var1 = NULL) {
      if (is.null(vc)) return(TRUE)
      v <- vc$vcov[vc$grp == grp & is.na(vc$var2) &
                     (if (is.null(var1)) TRUE else vc$var1 %in% var1)]
      !length(v) || all(v < 1e-6 * max(vc$vcov[is.na(vc$var2)]))
    }
    run_zero <- length(random_effects) && tiny(spec$run_var)
    slope_zero <- tiny(spec$subject_var, spec$day_var)

    if (length(random_effects) && (run_zero || !slope_zero)) {
      notes <- c(notes, paste0(
        "Runs did not differ beyond the variables in the model (run ",
        "variance estimated as zero), so run was left out as a random ",
        "effect."))
      random_effects <- character()
    }
    fitted <- if (slope_zero) fitted else try_fit(random_effects)
    if (inherits(fitted, "error")) {
      notes <- c(notes, paste0(
        "Animals' day-to-day trends did not differ (day slope variance ",
        "estimated as zero), so each animal has a random intercept only."))
      random_effects <- c(random_effects,
                          paste0("(1 | ", spec$subject_var, ")"))
      fitted <- try_fit(random_effects)
    }

    if (inherits(fitted, "error")) {
      random_effects <- paste0("(1 | ", spec$subject_var, ")")
      if (!any(grepl("random intercept only", notes))) {
        notes <- c(notes, "Random effects simplified to an intercept per animal.")
      }
      fitted <- fit_steps(analysis, random_effects)
    }
  }

  analysis <- fitted$analysis
  warnings <- fitted$warnings
  timings <- fitted$timings

  # Effect sizes in outcome units
  effects <- NULL

  if (length(spec$drivers) || length(spec$interactions)) {
    if (is.function(progress)) progress("Estimating effect sizes")
    effects <- tryCatch(
      mt_driver_effects(
        common, spec$outcome, drivers = spec$drivers,
        adjustment = spec$adjustment, interactions = spec$interactions,
        subject_var = spec$subject_var, day_var = spec$day_var,
        random_effects = random_effects
      ),
      error = function(e) {
        notes <<- c(notes, paste("Effect sizes could not be estimated:",
                                 conditionMessage(e)))
        NULL
      }
    )
  }

  # Bootstrap CIs (driver and mechanism steps)
  boot <- NULL

  if (spec$bootstrap > 0L) {
    boot_steps <- steps[intersect(c("driver", "mechanism"), names(steps))]
    boot <- driver_bootstrap(
      common, spec, boot_steps, random_effects, B = spec$bootstrap,
      seed = spec$seed %||% 1,
      progress = if (is.function(progress)) function(b, B) {
        if (b == 1L || b %% 5L == 0L) {
          progress(paste0("Bootstrap resample ", b, " of ", B))
        }
      }
    )
    if (boot$failures > 0L) {
      notes <- c(notes, paste0(boot$failures, " of ", boot$B,
                               " bootstrap resamples failed and were ",
                               "left out."))
    }
  }

  structure(
    list(
      analysis = analysis,
      spec = spec,
      n_obs = nrow(common),
      n_subjects = length(unique(common[[spec$subject_var]])),
      n_dropped = nrow(data) - nrow(common),
      warnings = warnings,
      timings = timings,
      interaction_terms = terms,
      mechanism_labels = mechanism_labels,
      random_effects = random_effects,
      effects = effects,
      bootstrap = boot,
      notes = notes
    ),
    class = "metabo_app_result"
  )
}


# ------------------------------------------------------------
# Summaries of a workflow result
# ------------------------------------------------------------

app_partitions <- function(result) {

  att <- result$analysis$attribution
  terms <- result$interaction_terms

  rows <- lapply(names(att), function(nm) {
    vp <- att[[nm]]$variance_partition
    tab <- vp$partition_table
    label <- tab$Variable
    lookup <- rbind(
      if (!is.null(terms) && nrow(terms)) terms[, c("Column", "Label")],
      result$mechanism_labels)
    if (!is.null(lookup) && nrow(lookup)) {
      hit <- match(label, lookup$Column)
      label[!is.na(hit)] <- lookup$Label[hit[!is.na(hit)]]
    }
    data.frame(
      Analysis = nm,
      Variable = tab$Variable,
      Label = label,
      Shapley_R2 = tab$Shapley_R2,
      Percent = tab$Percent,
      Remaining_pct = 100 * tab$Shapley_R2 / (1 - vp$baseline_r2),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  ci <- result$bootstrap$intervals

  if (!is.null(ci)) {
    out <- merge(out, ci[, setdiff(names(ci), "n")],
                 by = c("Analysis", "Variable"), all.x = TRUE, sort = FALSE)
  }

  out
}


# Apply a table function to a result, or to every part of a
# split result with a column naming the part.

app_driver_export <- function(result, fun) {
  if (!inherits(result, "metabo_app_split")) return(fun(result))
  parts <- lapply(names(result$results), function(nm) {
    tab <- fun(result$results[[nm]])
    if (is.null(tab)) return(NULL)
    cbind(Part = nm, tab)
  })
  do.call(rbind, parts)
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

  parts <- app_partitions(result)

  describe <- function(a, what) {
    tab <- parts[parts$Analysis == a$analysis_name, , drop = FALSE]
    top <- tab[which.max(tab$Shapley_R2), ]
    top$Variable <- top$Label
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

  for (nm in names(att)) att[[nm]]$analysis_name <- nm

  if (!is.null(att$driver)) {
    out <- c(out, describe(att$driver, "Experimental drivers"))

    # A dominant driver can hide others with real effects.
    tab <- parts[parts$Analysis == "driver", , drop = FALSE]
    eff <- result$effects
    pos <- pmax(tab$Shapley_R2, 0)
    share <- if (sum(pos) > 0) pos / sum(pos) else rep(0, nrow(tab))
    if (nrow(tab) > 1L && max(share) > 0.75 && !is.null(eff)) {
      top <- tab$Variable[which.max(share)]
      others <- unique(eff$Variable[eff$p < 0.05 & eff$Variable != top &
                                      !nzchar(eff$Within)])
      if (length(others)) {
        out <- c(out, paste0(
          "Shares show how much variation each driver accounts for, not ",
          "whether its effect is real: ", paste(others, collapse = ", "),
          " has a significant effect (see Effect sizes) but a small share ",
          "next to ", top, ". To rank drivers beyond ", top,
          ", move it to 'Adjust for' or split the analysis by it."))
      }
    }
  }

  if (!is.null(att$mechanism)) {
    out <- c(out, describe(
      att$mechanism,
      if (!is.null(att$driver)) {
        "Beyond the drivers, physiological mechanisms"
      } else "Physiological mechanisms"
    ))
  }

  out <- c(out, result$notes)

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
