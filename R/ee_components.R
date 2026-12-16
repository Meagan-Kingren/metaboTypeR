# ============================================================
# ee_components.R
# metaboTypeR
#
# Within-animal decomposition of energy expenditure into
# resting, activity and food-related parts, and the
# thermoregulatory cost of a cooler housing temperature.
# ============================================================


#' Energy Expenditure Components
#'
#' `mt_ee_component_metrics()` lists the metrics returned by
#' [mt_ee_decomposition()].
#'
#' @return A data frame.
#'
#' @export

mt_ee_component_metrics <- function() {
  data.frame(
    key = c("Resting_EE", "Activity_cost", "TEF", "Activity_EE_pct",
            "TEF_pct", "Resting_EE_pct", "Mean_EE", "Fit_R2"),
    label = c("Resting EE (EE at zero activity)", "Activity cost",
              "Thermic effect of food", "Share of EE from activity",
              "Share of EE from food", "Share of EE at rest",
              "Mean EE", "Decomposition fit (R\\u00b2)"),
    unit = c("kcal/hr", "kcal per m", "kcal per g", "%", "%", "%",
             "kcal/hr", ""),
    description = c(
      "Intercept of hourly EE regressed on activity and recent food intake: EE with no movement and no recent feeding.",
      "Extra EE per meter moved, from the same regression.",
      "Extra EE per gram eaten, summed over the hours after eating.",
      "Activity cost x mean activity, as a percentage of mean EE.",
      "Food term x mean recent intake, as a percentage of mean EE.",
      "Resting EE as a percentage of mean EE.",
      "Mean hourly EE over the unit analysed.",
      "Share of hourly EE variation explained by activity and food."
    ),
    body_mass = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
    daily = "mean",
    stringsAsFactors = FALSE
  )
}


#' Decompose Energy Expenditure Within Each Animal
#'
#' Regress each animal's hourly energy expenditure on its
#' hourly activity and recent food intake:
#'
#' `EE[h] = resting + activity_cost * activity[h] +
#'   food_term * food intake over hours h-(lag-1)..h`
#'
#' fitted per animal and day (`unit = "day"`) or once per animal
#' over the selected days (`unit = "animal"`, more stable). The
#' intercept is resting energy expenditure estimated from the
#' data rather than from the macro's quietest 30 minutes; the
#' activity slope is the energy cost of movement; the food term,
#' multiplied by the window length, is the thermic effect of
#' food per gram.
#'
#' Hourly bins limit how finely these can be separated: activity
#' and feeding often happen in the same hours, so the food term
#' in particular is imprecise. Compare groups rather than
#' reading single animals.
#'
#' @param data Hourly data with `DateTime` and the EE, activity
#'   and food columns.
#' @param activity Activity column (m/hr), e.g.
#'   `"PedMeters_event"` or `"AllMeters_event"`.
#' @param food Food intake column (g/hr), e.g. `"Food_event"`,
#'   or `NULL` to leave food out.
#' @param ee EE column (kcal/hr).
#' @param food_lag Hours of food intake (current and preceding)
#'   counted towards each hour's EE.
#' @param unit `"day"` or `"animal"`.
#' @param subject_var Animal identifier.
#' @param lights_on,lights_off Light schedule, to assign days
#'   when `exp.phase_day` is missing.
#' @param day_range Optional range of days.
#' @param min_hours Hourly values needed per unit.
#'
#' @return A data frame (class `metabo_ee_components`) with one
#'   row per animal and day (or per animal) and the metrics of
#'   [mt_ee_component_metrics()], mean hourly body mass
#'   (`BodyMass_hourly`, the default ANCOVA covariate), and the
#'   animal-level columns.
#'   It can be passed to [mt_compare_outcome()] and, by day, to
#'   [mt_compare_trajectory()].
#'
#' @export

mt_ee_decomposition <- function(
    data,
    activity = "PedMeters_event",
    food = "Food_event",
    ee = "kcal_hr_M",
    food_lag = 2,
    unit = c("day", "animal"),
    subject_var = "subject.id",
    lights_on = NULL,
    lights_off = NULL,
    day_range = NULL,
    min_hours = 18
) {

  unit <- match.arg(unit)
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  needed <- c(subject_var, "DateTime", ee, activity, food)
  missing_cols <- setdiff(needed, names(data))

  if (length(missing_cols)) {
    stop("Column(s) not found: ", paste(missing_cols, collapse = ", "),
         ".", call. = FALSE)
  }

  food_lag <- max(1L, as.integer(food_lag))
  data <- add_phase_columns(data, lights_on, lights_off)

  if (!is.null(day_range)) {
    data <- data[data$exp.phase_day >= day_range[1] &
                   data$exp.phase_day <= day_range[2], , drop = FALSE]
  }

  bm_col <- intersect(c("BodyMass_QC", "BodyMass_Mnz"), names(data))[1]

  data$.time <- as.numeric(circadian_parse_time(data$DateTime)) / 3600
  data <- data[order(data[[subject_var]], data$.time), , drop = FALSE]

  # Food eaten in this hour and the preceding food_lag - 1 hours,
  # counting only hours that are actually consecutive.
  if (!is.null(food)) {
    data$.food_window <- stats::ave(
      seq_len(nrow(data)), data[[subject_var]],
      FUN = function(i) {
        t <- data$.time[i]
        f <- data[[food]][i]
        vapply(seq_along(i), function(k) {
          w <- which(t <= t[k] & t > t[k] - food_lag - 0.25)
          if (length(w) < food_lag || anyNA(f[w])) NA_real_ else sum(f[w])
        }, numeric(1))
      }
    )
  }

  key <- if (unit == "day") {
    paste(data[[subject_var]], data$exp.phase_day, sep = "\r")
  } else as.character(data[[subject_var]])

  rows <- lapply(split(seq_len(nrow(data)), key), function(i) {
    x <- data[i, , drop = FALSE]
    y <- x[[ee]]
    a <- x[[activity]]
    f <- if (!is.null(food)) x$.food_window else NULL
    ok <- !is.na(y) & !is.na(a)
    if (!is.null(f)) ok <- ok & !is.na(f)
    if (sum(ok) < min_hours) return(NULL)
    X <- cbind(1, a[ok], if (!is.null(food)) f[ok])
    if (qr(X)$rank < ncol(X)) return(NULL)
    fit <- stats::lm.fit(X, y[ok])
    b <- fit$coefficients
    yy <- y[ok]
    sst <- sum((yy - mean(yy))^2)
    mean_ee <- mean(yy)
    data.frame(
      subject = x[[subject_var]][1],
      exp.phase_day = if (unit == "day") x$exp.phase_day[1] else
        if (is.null(day_range)) min(x$exp.phase_day) else day_range[1],
      Hours = sum(ok),
      Mean_EE = mean_ee,
      Resting_EE = b[[1]],
      Activity_cost = b[[2]],
      TEF = if (!is.null(food)) b[[3]] * food_lag else NA_real_,
      Activity_EE_pct = 100 * b[[2]] * mean(a[ok]) / mean_ee,
      TEF_pct = if (!is.null(food)) 100 * b[[3]] * mean(f[ok]) / mean_ee else
        NA_real_,
      Resting_EE_pct = 100 * b[[1]] / mean_ee,
      BodyMass_hourly = if (!is.na(bm_col)) {
        bm <- mean(x[[bm_col]], na.rm = TRUE)
        if (is.finite(bm)) bm else NA_real_
      } else NA_real_,
      Fit_R2 = if (sst > 0) 1 - sum(fit$residuals^2) / sst else NA_real_,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)

  if (is.null(out) || !nrow(out)) {
    stop("No animal has ", min_hours, " complete hours of EE and activity",
         if (!is.null(food)) " (and food)", ".", call. = FALSE)
  }

  names(out)[names(out) == "subject"] <- subject_var

  if (all(is.na(out$BodyMass_hourly))) out$BodyMass_hourly <- NULL

  skip <- c(ee, activity, food, ".time", ".food_window",
            grep("BodyMass", names(data), value = TRUE))
  animal_vars <- animal_level_vars(data, subject_var, skip = skip)
  animal_covariates <- animal_level_numeric(data, subject_var, skip = skip)
  first <- !duplicated(as.character(data[[subject_var]]))
  lookup <- data[first, unique(c(subject_var,
                                 intersect(c("run_id", "Animal", "animal"),
                                           names(data)),
                                 animal_vars, animal_covariates)), drop = FALSE]
  lookup[[subject_var]] <- as.character(lookup[[subject_var]])
  out[[subject_var]] <- as.character(out[[subject_var]])
  out <- merge(out, lookup, by = subject_var, all.x = TRUE, sort = FALSE)
  out <- out[order(out[[subject_var]], out$exp.phase_day), , drop = FALSE]
  rownames(out) <- NULL

  catalog <- mt_ee_component_metrics()
  catalog$domain <- "EE components"
  catalog$source <- "hourly"
  catalog$columns <- catalog$key
  catalog$column <- catalog$key
  if (is.null(food)) {
    catalog <- catalog[!catalog$key %in% c("TEF", "TEF_pct"), ]
  }

  structure(
    out,
    catalog = catalog,
    animal_vars = animal_vars,
    animal_covariates = animal_covariates,
    subject_var = subject_var,
    settings = list(activity = activity, food = food, ee = ee,
                    food_lag = food_lag, unit = unit),
    class = c("metabo_ee_components", "data.frame")
  )
}


#' Thermoregulatory Cost of Cooler Housing
#'
#' Estimate how much more energy animals spend at a cooler
#' housing temperature than at a warmer (for mice usually
#' thermoneutral) one: the difference in estimated means,
#' cooler minus warmer, within each level of the other factors
#' and each light/dark phase, from [mt_compare_outcome()]. Also
#' given as a percentage of expenditure at the warmer
#' temperature.
#'
#' @param table Phase or daily table (or EE components table).
#' @param outcome EE outcome, e.g. `"TEE"`, `"EE_hourly"` or
#'   `"Resting_EE"`.
#' @param housing Housing temperature column.
#' @param warm Level of `housing` used as the reference
#'   (thermoneutral).
#' @param by Other group factors, e.g. `"injury"`.
#' @param ... Passed to [mt_compare_outcome()] (e.g.
#'   `covariates`, `day_range`, `run_effect`).
#'
#' @return A list with `cost` (difference, 95% CI, p and percent
#'   of warm EE per group and phase) and `comparison` (the
#'   underlying model).
#'
#' @export

mt_thermoregulatory_cost <- function(table, outcome, housing = "housing_temp",
                                     warm = "TN", by = NULL, ...) {

  if (!housing %in% names(table)) {
    stop("Housing column '", housing, "' not found.", call. = FALSE)
  }

  levels_h <- unique(as.character(stats::na.omit(table[[housing]])))

  if (!warm %in% levels_h) {
    stop("'", warm, "' is not a level of ", housing, " (levels: ",
         paste(levels_h, collapse = ", "), ").", call. = FALSE)
  }

  comparison <- mt_compare_outcome(table, outcome,
                                   factors = c(by, housing), ...)

  cond <- c(by, if (comparison$by_phase) "Phase")
  spec <- stats::as.formula(paste(
    "~", housing, if (length(cond)) paste("|", paste(cond, collapse = " * "))))

  emm <- if (comparison$mixed) {
    emmeans::emmeans(comparison$model, spec, lmer.df = "satterthwaite")
  } else {
    emmeans::emmeans(comparison$model, spec)
  }

  ref <- which(levels(emm)[[housing]] == warm)
  ct <- as.data.frame(summary(
    emmeans::contrast(emm, method = "trt.vs.ctrl", ref = ref,
                      adjust = "none"),
    infer = c(TRUE, TRUE)
  ))

  means <- as.data.frame(summary(emm))
  warm_means <- means[means[[housing]] == warm, , drop = FALSE]
  key <- function(d) {
    if (!length(cond)) return(rep("all", nrow(d)))
    do.call(paste, c(lapply(cond, function(cc) as.character(d[[cc]])),
                     sep = "\r"))
  }
  ct$Warm_mean <- warm_means$emmean[match(key(ct), key(warm_means))]
  ct$Percent <- 100 * ct$estimate / ct$Warm_mean

  cost <- data.frame(
    ct[, cond, drop = FALSE],
    Comparison = ct$contrast,
    Difference = ct$estimate,
    lower.CL = ct$lower.CL,
    upper.CL = ct$upper.CL,
    p = ct$p.value,
    Warm_mean = ct$Warm_mean,
    Percent = ct$Percent,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(cost = cost, comparison = comparison, housing = housing,
       warm = warm, by = by, outcome = outcome)
}
