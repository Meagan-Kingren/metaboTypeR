# ============================================================
# trajectory.R
# metaboTypeR
#
# How an outcome changes over experimental days, and whether
# that change differs between groups.
# ============================================================


#' Compare Trajectories Over Days Between Groups
#'
#' Fit a linear mixed model of an outcome on group factors,
#' experimental day and their interaction, with a random
#' intercept and (by default) a random day slope per animal:
#'
#' `outcome ~ groups * f(day) [+ body mass] + (1 + day | animal)`
#'
#' `f(day)` is a natural cubic spline (`time = "spline"`, the
#' default), which follows an acute change and recovery; each
#' day as its own level (`"factor"`); or a straight line
#' (`"linear"`). The group x time term tests whether the
#' trajectories differ in shape. Estimated means are reported
#' for every day and group, with group differences on each day
#' (Tukey adjusted within each day and comparison set).
#'
#' @param table Day-level table: [mt_daily_table()],
#'   [mt_phase_table()] (one phase is selected with `phase`),
#'   or [mt_rhythm_table()].
#' @param outcome Column to analyse.
#' @param factors Group factors.
#' @param time `"spline"`, `"factor"` or `"linear"`.
#' @param df Spline degrees of freedom (2-6).
#' @param phase For phase tables, `"Light"` or `"Dark"`.
#' @param body_mass Body mass column, `"auto"` (as in
#'   [mt_compare_outcome()]) or `NULL`.
#' @param reference_day Optional day to express values
#'   relative to, per animal. Its rows are then left out.
#' @param scale With `reference_day`: `"change"` (value minus
#'   reference) or `"percent"` (percent change).
#' @param day_range Optional range of days.
#' @param random_slope Include a random day slope per animal.
#'   If the fit is singular it is dropped automatically.
#' @param contrasts Day-by-day differences: `"first"` compares
#'   the levels of the first factor within each level of the
#'   others (e.g. burn vs sham at each housing temperature);
#'   `"all"` compares every pair of group combinations.
#'
#' @return A list of class `metabo_trajectory` with `model`,
#'   `anova`, `emmeans` (per group and day), `contrasts` (per
#'   day), `observed` (group means and SE per day), `formula`,
#'   `random_slope`, `n_subjects`, `n_obs`, `singular`, `notes`
#'   and `data`.
#'
#' @importFrom splines ns
#' @export

mt_compare_trajectory <- function(
    table,
    outcome,
    factors,
    time = c("spline", "factor", "linear"),
    df = 3,
    phase = NULL,
    body_mass = "auto",
    reference_day = NULL,
    scale = c("change", "percent"),
    day_range = NULL,
    random_slope = TRUE,
    contrasts = c("first", "all")
) {

  time <- match.arg(time)
  contrasts <- match.arg(contrasts)
  scale <- match.arg(scale)
  catalog <- attr(table, "catalog")
  subject_var <- attr(table, "subject_var")
  notes <- character()

  if (is.null(catalog) || is.null(subject_var)) {
    stop("table must come from mt_daily_table(), mt_phase_table() or ",
         "mt_rhythm_table().", call. = FALSE)
  }

  if (!outcome %in% names(table)) {
    stop("Outcome '", outcome, "' is not in the table.", call. = FALSE)
  }

  factors <- as.character(factors)

  if (!length(factors)) {
    stop("Choose at least one group factor.", call. = FALSE)
  }

  if (length(setdiff(factors, names(table)))) {
    stop("Group factor(s) not found: ",
         paste(setdiff(factors, names(table)), collapse = ", "), ".",
         call. = FALSE)
  }

  if (identical(body_mass, "auto")) {
    wants <- catalog$body_mass[catalog$key == outcome]
    body_mass <- if (length(wants) && isTRUE(wants)) {
      c("BodyMass_hourly", "BodyMass")[
        c("BodyMass_hourly", "BodyMass") %in% names(table)][1]
    } else NULL
    if (!length(body_mass) || is.na(body_mass)) body_mass <- NULL
  }

  d <- as.data.frame(table, stringsAsFactors = FALSE)

  if ("Full" %in% names(d)) d <- d[d$Full, , drop = FALSE]

  if ("Phase" %in% names(d) && length(unique(d$Phase)) > 1L) {
    if (is.null(phase)) {
      stop("This table has light and dark phases: choose one with ",
           "phase = \"Light\" or \"Dark\", or use mt_daily_table().",
           call. = FALSE)
    }
    d <- d[d$Phase == phase, , drop = FALSE]
  }

  if (!is.null(day_range)) {
    d <- d[d$exp.phase_day >= day_range[1] &
             d$exp.phase_day <= day_range[2], , drop = FALSE]
  }

  needed <- c(outcome, factors, subject_var, "exp.phase_day", body_mass)
  d <- d[stats::complete.cases(d[, needed, drop = FALSE]), , drop = FALSE]

  # Values relative to a reference day, per animal.
  if (!is.null(reference_day)) {
    ref <- d[d$exp.phase_day == reference_day, c(subject_var, outcome),
             drop = FALSE]
    names(ref)[2] <- ".ref"
    d <- merge(d, ref, by = subject_var)
    lost <- setdiff(unique(table[[subject_var]]), unique(d[[subject_var]]))
    if (length(lost)) {
      notes <- c(notes, paste0(
        length(lost), " animal(s) have no value on day ", reference_day,
        " and were left out."))
    }
    d <- d[d$exp.phase_day != reference_day, , drop = FALSE]
    d[[outcome]] <- if (scale == "change") {
      d[[outcome]] - d$.ref
    } else {
      ifelse(d$.ref != 0, 100 * (d[[outcome]] / d$.ref - 1), NA_real_)
    }
    d <- d[!is.na(d[[outcome]]), , drop = FALSE]
  }

  days <- sort(unique(d$exp.phase_day))

  if (length(days) < 3L) {
    stop("At least 3 days are needed for a trajectory.", call. = FALSE)
  }

  for (f in factors) {
    d[[f]] <- factor(d[[f]])
    if (nlevels(d[[f]]) < 2L) {
      stop("Factor '", f, "' has only one level in the data used.",
           call. = FALSE)
    }
  }

  if (time == "spline") {
    df <- max(2L, min(as.integer(df), length(days) - 1L, 6L))
  }

  d$.y <- d[[outcome]]
  d$.subject <- factor(d[[subject_var]])
  d$.t <- d$exp.phase_day
  d$.tc <- (d$.t - mean(d$.t)) / stats::sd(d$.t)

  time_term <- switch(
    time,
    spline = sprintf("splines::ns(.t, df = %d)", df),
    factor = "factor(.t)",
    linear = ".t"
  )

  fixed <- paste0(".y ~ (", paste(factors, collapse = " * "), ") * ",
                  time_term)

  mass_mean <- NA_real_

  if (!is.null(body_mass)) {
    mass_mean <- mean(d[[body_mass]])
    d$.mass <- d[[body_mass]] - mass_mean
    fixed <- paste(fixed, "+ .mass")
  }

  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old), add = TRUE)

  fit <- function(slope) {
    f <- stats::as.formula(paste(
      fixed, if (slope) "+ (1 + .tc | .subject)" else "+ (1 | .subject)"
    ))
    # Formula and data go into the call itself, so emmeans can
    # recover them without looking up names in other environments.
    m <- suppressMessages(do.call(lmerTest::lmer, list(
      formula = f, data = d,
      control = lme4::lmerControl(optimizer = "bobyqa",
                                  optCtrl = list(maxfun = 2e5))
    )))
    list(model = m, formula = f)
  }

  used_slope <- isTRUE(random_slope)
  res <- fit(used_slope)

  if (used_slope && lme4::isSingular(res$model)) {
    used_slope <- FALSE
    res <- fit(FALSE)
    notes <- c(notes, paste(
      "The random day slope per animal was dropped because the fit was",
      "singular (animals' slopes did not vary beyond what the group",
      "trajectories explain)."))
  }

  model <- res$model

  anova_table <- as.data.frame(stats::anova(model, type = 3))
  anova_table <- data.frame(Effect = rownames(anova_table), anova_table,
                            check.names = FALSE, row.names = NULL)
  anova_table$Effect <- gsub("splines::ns\\(\\.t, df = [0-9]+\\)|factor\\(\\.t\\)|\\.t",
                             "Day", anova_table$Effect)
  anova_table$Effect <- gsub("\\.mass", "Body mass", anova_table$Effect)

  spec <- stats::as.formula(paste("~", paste(factors, collapse = " * "),
                                  "| .t"))

  emm <- suppressMessages(emmeans::emmeans(
    model, spec, at = list(.t = days),
    lmer.df = "satterthwaite"
  ))

  emm_table <- as.data.frame(summary(emm))
  names(emm_table)[names(emm_table) == "emmean"] <- "Mean"
  names(emm_table)[names(emm_table) == ".t"] <- "Day"

  # Day-by-day differences: by default the first factor is compared
  # within each level of the other factors (e.g. burn vs sham at each
  # housing temperature), which is what a factorial design asks and
  # needs far fewer comparisons than all pairs of group combinations.
  others <- factors[-1]
  contrast_spec <- if (contrasts == "first" && length(others)) {
    stats::as.formula(paste("~", factors[1], "|",
                            paste(c(others, ".t"), collapse = " * ")))
  } else spec

  contrast_emm <- if (identical(contrast_spec, spec)) emm else
    suppressMessages(emmeans::emmeans(model, contrast_spec,
                                      at = list(.t = days),
                                      lmer.df = "satterthwaite"))

  contrast_table <- as.data.frame(summary(
    emmeans::contrast(contrast_emm, method = "pairwise", adjust = "tukey"),
    infer = c(TRUE, TRUE)
  ))
  names(contrast_table)[names(contrast_table) == ".t"] <- "Day"

  if (contrasts == "first" && length(others)) {
    within <- do.call(paste, c(lapply(others, function(o) {
      paste0(o, " = ", contrast_table[[o]])
    }), sep = ", "))
    contrast_table$contrast <- paste0(contrast_table$contrast, " (",
                                      within, ")")
  }

  group <- if (length(factors) == 1L) as.character(d[[factors]]) else
    do.call(paste, c(lapply(factors, function(f) as.character(d[[f]])),
                     sep = " / "))

  obs <- stats::aggregate(
    d$.y, list(Group = group, Day = d$.t),
    function(x) c(mean = mean(x), se = stats::sd(x) / sqrt(length(x)),
                  n = length(x))
  )
  observed <- data.frame(Group = obs$Group, Day = obs$Day,
                         Mean = obs$x[, "mean"], SE = obs$x[, "se"],
                         N = obs$x[, "n"])

  slope <- if (!is.null(body_mass)) lme4::fixef(model)[[".mass"]] else
    NA_real_

  structure(
    list(
      model = model,
      anova = anova_table,
      emmeans = emm_table,
      contrasts = contrast_table,
      contrast_type = contrasts,
      observed = observed,
      formula = paste(deparse(res$formula), collapse = " "),
      outcome = outcome,
      factors = factors,
      time = time,
      df = if (time == "spline") df else NA_integer_,
      phase = phase,
      reference_day = reference_day,
      scale = if (is.null(reference_day)) "raw" else scale,
      body_mass = list(column = body_mass, mean = mass_mean,
                       slope = slope),
      random_slope = used_slope,
      n_subjects = nlevels(d$.subject),
      n_obs = nrow(d),
      singular = lme4::isSingular(model),
      notes = notes,
      data = d
    ),
    class = "metabo_trajectory"
  )
}


# Days on which groups differ, from the day-wise contrasts.

trajectory_divergent_days <- function(trajectory, alpha = 0.05) {
  ct <- trajectory$contrasts
  sig <- ct[!is.na(ct$p.value) & ct$p.value < alpha, , drop = FALSE]
  if (!nrow(sig)) return(data.frame(contrast = character(),
                                    days = character()))
  out <- stats::aggregate(sig$Day, list(contrast = sig$contrast),
                          function(x) paste(sort(unique(x)), collapse = ", "))
  names(out)[2] <- "days"
  out
}
