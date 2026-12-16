# ============================================================
# mediation.R
# metaboTypeR
#
# What carries a treatment's effect, and when:
#   - mt_mediation(): how much of a treatment's effect on an
#     outcome (e.g. burn on TEE) runs through measured
#     mediators (food intake, activity, body mass), with
#     bootstrap intervals
#   - mt_compare_windows(): treatment effects in early vs late
#     windows (e.g. acute vs chronic), with a window x factor
#     test
#   - mt_within_between(): split a time-varying variable into
#     its between-animal and within-animal parts
# ============================================================


# Order levels with a control-like level first, so effects read
# as treatment minus control.

control_first <- function(x) {
  lv <- sort(unique(as.character(stats::na.omit(x))))
  ctrl <- grepl(paste0("^(sham|control|ctrl|vehicle|veh|wt|wild|chow|",
                       "placebo|saline|pbs|naive|untreated|normal)"),
                lv, ignore.case = TRUE)
  c(lv[ctrl], lv[!ctrl])
}


# Normalize a windows argument: named list of length-2 day
# ranges. NULL stays NULL.

parse_windows <- function(windows) {

  if (is.null(windows) || !length(windows)) return(NULL)

  if (is.numeric(windows) && length(windows) == 2L) {
    windows <- list(Window = windows)
  }

  if (is.null(names(windows)) || any(!nzchar(names(windows)))) {
    stop("Windows need names, e.g. list(Acute = c(1, 3), ",
         "Chronic = c(7, 13)).", call. = FALSE)
  }

  bad <- !vapply(windows, function(w) {
    is.numeric(w) && length(w) == 2L && all(is.finite(w)) && w[1] <= w[2]
  }, logical(1))

  if (any(bad)) {
    stop("Each window must be two days, first <= last: ",
         paste(names(windows)[bad], collapse = ", "), ".", call. = FALSE)
  }

  windows
}


# Rows of a table falling in each window, stacked with a Window
# column (a factor in the order given).

stack_windows <- function(table, windows, day_col = "exp.phase_day") {
  parts <- lapply(names(windows), function(nm) {
    w <- windows[[nm]]
    day <- floor(table[[day_col]])
    part <- table[!is.na(day) & day >= w[1] & day <= w[2], , drop = FALSE]
    if (nrow(part)) part$Window <- nm
    part
  })
  out <- do.call(rbind, parts)
  out$Window <- factor(out$Window, levels = names(windows))
  out
}


# ------------------------------------------------------------
# Within- and between-animal parts
# ------------------------------------------------------------

#' Split Variables into Between- and Within-Animal Parts
#'
#' A time-varying measurement such as hourly food intake mixes
#' two questions: do animals that eat more spend more energy
#' (between animals), and does an animal spend more energy in
#' the hours it eats more (within an animal)? This adds, for
#' each variable, its animal mean (`<var>_between`) and the
#' deviation from that mean (`<var>_within`), so the two can be
#' estimated or attributed separately.
#'
#' @param data Data frame.
#' @param vars Numeric columns to split.
#' @param subject_var Animal identifier.
#'
#' @return `data` with `<var>_between` and `<var>_within`
#'   columns.
#'
#' @export

mt_within_between <- function(data, vars, subject_var = "subject.id") {

  missing_cols <- setdiff(c(vars, subject_var), names(data))

  if (length(missing_cols)) {
    stop("Column(s) not found: ", paste(missing_cols, collapse = ", "),
         ".", call. = FALSE)
  }

  for (v in vars) {
    if (!is.numeric(data[[v]])) {
      stop("'", v, "' must be numeric.", call. = FALSE)
    }
    m <- stats::ave(data[[v]], data[[subject_var]],
                    FUN = function(x) mean(x, na.rm = TRUE))
    data[[paste0(v, "_between")]] <- m
    data[[paste0(v, "_within")]] <- data[[v]] - m
  }

  data
}


# ------------------------------------------------------------
# Mediation
# ------------------------------------------------------------

#' How Much of a Treatment Effect Runs Through Each Mediator
#'
#' Split the effect of a treatment (for example burn injury) on
#' an outcome (for example total energy expenditure) into the
#' part carried by measured mediators (for example food intake,
#' activity, body mass) and the part that remains (the direct
#' effect). Each animal contributes one value per variable: its
#' mean over the selected days (and phase).
#'
#' Three linear models are fitted on the animal means, each
#' adjusted for the other experimental factors and covariates:
#' the total effect (outcome ~ treatment), the effect of the
#' treatment on each mediator (path a), and the outcome on the
#' treatment and all mediators together (paths b and the direct
#' effect). The indirect effect through a mediator is a x b;
#' total = direct + sum of indirect effects. Intervals come
#' from resampling animals within each group.
#'
#' Mediation estimates assume no unmeasured confounding of the
#' mediator-outcome relation and that the mediators are not
#' themselves caused by the outcome. Treat them as a description
#' of how the effect is shared, not as proof of mechanism.
#'
#' @param table Daily or phase table from [mt_daily_table()] or
#'   [mt_phase_table()].
#' @param outcome Outcome column, e.g. `"TEE"`.
#' @param treatment Treatment factor, e.g. `"injury"`. Each level
#'   is compared with the control level (a level named like
#'   Sham, Control, Vehicle or WT, otherwise the first).
#' @param mediators Mediator columns, e.g. `c("Food",
#'   "PedMeters", "BodyMass_hourly")`.
#' @param factors Other experimental factors to adjust for, e.g.
#'   `"housing_temp"`.
#' @param covariates Covariates, e.g. `"LeanMass_g"`.
#' @param day_range Days to average over.
#' @param windows Named list of day ranges, e.g.
#'   `list(Acute = c(1, 3), Chronic = c(7, 13))`, to estimate the
#'   mediation separately in each. Overrides `day_range`.
#' @param phase For a phase table: `"Light"`, `"Dark"` or `NULL`
#'   (both, averaged).
#' @param by Estimate separately within each level of this
#'   factor (e.g. `"housing_temp"`).
#' @param run_var Run column. With 3 or more runs, run enters
#'   every model as a fixed effect, so differences between runs
#'   do not bias the paths; factors that are constant within each
#'   run (e.g. housing temperature, when every run had one
#'   temperature) are then represented by run. `NULL` to ignore.
#' @param B Bootstrap resamples (0 for none).
#' @param seed Random seed.
#' @param conf Interval level.
#'
#' @return A list of class `metabo_mediation` with `effects`
#'   (one row per window, subgroup, comparison and path:
#'   Total, Direct and one Indirect row per mediator, with
#'   estimate, interval and proportion of the total), `paths`
#'   (a and b for each mediator), `animals` (the data used) and
#'   `notes`.
#'
#' @export

mt_mediation <- function(table, outcome, treatment, mediators,
                         factors = NULL, covariates = NULL,
                         day_range = NULL, windows = NULL, phase = NULL,
                         by = NULL, run_var = "run_id", B = 1000,
                         seed = 1, conf = 0.95) {

  subject_var <- attr(table, "subject_var") %||% "subject.id"
  catalog <- attr(table, "catalog")
  notes <- character()
  table <- as.data.frame(table)

  factors <- setdiff(as.character(factors), c(treatment, by))
  covariates <- as.character(covariates)
  mediators <- as.character(mediators)
  if (!is.null(run_var) && !run_var %in% names(table)) run_var <- NULL
  needed <- c(outcome, treatment, mediators, factors, covariates, by)
  missing_cols <- setdiff(needed, names(table))

  if (length(missing_cols)) {
    stop("Column(s) not found: ", paste(missing_cols, collapse = ", "),
         ".", call. = FALSE)
  }

  if (!length(mediators)) {
    stop("Choose at least one mediator.", call. = FALSE)
  }

  if (outcome %in% mediators) {
    stop("The outcome cannot also be a mediator.", call. = FALSE)
  }

  clash <- intersect(covariates, mediators)
  if (length(clash)) {
    covariates <- setdiff(covariates, clash)
    notes <- c(notes, paste0(
      paste(clash, collapse = ", "), " is a mediator, so it is not also ",
      "used as a covariate."))
  }

  if (!is.null(phase) && nzchar(phase) && "Phase" %in% names(table)) {
    table <- table[as.character(table$Phase) == phase, , drop = FALSE]
  }

  windows <- parse_windows(windows)
  if (is.null(windows)) {
    rng <- day_range %||% range(floor(table$exp.phase_day), na.rm = TRUE)
    windows <- list(All = rng)
  }

  units <- function(v) {
    if (is.null(catalog) || !v %in% catalog$key) return("")
    catalog$unit[catalog$key == v]
  }

  set.seed(seed)
  alpha <- (1 - conf) / 2
  effects <- list()
  paths <- list()
  animals_all <- list()

  for (wn in names(windows)) {

    w <- windows[[wn]]
    day <- floor(table$exp.phase_day)
    part <- table[!is.na(day) & day >= w[1] & day <= w[2], , drop = FALSE]

    if (!nrow(part)) {
      notes <- c(notes, paste0(wn, ": no data in days ", w[1], "-", w[2],
                               "."))
      next
    }

    # One row per animal: mean of each numeric variable, first
    # value of each factor.
    num <- c(outcome, mediators, covariates)
    keys <- unique(c(subject_var, treatment, factors, by, run_var))
    agg <- stats::aggregate(
      part[, num, drop = FALSE],
      by = part[, keys, drop = FALSE],
      FUN = function(x) mean(x, na.rm = TRUE)
    )
    agg <- agg[stats::complete.cases(agg[, c(num, keys)]), , drop = FALSE]
    agg <- agg[apply(agg[, num, drop = FALSE], 1, function(r) all(is.finite(r))),
               , drop = FALSE]
    agg$Window <- wn
    animals_all[[wn]] <- agg

    by_levels <- if (is.null(by)) "All" else
      sort(unique(as.character(agg[[by]])))

    for (bl in by_levels) {

      d <- if (is.null(by)) agg else agg[as.character(agg[[by]]) == bl, ]
      lv <- control_first(d[[treatment]])

      if (length(lv) < 2L) {
        notes <- c(notes, paste0(wn, if (!is.null(by)) paste0(", ", by,
                   " = ", bl), ": only one level of ", treatment, "."))
        next
      }

      d[[treatment]] <- factor(d[[treatment]], levels = lv)
      use_factors <- factors[vapply(factors, function(f) {
        length(unique(d[[f]])) > 1L
      }, logical(1))]

      # Run as a fixed effect; factors constant within run are
      # then carried by run.
      use_run <- !is.null(run_var) && length(unique(d[[run_var]])) >= 3L
      if (use_run) {
        nested <- use_factors[vapply(use_factors, function(f) {
          all(tapply(as.character(d[[f]]), d[[run_var]],
                     function(x) length(unique(x)) == 1L))
        }, logical(1))]
        if (length(nested) &&
            !any(grepl("constant within each run", notes))) {
          notes <- c(notes, paste0(
            paste(nested, collapse = ", "), " is constant within each ",
            "run, so it is adjusted for through run."))
        }
        use_factors <- c(setdiff(use_factors, nested), run_var)
        if (all(tapply(as.character(d[[treatment]]), d[[run_var]],
                       function(x) length(unique(x)) == 1L))) {
          stop("Each run has a single level of ", treatment, ": its ",
               "effect cannot be separated from run.", call. = FALSE)
        }
      }
      for (f in use_factors) d[[f]] <- factor(d[[f]])

      fit_once <- function(dd) {
        rhs <- c(treatment, use_factors, covariates)
        old <- options(contrasts = c("contr.sum", "contr.poly"))
        on.exit(options(old))
        dd[[treatment]] <- stats::relevel(factor(dd[[treatment]],
                                                 levels = lv), lv[1])
        # treatment coded as dummies (vs control) for readable paths
        trt <- dd[[treatment]]
        tm <- stats::model.matrix(
          ~ trt, contrasts.arg = list(trt = "contr.treatment"))[, -1,
                                                               drop = FALSE]
        colnames(tm) <- paste0(".trt", seq_len(ncol(tm)))
        dd <- cbind(dd, tm)
        base <- paste(c(colnames(tm), use_factors, covariates),
                      collapse = " + ")
        tot <- stats::lm(stats::as.formula(paste(outcome, "~", base)), dd)
        full <- stats::lm(stats::as.formula(
          paste(outcome, "~", base, "+", paste(mediators, collapse = " + "))),
          dd)
        a <- sapply(mediators, function(m) {
          stats::coef(stats::lm(stats::as.formula(paste(m, "~", base)),
                                dd))[colnames(tm)]
        })
        a <- matrix(a, nrow = ncol(tm),
                    dimnames = list(colnames(tm), mediators))
        b <- stats::coef(full)[mediators]
        list(total = stats::coef(tot)[colnames(tm)],
             direct = stats::coef(full)[colnames(tm)],
             a = a, b = b)
      }

      n_min <- min(table(d[[treatment]]))
      p_needed <- 1 + (length(lv) - 1) + length(use_factors) +
        length(covariates) + length(mediators)

      if (nrow(d) <= p_needed + 2L || n_min < 3L) {
        notes <- c(notes, paste0(
          wn, if (!is.null(by)) paste0(", ", by, " = ", bl), ": ",
          nrow(d), " animals are too few for ", length(mediators),
          " mediator(s) and the adjustments."))
        next
      }

      est <- fit_once(d)

      # Bootstrap within treatment x factor cells
      cells <- interaction(d[c(treatment, setdiff(use_factors, run_var))],
                           drop = TRUE)
      idx_by_cell <- split(seq_len(nrow(d)), cells)
      draws <- NULL
      if (B > 0) {
        draws <- lapply(seq_len(B), function(i) {
          idx <- unlist(lapply(idx_by_cell, function(ix) {
            ix[sample.int(length(ix), length(ix), replace = TRUE)]
          }), use.names = FALSE)
          tryCatch(fit_once(d[idx, , drop = FALSE]), error = function(e) NULL)
        })
        draws <- draws[!vapply(draws, is.null, logical(1))]
      }

      for (k in seq_along(lv)[-1]) {
        comp <- paste(lv[k], "-", lv[1])
        tk <- k - 1
        ind <- est$a[tk, ] * est$b
        rows <- data.frame(
          Path = c("Total", "Direct", paste("Via", mediators)),
          Mediator = c("", "", mediators),
          Estimate = c(est$total[tk], est$direct[tk], ind),
          stringsAsFactors = FALSE)
        if (length(draws)) {
          mat <- t(vapply(draws, function(x) {
            c(x$total[tk], x$direct[tk], x$a[tk, ] * x$b)
          }, numeric(2 + length(mediators))))
          rows$lower <- apply(mat, 2, stats::quantile, alpha, na.rm = TRUE)
          rows$upper <- apply(mat, 2, stats::quantile, 1 - alpha,
                              na.rm = TRUE)
          # two-sided bootstrap p: share of draws on the other side of 0
          rows$p <- apply(mat, 2, function(x) {
            x <- x[is.finite(x)]
            min(1, 2 * min(mean(x <= 0), mean(x >= 0)))
          })
        } else {
          rows$lower <- rows$upper <- rows$p <- NA_real_
        }
        rows$Proportion <- if (abs(est$total[tk]) > 0) {
          rows$Estimate / est$total[tk]
        } else NA_real_
        rows$Proportion[1] <- 1
        rows$Window <- wn
        rows$Days <- paste0(w[1], "-", w[2])
        rows$Subgroup <- if (is.null(by)) "" else paste0(by, " = ", bl)
        rows$Comparison <- comp
        rows$n_animals <- nrow(d)
        effects[[length(effects) + 1]] <- rows

        paths[[length(paths) + 1]] <- data.frame(
          Window = wn, Subgroup = rows$Subgroup[1], Comparison = comp,
          Mediator = mediators,
          a = est$a[tk, ], a_unit = vapply(mediators, units, ""),
          b = est$b, b_unit = paste0(units(outcome), " per ",
                                     vapply(mediators, units, "")),
          stringsAsFactors = FALSE)
      }
    }
  }

  effects <- do.call(rbind, effects)

  if (is.null(effects)) {
    stop(paste(c("No mediation could be estimated.", notes),
               collapse = " "), call. = FALSE)
  }

  first <- c("Window", "Days", "Subgroup", "Comparison", "Path",
             "Mediator")
  effects <- effects[, c(first, setdiff(names(effects), first))]
  rownames(effects) <- NULL

  structure(
    list(effects = effects, paths = do.call(rbind, paths),
         animals = do.call(rbind, animals_all), outcome = outcome,
         outcome_unit = units(outcome), treatment = treatment,
         mediators = mediators, factors = factors,
         covariates = covariates, by = by, run_var = run_var,
         windows = windows, B = B,
         phase = phase, notes = notes),
    class = "metabo_mediation"
  )
}


# ------------------------------------------------------------
# Time windows
# ------------------------------------------------------------

#' Compare Treatment Effects Between Time Windows
#'
#' Estimate group differences separately in two or more windows
#' of the experiment (for example acute days 1-3 and chronic
#' days 7-13) from one mixed model with window as a
#' within-animal factor, and test whether the effects differ
#' between windows (the factor x window interaction).
#'
#' @param table Phase or daily table.
#' @param outcome Outcome column.
#' @param factors Group factors, e.g. `c("injury",
#'   "housing_temp")`.
#' @param windows Named list of day ranges, e.g.
#'   `list(Acute = c(1, 3), Chronic = c(7, 13))`.
#' @param covariates,run_effect,body_mass Passed to
#'   [mt_compare_outcome()].
#'
#' @return A list of class `metabo_windows` with `effects`
#'   (each factor's difference within each window, adjusted for
#'   the other factors), `anova` (with the factor x window
#'   tests), `comparison` (the fitted model) and `notes`.
#'
#' @export

mt_compare_windows <- function(table, outcome, factors,
                               windows = list(Acute = c(1, 3),
                                              Chronic = c(7, 13)),
                               covariates = NULL, body_mass = "auto",
                               run_effect = TRUE) {

  windows <- parse_windows(windows)

  if (length(windows) < 2L) {
    stop("Give at least two windows.", call. = FALSE)
  }

  long <- stack_windows(table, windows)
  attrs <- attributes(table)
  for (a in setdiff(names(attrs), c("names", "row.names", "class"))) {
    attr(long, a) <- attrs[[a]]
  }
  class(long) <- class(table)

  present <- levels(droplevels(long$Window))
  if (length(present) < 2L) {
    stop("Only one window has data.", call. = FALSE)
  }

  comparison <- mt_compare_outcome(
    long, outcome, factors = c(factors, "Window"), body_mass = body_mass,
    day = "none", covariates = covariates, run_effect = run_effect,
    check_slopes = FALSE
  )

  model <- comparison$model
  emm_args <- if (comparison$mixed) list(lmer.df = "satterthwaite") else
    list()

  rows <- list()

  for (f in factors) {
    spec <- stats::as.formula(paste("~", f, "| Window"))
    emm <- suppressMessages(
      do.call(emmeans::emmeans, c(list(model, spec), emm_args)))
    lv <- levels(emm)[[f]]
    ref <- match(control_first(lv)[1], lv)
    ct <- emmeans::contrast(emm, method = "trt.vs.ctrl", ref = ref,
                            adjust = "none")
    s <- as.data.frame(summary(ct, infer = c(TRUE, TRUE)))
    rows[[f]] <- data.frame(
      Factor = f, Window = as.character(s$Window),
      Days = vapply(as.character(s$Window), function(w) {
        paste(windows[[w]], collapse = "-")
      }, ""),
      Comparison = as.character(s$contrast), Estimate = s$estimate,
      lower.CL = s$lower.CL, upper.CL = s$upper.CL, p = s$p.value,
      stringsAsFactors = FALSE)
  }

  effects <- do.call(rbind, rows)
  rownames(effects) <- NULL

  structure(
    list(effects = effects, anova = comparison$anova,
         comparison = comparison, windows = windows, outcome = outcome,
         factors = factors, notes = comparison$notes),
    class = "metabo_windows"
  )
}
