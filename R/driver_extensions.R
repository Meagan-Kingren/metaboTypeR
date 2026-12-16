# ============================================================
# driver_extensions.R
# metaboTypeR
#
# Additions to the driver attribution workflow:
#   - interaction terms between two experimental factors
#     (e.g. injury x housing, diet x injury) as their own
#     attributed variable
#   - run as a random effect
#   - effect sizes in outcome units beside the R2 shares
#   - share of the variance left after adjustment
#   - cluster bootstrap CIs for the shares
#   - separate attribution within each level of a factor
# ============================================================


# ------------------------------------------------------------
# Interactions
# ------------------------------------------------------------

# Normalize interactions to a list of length-2 character vectors.
# Accepts list(c("a", "b")), c("a:b", "c:d") or "a x b".

parse_interactions <- function(interactions) {

  if (is.null(interactions) || !length(interactions)) return(list())

  if (is.character(interactions)) {
    interactions <- lapply(strsplit(interactions, "\\s*(:|\\*| x )\\s*"),
                           trimws)
  }

  interactions <- lapply(interactions, as.character)
  bad <- vapply(interactions, function(x) {
    length(x) != 2L || any(!nzchar(x)) || x[1] == x[2]
  }, logical(1))

  if (any(bad)) {
    stop("Each interaction needs two different variables, e.g. ",
         "c(\"injury\", \"housing_temp\").", call. = FALSE)
  }

  keys <- vapply(interactions, function(x) paste(sort(x), collapse = ":"),
                 character(1))
  interactions[!duplicated(keys)]
}


interaction_name <- function(pair) paste0(pair[1], "_x_", pair[2])


interaction_label <- function(pair) paste(pair[1], "\u00d7", pair[2])


# Contrast columns for one variable: sum-to-zero coding for a
# factor (one column per level minus one), centred values for a
# number.

interaction_contrasts <- function(x, name) {

  if (is.numeric(x)) {
    m <- matrix(x - mean(x, na.rm = TRUE), ncol = 1)
    colnames(m) <- name
    return(m)
  }

  f <- factor(x)

  if (nlevels(f) < 2L) {
    stop("'", name, "' has only one level here, so it cannot be ",
         "part of an interaction.", call. = FALSE)
  }

  cm <- stats::contr.sum(nlevels(f))
  m <- cm[as.integer(f), , drop = FALSE]
  colnames(m) <- paste0(name, levels(f)[-nlevels(f)])
  m
}


#' Add Interaction Terms for Driver Attribution
#'
#' Add one column per pair of variables holding their
#' interaction contrast, so the interaction can be attributed
#' as its own variable beside the main effects (for example
#' injury x housing temperature, diet x injury, or injury x
#' treatment). Factors are sum-to-zero coded, and numbers
#' centred, before multiplying, so the column carries only the
#' interaction: the part of the outcome where the effect of one
#' variable depends on the level of the other.
#'
#' Two-level factors give a single numeric column. Factors with
#' more levels give a matrix column (one column per contrast),
#' attributed as one variable.
#'
#' @param data Data frame.
#' @param interactions Pairs of variables: a list of length-2
#'   character vectors, or strings such as `"injury:housing_temp"`.
#'
#' @return `data` with a column `a_x_b` per pair. Attribute
#'   `interaction_terms`: data frame of column, variables and
#'   label.
#'
#' @export

mt_add_interactions <- function(data, interactions) {

  pairs <- parse_interactions(interactions)
  terms <- data.frame(Column = character(), Var1 = character(),
                      Var2 = character(), Label = character(),
                      stringsAsFactors = FALSE)

  for (pair in pairs) {
    missing_cols <- setdiff(pair, names(data))
    if (length(missing_cols)) {
      stop("Interaction variable(s) not found: ",
           paste(missing_cols, collapse = ", "), ".", call. = FALSE)
    }
    a <- interaction_contrasts(data[[pair[1]]], pair[1])
    b <- interaction_contrasts(data[[pair[2]]], pair[2])
    cols <- lapply(seq_len(ncol(a)), function(i) {
      a[, i] * b
    })
    m <- do.call(cbind, cols)
    colnames(m) <- as.vector(outer(colnames(b), colnames(a),
                                   function(y, x) paste0(x, ":", y)))
    nm <- interaction_name(pair)
    data[[nm]] <- if (ncol(m) == 1L) as.vector(m) else I(m)
    terms[nrow(terms) + 1, ] <- list(nm, pair[1], pair[2],
                                     interaction_label(pair))
  }

  attr(data, "interaction_terms") <- terms
  data
}


# ------------------------------------------------------------
# Effect sizes in outcome units
# ------------------------------------------------------------

#' Effect Sizes for Experimental Drivers
#'
#' Estimate, from one mixed model, how much each experimental
#' driver changes the outcome, in the outcome's own units:
#' the difference between levels of each factor (averaged over
#' the other factors), the change per standard deviation of a
#' numeric driver, and, for each interaction, the effect of the
#' first variable within each level of the second. These sit
#' beside the R2 shares, which say how much of the variation a
#' driver accounts for, not how large its effect is.
#'
#' @param data Data frame.
#' @param outcome Outcome column.
#' @param drivers Driver columns.
#' @param adjustment Adjustment columns.
#' @param interactions Pairs of variables, as in
#'   [mt_add_interactions()].
#' @param subject_var,day_var Subject and day columns.
#' @param random_effects Extra random-effect terms, e.g.
#'   `"(1 | run_id)"`.
#' @param per_day Multiply estimates by 24 in an extra column
#'   (for hourly rates such as kcal/hr). `NULL` decides from
#'   the outcome name.
#'
#' @return Data frame with Variable, Comparison, Within,
#'   Estimate, lower.CL, upper.CL, p and, when `per_day`,
#'   Per_day columns.
#'
#' @export

mt_driver_effects <- function(data, outcome, drivers, adjustment = character(),
                              interactions = list(),
                              subject_var = "subject.id",
                              day_var = "exp.day",
                              random_effects = character(),
                              per_day = NULL) {

  pairs <- parse_interactions(interactions)
  d <- as.data.frame(data)
  vars <- unique(c(adjustment, drivers, unlist(pairs)))
  vars <- vars[!vapply(d[vars], function(x) is.matrix(x) ||
                         inherits(x, "AsIs"), logical(1))]

  # Control-like levels first, so differences read as
  # treatment minus control (e.g. "LB - Sham").
  for (v in vars) {
    if (!is.numeric(d[[v]])) {
      lv <- sort(unique(as.character(stats::na.omit(d[[v]]))))
      ctrl <- grepl(paste0("^(sham|control|ctrl|vehicle|veh|wt|wild|chow|",
                           "placebo|saline|pbs|naive|untreated|normal)"),
                    lv, ignore.case = TRUE)
      d[[v]] <- factor(d[[v]], levels = c(lv[ctrl], lv[!ctrl]))
    }
  }

  fixed <- c(vars, vapply(pairs, function(p) paste(p, collapse = ":"),
                          character(1)))
  own_subject <- any(grepl(paste0("\\|\\s*", subject_var, "\\s*\\)"),
                           random_effects))
  f <- stats::as.formula(paste0(
    outcome, " ~ ", paste(fixed, collapse = " + "),
    if (!own_subject) paste0(" + (1 + ", day_var, " | ", subject_var, ")"),
    if (length(random_effects)) {
      paste0(" + ", paste(random_effects, collapse = " + "))
    }
  ))

  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old), add = TRUE)

  model <- suppressMessages(suppressWarnings(do.call(lme4::lmer, list(
    formula = f, data = d,
    control = lme4::lmerControl(optimizer = "bobyqa",
                                optCtrl = list(maxfun = 1e5))
  ))))

  per_day <- per_day %||% grepl("(_|^)hr(_|$)|per.?h(ou)?r|_h$", outcome,
                                ignore.case = TRUE)
  rows <- list()

  tidy <- function(ct, variable, within = "") {
    s <- as.data.frame(summary(ct, infer = c(TRUE, TRUE)))
    lo <- intersect(c("lower.CL", "asymp.LCL"), names(s))[1]
    hi <- intersect(c("upper.CL", "asymp.UCL"), names(s))[1]
    w <- if (nzchar(within)) {
      paste0(within, " = ", as.character(s[[within]]))
    } else ""
    data.frame(Variable = variable, Comparison = as.character(s$contrast),
               Within = w, Estimate = s$estimate, lower.CL = s[[lo]],
               upper.CL = s[[hi]], p = s$p.value,
               stringsAsFactors = FALSE)
  }

  emm <- function(spec) {
    suppressMessages(emmeans::emmeans(model, spec, lmer.df = "asymptotic"))
  }

  for (v in drivers) {
    if (!v %in% vars) next
    if (is.numeric(d[[v]])) {
      sdv <- stats::sd(d[[v]], na.rm = TRUE)
      b <- lme4::fixef(model)[[v]]
      se <- sqrt(diag(as.matrix(stats::vcov(model))))[[v]]
      z <- b / se
      rows[[length(rows) + 1]] <- data.frame(
        Variable = v, Comparison = "per SD", Within = "",
        Estimate = b * sdv, lower.CL = (b - 1.96 * se) * sdv,
        upper.CL = (b + 1.96 * se) * sdv, p = 2 * stats::pnorm(-abs(z)),
        stringsAsFactors = FALSE)
    } else {
      ct <- emmeans::contrast(emm(stats::as.formula(paste("~", v))),
                              "revpairwise", adjust = "none")
      rows[[length(rows) + 1]] <- tidy(ct, v)
    }
  }

  for (p in pairs) {
    if (is.numeric(d[[p[1]]])) next
    spec <- stats::as.formula(paste("~", p[1], "|", p[2]))
    if (is.numeric(d[[p[2]]])) next
    ct <- emmeans::contrast(emm(spec), "revpairwise", adjust = "none")
    rows[[length(rows) + 1]] <- tidy(ct, interaction_label(p), p[2])
  }

  out <- do.call(rbind, rows)
  if (is.null(out)) return(NULL)
  if (isTRUE(per_day)) out$Per_day <- out$Estimate * 24
  rownames(out) <- NULL
  out
}


# ------------------------------------------------------------
# Bootstrap of attribution shares
# ------------------------------------------------------------

# Resample animals with replacement (each copy becomes a new
# animal) and repeat the attribution steps. Returns percentile
# intervals for each variable's R2 share and percentage.

driver_bootstrap <- function(data, spec, steps, random_effects, B = 50,
                             seed = 1, progress = NULL) {

  set.seed(seed)
  subj <- spec$subject_var
  ids <- unique(as.character(data[[subj]]))
  rows_by_id <- split(seq_len(nrow(data)), as.character(data[[subj]]))
  draws <- list()
  failures <- 0L

  for (b in seq_len(B)) {

    if (is.function(progress)) progress(b, B)

    pick <- sample(ids, length(ids), replace = TRUE)
    idx <- unlist(rows_by_id[pick], use.names = FALSE)
    copy <- rep(seq_along(pick), lengths(rows_by_id[pick]))
    d <- data[idx, , drop = FALSE]
    d[[subj]] <- paste0(d[[subj]], "#", copy)

    out <- tryCatch({
      analysis <- suppressMessages(mt_analysis(
        d, subject_var = subj, group_var = spec$group_var,
        time_var = spec$time_var, day_var = spec$day_var))
      res <- list()
      for (nm in names(steps)) {
        st <- steps[[nm]]
        analysis <- suppressWarnings(suppressMessages(mt_add_attribution(
          analysis, outcome = spec$outcome, analysis_type = st$type,
          adjustment_covariates = st$adjustment,
          explanatory_covariates = st$explanatory, name = nm,
          overwrite = TRUE, random_effects = random_effects)))
        tab <- analysis$attribution[[nm]]$variance_partition$partition_table
        vp <- analysis$attribution[[nm]]$variance_partition
        res[[nm]] <- data.frame(
          Analysis = nm, Variable = tab$Variable,
          Shapley_R2 = tab$Shapley_R2, Percent = tab$Percent,
          Remaining_pct = 100 * tab$Shapley_R2 / (1 - vp$baseline_r2),
          rep = b, stringsAsFactors = FALSE)
      }
      do.call(rbind, res)
    }, error = function(e) NULL)

    if (is.null(out)) failures <- failures + 1L else draws[[b]] <- out
  }

  all <- do.call(rbind, draws)

  if (is.null(all)) {
    return(list(intervals = NULL, B = B, failures = failures))
  }

  key <- paste(all$Analysis, all$Variable, sep = "\r")
  q <- function(x, p) unname(stats::quantile(x, p, na.rm = TRUE))
  intervals <- do.call(rbind, lapply(split(all, key), function(x) {
    data.frame(
      Analysis = x$Analysis[1], Variable = x$Variable[1],
      R2_lower = q(x$Shapley_R2, 0.025), R2_upper = q(x$Shapley_R2, 0.975),
      Percent_lower = q(x$Percent, 0.025),
      Percent_upper = q(x$Percent, 0.975),
      Remaining_lower = q(x$Remaining_pct, 0.025),
      Remaining_upper = q(x$Remaining_pct, 0.975),
      n = nrow(x), stringsAsFactors = FALSE)
  }))
  rownames(intervals) <- NULL

  list(intervals = intervals, draws = all, B = B, failures = failures)
}
