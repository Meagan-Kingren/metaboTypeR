# ============================================================
# model_helpers.R
# metaboTypeR
#
# Shared model building for mt_compare_outcome() and
# mt_compare_trajectory(): covariates (ANCOVA), random effects
# for animal and run with automatic fallback when a variance is
# estimated as zero, a test of equal covariate slopes across
# groups, and tidy ANOVA tables.
# ============================================================


# Centre covariates and give them internal names (.cov1, ...).
# Returns the data, the fixed-effect terms and a description.

model_covariates <- function(d, covariates) {

  if (!length(covariates)) {
    return(list(d = d, terms = character(),
                info = data.frame(Column = character(), Term = character(),
                                  Mean = numeric(),
                                  stringsAsFactors = FALSE)))
  }

  info <- data.frame(Column = covariates,
                     Term = paste0(".cov", seq_along(covariates)),
                     Mean = NA_real_, stringsAsFactors = FALSE)

  for (i in seq_along(covariates)) {
    x <- as.numeric(d[[covariates[i]]])
    info$Mean[i] <- mean(x)
    d[[info$Term[i]]] <- x - info$Mean[i]
  }

  list(d = d, terms = info$Term, info = info)
}


# Should run enter as a random effect? Notes on balance.

model_run_check <- function(d, run_effect, factors, run_col = "run_id") {

  notes <- character()

  if (!isTRUE(run_effect) || !run_col %in% names(d)) {
    return(list(use = FALSE, notes = notes))
  }

  runs <- unique(as.character(d[[run_col]]))

  if (length(runs) < 3L) {
    if (length(runs) == 2L) {
      notes <- "Only 2 runs: run was not included as a random effect."
    }
    return(list(use = FALSE, notes = notes))
  }

  for (f in factors) {
    tab <- table(d[[run_col]], d[[f]])
    levels_per_run <- rowSums(tab > 0)
    if (all(levels_per_run == 1L)) {
      notes <- c(notes, paste0(
        "Each run contains only one level of '", f, "', so its effect ",
        "cannot be separated from run-to-run differences. Interpret '",
        f, "' with caution."))
    } else if (any(levels_per_run == 1L)) {
      notes <- c(notes, paste0(
        "Some runs contain only one level of '", f, "' (",
        paste(names(levels_per_run)[levels_per_run == 1L], collapse = ", "),
        "); run effects make those runs count less toward '", f, "'."))
    }
  }

  list(use = TRUE, notes = notes)
}


# Fit an lmer (or lm when there are no random effects), dropping
# random terms whose variance is estimated as zero: first the
# random day slope, then run. Formula and data go into the call
# itself so emmeans can recover them safely.

fit_metabo_model <- function(fixed, d, subject = c("intercept", "slope",
                                                   "none"),
                             run = FALSE) {

  subject <- match.arg(subject)
  notes <- character()

  random_part <- function(subject, run) {
    parts <- c(
      switch(subject,
             intercept = "(1 | .subject)",
             slope = "(1 + .tc | .subject)",
             none = NULL),
      if (run) "(1 | .run)"
    )
    parts
  }

  fit <- function(subject, run) {
    rp <- random_part(subject, run)
    f <- stats::as.formula(paste(c(fixed, rp), collapse = " + "))
    # bobyqa for random slopes (harder fits); lme4's default otherwise.
    control <- if (subject == "slope") {
      lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
    } else {
      lme4::lmerControl()
    }
    warns <- character()
    m <- if (length(rp)) {
      # Convergence warnings are kept as notes for the user.
      withCallingHandlers(
        suppressMessages(do.call(lmerTest::lmer, list(
          formula = f, data = d, control = control
        ))),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
    } else {
      do.call(stats::lm, list(formula = f, data = d))
    }
    list(model = m, formula = f, warnings = warns)
  }

  singular <- function(m) inherits(m, "merMod") && lme4::isSingular(m)

  res <- fit(subject, run)

  if (singular(res$model) && subject == "slope") {
    subject <- "intercept"
    res <- fit(subject, run)
    notes <- c(notes, paste(
      "The random day slope per animal was dropped because the fit was",
      "singular (animals' slopes did not vary beyond what the group",
      "trajectories explain)."))
  }

  if (singular(res$model) && run) {
    vc <- as.data.frame(lme4::VarCorr(res$model))
    if (any(vc$grp == ".run" & vc$vcov < 1e-10)) {
      run <- FALSE
      res <- fit(subject, run)
      notes <- c(notes, paste(
        "Run was dropped as a random effect because runs did not differ",
        "beyond what the other terms explain."))
    }
  }

  if (length(res$warnings)) {
    notes <- c(notes, paste0(
      "The model fit reported: ", paste(unique(res$warnings),
                                        collapse = "; "),
      ". Estimates may be unreliable; try fewer factors, a shorter day ",
      "range or no run effect."))
  }

  list(model = res$model, formula = res$formula, subject = subject,
       run = run, notes = notes)
}


# Type III ANOVA table for an lmer or lm fit, with readable names.

model_anova <- function(model, covariate_info) {

  a <- if (inherits(model, "merMod")) {
    as.data.frame(stats::anova(model, type = 3))
  } else {
    type3_anova_lm(model)
  }

  a <- data.frame(Effect = rownames(a), a, check.names = FALSE,
                  row.names = NULL)
  a$Effect <- readable_terms(a$Effect, covariate_info)
  a
}


# Replace an internal name (e.g. ".mass") only where it stands on
# its own, so "body.mass" is left alone.

replace_internal <- function(x, internal, label) {
  gsub(paste0("(^|[^A-Za-z0-9_.])\\", internal, "(?![A-Za-z0-9_.])"),
       paste0("\\1", label), x, perl = TRUE)
}

readable_terms <- function(x, covariate_info) {
  x <- gsub("splines::ns\\(\\.t, df = [0-9]+\\)|factor\\(\\.t\\)",
            "Day", x)
  x <- replace_internal(x, ".t", "Day")
  x <- replace_internal(x, ".day", "Day")
  x <- replace_internal(x, ".mass", "Body mass")
  for (i in seq_len(nrow(covariate_info))) {
    x <- replace_internal(x, covariate_info$Term[i],
                          covariate_label(covariate_info$Column[i]))
  }
  x
}


covariate_label <- function(column) {
  labels <- c(BodyMass_hourly = "Body mass", BodyMass = "Body mass (macro)",
              LeanMass_g = "Lean mass", FatMass_g = "Fat mass")
  ifelse(column %in% names(labels), labels[column], column)
}


# Slope of each covariate, from the fitted model.

model_covariate_slopes <- function(model, covariate_info) {
  if (!nrow(covariate_info)) return(covariate_info)
  coefs <- if (inherits(model, "merMod")) lme4::fixef(model) else
    stats::coef(model)
  covariate_info$Slope <- unname(coefs[covariate_info$Term])
  covariate_info$Label <- covariate_label(covariate_info$Column)
  covariate_info
}


# ANCOVA assumes each covariate has the same slope in every group.
# Refit with group x covariate terms and test them together.

model_slope_check <- function(fixed, d, factors, covariate_info, subject,
                              run) {

  if (!nrow(covariate_info)) return(NULL)

  d$.grp <- interaction(d[, factors, drop = FALSE], drop = TRUE)

  if (nlevels(d$.grp) < 2L) return(NULL)

  extra <- paste0(".grp:", covariate_info$Term, collapse = " + ")
  # A diagnostic refit: its own convergence messages are not shown.
  fit <- tryCatch(
    suppressWarnings(fit_metabo_model(paste(fixed, "+", extra), d,
                                      subject = subject, run = run)),
    error = function(e) NULL
  )

  if (is.null(fit)) return(NULL)

  a <- if (inherits(fit$model, "merMod")) {
    as.data.frame(stats::anova(fit$model, type = 3))
  } else {
    type3_anova_lm(fit$model)
  }

  # R may name the term ".grp:.cov1" or ".cov1:.grp".
  rows <- grepl("(^|:)\\.grp(:|$)", rownames(a))

  if (!any(rows)) return(NULL)

  term <- gsub("(^|:)\\.grp(:|$)", "", rownames(a)[rows])

  out <- data.frame(
    Covariate = covariate_label(covariate_info$Column[
      match(term, covariate_info$Term)]),
    F = a$`F value`[rows],
    p = a$`Pr(>F)`[rows],
    stringsAsFactors = FALSE
  )
  out$Equal_slopes <- out$p >= 0.05
  out
}


slope_check_notes <- function(check) {
  if (is.null(check) || all(check$Equal_slopes)) return(character())
  bad <- check[!check$Equal_slopes, , drop = FALSE]
  paste0(
    "The slope of ", paste(bad$Covariate, collapse = " and "),
    " differs between groups (p = ",
    paste(format_p(bad$p), collapse = ", "),
    "). Adjusted means assume a common slope, so group differences ",
    "depend on the covariate value: compare groups at similar ",
    tolower(paste(bad$Covariate, collapse = " and ")),
    " or report the slopes separately."
  )
}


# Covariates for an outcome: "auto" follows the catalog (energy
# outcomes: lean mass if available, otherwise hourly body mass).

resolve_covariates <- function(covariates, body_mass, catalog, outcome,
                               table) {

  if (!is.null(covariates)) {
    covariates <- as.character(covariates)
  } else if (identical(body_mass, "auto")) {
    wants <- catalog$body_mass[catalog$key == outcome]
    covariates <- if (length(wants) && isTRUE(wants)) {
      c("LeanMass_g", "BodyMass_hourly", "BodyMass")[
        c("LeanMass_g", "BodyMass_hourly", "BodyMass") %in% names(table)][1]
    } else character()
  } else if (is.null(body_mass)) {
    covariates <- character()
  } else {
    covariates <- as.character(body_mass)
  }

  covariates <- covariates[!is.na(covariates) & nzchar(covariates)]
  missing_cov <- setdiff(covariates, names(table))

  if (length(missing_cov)) {
    stop("Covariate column(s) not found: ",
         paste(missing_cov, collapse = ", "), ".", call. = FALSE)
  }

  covariates
}
