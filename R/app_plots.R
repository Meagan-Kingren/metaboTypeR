# ============================================================
# app_plots.R
# metaboTypeR
#
# Figures used by the Shiny application.
# ============================================================

utils::globalVariables(
  c("Step", "R2", "Gain", "Label", "Variable", "Percent",
    "Shapley_R2", "Fill", "hour", "value", "xmin", "xmax",
    "exp.phase_day", "Group", "se", "Mean", "lower.CL", "upper.CL",
    "ZT", "Day", "SE", "Share", "Component", "Difference",
    "EnergyBalance", "MassChange", "Label_axis", "Text", "R2_lower",
    "R2_upper", "Estimate", "Row", "Path", "Type", "lower", "upper",
    "Window", ".line", ".g", ".x", "exp.phase_day", "value", "Group")
)

app_colors <- c(
  adjustment = "#8D99A6",
  driver = "#4A86D8",
  mechanism = "#E3933F",
  general = "#6FA36D"
)


# ------------------------------------------------------------
# Light and dark styling
# ------------------------------------------------------------

# The app's look: "dark" (default) or "light", set by mt_app().

app_mode <- function() {
  mode <- getOption("metaboTypeR.theme", "dark")
  if (identical(mode, "light")) "light" else "dark"
}


# Colours for plot backgrounds, text and reference marks.

app_ink <- function() {
  if (app_mode() == "dark") {
    list(bg = "#161a20", text = "#e4e7eb", muted = "#a3adb9",
         grid = "#2b313a", ref = "#6c7682", band = "#262c35",
         err = "#cdd4dc", accent = "#6FA8F5")
  } else {
    list(bg = "#ffffff", text = "#1f2328", muted = "#59636e",
         grid = "#e6e8eb", ref = "#9aa1a9", band = "#e9ecef",
         err = "#3d444d", accent = "#2F6DB5")
  }
}


# theme_minimal() matched to the app's light or dark look.

app_theme <- function(base_size = 13) {
  ink <- app_ink()
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = ink$bg, colour = NA),
      panel.background = ggplot2::element_rect(fill = ink$bg, colour = NA),
      legend.background = ggplot2::element_rect(fill = ink$bg, colour = NA),
      legend.key = ggplot2::element_rect(fill = ink$bg, colour = NA),
      text = ggplot2::element_text(colour = ink$text),
      axis.text = ggplot2::element_text(colour = ink$muted),
      axis.title = ggplot2::element_text(colour = ink$text),
      strip.text = ggplot2::element_text(colour = ink$text),
      legend.text = ggplot2::element_text(colour = ink$text),
      panel.grid.major = ggplot2::element_line(colour = ink$grid),
      panel.grid.minor = ggplot2::element_line(colour = ink$grid,
                                               linewidth = 0.25)
    )
}


app_plot_ladder <- function(result) {

  steps <- app_r2_ladder(result)
  steps$Step <- factor(steps$Step, levels = steps$Step)
  steps$Fill <- c("adjustment", "driver", "mechanism")[
    match(as.character(steps$Step),
          c("Adjustment only", "+ Drivers", "+ Mechanisms"))]
  steps$Label <- ifelse(
    seq_len(nrow(steps)) == 1L,
    sprintf("R\u00b2 = %.3f", steps$R2),
    sprintf("R\u00b2 = %.3f\n(+%.3f)", steps$R2, steps$Gain)
  )

  ggplot2::ggplot(steps, ggplot2::aes(x = Step, y = R2, fill = Fill)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = Label), vjust = -0.3,
                       colour = app_ink()$text,
                       size = 4, lineheight = 0.9) +
    ggplot2::scale_fill_manual(values = app_colors, guide = "none") +
    ggplot2::scale_y_continuous(
      limits = c(0, max(1, max(steps$R2) * 1.15)),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(x = NULL, y = "Marginal R\u00b2 (fixed effects)") +
    app_theme(base_size = 14) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
}


app_plot_partition <- function(result, analysis_name) {

  a <- result$analysis$attribution[[analysis_name]]

  if (is.null(a)) {
    return(NULL)
  }

  tab <- app_partitions(result)
  tab <- tab[tab$Analysis == analysis_name, , drop = FALSE]
  tab <- tab[order(tab$Shapley_R2), ]
  wrapped <- vapply(tab$Label, wrap_label, character(1), width = 22)
  tab$Label_axis <- factor(wrapped, levels = unique(wrapped))

  show_pct <- isTRUE(a$percentages_interpretable) &&
    all(is.finite(tab$Percent))
  has_ci <- "R2_lower" %in% names(tab) && any(is.finite(tab$R2_lower))

  tab$Text <- if (show_pct) {
    sprintf("%.1f%%  (R\u00b2 %.3f)", tab$Percent, tab$Shapley_R2)
  } else {
    sprintf("R\u00b2 %.3f", tab$Shapley_R2)
  }
  if (has_ci) {
    tab$Text <- paste0(tab$Text, sprintf("\n95%% CI %.0f-%.0f%%",
                                         tab$Percent_lower,
                                         tab$Percent_upper))
  }

  xmax <- max(c(tab$Shapley_R2, if (has_ci) tab$R2_upper), 0.001,
              na.rm = TRUE)

  p <- ggplot2::ggplot(tab, ggplot2::aes(x = Shapley_R2, y = Label_axis)) +
    ggplot2::geom_col(fill = app_colors[[analysis_name]], width = 0.65)

  if (has_ci) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(xmin = R2_lower, xmax = R2_upper), width = 0.2,
      colour = app_ink()$err, orientation = "y")
  }

  p +
    ggplot2::geom_text(ggplot2::aes(x = if (has_ci) pmax(R2_upper,
                                                         Shapley_R2,
                                                         na.rm = TRUE)
                                    else Shapley_R2,
                                    label = Text),
                       colour = app_ink()$text,
                       hjust = -0.08, size = 3.8, lineheight = 0.9) +
    ggplot2::geom_vline(xintercept = 0, colour = app_ink()$ref) +
    ggplot2::coord_cartesian(
      xlim = c(min(0, if (has_ci) tab$R2_lower, tab$Shapley_R2,
                   na.rm = TRUE), xmax * 1.7)
    ) +
    ggplot2::labs(x = "Shapley share of marginal R\u00b2", y = NULL) +
    app_theme(base_size = 14) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
}


# Effect of each driver in outcome units, with 95% CI.

app_plot_driver_effects <- function(effects, outcome) {

  if (is.null(effects) || !nrow(effects)) return(NULL)

  e <- effects
  use_day <- "Per_day" %in% names(e)
  k <- if (use_day) 24 else 1
  e$Row <- paste0(e$Variable, ": ", e$Comparison,
                  ifelse(nzchar(e$Within), paste0("\n(", e$Within, ")"), ""))
  e$Row <- factor(e$Row, levels = rev(unique(e$Row)))

  ggplot2::ggplot(e, ggplot2::aes(x = Estimate * k, y = Row)) +
    ggplot2::geom_vline(xintercept = 0, colour = app_ink()$ref) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lower.CL * k,
                                        xmax = upper.CL * k),
                           width = 0.2, colour = app_ink()$err,
                           orientation = "y") +
    ggplot2::geom_point(size = 2.6, colour = app_colors[["driver"]]) +
    ggplot2::labs(
      x = paste0("Difference in ", outcome,
                 if (use_day) " (x 24 = per day)" else ""),
      y = NULL) +
    app_theme(base_size = 13) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}


# Mean of a variable per experimental hour, one line per run
# or group, with dark phases shaded. Used to check alignment.

app_plot_timeline <- function(data, variable, by = "run_id",
                              lights_on = 7, lights_off = 19) {

  if (!variable %in% names(data) || !by %in% names(data)) {
    return(NULL)
  }

  d <- data.frame(
    hour = floor(data$exp.hour),
    value = data[[variable]],
    by = as.character(data[[by]]),
    dark = if ("LightDark" %in% names(data)) {
      as.character(data$LightDark) == "Dark"
    } else NA,
    stringsAsFactors = FALSE
  )

  means <- stats::aggregate(value ~ hour + by, data = d, FUN = mean,
                            na.action = stats::na.omit)

  bands <- NULL

  if (!all(is.na(d$dark))) {
    dark_hours <- stats::aggregate(dark ~ hour, data = d, FUN = mean)
    dark_hours <- dark_hours$hour[dark_hours$dark > 0.5]
    if (length(dark_hours)) {
      breaks <- c(0, which(diff(dark_hours) > 1), length(dark_hours))
      bands <- data.frame(
        xmin = dark_hours[breaks[-length(breaks)] + 1],
        xmax = dark_hours[breaks[-1]] + 1
      )
    }
  }

  p <- ggplot2::ggplot(means, ggplot2::aes(x = hour, y = value,
                                           colour = by))

  if (!is.null(bands)) {
    p <- p + ggplot2::geom_rect(
      data = bands, inherit.aes = FALSE,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
      fill = app_ink()$band, alpha = 0.6
    )
  }

  p <- p +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::scale_x_continuous(
      breaks = seq(0, max(means$hour, 24) + 24, by = 24)
    ) +
    ggplot2::labs(x = "Experimental hour", y = variable, colour = NULL) +
    app_theme(base_size = 13) +
    ggplot2::theme(legend.position = if (length(unique(means$by)) > 12)
      "none" else "bottom",
                   panel.grid.minor = ggplot2::element_blank())

  attr(p, "hover_data") <- data.frame(
    .x = means$hour, .y = means$value,
    .tip = vapply(seq_len(nrow(means)), function(i) {
      tip_html(paste0(by, " ", means$by[i]),
               paste0("Hour ", means$hour[i], " (day ",
                      means$hour[i] %/% 24 + 1, ")"),
               paste0(variable, ": ", tip_num(means$value[i])))
    }, ""), stringsAsFactors = FALSE)
  p
}


# ------------------------------------------------------------
# Outcomes tab
# ------------------------------------------------------------

wrap_label <- function(x, width = 30) {
  paste(strwrap(x, width), collapse = "\n")
}

outcome_group_label <- function(table, factors) {
  if (length(factors) == 1L) {
    as.character(table[[factors]])
  } else {
    do.call(paste, c(lapply(factors, function(f) table[[f]]),
                     sep = " / "))
  }
}

outcome_plot_data <- function(table, outcome, factors, day_range) {
  d <- as.data.frame(table, stringsAsFactors = FALSE)
  if ("Full" %in% names(d)) d <- d[d$Full, , drop = FALSE]
  if (!is.null(day_range)) {
    d <- d[d$exp.phase_day >= day_range[1] &
             d$exp.phase_day <= day_range[2], , drop = FALSE]
  }
  d <- d[!is.na(d[[outcome]]) &
           stats::complete.cases(d[, factors, drop = FALSE]), ,
         drop = FALSE]
  d$Group <- outcome_group_label(d, factors)
  d$value <- d[[outcome]]
  d
}


app_plot_outcome_time <- function(table, outcome, factors, label,
                                  day_range = NULL, show_animals = FALSE) {

  d <- outcome_plot_data(table, outcome, factors, day_range)
  if (!nrow(d)) return(NULL)

  subject <- attr(table, "subject_var") %||% "subject.id"
  phase <- "Phase" %in% names(d)
  by <- c("Group", "exp.phase_day", if (phase) "Phase")
  m <- stats::aggregate(value ~ ., data = d[, c(by, "value")],
                        FUN = function(x) c(mean = mean(x),
                                            se = stats::sd(x) /
                                              sqrt(length(x)),
                                            n = length(x)))
  m <- data.frame(m[, by, drop = FALSE], mean = m$value[, "mean"],
                  se = m$value[, "se"], n = m$value[, "n"])
  m$se[is.na(m$se)] <- 0

  p <- ggplot2::ggplot(m, ggplot2::aes(x = exp.phase_day, y = mean,
                                       colour = Group, fill = Group))

  if (show_animals && subject %in% names(d)) {
    keys <- unique(c(subject, by, intersect(c("Animal", "animal"),
                                            names(d))))
    a <- stats::aggregate(d$value, d[, keys, drop = FALSE], mean)
    names(a)[ncol(a)] <- "value"
    a$.id <- animal_title(table, a, subject)
    a$.line <- paste(a[[subject]], if (phase) a$Phase)
    p <- p +
      ggplot2::geom_line(data = a, inherit.aes = FALSE,
                         ggplot2::aes(x = exp.phase_day, y = value,
                                      colour = Group, group = .line),
                         alpha = 0.28, linewidth = 0.35) +
      ggplot2::geom_point(data = a, inherit.aes = FALSE,
                          ggplot2::aes(x = exp.phase_day, y = value,
                                       colour = Group),
                          size = 0.9, alpha = 0.45)
    hover <- data.frame(.x = a$exp.phase_day, .y = a$value,
                        .tip = vapply(seq_len(nrow(a)), function(i) {
                          tip_html(a$.id[i], a$Group[i],
                                   paste0("Day ", a$exp.phase_day[i],
                                          if (phase) paste0(", ", a$Phase[i])),
                                   paste0(label, ": ", tip_num(a$value[i])))
                        }, ""),
                        stringsAsFactors = FALSE)
    if (phase) hover$Phase <- a$Phase
  } else {
    hover <- data.frame(.x = m$exp.phase_day, .y = m$mean,
                        .tip = vapply(seq_len(nrow(m)), function(i) {
                          tip_html(m$Group[i],
                                   paste0("Day ", m$exp.phase_day[i],
                                          if (phase) paste0(", ", m$Phase[i])),
                                   paste0("Mean ", tip_num(m$mean[i]),
                                          " \u00b1 ", tip_num(m$se[i]),
                                          " SE (n = ", m$n[i], ")"))
                        }, ""),
                        stringsAsFactors = FALSE)
    if (phase) hover$Phase <- m$Phase
  }

  p <- p +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = mean - se, ymax = mean + se),
                         alpha = 0.15, colour = NA) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(size = 1.4) +
    ggplot2::labs(x = "Experimental day", y = wrap_label(label),
                  colour = NULL, fill = NULL) +
    app_theme(base_size = 12) +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid.minor = ggplot2::element_blank())

  if (phase) {
    p <- p + ggplot2::facet_wrap(~ Phase)
  }

  attr(p, "hover_data") <- hover
  p
}


app_plot_outcome_animals <- function(table, outcome, factors, label,
                                     day_range = NULL) {

  d <- outcome_plot_data(table, outcome, factors, day_range)
  if (!nrow(d)) return(NULL)

  subject <- attr(table, "subject_var") %||% "subject.id"
  phase <- "Phase" %in% names(d)
  keys <- unique(c(subject, "Group", if (phase) "Phase",
                   intersect(c("Animal", "animal"), names(d))))
  a <- stats::aggregate(d$value, d[, keys, drop = FALSE], mean)
  names(a)[ncol(a)] <- "value"

  # Numeric x with a fixed spread per animal, so hovering finds
  # the point that is drawn.
  groups <- sort(unique(a$Group))
  a$.g <- match(a$Group, groups)
  a$.x <- as.numeric(a$.g)
  cell <- paste(a$Group, if (phase) a$Phase)
  for (idx in split(seq_len(nrow(a)), cell)) {
    n <- length(idx)
    if (n > 1) {
      spread <- seq(-0.13, 0.13, length.out = n)
      a$.x[idx] <- a$.g[idx] +
        spread[rank(as.character(a[[subject]][idx]), ties.method = "first")]
    }
  }
  a$.id <- animal_title(table, a, subject)
  a$.tip <- vapply(seq_len(nrow(a)), function(i) {
    tip_html(a$.id[i], a$Group[i], if (phase) a$Phase[i],
             paste0(label, ": ", tip_num(a$value[i])))
  }, "")

  p <- ggplot2::ggplot(a, ggplot2::aes(y = value, colour = Group)) +
    ggplot2::geom_boxplot(ggplot2::aes(x = .g, group = .g),
                          outlier.shape = NA, width = 0.55,
                          colour = app_ink()$muted, fill = app_ink()$band) +
    ggplot2::geom_point(ggplot2::aes(x = .x), size = 1.9, alpha = 0.85) +
    ggplot2::scale_x_continuous(breaks = seq_along(groups),
                                labels = groups) +
    ggplot2::labs(x = NULL, y = wrap_label(label)) +
    ggplot2::guides(colour = "none") +
    app_theme(base_size = 12) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                       hjust = 1),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_blank())

  if (phase) {
    p <- p + ggplot2::facet_wrap(~ Phase)
  }

  hover <- data.frame(.x = a$.x, .y = a$value, .tip = a$.tip,
                      stringsAsFactors = FALSE)
  if (phase) hover$Phase <- a$Phase
  attr(p, "hover_data") <- hover
  p
}


app_plot_emmeans <- function(comparison, label) {

  e <- comparison$emmeans
  e$Group <- outcome_group_label(e, comparison$factors)

  p <- ggplot2::ggplot(e, ggplot2::aes(x = Group, y = Mean,
                                       colour = Group)) +
    ggplot2::geom_pointrange(ggplot2::aes(ymin = lower.CL,
                                          ymax = upper.CL),
                             size = 0.5) +
    ggplot2::labs(x = NULL, y = wrap_label(label)) +
    ggplot2::guides(colour = "none") +
    app_theme(base_size = 12) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                       hjust = 1),
                   panel.grid.minor = ggplot2::element_blank())

  if ("Phase" %in% names(e)) {
    p <- p + ggplot2::facet_wrap(~ Phase)
  }

  p
}


# Group mean +/- SE of each animal's average 24-hour profile.

app_plot_daily_profile <- function(profile, factors, subject_var, label,
                                   dark_start = 12, show_animals = FALSE) {

  d <- profile[stats::complete.cases(profile[, factors, drop = FALSE]), ,
               drop = FALSE]
  if (!nrow(d)) return(NULL)

  d$Group <- outcome_group_label(d, factors)

  m <- stats::aggregate(
    value ~ Group + ZT, data = d,
    FUN = function(x) c(mean = mean(x),
                        se = stats::sd(x) / sqrt(length(x)))
  )
  m <- data.frame(Group = m$Group, ZT = m$ZT + 0.5,
                  mean = m$value[, "mean"], se = m$value[, "se"])
  m$se[is.na(m$se)] <- 0

  p <- ggplot2::ggplot(m, ggplot2::aes(x = ZT, y = mean, colour = Group,
                                       fill = Group)) +
    ggplot2::annotate("rect", xmin = dark_start, xmax = 24,
                      ymin = -Inf, ymax = Inf, fill = app_ink()$band,
                      alpha = 0.6)

  if (show_animals && subject_var %in% names(d)) {
    d$.x <- d$ZT + 0.5
    d$.line <- as.character(d[[subject_var]])
    d$.id <- animal_title(NULL, d, subject_var)
    p <- p +
      ggplot2::geom_line(data = d, inherit.aes = FALSE,
                         ggplot2::aes(x = .x, y = value, colour = Group,
                                      group = .line),
                         alpha = 0.25, linewidth = 0.3)
    hover <- data.frame(
      .x = d$.x, .y = d$value,
      .tip = vapply(seq_len(nrow(d)), function(i) {
        tip_html(d$.id[i], d$Group[i],
                 paste0("ZT ", d$ZT[i]),
                 paste0(label, ": ", tip_num(d$value[i])))
      }, ""), stringsAsFactors = FALSE)
  } else {
    hover <- data.frame(
      .x = m$ZT, .y = m$mean,
      .tip = vapply(seq_len(nrow(m)), function(i) {
        tip_html(m$Group[i], paste0("ZT ", m$ZT[i] - 0.5),
                 paste0("Mean ", tip_num(m$mean[i]), " \u00b1 ",
                        tip_num(m$se[i]), " SE"))
      }, ""), stringsAsFactors = FALSE)
  }

  p <- p +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = mean - se,
                                      ymax = mean + se),
                         alpha = 0.15, colour = NA) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::scale_x_continuous(breaks = seq(0, 24, 6),
                                limits = c(0, 24)) +
    ggplot2::labs(x = "Hours after lights-on (ZT)",
                  y = wrap_label(label), colour = NULL, fill = NULL) +
    app_theme(base_size = 12) +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid.minor = ggplot2::element_blank())

  attr(p, "hover_data") <- hover
  p
}


# Model-estimated trajectories with observed group means.

app_plot_trajectory <- function(r, label) {

  e <- r$emmeans
  e$Group <- outcome_group_label(e, r$factors)
  obs <- r$observed

  ggplot2::ggplot(e, ggplot2::aes(x = Day, y = Mean, colour = Group,
                                  fill = Group)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower.CL, ymax = upper.CL),
                         alpha = 0.07, colour = NA) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_pointrange(
      data = obs,
      ggplot2::aes(x = Day, y = Mean, ymin = Mean - SE, ymax = Mean + SE,
                   colour = Group),
      inherit.aes = FALSE, size = 0.25, alpha = 0.7,
      position = ggplot2::position_dodge(width = 0.3)
    ) +
    ggplot2::labs(x = "Experimental day", y = wrap_label(label, 28),
                  colour = NULL, fill = NULL) +
    app_theme(base_size = 13) +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid.minor = ggplot2::element_blank())
}


# Mean share of EE at rest, from activity and from food, per group.

app_plot_ee_shares <- function(table, factors) {

  cols <- intersect(c("Resting_EE_pct", "Activity_EE_pct", "TEF_pct"),
                    names(table))
  d <- as.data.frame(table)
  d <- d[stats::complete.cases(d[, c(factors, cols)]), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d$Group <- outcome_group_label(d, factors)

  long <- do.call(rbind, lapply(cols, function(cc) {
    m <- tapply(d[[cc]], d$Group, mean)
    data.frame(Group = names(m), Component = cc, Share = as.numeric(m))
  }))
  long$Component <- factor(
    long$Component, levels = rev(c("Resting_EE_pct", "Activity_EE_pct",
                                   "TEF_pct")),
    labels = rev(c("Resting", "Activity", "Food (TEF)")))
  long <- long[!is.na(long$Component), , drop = FALSE]

  ggplot2::ggplot(long, ggplot2::aes(x = Group, y = Share,
                                     fill = Component)) +
    ggplot2::geom_col(width = 0.65) +
    ggplot2::scale_fill_manual(
      values = c("Resting" = "#8FA6C2", "Activity" = "#4A86D8",
                 "Food (TEF)" = "#E39B3B"),
      breaks = c("Resting", "Activity", "Food (TEF)")) +
    ggplot2::labs(x = NULL, y = "Share of mean EE (%)", fill = NULL) +
    app_theme(base_size = 12) +
    ggplot2::theme(legend.position = "bottom",
                   axis.text.x = ggplot2::element_text(angle = 30,
                                                       hjust = 1),
                   panel.grid.minor = ggplot2::element_blank())
}


# Extra EE at the cooler temperature, with 95% CI, per group.

app_plot_thermo_cost <- function(result, label) {

  ct <- result$cost
  cond <- setdiff(names(ct), c("Comparison", "Difference", "lower.CL",
                               "upper.CL", "p", "Warm_mean", "Percent",
                               "Phase"))
  ct$Group <- if (length(cond)) outcome_group_label(ct, cond) else
    ct$Comparison

  p <- ggplot2::ggplot(ct, ggplot2::aes(x = Group, y = Difference)) +
    ggplot2::geom_hline(yintercept = 0, colour = app_ink()$ref) +
    ggplot2::geom_pointrange(ggplot2::aes(ymin = lower.CL,
                                          ymax = upper.CL),
                             colour = app_ink()$accent, size = 0.5) +
    ggplot2::labs(x = NULL,
                  y = wrap_label(paste0("Extra ", label, ", ",
                                        ct$Comparison[1]))) +
    app_theme(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  if ("Phase" %in% names(ct)) p <- p + ggplot2::facet_wrap(~ Phase)
  p
}


# Mean daily energy balance vs body mass trend, one point per animal.

app_plot_energy_balance <- function(check, table) {

  a <- check$animals
  subject <- attr(table, "subject_var") %||% "subject.id"
  groups <- intersect(c("injury", "housing_temp", "treatment", "genotype"),
                      attr(table, "animal_vars"))
  if (!length(groups)) {
    groups <- intersect("group", attr(table, "animal_vars"))
  }
  if (length(groups)) {
    first <- table[!duplicated(table[[subject]]),
                   unique(c(subject, groups,
                            intersect("Animal", names(table)))),
                   drop = FALSE]
    a <- merge(a, first, by = subject, all.x = TRUE)
    a$Group <- outcome_group_label(a, groups)
  } else {
    a$Group <- "All"
  }

  a$.id <- animal_title(table, a, subject)
  hover <- data.frame(
    .x = a$EnergyBalance, .y = a$MassChange,
    .tip = vapply(seq_len(nrow(a)), function(i) {
      tip_html(a$.id[i], a$Group[i],
               paste0("Energy balance: ", tip_num(a$EnergyBalance[i]),
                      " kcal/day"),
               paste0("Mass trend: ", tip_num(a$MassChange[i]), " g/day"))
    }, ""), stringsAsFactors = FALSE)

  p <- ggplot2::ggplot(a, ggplot2::aes(x = EnergyBalance, y = MassChange)) +
    ggplot2::geom_hline(yintercept = 0, colour = app_ink()$ref) +
    ggplot2::geom_vline(xintercept = 0, colour = app_ink()$ref) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, colour = app_ink()$muted,
                         linewidth = 0.6, se = TRUE) +
    ggplot2::geom_point(ggplot2::aes(colour = Group), size = 2,
                        alpha = 0.85) +
    ggplot2::labs(x = "Mean energy balance (kcal/day)",
                  y = "Body mass trend (g/day)", colour = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2)) +
    app_theme(base_size = 12) +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid.minor = ggplot2::element_blank())

  attr(p, "hover_data") <- hover
  p
}
