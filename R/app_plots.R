# ============================================================
# app_plots.R
# metaboTypeR
#
# Figures used by the Shiny application.
# ============================================================

utils::globalVariables(
  c("Step", "R2", "Gain", "Label", "Variable", "Percent",
    "Shapley_R2", "Fill")
)

app_colors <- c(
  adjustment = "#9AA5B1",
  driver = "#2F6DB5",
  mechanism = "#D9822B",
  general = "#5B8C5A"
)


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
                       size = 4, lineheight = 0.9) +
    ggplot2::scale_fill_manual(values = app_colors, guide = "none") +
    ggplot2::scale_y_continuous(
      limits = c(0, max(1, max(steps$R2) * 1.15)),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(x = NULL, y = "Marginal R\u00b2 (fixed effects)") +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
}


app_plot_partition <- function(result, analysis_name) {

  a <- result$analysis$attribution[[analysis_name]]

  if (is.null(a)) {
    return(NULL)
  }

  tab <- a$variance_partition$partition_table
  tab <- tab[order(tab$Shapley_R2), ]
  tab$Variable <- factor(tab$Variable, levels = tab$Variable)

  show_pct <- isTRUE(a$percentages_interpretable) &&
    all(is.finite(tab$Percent))

  tab$Label <- if (show_pct) {
    sprintf("%.1f%%  (R\u00b2 %.3f)", tab$Percent, tab$Shapley_R2)
  } else {
    sprintf("R\u00b2 %.3f", tab$Shapley_R2)
  }

  ggplot2::ggplot(tab, ggplot2::aes(x = Shapley_R2, y = Variable)) +
    ggplot2::geom_col(fill = app_colors[[analysis_name]], width = 0.65) +
    ggplot2::geom_text(ggplot2::aes(label = Label), hjust = -0.08,
                       size = 4) +
    ggplot2::scale_x_continuous(
      limits = c(0, max(tab$Shapley_R2, 0.001) * 1.55),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::labs(x = "Shapley share of marginal R\u00b2", y = NULL) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
}
