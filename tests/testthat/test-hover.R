# ============================================================
# test-hover.R
# metaboTypeR
#
# Hover tooltips identify animals in the app's figures.
# ============================================================


hover_table <- function() {
  set.seed(4)
  d <- expand.grid(subject.id = sprintf("S%02d", 1:8), exp.phase_day = 1:3,
                   Phase = c("Light", "Dark"), stringsAsFactors = FALSE)
  d$Animal <- paste0("1_", match(d$subject.id, sprintf("S%02d", 1:8)))
  d$injury <- ifelse(match(d$subject.id, sprintf("S%02d", 1:8)) <= 4,
                     "Sham", "Burn")
  d$TEE <- 5 + stats::rnorm(nrow(d))
  d$Full <- TRUE
  attr(d, "subject_var") <- "subject.id"
  d
}


# A hover event as Shiny sends it: plot area 0-100 px wide and
# tall, data domain 0-10 on both axes, no facets.

fake_hover <- function(x, y) {
  list(x = x, y = y,
       coords_img = list(x = x * 10, y = 100 - y * 10),
       coords_css = list(x = x * 10, y = 100 - y * 10),
       img_css_ratio = list(x = 1, y = 1),
       domain = list(left = 0, right = 10, bottom = 0, top = 10),
       range = list(left = 0, right = 100, bottom = 100, top = 0),
       log = list(x = NULL, y = NULL),
       mapping = list(x = ".x", y = ".y"))
}


testthat::test_that("per-animal plots carry one tooltip per animal", {

  tab <- hover_table()
  p <- metaboTypeR:::app_plot_outcome_animals(tab, "TEE", "injury", "TEE")
  hd <- attr(p, "hover_data")

  testthat::expect_equal(nrow(hd), 8 * 2)
  testthat::expect_true(all(c(".x", ".y", ".tip", "Phase") %in% names(hd)))
  testthat::expect_true(any(grepl("<strong>S01 \\(1_1\\)</strong>",
                                  hd$.tip)))
  # points stay within their group's box
  testthat::expect_true(all(abs(hd$.x - round(hd$.x)) <= 0.13 + 1e-9))

  # means per animal match what is drawn
  s01 <- tab[tab$subject.id == "S01" & tab$Phase == "Dark", ]
  testthat::expect_equal(
    hd$.y[grepl("S01 ", hd$.tip) & hd$Phase == "Dark"], mean(s01$TEE))
})


testthat::test_that("over-time plots: group means, or each animal", {

  tab <- hover_table()
  means <- metaboTypeR:::app_plot_outcome_time(tab, "TEE", "injury", "TEE")
  testthat::expect_match(attr(means, "hover_data")$.tip[1], "n = 4")

  each <- metaboTypeR:::app_plot_outcome_time(tab, "TEE", "injury", "TEE",
                                              show_animals = TRUE)
  hd <- attr(each, "hover_data")
  testthat::expect_equal(nrow(hd), 8 * 3 * 2)
  testthat::expect_true(any(grepl("S08 \\(1_8\\)", hd$.tip)))
  testthat::expect_s3_class(each, "ggplot")
})


testthat::test_that("the nearest point within reach is reported", {

  p <- ggplot2::ggplot()
  attr(p, "hover_data") <- data.frame(
    .x = c(2, 5), .y = c(3, 7),
    .tip = c(metaboTypeR:::tip_html("A1", "Sham"), "B2"),
    stringsAsFactors = FALSE)

  testthat::expect_equal(metaboTypeR:::hover_tip(p, fake_hover(2.05, 3)),
                         "<strong>A1</strong><br>Sham")
  testthat::expect_equal(metaboTypeR:::hover_tip(p, fake_hover(5, 6.95)),
                         "B2")
  testthat::expect_null(metaboTypeR:::hover_tip(p, fake_hover(9, 1)))
  testthat::expect_null(metaboTypeR:::hover_tip(ggplot2::ggplot(),
                                                fake_hover(2, 3)))

  # text is escaped
  testthat::expect_equal(metaboTypeR:::tip_html("<b>", "a & b"),
                         "<strong>&lt;b&gt;</strong><br>a &amp; b")
})
