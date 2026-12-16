# ============================================================
# app_hover.R
# metaboTypeR
#
# Hover tooltips: point at an animal (or a group mean) in a
# figure to see who it is. A plot function attaches
# attr(p, "hover_data"): a data frame with the plotted
# positions (.x, .y), any facet column, and the tooltip text
# (.tip). No extra packages: Shiny's hover events and
# nearPoints().
# ============================================================


# plotOutput with hover events and a floating tooltip.

hover_plot_output <- function(id, height = "340px") {
  shiny::div(
    class = "mt-hover-wrap",
    style = "position: relative;",
    shiny::plotOutput(
      id, height = height,
      hover = shiny::hoverOpts(paste0(id, "_hover"), delay = 50,
                               delayType = "throttle", nullOutside = TRUE)
    ),
    shiny::uiOutput(paste0(id, "_tip"))
  )
}


# Render a hoverable plot. `plot` is a reactive returning a
# ggplot (with or without hover data).

register_hover_plot <- function(input, output, id, plot) {

  output[[id]] <- shiny::renderPlot(plot(), res = 96)

  output[[paste0(id, "_tip")]] <- shiny::renderUI({
    h <- input[[paste0(id, "_hover")]]
    if (is.null(h)) return(NULL)
    p <- tryCatch(plot(), error = function(e) NULL)
    tip <- hover_tip(p, h)
    if (is.null(tip)) return(NULL)
    # Open towards the middle so the tooltip stays inside the card.
    ratio <- h$img_css_ratio$x %||% 1
    width_css <- (h$range$right %||% 600) / ratio
    flip <- isTRUE(h$coords_css$x > 0.55 * width_css)
    shiny::div(
      class = "mt-tip",
      style = sprintf("left: %.0fpx; top: %.0fpx;%s",
                      h$coords_css$x + if (flip) -14 else 14,
                      h$coords_css$y + 8,
                      if (flip) " transform: translateX(-100%);" else ""),
      shiny::HTML(tip)
    )
  })
}


# Tooltip text for the point nearest the hover position.

hover_tip <- function(p, hover, threshold = 12) {
  hd <- attr(p, "hover_data")
  if (is.null(hd) || !nrow(hd) || is.null(hover)) return(NULL)
  near <- tryCatch(
    shiny::nearPoints(hd, hover, xvar = ".x", yvar = ".y",
                      threshold = threshold, maxpoints = 1),
    error = function(e) NULL
  )
  if (is.null(near) || !nrow(near)) return(NULL)
  near$.tip[1]
}


# HTML for one tooltip: a bold title and further lines.

tip_html <- function(title, ...) {
  lines <- list(...)
  lines <- lines[lengths(lines) > 0]
  esc <- function(x) {
    x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  body <- if (length(lines)) {
    do.call(paste, c(lapply(lines, esc), sep = "<br>"))
  } else NULL
  paste0("<strong>", esc(title), "</strong>",
         if (!is.null(body)) paste0("<br>", body) else "")
}


# Readable number for tooltips.

tip_num <- function(x, digits = 3) {
  ifelse(is.finite(x), formatC(signif(x, digits), format = "fg",
                               digits = digits, flag = "#"), "NA")
}


# Animal identity: subject ID plus cage/animal label when the
# table has one (e.g. subject.id 3414 and Animal 1_1).

animal_title <- function(table, d, subject) {
  id <- as.character(d[[subject]])
  extra <- intersect(c("Animal", "animal", "Mouse", "mouse"), names(d))
  extra <- setdiff(extra, subject)
  if (length(extra)) {
    lab <- as.character(d[[extra[1]]])
    id <- ifelse(!is.na(lab) & lab != id, paste0(id, " (", lab, ")"), id)
  }
  id
}


app_hover_css <- function() {
  ink <- app_ink()
  bg <- if (app_mode() == "dark") "rgba(11, 13, 16, 0.94)" else
    "rgba(255, 255, 255, 0.97)"
  paste0(
    ".mt-tip { position: absolute; z-index: 1000; pointer-events: none;",
    " background: ", bg, "; color: ", ink$text, ";",
    " border: 1px solid ", if (app_mode() == "dark") "#3a424d" else
      "#c9ced4", "; border-radius: 6px; padding: 6px 9px;",
    " font-size: 0.82rem; line-height: 1.3; max-width: 260px;",
    " width: max-content;",
    " box-shadow: 0 4px 14px rgba(0, 0, 0, 0.35); }"
  )
}
