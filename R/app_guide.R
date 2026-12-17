# ============================================================
# app_guide.R
# metaboTypeR
#
# The in-app Guide tab (inst/guide/guide.md, rendered with
# commonmark) and "How to use this tab" links that open it at
# the right section.
# ============================================================


# HTML of the guide, with ids on the headings written as
# "## Title {#id}".

guide_html <- function() {
  path <- system.file("guide", "guide.md", package = "metaboTypeR")
  if (!nzchar(path)) return("<p>The guide is not installed.</p>")
  md <- paste(readLines(path, encoding = "UTF-8", warn = FALSE),
              collapse = "\n")
  html <- commonmark::markdown_html(md, extensions = TRUE)
  gsub("<h2>(.*?) \\{#([A-Za-z0-9_-]+)\\}</h2>", "<h2 id=\"guide-\\2\">\\1</h2>",
       html, perl = TRUE)
}


app_guide_ui <- function() {
  bslib::nav_panel(
    "Guide",
    value = "guide",
    shiny::div(
      class = "container-lg py-3 mt-guide",
      style = "max-width: 920px;",
      shiny::HTML(guide_html())
    )
  )
}


# A small link that opens the Guide at one section.

guide_link <- function(section, label = "How to use this tab") {
  shiny::tags$a(
    href = "#", class = "small d-inline-block mb-2",
    onclick = paste0(
      "var t = document.querySelector('a[data-value=\"guide\"]');",
      "if (t) { t.click(); setTimeout(function() {",
      "var h = document.getElementById('guide-", section, "');",
      "if (h) h.scrollIntoView({behavior: 'smooth'}); }, 150); }",
      "return false;"),
    shiny::icon("circle-question"), " ", label
  )
}


app_guide_css <- function() {
  paste(
    ".mt-guide table { width: 100%; margin-bottom: 1rem; font-size: 0.9rem; }",
    ".mt-guide th, .mt-guide td { padding: 6px 8px; vertical-align: top;",
    "  border-bottom: 1px solid var(--bs-border-color); }",
    ".mt-guide h2 { margin-top: 2rem; padding-top: 0.5rem; }",
    ".mt-guide code { font-size: 0.85em; }",
    sep = "\n"
  )
}
