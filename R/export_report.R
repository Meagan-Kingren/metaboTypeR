#' Export Report
#'
#' Export mechanistic inference report.
#'
#' @param results metabo_explanation object.
#' @param file Output HTML file.
#'
#' @return File path.
#'
#' @export

export_report <- function(
    results,
    file = "metabo_report.html"
) {

  html <- paste0(

    '<!DOCTYPE html>
<html>

<head>

<title>metaboTypeR Report</title>

<style>

body {
  font-family: Arial, sans-serif;
  margin: 40px;
  max-width: 1100px;
}

table {
  border-collapse: collapse;
  width: 100%;
}

table, th, td {
  border: 1px solid #CCCCCC;
}

th, td {
  padding: 8px;
}

</style>

</head>

<body>

<h1>metaboTypeR Mechanistic Inference Report</h1>

<h2>Interpretation</h2>

<p>',

results$interpretation,

'</p>

<h2>Results Narrative</h2>

<p>',

generate_results_text(results),

'</p>

<h2>Variance Partition Table</h2>

',

knitr::kable(
  results$variance_partition$partition_table,
  format = "html"
),

'

<h2>Model Diagnostics</h2>

',

knitr::kable(
  results$variance_partition$diagnostics,
  format = "html"
),

'

<h2>Treatment Attenuation</h2>

',

knitr::kable(
  results$treatment_attenuation,
  format = "html"
),

'

<h2>Effect Sizes</h2>

',

knitr::kable(
  results$effect_sizes,
  format = "html"
),

'

<h2>Model Comparison</h2>

',

knitr::kable(
  results$model_table,
  format = "html"
),

'

</body>

</html>'

  )

  writeLines(
    html,
    con = file
  )

  message(
    "Report written to: ",
    normalizePath(file)
  )

  invisible(file)

}
