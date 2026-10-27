#' Generate Results Text
#'
#' Generate a manuscript-style results summary.
#'
#' @param results metabo_explanation object.
#'
#' @return Character string.
#'
#' @export

generate_results_text <- function(
    results
) {

  vp <-

    results$
    variance_partition$
    partition_table

  att <-

    results$
    treatment_attenuation

  top_var <-

    vp$Variable[1]

  top_pct <-

    round(
      vp$Percent[1],
      1
    )

  second_var <-

    vp$Variable[2]

  second_pct <-

    round(
      vp$Percent[2],
      1
    )

  third_var <-

    vp$Variable[3]

  third_pct <-

    round(
      vp$Percent[3],
      1
    )

  full_change <-

    round(

      abs(

        att$Percent_Change[
          att$Model == "full"
        ]

      ),

      1

    )

  paste0(

    top_var,

    " accounted for the largest proportion of explained variance (",

    top_pct,

    "%), followed by ",

    second_var,

    " (",

    second_pct,

    "%) and ",

    third_var,

    " (",

    third_pct,

    "%). ",

    "Adjustment for the complete covariate set altered the treatment effect by approximately ",

    full_change,

    "%, indicating that the evaluated covariates contribute substantially to phenotype variation but do not fully explain the observed treatment effect."

  )

}
