#' Interpret Model Comparison
#'
#' Generate a narrative interpretation
#' of mechanistic inference results.
#'
#' @param comparison metabo_explanation object.
#'
#' @return Character string.
#'
#' @export

interpret_comparison <- function(
    comparison
) {

  vp <-

    comparison$
    variance_partition$
    partition_table

  att <-

    comparison$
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

  activity_idx <-

    grep(
      "Ped",
      vp$Variable
    )

  activity_pct <-

    if(length(activity_idx) > 0) {

      round(
        vp$Percent[
          activity_idx[1]
        ],
        1
      )

    } else {

      NA_real_

    }

  full_change <-

    round(

      abs(

        att$Percent_Change[
          att$Model == "full"
        ]

      ),

      1

    )

  message <- paste0(

    top_var,

    " accounted for the largest share of explained variance (",

    top_pct,

    "%), followed by ",

    second_var,

    " (",

    second_pct,

    "%). "

  )

  if(!is.na(activity_pct)) {

    message <-

      paste0(

        message,

        "Locomotor activity contributed ",

        activity_pct,

        "% of explained variance. "

      )

  }

  message <-

    paste0(

      message,

      "Adjustment for the candidate covariates altered the treatment effect by approximately ",

      full_change,

      "% in the full model. ",

      "Together, these findings suggest that body mass and food intake contribute substantially to phenotype variation, but do not fully explain the observed treatment effect."

    )

  message

}
