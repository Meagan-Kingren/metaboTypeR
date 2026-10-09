#' Interpret Model Comparison
#'
#' @param comparison metabo_explanation object.
#'
#' @return Character output.
#'
#' @export

interpret_comparison <- function(
    comparison
) {

  effects <-

    comparison$effect_sizes

  att <-

    comparison$treatment_attenuation

  top_cov <-

    gsub(
      "plus_",
      "",
      effects$Model[1]
    )

  second_cov <-

    gsub(
      "plus_",
      "",
      effects$Model[2]
    )

  activity_row <-

    effects[
      grepl(
        "Ped",
        effects$Model
      ),
    ]

  full_row <-

    att[
      att$Model == "full",
    ]

  msg <- paste(

    top_cov,

    "produced the largest improvement in explanatory power (",

    round(
      effects$Relative_Importance[1] * 100,
      1
    ),

    "%), followed by",

    second_cov,

    "(",

    round(
      effects$Relative_Importance[2] * 100,
      1
    ),

    "%).\n\n",

    "Activity contributed little additional explanatory value (",

    round(
      activity_row$Relative_Importance * 100,
      2
    ),

    "%).\n\n",

    "The treatment effect changed by",

    round(
      full_row$Percent_Change,
      1
    ),

    "% after adjustment in the full model,",

    "suggesting that these candidate variables",

    "do not fully explain the observed phenotype."

  )

  msg

}
