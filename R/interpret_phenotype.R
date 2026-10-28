#' Interpret Phenotype Attribution
#'
#' @param phenotype metabo_phenotype object.
#'
#' @return Character string.
#'
#' @export

interpret_phenotype <- function(
    phenotype
) {

  vp <-

    phenotype$
    variance_partition$
    partition_table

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

  msg <- paste0(

    top_var,

    " explained the largest proportion of phenotype variance (",

    top_pct,

    "%), followed by ",

    second_var,

    " (",

    second_pct,

    "%). "

  )

  if(nrow(vp) >= 3) {

    msg <- paste0(

      msg,

      vp$Variable[3],

      " explained ",

      round(
        vp$Percent[3],
        1
      ),

      "% of phenotype variance. "

    )

  }

  msg <- paste0(

    msg,

    "Variance attribution was estimated using Shapley decomposition."

  )

  msg

}
