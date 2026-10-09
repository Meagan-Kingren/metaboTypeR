fit_ree_fraction_model <- function(
    data
) {

  fit_longitudinal_model(

    data,

    outcome =
      "REE_fraction"

  )

}

fit_aee_fraction_model <- function(
    data
) {

  fit_longitudinal_model(

    data,

    outcome =
      "AEE_fraction"

  )

}

