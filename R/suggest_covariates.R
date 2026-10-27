suggest_covariates <- function(data) {

  vars <-

    names(data)

  candidates <-

    vars[
      grepl(
        "_QC$",
        vars
      )
    ]

  candidates <-

    unique(

      c(

        candidates,

        intersect(
          vars,
          c(
            "injury",
            "housing_temp",
            "Diet",
            "RER_M"
          )
        )

      )

    )

  candidates

}
