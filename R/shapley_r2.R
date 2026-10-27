#' Shapley Variance Decomposition
#'
#' Calculate Shapley contributions for
#' mechanistic variables while retaining
#' adjustment variables in all models.
#'
#' @param model Full mixed model.
#' @param adjust_vars Variables retained
#'   in every model.
#'
#' @return Data frame.
#'
#' @export

shapley_r2 <- function(

  model,

  adjust_vars = c(
    "sex",
    "exp.day"
  )

) {

  vars <-

    identify_partition_vars(
      model,
      adjust_vars = adjust_vars
    )

  fits <-

    fit_subset_models(
      model,
      adjust_vars = adjust_vars
    )

  r2_values <-

    sapply(
      fits,
      calculate_model_r2
    )

  model_names <-

    gsub(
      "\\.Marginal R2$",
      "",
      names(r2_values)
    )

  names(r2_values) <-

    model_names

  contrib <-

    stats::setNames(
      numeric(length(vars)),
      vars
    )

  subsets <-

    generate_submodels(
      vars
    )

  for(v in vars) {

    marginal <-

      numeric()

    for(S in subsets) {

      if(v %in% S)
        next

      S_name <-

        if(length(S) == 0) {

          ""

        } else {

          paste(
            sort(S),
            collapse = "+"
          )

        }

      Sv_name <-

        paste(
          sort(
            c(S, v)
          ),
          collapse = "+"
        )

      r2_S <-

        if(
          S_name == ""
        ) {

          0

        } else if(
          S_name %in%
          names(r2_values)
        ) {

          r2_values[
            S_name
          ]

        } else {

          NA_real_

        }

      r2_Sv <-

        if(
          Sv_name %in%
          names(r2_values)
        ) {

          r2_values[
            Sv_name
          ]

        } else {

          NA_real_

        }

      if(
        !is.na(r2_S) &&
        !is.na(r2_Sv)
      ) {

        marginal <-

          c(
            marginal,
            r2_Sv - r2_S
          )

      }

    }

    contrib[v] <-

      mean(
        marginal,
        na.rm = TRUE
      )

  }

  out <-

    data.frame(

      Variable =
        names(contrib),

      Shapley_R2 =
        as.numeric(contrib),

      row.names = NULL

    )

  out[order(
    out$Shapley_R2,
    decreasing = TRUE
  ), ]

}
