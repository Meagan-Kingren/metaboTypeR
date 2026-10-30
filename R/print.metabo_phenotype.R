#' @export

print.metabo_phenotype <- function(
    x,
    ...
) {

  cat(
    "\n====================================\n"
  )

  cat(
    "metaboTypeR Phenotype Attribution\n"
  )

  cat(
    "====================================\n\n"
  )

  cat(
    "Analysis Type\n"
  )

  cat(
    "-------------\n"
  )

  cat(
    x$analysis_type,
    "\n\n"
  )

  if(
    !is.null(
      x$stability
    )
  ) {

    cat(
      "Attribution Stability\n"
    )

    cat(
      "---------------------\n"
    )

    cat(
      "Level: ",
      x$stability$stability_level,
      "\n",
      sep = ""
    )

    cat(
      "Negative Shapley Values: ",
      x$stability$negative_shapley_values,
      "\n",
      sep = ""
    )

    cat(
      "Singular Models: ",
      x$stability$singular_models,
      "\n",
      sep = ""
    )

    cat(
      "Non-Positive Attributed Variance: ",
      x$stability$unstable_total_variance,
      "\n",
      sep = ""
    )

    cat(
      "Total Attributed Variance: ",
      round(
        x$stability$total_partitioned_r2,
        6
      ),
      "\n\n",
      sep = ""
    )

    cat(
      x$stability$interpretation,
      "\n\n"
    )

  }

  cat(
    "Interpretation\n"
  )

  cat(
    "--------------\n"
  )

  cat(
    x$interpretation,
    "\n\n"
  )

  cat(
    "Variance Partition\n"
  )

  cat(
    "------------------\n\n"
  )

  print(

    x$
      variance_partition$
      partition_table,

    row.names = FALSE

  )

  cat(
    "\n"
  )

  invisible(x)

}
