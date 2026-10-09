#' @export

print.metabo_explanation <-
  function(x, ...) {

    cat(
      "\nmetaboTypeR Explanation\n"
    )

    cat(
      "\nBest Model:\n"
    )

    print(
      utils::head(
        x$model_table,
        1
      )
    )

    cat(
      "\nCovariate Ranking:\n"
    )

    print(
      x$covariate_ranking
    )

    invisible(x)

  }
