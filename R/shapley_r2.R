# ============================================================
# shapley_r2.R
# metaboTypeR
#
# Exact conditional Shapley decomposition of marginal R2.
# Supports reuse of precomputed subset models.
# ============================================================

shapley_r2 <- function(
    model,
    adjust_vars = c("sex", "exp.day"),
    fits = NULL
) {

  vars <- identify_partition_vars(
    model,
    adjust_vars = adjust_vars
  )

  p <- length(vars)

  if (p == 0L) {
    stop(
      "No explanatory variables available.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 1. Obtain subset models
  # --------------------------------------------------------

  if (is.null(fits)) {

    fits <- fit_subset_models(
      model = model,
      adjust_vars = adjust_vars
    )
  }

  # --------------------------------------------------------
  # 2. Verify required subsets
  # --------------------------------------------------------

  expected_subsets <- c(
    list(character(0)),
    generate_submodels(vars)
  )

  expected_names <- vapply(
    expected_subsets,
    function(x) {
      if (length(x) == 0L) {
        ".baseline"
      } else {
        paste(sort(x), collapse = "+")
      }
    },
    character(1)
  )

  if (
    !is.list(fits) ||
    length(fits) != length(expected_names) ||
    anyDuplicated(names(fits)) ||
    !setequal(names(fits), expected_names)
  ) {
    stop(
      "Precomputed fits do not match required subsets.",
      call. = FALSE
    )
  }

  if (!all(vapply(
    fits,
    inherits,
    logical(1),
    what = "lmerMod"
  ))) {
    stop(
      "All subset fits must be lmerMod objects.",
      call. = FALSE
    )
  }

  if (length(unique(vapply(
    fits,
    stats::nobs,
    numeric(1)
  ))) != 1L) {
    stop(
      "Subset models use different observation counts.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 3. Calculate marginal R2
  # --------------------------------------------------------

  fits <- fits[expected_names]

  r2_values <- vapply(
    fits,
    calculate_model_r2,
    numeric(1)
  )

  if (any(!is.finite(r2_values))) {
    stop(
      "One or more subset models returned invalid R2.",
      call. = FALSE
    )
  }

  baseline_r2 <- unname(
    r2_values[[".baseline"]]
  )

  full_name <- paste(
    sort(vars),
    collapse = "+"
  )

  full_r2 <- unname(
    r2_values[[full_name]]
  )

  # --------------------------------------------------------
  # 4. Calculate exact Shapley contributions
  # --------------------------------------------------------

  contributions <- stats::setNames(
    numeric(p),
    vars
  )

  for (v in vars) {

    remaining <- setdiff(vars, v)

    subsets <- c(
      list(character(0)),
      if (length(remaining) > 0L) {
        generate_submodels(remaining)
      } else {
        list()
      }
    )

    contribution <- 0

    for (S in subsets) {

      k <- length(S)

      weight <- exp(
        lgamma(k + 1) +
          lgamma(p - k) -
          lgamma(p + 1)
      )

      S_name <- if (k == 0L) {
        ".baseline"
      } else {
        paste(sort(S), collapse = "+")
      }

      Sv_name <- paste(
        sort(c(S, v)),
        collapse = "+"
      )

      contribution <- contribution +
        weight * (
          r2_values[[Sv_name]] -
            r2_values[[S_name]]
        )
    }

    contributions[[v]] <- contribution
  }

  # --------------------------------------------------------
  # 5. Verify Shapley efficiency
  # --------------------------------------------------------

  incremental_r2 <- full_r2 - baseline_r2

  efficiency_error <- abs(
    sum(contributions) - incremental_r2
  )

  if (
    !is.finite(efficiency_error) ||
    efficiency_error > 1e-6
  ) {
    stop(
      paste0(
        "Shapley efficiency check failed: ",
        signif(efficiency_error, 6)
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # 6. Construct result
  # --------------------------------------------------------

  out <- data.frame(
    Variable = names(contributions),
    Shapley_R2 = as.numeric(contributions),
    row.names = NULL
  )

  out <- out[
    order(
      out$Shapley_R2,
      decreasing = TRUE
    ),
    ,
    drop = FALSE
  ]

  rownames(out) <- NULL

  attr(out, "baseline_r2") <- baseline_r2
  attr(out, "full_r2") <- full_r2
  attr(out, "incremental_r2") <- incremental_r2
  attr(out, "efficiency_error") <- efficiency_error

  out
}
