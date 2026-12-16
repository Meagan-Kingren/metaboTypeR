# ============================================================
# diet.R
# metaboTypeR
#
# Diet energy density, energy intake and energy balance.
# ============================================================


#' Add Diet Energy Density
#'
#' Record the energy density of the diet (kcal per gram) for
#' each animal, as the column `Diet_kcal_per_g`. With it,
#' [mt_phase_table()] adds energy intake (QC'd food intake x
#' kcal/g) and energy balance (energy intake minus total energy
#' expenditure).
#'
#' Use the diet's metabolizable energy (as given on its data
#' sheet) rather than gross energy, so intake is comparable
#' with expenditure.
#'
#' @param data Time-series data with one row per animal per
#'   time bin.
#' @param kcal_per_g Either one number (one diet for all
#'   animals) or a named numeric vector giving kcal/g for each
#'   level of `by`, e.g. `c(Chow = 3.1, HFD = 5.2)`.
#' @param by Column defining the diet groups, needed when
#'   `kcal_per_g` has more than one value.
#'
#' @return `data` with `Diet_kcal_per_g`.
#'
#' @export

mt_add_diet <- function(data, kcal_per_g, by = NULL) {

  if (!is.numeric(kcal_per_g) || !length(kcal_per_g) ||
      anyNA(kcal_per_g) || any(kcal_per_g <= 0)) {
    stop("kcal_per_g must be positive numbers.", call. = FALSE)
  }

  if (any(kcal_per_g < 1 | kcal_per_g > 10)) {
    warning("kcal/g outside 1-10 is unusual for rodent diets; check ",
            "the values.", call. = FALSE)
  }

  if (length(kcal_per_g) == 1L && is.null(names(kcal_per_g))) {
    data$Diet_kcal_per_g <- unname(kcal_per_g)
    return(data)
  }

  if (is.null(by) || !by %in% names(data)) {
    stop("With more than one diet, give the column that defines the ",
         "diet groups in `by`.", call. = FALSE)
  }

  if (is.null(names(kcal_per_g)) || any(!nzchar(names(kcal_per_g)))) {
    stop("Name each kcal/g value by its group, e.g. ",
         "c(Chow = 3.1, HFD = 5.2).", call. = FALSE)
  }

  groups <- unique(stats::na.omit(as.character(data[[by]])))
  missing_groups <- setdiff(groups, names(kcal_per_g))

  if (length(missing_groups)) {
    stop("No kcal/g given for: ", paste(missing_groups, collapse = ", "),
         ".", call. = FALSE)
  }

  data$Diet_kcal_per_g <- unname(kcal_per_g[as.character(data[[by]])])
  data
}


#' Check Energy Balance Against Body Mass Change
#'
#' Energy balance (intake minus expenditure) should track body
#' mass change: an animal in positive balance gains mass. For
#' each animal, compare its mean daily energy balance with its
#' rate of body mass change over the analysed days, and across
#' animals fit body mass change on energy balance.
#'
#' A weak or negative relation points to problems in the intake
#' data (e.g. food spillage or hopper errors), the diet's kcal/g,
#' or body mass measurement. The slope (g per kcal) is typically
#' around 0.1-0.15 (roughly 7-10 kcal per gram of tissue).
#'
#' @param daily_table Output of [mt_daily_table()] with
#'   `EnergyBalance` and `BodyMass_hourly`.
#' @param day_range Optional range of days.
#'
#' @return A list with `animals` (per-animal mean energy balance
#'   in kcal/day and body mass change in g/day), `slope`,
#'   `slope_ci`, `r` (correlation) and `n`.
#'
#' @export

mt_energy_balance_check <- function(daily_table, day_range = NULL) {

  subject_var <- attr(daily_table, "subject_var") %||% "subject.id"
  needed <- c("EnergyBalance", "BodyMass_hourly", "exp.phase_day")

  if (!all(needed %in% names(daily_table))) {
    stop("The daily table needs energy balance (add a diet) and hourly ",
         "body mass.", call. = FALSE)
  }

  d <- as.data.frame(daily_table)
  if (!is.null(day_range)) {
    d <- d[d$exp.phase_day >= day_range[1] &
             d$exp.phase_day <= day_range[2], , drop = FALSE]
  }
  d <- d[stats::complete.cases(d[, needed]), , drop = FALSE]

  animals <- do.call(rbind, lapply(split(d, d[[subject_var]]), function(a) {
    if (nrow(a) < 3L) return(NULL)
    data.frame(
      subject = a[[subject_var]][1],
      Days = nrow(a),
      EnergyBalance = mean(a$EnergyBalance),
      MassChange = unname(stats::coef(stats::lm(BodyMass_hourly ~
                                                  exp.phase_day, a))[2]),
      stringsAsFactors = FALSE
    )
  }))

  if (is.null(animals) || nrow(animals) < 3L) {
    stop("Too few animals with 3 or more days of energy balance and ",
         "body mass.", call. = FALSE)
  }

  names(animals)[1] <- subject_var
  fit <- stats::lm(MassChange ~ EnergyBalance, data = animals)
  ci <- stats::confint(fit)["EnergyBalance", ]

  list(
    animals = animals,
    slope = unname(stats::coef(fit)[2]),
    slope_ci = unname(ci),
    intercept = unname(stats::coef(fit)[1]),
    r = stats::cor(animals$EnergyBalance, animals$MassChange),
    n = nrow(animals)
  )
}
