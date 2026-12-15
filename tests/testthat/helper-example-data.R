# ============================================================
# helper-example-data.R
# metaboTypeR
#
# Shared deterministic test-data generators.
#
# No models or analyses are fitted when this helper is sourced.
# Synthetic data are used only for software testing.
# ============================================================


make_attribution_test_data <- function(
    n_subjects = 40L,
    n_days = 10L,
    seed = 20261215L
) {

  # --------------------------------------------------------
  # 1. Validate arguments
  # --------------------------------------------------------

  if (
    !is.numeric(n_subjects) ||
    length(n_subjects) != 1L ||
    !is.finite(n_subjects) ||
    n_subjects < 4
  ) {

    stop(
      "n_subjects must be a finite number of at least 4.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(n_days) ||
    length(n_days) != 1L ||
    !is.finite(n_days) ||
    n_days < 3
  ) {

    stop(
      "n_days must be a finite number of at least 3.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(seed) ||
    length(seed) != 1L ||
    !is.finite(seed)
  ) {

    stop(
      "seed must be one finite numeric value.",
      call. = FALSE
    )
  }

  n_subjects <- as.integer(n_subjects)
  n_days <- as.integer(n_days)
  seed <- as.integer(seed)

  set.seed(seed)


  # --------------------------------------------------------
  # 2. Create longitudinal observation grid
  # --------------------------------------------------------

  data <- expand.grid(
    subject.id = seq_len(n_subjects),
    exp.day = seq_len(n_days),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  data$subject.id <- factor(
    data$subject.id
  )

  n <- nrow(data)

  subject_index <- as.integer(
    data$subject.id
  )


  # --------------------------------------------------------
  # 3. Add required metabo_analysis columns
  # --------------------------------------------------------

  # mt_analysis() requires group and exp.hour.
  #
  # group is an independent subject-level experimental
  # grouping variable.
  #
  # exp.hour is a within-day observation-time variable.
  # This fixture contains one observation per animal per day,
  # so all records are assigned the same nominal time.

  subject_group <- rep(
    c("Control", "Treatment"),
    length.out = n_subjects
  )

  data$group <- factor(
    subject_group[subject_index],
    levels = c(
      "Control",
      "Treatment"
    )
  )

  data$exp.hour <- 12


  # --------------------------------------------------------
  # 4. Add subject-level covariates
  # --------------------------------------------------------

  subject_sex <- sample(
    c("Female", "Male"),
    n_subjects,
    replace = TRUE
  )

  subject_temp <- sample(
    c("RT", "TN"),
    n_subjects,
    replace = TRUE
  )

  data$sex <- factor(
    subject_sex[subject_index],
    levels = c(
      "Female",
      "Male"
    )
  )

  data$housing_temp <- factor(
    subject_temp[subject_index],
    levels = c(
      "RT",
      "TN"
    )
  )


  # --------------------------------------------------------
  # 5. Generate continuous explanatory variables
  # --------------------------------------------------------

  data$Food_QC <- pmax(
    0,
    25 +
      0.8 * data$exp.day +
      2.0 * (data$housing_temp == "RT") +
      rnorm(
        n,
        mean = 0,
        sd = 5
      )
  )

  subject_body_mass <- 25 +
    rnorm(
      n_subjects,
      mean = 0,
      sd = 3
    )

  data$BodyMass_QC <- pmax(
    1,
    subject_body_mass[subject_index] +
      0.08 * data$exp.day +
      rnorm(
        n,
        mean = 0,
        sd = 0.35
      )
  )

  data$PedMeters_QC <- pmax(
    0,
    2200 -
      45 * data$exp.day +
      250 * (data$housing_temp == "RT") +
      rnorm(
        n,
        mean = 0,
        sd = 450
      )
  )


  # --------------------------------------------------------
  # 6. Generate subject-specific random effects
  # --------------------------------------------------------

  subject_intercepts <- rnorm(
    n_subjects,
    mean = 0,
    sd = 0.35
  )

  subject_slopes <- rnorm(
    n_subjects,
    mean = 0,
    sd = 0.025
  )


  # --------------------------------------------------------
  # 7. Generate outcome
  # --------------------------------------------------------

  data$kcal_hr_M <-
    2.0 +
    0.03 * data$exp.day +
    0.45 * (data$housing_temp == "RT") +
    0.10 * (data$group == "Treatment") +
    0.015 * data$Food_QC +
    0.025 * data$BodyMass_QC +
    0.00006 * data$PedMeters_QC +
    subject_intercepts[subject_index] +
    subject_slopes[subject_index] *
    data$exp.day +
    rnorm(
      n,
      mean = 0,
      sd = 0.12
    )


  # --------------------------------------------------------
  # 8. Arrange columns consistently
  # --------------------------------------------------------

  preferred_columns <- c(
    "subject.id",
    "group",
    "sex",
    "housing_temp",
    "exp.day",
    "exp.hour",
    "Food_QC",
    "BodyMass_QC",
    "PedMeters_QC",
    "kcal_hr_M"
  )

  data <- data[
    ,
    preferred_columns,
    drop = FALSE
  ]


  # --------------------------------------------------------
  # 9. Return data
  # --------------------------------------------------------

  rownames(data) <- NULL

  data
}
