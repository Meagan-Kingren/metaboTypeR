---
title: "NEWS"
output: html_document
---

# metaboTypeR 0.3.0 (beta)

## Documentation

- **Guide tab** in the app (from `inst/guide/guide.md`), with a *How to use
  this tab* link on every tab that opens it at the right section.
- New vignette, `vignette("getting-started")`: a complete analysis of the
  simulated example, from import to drivers and mediation.
- A shareable user guide (file formats, every tab's settings, reading the
  results, troubleshooting) and a Documentation section in the README.

## Beta testing

- **Example data.** `mt_demo_files()` writes a simulated experiment in the
  formats the app accepts (four Promethion runs, 24 mice, sham vs burn at RT
  and TN, start times, metadata, a two-row-header DEXA export);
  `mt_demo_import()` imports it. On the Import tab, **Try with example data**
  loads it in one click and **Example files** downloads the files to practise
  the upload. The values are simulated, not from real animals.
- **Beta mode.** `mt_app(beta = TRUE)` shows a beta banner, a Report a
  problem link (a prefilled GitHub issue with the version) and an **About**
  page with testing steps. The link comes from `feedback_url` or the
  `BugReports` field of DESCRIPTION.
- **Shared server.** `mt_app(hosted = TRUE)` caps bootstrap resamples (50
  for drivers, 2000 for mediation) and explains on the About page how
  uploaded files are handled.
- **Publishing.** `app.R` (entry point for hosting) and
  `deploy/deploy_beta.R` publish the beta to Posit Connect Cloud, uploading
  only the package code: the `validation/` data stays private. Steps in
  `deploy/README.md`.

## Hover to identify animals

- Point at a dot in a per-animal plot (Outcomes, Rhythms, EE components,
  energy balance) to see the animal's ID, cage label (e.g. `3414 (1_1)`),
  group and value. Over-time plots and the 24-hour profile show group means
  on hover, and a **Show each animal** switch draws each animal's line,
  so outliers can be found the same way. The import alignment plot can be
  coloured by animal. Built on Shiny's hover events: no new packages.
- The cage/animal label (`Animal`) is carried into the phase, daily, rhythm
  and EE component tables.

## Mediation, time windows, within/between animals, dark interface

- **Mediation.** New `mt_mediation()` splits a treatment's effect on an
  outcome (e.g. burn on TEE) into the part carried by each measured mediator
  (food intake, activity, body mass, ...) and the direct remainder, from
  animal means over the selected days, adjusted for other factors,
  covariates (e.g. lean mass) and run, with bootstrap intervals. Optional
  windows (acute vs chronic) and subgroups (e.g. within each housing
  temperature). New **Mediation** tab.
- **Early vs late.** New `mt_compare_windows()` estimates group differences
  in two or more windows from one mixed model with window as a within-animal
  factor and tests whether they differ (factor x window). The Outcomes tab has
  an "Early vs late" option.
- **Within vs between animals.** New `mt_within_between()` splits a
  variable into each animal's mean and the hour-to-hour deviation from it.
  The driver workflow (`spec$within_between`) attributes the two parts of
  each mechanism separately.
- **Driver windows.** `spec$windows` runs the attribution separately in each
  window (combined with `split_by` if given). Split results are now named by
  part, e.g. "housing_temp = RT" or "Acute (days 1-3)", and exports have a
  `Part` column.
- **Dark interface.** The app is dark by default, with matching figures;
  `launch_metaboTypeR(theme = "light")` or `mt_app(theme = "light")` gives the
  light version.
- In the burn data: burn raises daily TEE by about 0.54 kcal/day (lean mass,
  housing via run), and almost none of it runs through food intake or
  activity (direct part 0.56); the effect grows from acute days 1-3 (+0.33,
  p = 0.18) to chronic days 7-14 (+0.63, p = 0.007; injury x window
  p = 0.008). In the drivers, between-animal food intake matters acutely,
  within-animal (hour-to-hour) food intake and activity chronically.

## Drivers: effect sizes, interactions, runs, subgroups and intervals

- **Shares vs effect sizes.** Driver results now show each driver's effect in
  the outcome's units next to its R2 share (`mt_driver_effects()`):
  the difference between levels of each factor, adjusted for the other
  variables, with 95% CI and p, and per day for hourly rates (x 24). A large
  factor such as housing temperature can take almost all of the share while
  another, such as injury, has a smaller but significant effect; the summary
  now says so and suggests adjusting for, or splitting by, the dominant factor.
- **Share of the remaining variance.** Each share is also given as a
  percentage of the variance not explained by the adjustment variables
  (`Remaining_pct`).
- **Interactions.** New `mt_add_interactions()` adds the interaction of any
  two drivers or adjustment variables (injury x housing, diet x injury,
  diet x housing, injury x treatment, ...) as its own attributed driver,
  coded so it carries only the interaction. Effect sizes show the first
  variable's effect within each level of the second. In the app, the
  Interactions menu lists every pair of the chosen variables.
- **Run as a random effect** in all attribution models (`spec$run_var`,
  3 or more runs). If the run variance is estimated as zero, run is left out
  with a note. A note flags factors with a single level per run.
- **Subgroups.** `spec$split_by` runs the whole attribution within each
  level of a factor (e.g. at RT and at TN). The app shows one level at a time
  and exports all levels.
- **Bootstrap intervals.** `spec$bootstrap` resamples animals and refits
  every model to give 95% intervals for the shares (slow: every model is
  refitted per resample).
- **Variance components estimated as zero** (for example a run effect that a
  driver absorbs, or no day-to-day differences between animals) no longer
  stop the attribution. `performance::r2_nakagawa()` drops all random effects
  under its default tolerance in that case (and newer versions warn); the
  marginal R2 is now recomputed with a zero tolerance, which equals the value
  without the zero component. Results that were computed before are
  unchanged. If a model still fails, the workflow simplifies the random
  effects (run, then the day slope) and says so.
- Error bars use `geom_errorbar(orientation = "y")` (ggplot2 4.0 deprecates
  `geom_errorbarh()`).
- `build_model()`, `explain_drivers()`, `explain_mechanisms()` and
  `mt_add_attribution()` gain `random_effects`.
- In the burn data (hourly kcal/hr, with run as a random effect): housing
  takes 95% of the drivers' share, injury 4%, yet burn raises EE by
  0.63 kcal/day (95% CI 0.23-1.03, p = 0.002): 0.81 kcal/day at RT
  (p = 0.005) and 0.46 at TN (p = 0.12). Within RT, injury explains 5.9% of
  the remaining variance; within TN, 1.4%.

## Energy expenditure components and energy balance

- **Diet.** New `mt_add_diet()` records the diet's energy density
  (`Diet_kcal_per_g`): one value for all animals, or a named value per level
  of a group column (e.g. two diets assigned by intervention). The Import &
  align tab has a Diet panel that asks whether there is one diet for all
  animals and, if not, which column defines the diets and the kcal/g of each.
  Excluded groups need no value. `mt_import_runs()` gains `diet_kcal_per_g`
  and `diet_by`.
- **Energy intake and balance.** With a diet set, the phase and daily tables
  gain `EnergyIntake` (food x kcal/g) and `EnergyBalance` (intake minus total
  EE from hourly kcal/hr, `TEE_hourly`), available as outcomes in every tab.
  `mt_energy_balance_check()` compares each animal's mean balance with its
  body mass trend as a sanity check on intake, diet energy and calorimetry.
- **EE decomposition.** New `mt_ee_decomposition()` regresses each animal's
  hourly EE on activity and recent food intake, per animal or per animal and
  day, giving resting EE (intercept), activity cost (kcal/m), thermic effect
  of food (kcal/g) and each one's share of EE. The table works with
  `mt_compare_outcome()` and `mt_compare_trajectory()`.
- **Thermoregulatory cost.** New `mt_thermoregulatory_cost()` estimates the
  extra EE at the cooler housing temperature (cooler minus warmer, within each
  group and phase), in kcal and as a percentage.
- **DEXA exports.** New `mt_read_body_composition()` reads body composition
  files with two header rows (a measure such as "Lean (g)" spanning "Pre" and
  "Post" columns) into names like "Lean (g) Pre". The Import tab uses it for
  uploads. Lean and fat columns are guessed in grams (not %) at the baseline
  timepoint ("Pre"); `mt_add_body_composition()` gains `timepoint`. If the ID
  column is missing or matches nothing, the column whose values match the
  animal IDs or subject.id is used, with a note. Body composition is now
  joined after exclusions, so match counts cover the analysed animals.
- **Burn DEXA.** Pre-scan lean and fat mass for 61 of 62 analysed animals
  (3613 has no scan), added as `validation/burn/raw_data/burn_dexa.csv`.
  Adjusting for lean mass instead of hourly body mass: TEE injury p 0.011 ->
  0.020, REE 0.002 -> 0.007, and the unequal-slopes warning for REE with body
  mass (p = 0.010) is gone with lean mass (p = 0.13).
- **EE components tab** with Decomposition, Thermoregulatory cost and Energy
  balance sections.
- With TD.95092 (3.8 kcal/g), burn-study animals average +6 kcal/day of
  balance but gain only 0.17 g/day, and balance does not track mass change
  across animals: intake is probably overestimated (spillage). Run 5 eats
  about half as much food as the other runs (2.3 vs 4.1-4.4 g/day).
- In the burn data, resting EE from the decomposition is higher after burn
  (p < 0.001) and at RT (p = 0.01, confounded with run); RT raises daily TEE
  by about 2.8 kcal (38%) in both burn and sham.

## Model validity

- **Lean and fat mass.** New `mt_add_body_composition()` joins per-animal
  body composition (e.g. DEXA) as `LeanMass_g` and `FatMass_g`, matched on the
  animal column or `subject.id`, with column names guessed. The Import & align
  tab has a Body composition panel; lean/fat columns in the metadata file are
  used when no file is given. `mt_import_runs()` gains `body_composition`,
  `body_composition_id`, `lean_col` and `fat_col`.
- **Covariates (ANCOVA).** `mt_compare_outcome()` and
  `mt_compare_trajectory()` take `covariates` (one or more columns). Energy
  outcomes are adjusted for lean mass by default when available, otherwise
  hourly body mass. Any numeric per-animal value (lean, fat or body mass at
  injury, organ masses) is carried through the phase, daily and rhythm tables
  and offered in the app's "Adjust for" menu.
- **Equal-slopes check.** With covariates, a second model tests group x
  covariate slopes; unequal slopes produce a note explaining that adjusted
  means then depend on the covariate value.
- **Run as a random effect.** With 3 or more runs, models include a random
  intercept per run (`run_effect = TRUE`), dropped with a note when runs do
  not differ. A note flags factors confounded with run. In the burn data every
  run is entirely RT or TN, so housing temperature is confounded with run;
  accounting for run sharpens the injury effect on TEE (p 0.12 -> 0.009).
- Model convergence warnings are reported as notes in the results instead of
  only in the R console.
- The `body_mass` argument of the comparison functions still works.

## Trajectories

- New **Trajectories** tab: how any outcome (per day, or per light or dark
  phase) or daily rhythm metric changes over experimental days, by group.
  Optionally as change or % change from a reference day, and adjusted for
  body mass. Shows model-estimated trajectories with 95% CIs over observed
  group means, the group x day test, and day-by-day group differences.
- New `mt_compare_trajectory()`: `outcome ~ groups * f(day) + (1 + day |
  animal)`, with `f(day)` a natural spline (default), one level per day, or a
  straight line. A singular random slope is dropped automatically, with a
  note. Day-by-day differences compare the first group factor within each
  level of the others (e.g. burn vs sham at each housing temperature), or all
  pairs.
- Model fitting in `mt_compare_outcome()` and `mt_compare_trajectory()` no
  longer looks up `f`, `d` or `formula` in the user's workspace when emmeans
  recovers the model data.
- Hourly QC'd body mass is now the first body mass outcome; the macro's
  `BodyMass_g` is listed as "Body mass (macro circadian file)".
- `fit_longitudinal_model()` is unchanged; note that it models
  `sex * housing_temp * day` (linear day, no injury term).

## Rhythms

- New **Rhythms** tab for hourly energy expenditure, RER, VH2O, food and water
  intake, and movement: average 24-hour profile by group (hours after
  lights-on), a rhythm metric over days or per animal, and group comparisons.
- New `mt_rhythm_table()`: per animal and day (lights-on to lights-on), a
  24-hour cosinor fit gives MESOR, amplitude, relative amplitude, acrophase
  (hours after lights-on, unwrapped around the overall mean so peaks either
  side of midnight average correctly) and fit R2, plus the dark/light ratio
  and the share of the day's total in the dark phase.
- New `mt_rhythm_stability()`: interdaily stability and intradaily
  variability per animal over the selected days.
- New `mt_daily_profile()`, `mt_rhythm_variables()`, `mt_rhythm_metrics()`.
- `mt_compare_outcome()` fits a linear model with type III tests when there
  is one value per animal, and leaves out day when it does not vary.
- Fix: `summarize_rhythm_metrics()` averaged peak hours arithmetically, so
  peaks at 23:00 and 01:00 averaged to 12:00; it now uses a circular mean.
- Analysis tabs are no longer numbered: 1. Import & align, 2. Data, Outcomes,
  Rhythms, Drivers, Driver results.

## Outcomes

- New **Outcomes** tab: energy expenditure (TEE, mean EE, REE, basal EE, AEE),
  RER, water vapor loss, feeding, drinking, movement and body mass, per
  light/dark phase or per day, with time-course and per-animal plots and a
  mixed-model group comparison (random intercept per animal; group factors x
  light/dark; experimental day; body mass as a covariate for energy outcomes).
  Results: type III ANOVA, body-mass-adjusted means and Tukey-adjusted
  pairwise differences, all downloadable.
- Definitions follow the Sable Systems Data Analysis Guide: TEE = `Tot_EE`,
  REE = `QR_EE_30`, basal EE = `R_EE_30`, AEE = `QA_EE_15`.
- New `mt_outcome_catalog()`, `mt_phase_table()`, `mt_daily_table()` and
  `mt_compare_outcome()`.
- Food and water intake amounts default to the QC'd hourly data. The macro's
  event-detected totals are shown as bouts x bout size, because in some
  exports `UptakeA_Sum` holds the bout count (burn run 3).
- Body mass adjustments use the hourly QC'd body mass; the phase table warns
  when the macro's `BodyMass_g` disagrees with it (burn run 3: 100x).
- The app's driver tabs are now "4. Drivers" and "5. Driver results".

## Circadian merge

- The app's Import & align tab takes the macro's circadian summary file
  (choose its animal, day and cycle columns). It is merged after QC with the
  start-time renumbering below, and a per-run check compares each 12-hour
  phase's circadian `Avg_EE` with the mean hourly `kcal_hr_M`, flagging runs
  below 90% agreement.
- `mt_import_runs()` gains `circadian` and related arguments and returns
  `circadian_agreement` and `circadian_offsets`.
- New `mt_circadian_agreement()` runs the same check on any merged dataset.

- `merge_circadian()` now uses each run's start time to renumber the macro's
  circadian days (`method = "start_time"`, the default). The macro numbers
  days from each file's first timestamp (`N` = dark phase, `N.5` = light phase
  of the Nth lights-on-to-lights-on day). Each hourly row gets a phase date and
  `Cycle`, `exp.phase_day` counts days from the one containing the start time,
  and circadian days are shifted by the per-run offset before joining. No rows
  are removed. New required arguments: `lights_on`, `lights_off`.
- The previous behaviour (join on `exp.day_merge`) is `method = "day_column"`.
- On the burn data this corrects run 5, whose file starts after midnight:
  agreement between circadian `Avg_EE` and hourly `kcal_hr_M` rises from 74%
  to 97% of 12-hour phases. Runs 3 and 4 no longer split a light phase at the
  start-time boundary.
- `mt_import_runs()` adds a `file_start` column so the macro's day numbers can
  still be read after rows are trimmed. `metabo_process()` records it before
  `align_experiment()` and passes its light settings to `merge_circadian()`.

## Shiny app

- New `launch_metaboTypeR()` opens an interactive app that attributes
  variation in a phenotype to experimental drivers and physiological
  mechanisms. Upload processed data (.csv, .tsv or .rds, including a
  `metabo_analysis` object), assign variables to adjustment, driver and
  mechanism groups, and view the nested R2 steps, Shapley breakdowns,
  stability diagnostics and model warnings. Results download as CSV or RDS.
- New `mt_app()` returns the app object for deployment.
- New `mt_run_driver_workflow()` runs the driver and mechanism attributions
  (and optionally the general one) on a common set of complete rows.
- New `mt_example_attribution_data()` simulates a small hourly dataset for
  demos and tests.
- New **Import & align** tab: upload macro output from several runs, set
  each file's timestamp column and start time (typed, or filled in from a
  start-time table), then align, renumber experimental minute, hour and day,
  trim to a time window, add metadata, exclude groups or animals, and run QC.
  An alignment plot, per-run summary and QC log show what was done.
- New `mt_import_runs()` runs the same import pipeline from code. It accepts
  start times with or without seconds and in m/d/yy format.
- The app reproduces the validated burn data from the six raw run files
  (20,812 rows; identical exp.min, exp.hour, exp.day, metadata and QC).
- QC in the app logs every module. `run_qc()` itself only keeps the last
  module's log entries, because later dplyr steps drop the `qc_log`
  attribute.
- The app reproduces the validated burn attribution benchmarks
  (driver 0.3273, mechanism 0.0948, general 0.4220 incremental R2).

# metaboTypeR 0.2.0

## Major Additions

- Added phenotype attribution framework
- Added driver attribution workflow
- Added mechanistic attribution workflow
- Added attribution stability assessment

## Validation

- Thermoneutral housing dataset
- Burn injury dataset

## New Functions

- explain_phenotype()
- explain_drivers()
- explain_mechanisms()
- check_attribution_stability()
