
<!-- README.md is generated from README.Rmd. Please edit that file -->

# metaboTypeR

<!-- badges: start -->

<!-- badges: end -->

Tools for preprocessing, quality control, model comparison, and
mechanistic interpretation of indirect calorimetry data.

## Overview

`metaboTypeR` provides an end-to-end workflow for metabolic phenotyping
studies using Promethion and related indirect calorimetry systems.

The package was developed to support longitudinal metabolic studies
where investigators need to move beyond detecting treatment effects and
toward identifying the treatment effects, experimental drivers, and
physiological mechanisms that explain metabolic phenotypes.

Current functionality includes:

- Promethion data import
- Circadian cycle assignment
- Experimental alignment
- Quality-control filtering
- Longitudinal mixed-effects modeling
- Model comparison
- Covariate evaluation
- Mechanistic inference

Unlike traditional calorimetry workflows that focus primarily on
statistical significance, `metaboTypeR` is designed to help answer:

> Which biological variables best explain a metabolic phenotype?

------------------------------------------------------------------------

## Installation

Install the development version from GitHub:

``` r
remotes::install_github(
  "Meagan-Kingren/metaboTypeR"
)
```

Load the package:

``` r
library(metaboTypeR)
```

------------------------------------------------------------------------

## Included Example Dataset

The package includes an example calorimetry dataset:

``` r
data(sham_example)

dim(sham_example)

names(sham_example)
```

The dataset contains longitudinal metabolic measurements collected from
sham-operated mice housed at either room temperature (RT) or
thermoneutrality (TN).

------------------------------------------------------------------------

## Example Workflow

### Identify Missing Values

``` r
check_model_inputs(

  sham_example,

  c(
    "BodyMass_Mnz_QC",
    "PedMeters_QC",
    "FoodInA_QC"
  )

)
```

------------------------------------------------------------------------

### Compare Candidate Biological Explanations

``` r
mods <- compare_models(

  data = sham_example,

  outcome = "kcal_hr_M",

  baseline = c(
    "sex",
    "housing_temp",
    "exp.day"
  ),

  candidate_covariates = c(
    "BodyMass_Mnz_QC",
    "PedMeters_QC",
    "FoodInA_QC"
  )

)
```

Summarize model support:

``` r
summarize_models(mods)
```

------------------------------------------------------------------------

### Explain a Phenotype

``` r
results <- explain_outcome(

  data = sham_example,

  outcome = "kcal_hr_M",

  treatment = "housing_temp",

  baseline = c(
    "sex",
    "housing_temp",
    "exp.day"
  ),

  candidate_covariates = c(
    "BodyMass_Mnz_QC",
    "PedMeters_QC",
    "FoodInA_QC"
  )

)

results
```

Example output:

``` text
Best Model:
full

Covariate Ranking:
Food intake
Body mass
Activity
```

------------------------------------------------------------------------

## Documentation

- **In the app:** the **Guide** tab, and a *How to use this tab* link on
  each tab that opens it at the right section.
- **Worked example in R:** `vignette("getting-started", package = "metaboTypeR")`
  runs every analysis on the simulated example (`mt_demo_import()`).
- **Function help:** `?mt_import_runs`, `?mt_compare_outcome`,
  `?mt_run_driver_workflow`, `?mt_mediation`, ...
- **User guide** (shareable document): file formats, each tab's settings,
  how to read the results, troubleshooting.

## Interactive App

To attribute a phenotype to its drivers without writing code, launch the app:

```r
library(metaboTypeR)
launch_metaboTypeR()
```

1. **Import & align**: upload the macro output files, one per run. Give each
   file its timestamp column and start time (or upload a table of
   `run_id, start_time`). Each run's start becomes hour 0, so runs recorded on
   different dates share one experimental timeline. Optionally trim to a time
   window, add metadata and the macro's circadian summary file, exclude groups
   or animals, and run QC. A per-run check shows how well the merged circadian
   values match the hourly data.
2. **Data**: use the imported dataset, upload already-processed data
   (.csv, .tsv or .rds), or try the simulated demo dataset.
3. **Outcomes**: energy expenditure (TEE, REE, basal and active EE), RER,
   water loss, feeding, drinking and movement per light/dark phase or per day,
   compared between groups with a mixed model adjusted for body mass.
4. **Rhythms**: the daily rhythm of an hourly variable: 24-hour profiles,
   cosinor amplitude and peak time per day, dark/light ratio, and day-to-day
   stability, compared between groups.
5. **Trajectories**: how an outcome or rhythm metric changes over days, by
   group: estimated trajectories, the group x day test, and the days on which
   groups differ.
6. **Drivers**: choose the outcome, then sort variables into *Adjust for*
   (for example sex and day), *Experimental drivers* (for example injury and
   housing temperature) and *Physiological mechanisms* (for example food
   intake, body mass and activity).
7. **Driver results**: see how much variance the drivers add, how much the mechanisms
   add beyond the drivers, which variables account for each gain, and the
   stability diagnostics. Download tables and the full analysis object.

The same steps are available from code with `mt_import_runs()`,
`mt_phase_table()`, `mt_rhythm_table()`, `mt_compare_outcome()`,
`mt_compare_trajectory()` and `mt_run_driver_workflow()`.

## Core Functions

### Data Processing

``` r
import_promethion()

assign_circadian()

align_experiment()

merge_circadian()
```

### Quality Control

``` r
run_qc()

qc_bodymass()

qc_food()

qc_water()

qc_activity()

qc_rer()
```

### Modeling

``` r
fit_energy_model()

fit_tee_model()

fit_ree_model()

fit_rer_model()

fit_longitudinal_model()
```

### Mechanistic Inference

``` r
compare_models()

evaluate_covariates()

explain_outcome()

treatment_persistence()
```

### Visualization

``` r
plot_longitudinal()

plot_covariate_importance()
```

------------------------------------------------------------------------

## Scientific Philosophy

Many calorimetry analyses stop after determining whether a treatment
effect exists.

`metaboTypeR` is designed to support a different question:

> Does body mass, activity, food intake, or another biological variable
> explain the observed phenotype?

The package uses mixed-effects modeling and model-comparison approaches
to help distinguish between candidate mechanisms and identify which
variables provide the greatest explanatory power.

## Analysis Modes

metaboTypeR supports multiple complementary analytical frameworks. These
analyses answer different biological questions and should not be
interpreted interchangeably.

### Treatment Explanation

Use:

``` r
explain_outcome()
```

Question:

> Why does treatment X affect phenotype Y?

Examples:

- Burn injury
- Thermoneutral housing
- Dietary intervention
- Drug treatment

Outputs:

- Treatment attenuation
- Treatment persistence
- Relative importance
- Variance partitioning

------------------------------------------------------------------------

### Driver Attribution

Use:

``` r
explain_drivers()
```

Question:

> Which experimental manipulations drive phenotype variation?

Examples:

``` text
injury
housing_temp
diet
drug
genotype
```

Driver attribution focuses on upstream experimental variables.

------------------------------------------------------------------------

### Mechanistic Attribution

Use:

``` r
explain_mechanisms()
```

Question:

> Through which physiological mechanisms is the phenotype expressed?

Examples:

``` text
Food intake
Body mass
Activity
RER
REE
TEE
```

Mechanistic attribution focuses on downstream physiological mediators.

------------------------------------------------------------------------

### Why Separate Drivers From Mechanisms?

Experimental manipulations and physiological responses exist at
different levels of the biological hierarchy.

``` text
Burn Injury
          \
           → Food Intake
          /
Housing Temperature

Food Intake → Body Mass

Body Mass → Energy Expenditure
```

Separating driver attribution from mechanistic attribution often
produces more biologically interpretable conclusions.

## Attribution Stability

Variance attribution may become unstable when explanatory variables are
highly correlated or when model decomposition assumptions are violated.

metaboTypeR automatically evaluates:

- Negative Shapley values
- Singular submodels
- Non-positive total attributed variance

and classifies analyses as:

### Stable

No major instability indicators detected.

Criteria:

- Positive total attributed variance
- No singular models
- No negative Shapley values

### Caution

Minor instability indicators detected.

Criteria:

- One negative Shapley value
- Positive total attributed variance
- No singular models

### Unstable

Major instability indicators detected.

Criteria include:

- Multiple negative Shapley values
- Singular submodels
- Non-positive total attributed variance

Unstable results should not be interpreted using percentage attribution
values.

------------------------------------------------------------------------

## Attribution Stability Validation

| Dataset          | Analysis                | Stability |
|------------------|-------------------------|-----------|
| Thermoneutrality | Driver Attribution      | Stable    |
| Thermoneutrality | Mechanistic Attribution | Unstable  |
| Burn Injury      | Driver Attribution      | Caution   |
| Burn Injury      | Mechanistic Attribution | Stable    |

These validation studies demonstrate that metaboTypeR not only performs
attribution analyses but also evaluates whether those analyses are
mathematically trustworthy.

## Development Status

Current functionality includes:

- Promethion data import
- Metadata integration
- Experimental alignment
- Circadian assignment and integration
- Quality-control filtering
- Longitudinal mixed-effects modeling
- Model comparison
- Treatment explanation
- Driver attribution
- Mechanistic attribution
- Attribution stability assessment
- Automated interpretation
- Validation workflows

Current validation datasets include:

- Thermoneutral housing
- Burn injury

Additional validation studies are in development.

------------------------------------------------------------------------

## License

MIT License
