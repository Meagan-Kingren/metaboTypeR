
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
toward identifying the biological variables that explain those effects.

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

------------------------------------------------------------------------

## Development Status

Current development includes:

- Complete-case model comparison
- Missing-data diagnostics
- Mechanistic inference framework
- Treatment attenuation analysis (in development)

------------------------------------------------------------------------

## License

MIT License
