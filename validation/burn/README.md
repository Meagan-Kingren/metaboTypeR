# Burn Validation Dataset

## Objective

Validate that **metaboTypeR** can process, harmonize,
align, merge, quality-control, and analyze a complex 
multi-run burn injury study collected across independent 
Promethion experiments.

---

# Dataset Structure

### Inputs

- Six independent Promethion time-series exports
- Burn metadata file
- Run-start alignment file
- Circadian summary dataset

### Workflow

```text
import_promethion_runs()
          ↓
harmonize_promethion_types()
          ↓
add_metadata()
          ↓
align_experiment_runs()
          ↓
assign_circadian()
          ↓
merge_circadian()
          ↓
run_qc()
          ↓
explain_outcome()
          ↓
explain_phenotype()
```

---

# Data Engineering Validation

## Multi-run Import

All six Promethion runs imported successfully.

The importer automatically harmonized inconsistent data types across exports, including:

- Animal IDs
- Food intake variables
- Water intake variables
- Environmental variables

An audit trail of all conversions was generated during import.

### Example Harmonizations

```text
FoodInA_M: character → numeric
WaterInA_M: character → numeric
Animal: numeric → character
EnviroTemp_M: character → numeric
```

---

## Run Alignment

Run-specific biological start times were supplied using:

```text
run_start.csv
```

These were used to generate:

```text
exp.min
exp.hour
exp.day
```

allowing cohorts collected months apart to be aligned
to a common biological timeline.

---

## Circadian Integration

Merge Keys:

```text
Time-Series:
subject.id
exp.day_merge
Cycle

Circadian:
Animal
exp.day
Cycle
```

### Merge Performance

| Metric | Value |
|----------|----------:|
| Total Rows | 33,723 |
| Circadian Matches | 33,013 |
| Merge Success | 97.9% |

Most unmatched observations were associated 
with pre-experimental measurements that lacked 
corresponding circadian summaries.

---

# Burn Treatment-Explanation Validation

## Biological Question

**Why does burn injury alter energy expenditure?**

### Treatment Variable

```text
injury
```

### Candidate Mechanisms

```text
Food_QC
BodyMass_QC
PedMeters_QC
housing_temp
```

---

## Variance Partition

| Variable | Variance Explained (%) |
|----------|----------------------:|
| housing_temp | 52.3 |
| Food_QC | 33.8 |
| PedMeters_QC | 7.6 |
| BodyMass_QC | 6.3 |
| injury | 0.02 |

---

## Relative Importance

| Variable | Relative Importance (%) |
|----------|------------------------:|
| Food_QC | 62.1 |
| BodyMass_QC | 21.8 |
| PedMeters_QC | 12.3 |
| housing_temp | 3.8 |

---

## Treatment Attenuation

Full model attenuation:

```text
~1%
```

---

## Interpretation

Housing temperature accounted for the largest
proportion of explained variance in energy 
expenditure, followed by food intake. Activity
and body mass contributed smaller portions of 
variance. Adjustment for all candidate covariates
altered the injury coefficient by approximately 1%,
indicating that burn injury remained a largely 
independent determinant of energy expenditure.

---

# Burn Phenotype Attribution Validation

## Biological Question

**What explains variation in energy expenditure across all animals?**

### Adjustment Variables

```text
sex
exp.day
```

### Explanatory Variables

```text
injury
housing_temp
Food_QC
BodyMass_QC
PedMeters_QC
```

---

## Variance Partition

| Variable | Variance Explained (%) |
|----------|----------------------:|
| housing_temp | 52.3 |
| Food_QC | 33.8 |
| PedMeters_QC | 7.6 |
| BodyMass_QC | 6.3 |
| injury | 0.02 |

---

## Interpretation

Across the study population, housing temperature 
explained the largest proportion of energy expenditure 
variability. Food intake explained an additional large 
fraction of variance. Activity and body mass explained 
smaller proportions. Once downstream physiological 
variables were included, the binary burn injury variable
contributed little unique explanatory variance.

This suggests that a substantial fraction of burn-
associated variability may be expressed through 
downstream physiological responses rather than the 
injury label itself.

---

# Lessons Learned

This validation study revealed the importance of distinguishing between two analytical frameworks:

## Treatment Explanation

```r
explain_outcome()
```

Question:

> Why does treatment X affect phenotype Y?

Examples:

- Burn injury
- Thermoneutral housing
- Pharmacological interventions

Outputs:

- Treatment attenuation
- Treatment persistence
- Effect sizes
- Variance partitioning

---

## Phenotype Attribution

```r
explain_phenotype()
```

Question:

> What variables explain variation in phenotype Y?

Examples:

- injury
- housing temperature
- food intake
- body mass
- activity

Outputs:

- Variance partitioning
- Phenotype attribution
- Mechanistic interpretation

---

# Validation Outcome

✅ Multi-run import validated

✅ Data-type harmonization validated

✅ Metadata integration validated

✅ Run-start alignment validated

✅ Circadian integration validated

✅ QC workflow validated

✅ Treatment-explanation framework validated

✅ Phenotype-attribution framework validated

The burn dataset represents the first complete end-to-end 
validation of metaboTypeR on a biologically complex, multi-cohort 
metabolic phenotyping study.


## Driver Attribution

Explanatory variables:

- injury
- housing temperature

Result:

housing temperature accounted for nearly all
unique variance in energy expenditure, whereas
burn injury contributed little unique variance.

This result is consistent with prior manual
analysis indicating that housing temperature
was the dominant determinant of hypermetabolism
within this study.
