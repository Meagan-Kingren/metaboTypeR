# Burn Validation Dataset

## Objective

Validate that metaboTypeR can process, harmonize, and analyze a complex multi-run burn injury study collected across multiple Promethion cohorts.

---

# Dataset Description

Inputs:

- Six independent Promethion time-series exports
- Burn metadata file
- Run-start alignment file
- Circadian summary dataset

Outcome:

```text
kcal_hr_M
```

Primary experimental manipulation:

```text
injury
```

Secondary experimental manipulation:

```text
housing_temp
```

---

# Data Engineering Validation

Validated workflow:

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
```

### Merge Performance

| Metric | Value |
|----------|----------:|
| Total Rows | 33,723 |
| Rows with Circadian Data | 33,013 |
| Merge Success | 97.9% |

---

# Treatment Explanation

## Biological Question

Why does burn injury alter energy expenditure?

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

### Results

| Variable | Variance Explained (%) |
|----------|----------------------:|
| housing_temp | 52.3 |
| Food_QC | 33.8 |
| PedMeters_QC | 7.6 |
| BodyMass_QC | 6.3 |
| injury | 0.02 |

### Interpretation

Housing temperature accounted for the largest proportion of explained variance in energy expenditure, followed by food intake. Adjustment for the evaluated mechanistic variables altered the injury coefficient by approximately 1%, indicating that burn injury remained a largely independent determinant of energy expenditure.

---

# Driver Attribution

## Biological Question

Which experimental manipulations drive variation in energy expenditure?

### Adjustment Variables

```text
sex
exp.day
```

### Driver Variables

```text
injury
housing_temp
```

### Attribution Stability

| Analysis | Stability |
|-----------|-----------|
| Driver Attribution | Caution |

### Interpretation

Driver attribution produced a largely stable decomposition but identified a small number of negative Shapley values.

Housing temperature emerged as the dominant experimental driver of energy expenditure variability.

Burn injury contributed little unique variance after accounting for housing temperature.

---

# Mechanistic Attribution

## Biological Question

Through which physiological mechanisms is the phenotype expressed?

### Adjustment Variables

```text
sex
exp.day
injury
housing_temp
```

### Mechanism Variables

```text
Food_QC
BodyMass_QC
PedMeters_QC
```

### Attribution Stability

| Analysis | Stability |
|-----------|-----------|
| Mechanistic Attribution | Stable |

### Interpretation

Mechanistic attribution produced a stable decomposition with positive attributed variance and no singular models.

Food intake explained the largest proportion of phenotype variance, followed by activity and body mass.

These results suggest that food intake is a major physiological mediator of energy expenditure variation in the burn model.

---

# Attribution Stability Summary

| Analysis | Stability |
|-----------|-----------|
| Treatment Explanation | Stable |
| Driver Attribution | Caution |
| Mechanistic Attribution | Stable |

---

# Validation Outcome

✅ Multi-run import validated

✅ Metadata integration validated

✅ Run alignment validated

✅ Circadian integration validated

✅ Treatment Explanation validated

✅ Driver Attribution validated

✅ Mechanistic Attribution validated

✅ Attribution Stability Assessment validated

The burn dataset represents the first complete end-to-end validation of metaboTypeR on a biologically complex multi-cohort metabolic phenotyping study.
