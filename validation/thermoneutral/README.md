# Thermoneutral Validation Dataset

## Objective

Validate that metaboTypeR can identify treatment effects, experimental drivers, and physiological mechanisms underlying metabolic phenotypes in a well-characterized thermoneutral housing model.

---

# Dataset Description

Thermoneutrality validation uses sham-operated mice housed at:

- Room Temperature (RT)
- Thermoneutrality (TN)

Outcome:

```text
kcal_hr_M
```

Primary experimental manipulation:

```text
housing_temp
```

---

# Validation Workflow

```text
Data Import
        ↓
Quality Control
        ↓
Treatment Explanation
        ↓
Driver Attribution
        ↓
Mechanistic Attribution
        ↓
Attribution Stability Assessment
```

---

# Treatment Explanation

## Biological Question

Why does housing temperature alter energy expenditure?

### Treatment Variable

```text
housing_temp
```

### Candidate Mechanisms

```text
FoodInA_QC
BodyMass_Mnz_QC
PedMeters_QC
```

### Interpretation

The treatment explanation workflow identified candidate physiological variables associated with the housing-temperature phenotype and generated attenuation, effect-size, and variance-partitioning metrics.

---

# Driver Attribution

## Biological Question

Which experimental manipulation drives phenotype variation?

### Adjustment Variables

```text
sex
exp.day
```

### Driver Variables

```text
housing_temp
```

### Results

| Variable | Variance Explained (%) |
|----------|----------------------:|
| housing_temp | 100 |

### Attribution Stability

| Analysis | Stability |
|-----------|-----------|
| Driver Attribution | Stable |

### Interpretation

Housing temperature was the only driver variable included in the attribution model and therefore accounted for 100% of the attributed variance.

This result is consistent with the experimental design and serves as a positive-control validation of the driver-attribution framework.

---

# Mechanistic Attribution

## Biological Question

Through which physiological mechanisms is the thermoneutral phenotype expressed?

### Adjustment Variables

```text
sex
exp.day
housing_temp
```

### Mechanism Variables

```text
FoodInA_QC
BodyMass_Mnz_QC
PedMeters_QC
```

### Attribution Stability

| Analysis | Stability |
|-----------|-----------|
| Mechanistic Attribution | Unstable |

### Diagnostics

- Negative Shapley values detected
- Singular submodels detected
- Non-positive total attributed variance

### Interpretation

Mechanistic attribution was unstable because food intake, body mass, activity, and housing temperature were highly correlated.

Variance attribution percentages should not be interpreted for this model.

This result demonstrates the importance of attribution stability assessment when evaluating strongly correlated physiological mediators.

---

# Validation Outcome

✅ Treatment Explanation validated

✅ Driver Attribution validated

✅ Attribution Stability Assessment validated

⚠ Mechanistic Attribution identified instability due to highly correlated mediators

This dataset serves as a positive-control validation for treatment explanation and driver attribution workflows.
