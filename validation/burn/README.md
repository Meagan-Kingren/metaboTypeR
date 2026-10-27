# Burn Validation Dataset

## Study Design

6 Promethion runs collected across multiple months.

Workflow:

1. import_promethion_runs()
2. add_metadata()
3. align_experiment_runs()
4. assign_circadian()
5. merge_circadian()
6. run_qc()
7. explain_outcome()

## Data Integration

Time-series rows: 33,723

Rows with circadian data: 33,013

Merge success rate: 97.9%

## Treatment Variable

injury

## Candidate Mechanisms

- Food_QC
- BodyMass_QC
- PedMeters_QC
- housing_temp

## Variance Partition

| Variable | Percent |
|-----------|---------:|
| housing_temp | 52.3 |
| Food_QC | 33.8 |
| PedMeters_QC | 7.6 |
| BodyMass_QC | 6.3 |
| injury | 0.02 |

## Relative Importance

| Variable | Percent |
|-----------|---------:|
| Food_QC | 62.1 |
| BodyMass_QC | 21.8 |
| PedMeters_QC | 12.3 |
| housing_temp | 3.8 |

## Treatment Attenuation

The injury effect changed by approximately 1% in the fully adjusted model.

## Interpretation

Housing temperature accounted for the largest share of explained variance (52.3%), followed by food intake (33.8%). Activity and body mass contributed smaller proportions of variance. Adjustment for these candidate covariates altered the injury effect by only ~1%, suggesting that burn injury remained a largely independent determinant of energy expenditure.
