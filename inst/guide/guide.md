# metaboTypeR guide

metaboTypeR turns Promethion indirect calorimetry output into group comparisons and asks what drives an energy-expenditure phenotype. It aligns runs recorded on different dates, applies QC, and compares energy expenditure (EE), RER, water loss, feeding, drinking, movement and body mass between groups, with lean-mass ANCOVA and run as a random effect. Every tab calls a documented R function, so any result can be reproduced in a script (see *Using the R package*).

## Getting started {#getting-started}

The fastest way in is the example data: on **1. Import & align**, press **Try with example data**, then **Use this data**, and every tab works. The example is simulated (4 runs, 24 mice, sham vs burn at room temperature and thermoneutrality, DEXA lean mass, a 3.8 kcal/g diet); it does not come from real animals. **Example files** downloads the same files to practise uploading.

Work through the tabs in order: import and align your runs once, press **Use this data**, then use any analysis tab. Each analysis tab has a sidebar of settings, a button that fits the model, and download buttons. Changing a setting clears the old result, so what you see always matches the sidebar.

1. **Your files**: macro output (required), start times, metadata, DEXA or EchoMRI, diet, circadian summary.
2. **1. Import & align**: align, QC and join them.
3. **2. Data**: use the imported data (or load data that is already aligned).
4. **Analysis tabs**, in any order: Outcomes, Rhythms, Trajectories, EE components, Drivers and Driver results, Mediation.

## Preparing your files {#files}

Only the macro output files are required. All files are .csv; column names are picked up automatically where possible, and you can change each choice.

| File | One row per | What it must contain | What it adds |
| --- | --- | --- | --- |
| Macro output (hourly), one file per run (required) | Animal × hour | A timestamp column (e.g. `DateTime`), an animal/cage column (e.g. `Animal`), and the macro's measures (`kcal_hr_M`, `RER_M`, `VO2_M`, `FoodInA_M`, `WaterInA_M`, `PedMeters_M`, `BodyMass_Mnz`, ...) | Everything hourly |
| Start-time table (optional) | Run | `run_id` or `file`, and `start_time` (e.g. `2023-06-27 07:30`) | Hour 0 for each run |
| Metadata (recommended) | Animal | The animal column, `subject.id`, group columns (e.g. `injury`, `housing_temp`, `sex`), optional `body.mass` | Groups, exclusions, covariates |
| DEXA or EchoMRI (optional) | Animal | An ID matching `Animal` or `subject.id`; lean and fat mass in grams. Two header rows (`Lean (g)` over `Pre` / `Post`) are fine | Lean mass for ANCOVA |
| Circadian summary (optional) | Animal × light/dark phase | Animal ID, day (Day N = dark, N.5 = light) and the macro's EE columns | REE (`QR_EE_30`), basal EE (`R_EE_30`), AEE (`QA_EE_15`), TEE (`Tot_EE`) |

**Diet** is set on the Import tab: one diet for all animals (its kcal/g), or a kcal/g per group. Use the metabolizable energy from the diet's data sheet. The diet adds energy intake and energy balance.

IDs must match across files: the macro files' animal column, the metadata's animal column, and the DEXA ID (cage label or `subject.id`). After import, the notes say how many animals matched each file.

## Import, align and QC {#import}

Each run's start time becomes hour 0, so experimental minute, hour and day are counted from it and runs recorded on different dates line up. Circadian days are renumbered from the same start time.

1. **Upload the macro files**, one per run, and check the **animal (cage) column**.
2. **Set each run's start time** and timestamp column in the runs table, or upload a start-time table.
3. **Time window**: hours from the start to keep (e.g. 0 to 336 for 14 days).
4. **Metadata**: upload it and pick the column that matches the animal column.
5. **Body composition (DEXA)**: the app picks the ID column and lean and fat mass in grams at the baseline ("Pre") scan.
6. **Diet**: one diet, or a kcal/g per group.
7. **Circadian summary** (optional): adds REE, basal EE, AEE and TEE, and a table of agreement with the hourly data per run.
8. **Exclusions**: drop whole groups or single animals.
9. **QC**: RER limits, the largest believable food or water per bin, body-mass limits and jumps. Every QC step is logged.
10. Press **Align and QC**, read the notes, then press **Use this data**.

**Check the alignment plot before analysing**: with the right start times, every run's daily rhythm lines up. Colour it by animal and point at a line to find an animal that misbehaves.

**2. Data** is for data that is already aligned and QC'd (one row per animal and hour, .csv or .rds). Set the animal, group, day and hour columns and the light schedule.

## Outcomes {#outcomes}

Compares one outcome between groups with a mixed model: group factors as fixed effects, each animal as a random effect, and run as a random effect with 3 or more runs.

- **Outcome**: energy expenditure (hourly EE, TEE, and with a circadian file REE, basal EE, AEE), RER, water loss, feeding, drinking, movement, body mass, and with a diet energy intake and balance.
- **Per phase or per day**: per phase keeps light and dark separate; per day sums or averages the whole day. Partial phases (under 10 hours) are left out.
- **Adjust for (ANCOVA)**: for outcomes that scale with body size the default is DEXA lean mass, then hourly body mass, then metadata body mass. Choose *None* for RER.
- **Model options**: day as a linear trend, each day separately, or left out; run as a random effect.
- **Early vs late**: also compare two windows (e.g. acute and chronic) in one model, with a factor × window test.

Results: the model summary, a type III ANOVA table (Satterthwaite), estimated means with 95% intervals, pairwise differences, the **equal-slopes check** (p < 0.05: groups differ in how the outcome scales with the covariate, so compare at a stated covariate value), and notes on fit warnings and factors confounded with run.

Point at a dot or line in a plot to see the animal's ID, cage, group and value; tick **Show each animal** on the over-time plot to draw every animal.

## Rhythms {#rhythms}

Describes each animal's 24-hour pattern, day by day: MESOR (rhythm-adjusted mean), amplitude and relative amplitude, acrophase (peak time, hours after lights-on), rhythm R², dark/light ratio and dark share, and, one value per animal, interdaily stability (IS, how alike the days are) and intradaily variability (IV, how fragmented). A day needs 20 hours of data. The 24-hour profile shows each group's mean by hour, dark phase shaded.

## Trajectories {#trajectories}

Models how an outcome or rhythm metric changes across days and where groups part. Show raw values, the change from a reference day, or the % change. The day term is a smooth curve (spline, 3 df by default), each day separately, or a straight line. Results give the group × day test and day-by-day comparisons: the first factor within the others, or all pairs of groups.

## EE components {#ee}

- **Decomposition**: each animal's hourly EE regressed on activity and recent food intake. Intercept = **resting EE**, slopes = **activity cost** (kcal per metre) and **thermic effect of food** (kcal per gram), plus each part's share of EE. Fit per animal (stable) or per animal and day (to follow change). Activity and feeding overlap in time, so the food term is imprecise.
- **Thermoregulatory cost**: extra EE at the cooler housing temperature, cooler minus warmer, in kcal and %. If each run had one temperature, housing is confounded with run.
- **Energy balance** (needs a diet): each animal's mean daily balance against its body-mass trend. Stored as fat, a surplus gives about 0.1 g per kcal; a slope near zero points to intake counted wrongly (spilled food), a wrong kcal/g or drift.

## Drivers {#drivers}

Shares the variance explained in an hourly outcome (usually EE) among variables, in nested steps, with Shapley values:

1. **Adjust for**: variables taken as given (sex, day, body or lean mass); no share.
2. **Experimental drivers**: what the experiment changed (injury, housing, diet, treatment).
3. **Physiological mechanisms**: measured behaviour and physiology (food, activity, water), adjusted for the drivers too.

Options: **interactions** between any two drivers or adjustment variables (ranked as their own driver); **run** as a random effect; **analyse separately within each level** of a factor; **time windows**; **within vs between animals** for mechanisms; **bootstrap** intervals (slow: every model is refitted per resample).

**Driver results** give a summary, the R² gained per step, each step's shares, **effect sizes** (difference in outcome units with 95% CI, and per day for hourly rates) and each share as a % of the step's gain and of the variance left after adjustment.

**Shares are not effect sizes.** A share says how much variation a variable accounts for, not whether its effect is real: a factor with a large effect (such as housing temperature) can take almost all of it while another (such as injury) has a smaller, significant effect. To rank drivers beyond that factor, move it to *Adjust for* or analyse within its levels.

## Mediation {#mediation}

Splits a treatment's effect on an outcome into the part that goes along with each mediator (indirect = a × b) and the part that remains (direct); total = direct + indirect. Each animal contributes its mean over the selected days; other factors, a covariate and run are adjusted for; intervals come from resampling animals within groups. Choose the outcome, phase, treatment (compared with its control level), mediators, adjustments, an optional subgroup factor and one period or two windows.

Mediation describes how an effect is shared, not proof of mechanism: it assumes nothing unmeasured drives both mediator and outcome. When the total effect is small, read the kcal values and intervals rather than the shares.

## Using the R package {#package}

| Tab | Function(s) |
| --- | --- |
| Import & align | `mt_import_runs()`, `mt_read_body_composition()`, `mt_add_diet()`, `mt_add_body_composition()` |
| Outcomes | `mt_phase_table()`, `mt_daily_table()`, `mt_compare_outcome()`, `mt_compare_windows()` |
| Rhythms | `mt_rhythm_table()`, `mt_daily_profile()` |
| Trajectories | `mt_compare_trajectory()` |
| EE components | `mt_ee_decomposition()`, `mt_thermoregulatory_cost()`, `mt_energy_balance_check()` |
| Drivers | `mt_run_driver_workflow()`, `mt_driver_effects()`, `mt_add_interactions()`, `mt_within_between()` |
| Mediation | `mt_mediation()` |
| Example data | `mt_demo_files()`, `mt_demo_import()` |

A worked example: `vignette("getting-started", package = "metaboTypeR")`.

## Troubleshooting {#troubleshooting}

| What you see | What to do |
| --- | --- |
| Runs' rhythms do not line up on the alignment plot | Check each run's start time and timestamp column |
| Animals "without metadata" or "without DEXA" | Pick the ID column that matches (cage label or `subject.id`) |
| No energy intake or balance | Set the diet's kcal/g on Import & align |
| No REE, AEE or TEE (circadian) | Upload the macro's 12 h circadian summary |
| "Run is not used as a random effect" | Expected with fewer than 3 runs |
| Equal-slopes check p < 0.05 | Compare at a stated covariate value, or analyse within groups |
| A long wait on Drivers | Reduce variables, windows or bootstrap resamples |

Report problems with the **Report a problem** link (beta) or on the package's GitHub issues page: the tab, your settings, what you expected and what happened, and a screenshot. Do not attach unpublished data to a public issue.
