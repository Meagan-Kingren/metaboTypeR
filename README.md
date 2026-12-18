
<!-- README.md is generated from README.Rmd. Please edit that file -->

# metaboTypeR

<!-- badges: start -->
<!-- badges: end -->

Group comparisons and phenotype drivers for Promethion indirect
calorimetry data, as an R package and a Shiny app. Version 0.3.0 (beta).

## Installation

Install from GitHub:

``` r
# install.packages("pak")
pak::pak("Meagan-Kingren/metaboTypeR")
```

or

``` r
remotes::install_github("Meagan-Kingren/metaboTypeR")
```

Launch the app:

``` r
library(metaboTypeR)
launch_metaboTypeR()
```

To try it without your own data, press **Try with example data** on the
**Import & align** tab. The example is simulated and does not come from
real animals.

## Documentation

- **In the app:** the **Guide** tab, and a *How to use this tab* link on
  each tab that opens it at the right section.
- **Worked example in R:**
  `vignette("getting-started", package = "metaboTypeR")` runs every
  analysis on the simulated example (`mt_demo_import()`).
- **Attribution functions in R:**
  `vignette("attribution-workflow", package = "metaboTypeR")`.
- **Function help:** `?mt_import_runs`, `?mt_compare_outcome`,
  `?mt_run_driver_workflow`, `?mt_mediation`, …
- **Problems and suggestions:** [GitHub
  Issues](https://github.com/Meagan-Kingren/metaboTypeR/issues). Do not
  attach unpublished data to a public issue.

The rest of this page explains what each tab of the app does, why it is
there, and how its calculations are done.

## Purpose and overall design

metaboTypeR takes hourly Promethion macro output from several runs and
asks two questions: how do groups differ in energy expenditure (EE) and
related physiology, and what drives those differences. Every app tab
calls documented package functions, so every result can be reproduced in
a script.

<figure>
<img src="man/figures/workflow.png"
alt="metaboTypeR workflow: input files feed Import &amp; align, which feeds the comparison tabs (Outcomes, Rhythms, Trajectories, EE components) and the explanatory tabs (Drivers, Mediation)." />
<figcaption aria-hidden="true">metaboTypeR workflow: input files feed
Import &amp; align, which feeds the comparison tabs (Outcomes, Rhythms,
Trajectories, EE components) and the explanatory tabs (Drivers,
Mediation).</figcaption>
</figure>

The workflow runs in one direction:

1.  **Import & align** joins runs recorded on different dates onto one
    experimental clock, applies QC, and adds metadata, body composition
    and diet.
2.  **Descriptive and comparative tabs** (Outcomes, Rhythms,
    Trajectories, EE components) ask *whether and when* groups differ.
3.  **Explanatory tabs** (Drivers, Mediation) ask *what accounts for*
    the differences.

Three design choices run through every tab:

- **The animal is the unit of replication.** Hourly rows are repeated
  measures, so every model has a random intercept per animal, or works
  on animal means.
- **Run is handled explicitly.** With 3 or more runs, run enters as a
  random effect (or a fixed effect in mediation). The app warns when a
  factor is constant within runs and so confounded with run.
- **Body size is adjusted by ANCOVA**, not by dividing by mass. Lean
  mass from DEXA is the default covariate for EE outcomes, with a test
  of equal slopes across groups.

## Import & align

**Why it exists.** Promethion studies are often run as several cohorts
on different dates and systems. Clock time cannot be compared across
runs, and each file’s QC needs to be the same. This tab puts every run
on one experimental clock and produces one analysis-ready dataset.

**Inputs.** Hourly macro output (one file per run, required); a
start-time table; animal metadata (groups, `subject.id`); DEXA or
EchoMRI body composition; diet energy density; and optionally the
macro’s 12-hour circadian summary.

**Calculations.**

- **Alignment.** Each run’s start time becomes hour 0. Experimental
  minute, hour and day are counted from it, and circadian days are
  renumbered from the same start. Rows outside the chosen window
  (e.g. hours 0 to 336) are dropped.
- **Light/dark phases.** Each hour is assigned to the light or dark
  phase from the light schedule. Day N is the dark phase and N.5 the
  following light phase, matching the macro’s circadian file.
- **QC.** Each step is logged with the number of values changed.
  Defaults: RER kept within 0.6 to 1.2; single food or water events
  above 1 g removed; body mass readings of zero, above 50 g, or more
  than 5% from the animal’s local running median removed; movement
  events outside 0.1 to 200 m (pedestrian) or 0.15 to 300 m (all
  movement) per bin removed. Cumulative food and water counters are
  repaired at resets and converted to per-bin events.
- **Exclusions.** Whole groups or single animals can be dropped before
  anything is calculated.
- **Body composition.** Two-row-header exports (e.g. `Lean (g)` above
  `Pre`/`Post`) are read into single names. The app picks lean and fat
  mass in grams at the baseline scan, skips % columns, and matches the
  ID column to the animals automatically.
- **Diet.** Either one kcal/g for all animals or one per group. It is
  stored per animal so intake can be converted to energy.
- **Circadian summary.** When supplied, it adds the macro’s REE, basal
  EE, AEE and TEE, plus a per-run table of agreement with the hourly
  data.

**Output.** The notes report how many animals matched each file, the QC
log, and an alignment plot. The plot is the check that start times are
right: with correct start times, every run’s daily rhythm lines up.

## Outcomes

**Why it exists.** This is the primary group comparison: does an outcome
differ between groups, accounting for repeated days, run and body size?
It covers energy expenditure (hourly EE, TEE, and from the circadian
file REE, basal EE and AEE), RER, water vapour loss, feeding and
drinking (amounts and bouts), movement, sleep, body mass, and with a
diet energy intake and balance.

**Summaries.** Hourly data are collapsed to one value per animal, day
and phase (`mt_phase_table()`). Amounts (food, water, distance, TEE) are
summed over the phase; rates (hourly EE, RER) are averaged;
circadian-file values are taken as given. Phases with fewer than 10
hours are dropped. A daily table (`mt_daily_table()`) combines the two
phases of each day.

**Energy definitions** (from the macro’s circadian file):

| Measure  | Macro column | Meaning in the app |
|----------|--------------|--------------------|
| REE      | `QR_EE_30`   | Resting EE         |
| Basal EE | `R_EE_30`    | Basal EE           |
| AEE      | `QA_EE_15`   | Active EE          |
| TEE      | `Tot_EE`     | Total EE per phase |

**Model** (`mt_compare_outcome()`): a linear mixed model fitted with
lme4, using sum-to-zero contrasts.

``` math
y = \text{groups} \times \text{phase} + f(\text{day}) + \beta\,(\text{covariate} - \overline{\text{covariate}}) + u_{\text{animal}} + v_{\text{run}} + \varepsilon
```

- **Day** enters as a centred linear trend, as a factor, or not at all.
- **Covariates** are centred at their mean, so estimated means are at
  the average lean mass. The default for EE outcomes is DEXA lean mass,
  then hourly body mass, then metadata body mass; none for RER.
- **Random effects:** an intercept per animal, plus an intercept per run
  when there are 3 or more runs.
- **Tests:** type III ANOVA with Satterthwaite degrees of freedom
  (lmerTest); estimated marginal means with 95% CIs at the mean
  covariate and mean day (emmeans); Tukey-adjusted pairwise contrasts.
- **Equal-slopes check:** a second model adds group × covariate terms.
  If p \< 0.05, the groups scale differently with the covariate, and
  comparisons should be stated at a given covariate value.

**Early vs late windows** (`mt_compare_windows()`): the same model with
window (e.g. acute days 1 to 3, chronic days 7 to 13) as a within-animal
factor. Group differences are estimated within each window, and the
group × window term tests whether the effect changes over time.

## Rhythms

**Why it exists.** Injury, temperature and diet can change *when* energy
is spent without changing the daily total. Shifts in timing, amplitude
or fragmentation are missed by daily means, so this tab describes each
animal’s 24-hour pattern.

**Per animal and day: cosinor fit.** For one hourly variable, a 24-hour
cosine is fitted by least squares to each animal-day with at least 20
hourly values, with t in hours after lights-on:

``` math
y(t) = M + b\cos\left(\frac{2\pi t}{24}\right) + c\sin\left(\frac{2\pi t}{24}\right) + \varepsilon
```

- **MESOR** = M, the rhythm-adjusted mean.
- **Amplitude** = √(b² + c²), half the peak-to-trough range; **relative
  amplitude** = amplitude / MESOR.
- **Acrophase** = the time of the fitted peak, in hours after lights-on.
  Values are unwrapped around the overall circular mean peak, so times
  either side of midnight can be averaged and modelled.
- **Rhythm R²** = the share of the day’s hourly variation explained by
  the cosine.
- **Dark/light ratio** and **dark share** = dark-phase mean over
  light-phase mean, and the dark phase’s share of the daily total.

**Per animal, over several days: nonparametric stability** (Van Someren
et al., 1999), from animals with enough complete days:

- **Interdaily stability (IS):** variance of the average 24-hour profile
  relative to total variance. It runs 0 to 1, higher when days repeat
  closely.
- **Intradaily variability (IV):** mean squared hour-to-hour change
  relative to total variance. It runs about 0 to 2, higher when the
  rhythm is fragmented.

**Comparisons.** Rhythm metrics are compared between groups with the
same mixed model as Outcomes. They can also be followed over days in
Trajectories. The 24-hour profile plot shows each group’s mean by hour,
with the dark phase shaded.

## Trajectories

**Why it exists.** A treatment effect averaged over the study can hide
an acute response followed by recovery, or a gradual divergence. This
tab models how an outcome or rhythm metric changes across days, and on
which days groups differ.

**Model** (`mt_compare_trajectory()`):

``` math
y = \text{groups} \times f(\text{day}) + \beta\,(\text{covariate} - \overline{\text{covariate}}) + (1 + \text{day} \mid \text{animal}) + (1 \mid \text{run}) + \varepsilon
```

- **f(day)** is a natural cubic spline (3 df by default), which can
  follow an acute change and recovery; or each day as a factor; or a
  straight line.
- **Random effects:** an intercept and a day slope per animal; run as
  above.
- **Scale:** raw values, change from a reference day, or % change from
  it. The reference day is computed per animal and then left out of the
  model.
- **Tests:** the group × time term (type III, Satterthwaite) tests
  whether trajectories differ in shape. Estimated means for every group
  and day give day-by-day differences: the first factor within the
  others, or all pairs. These are Tukey-adjusted within each day and
  comparison set.
- **Divergent days:** the days on which the difference reaches p \< 0.05
  are listed, to show where groups part.

## Model validity: body size, run and equal slopes

These checks are built into the Outcomes, Trajectories, EE components
and Drivers models rather than being a separate tab. They were added
because they are the commonest reasons calorimetry comparisons go wrong.

**Body size by ANCOVA, not ratios.** Dividing EE by body mass assumes EE
is proportional to mass with a zero intercept. That rarely holds, and it
can create or hide group differences. The models instead include lean
mass (and optionally fat mass) as covariates, centred at the sample
mean, in line with published guidance for mouse energy expenditure
(Tschöp et al., 2012). The default order is DEXA lean mass at baseline,
then mean hourly body mass, then metadata body mass.

**Equal slopes.** ANCOVA compares groups at a common covariate value,
which is only meaningful if the EE–lean mass slope is similar across
groups. A second model adds group × covariate terms. The app reports
that test, and when p \< 0.05 it advises stating comparisons at a given
lean mass.

**Run.** Cohorts measured on different dates differ in ways unrelated to
treatment. With 3 or more runs, run is a random intercept; with 2 it is
left out, with a note. The app also checks the design: if every run
contains only one level of a factor (e.g. one housing temperature per
run), that factor is confounded with run, and the notes say so.

**Fit problems.** Singular fits and convergence warnings are reported in
the notes. Where a random-effect structure cannot be estimated, the
Drivers workflow falls back to a simpler one, and reports which
structure it used.

## EE components

**Why it exists.** A change in TEE can come from resting metabolism,
activity, the cost of digesting food, or keeping warm. These need
different explanations, so this tab splits EE into parts and checks the
intake data against body mass.

**Decomposition** (`mt_ee_decomposition()`). Each animal’s hourly EE is
regressed on its activity and its recent food intake:

``` math
\text{EE}_h = \text{REE} + a\,\text{activity}_h + f \sum_{k=0}^{L-1} \text{food}_{h-k} + \varepsilon_h
```

- The **intercept** estimates resting EE from the data, rather than from
  the macro’s quietest 30 minutes.
- **a** is the activity cost (kcal per metre).
- **f × L** is the thermic effect of food (kcal per gram), with a food
  window of L = 2 hours by default.
- Each part’s share of total EE is reported.
- The model is fitted once per animal over the chosen days (more
  stable), or per animal and day (to follow change). The results are
  then compared between groups with the Outcomes or Trajectories model,
  with mean hourly body mass as the default covariate.
- Activity and feeding happen in the same hours, so the food term is
  imprecise at hourly resolution. Group comparisons are more reliable
  than single-animal values.

**Thermoregulatory cost** (`mt_thermoregulatory_cost()`). This is the
extra EE at the cooler housing temperature: the difference in estimated
means, cooler minus warmer (thermoneutral), within each level of the
other factors and each phase. It comes from the Outcomes model, with its
95% CI and p, and is also given as a % of EE at the warmer temperature.
When each run had one temperature, housing is confounded with run and
the app says so.

**Energy intake and balance.** With a diet set, energy intake = QC’d
food intake (g) × the diet’s metabolizable energy (kcal/g), and energy
balance = intake − TEE, per phase and day.

**Energy balance check** (`mt_energy_balance_check()`). Across animals,
mean daily body-mass change (g/day) is regressed on mean daily energy
balance (kcal/day). Tissue gain is expected at roughly 0.1 to 0.15 g per
kcal (about 7 to 10 kcal per gram). A slope near zero or negative points
to intake measured wrongly (e.g. spilled food), a wrong kcal/g, or
body-mass drift.

## Drivers and Driver results

**Why it exists.** Group comparisons say *that* EE differs; they do not
say how much of the variation each experimental factor or physiological
process accounts for. This tab apportions the explained variance in an
hourly outcome (usually EE) among candidate variables. The question it
answers is “what drives this phenotype?”

**Nested steps.** Variables are entered in three ordered blocks:

1.  **Adjustment** (e.g. sex, day, lean or body mass): taken as given,
    in every model, and given no share.
2.  **Experimental drivers** (e.g. injury, housing temperature, diet,
    treatment): what the experiment manipulated.
3.  **Physiological mechanisms** (e.g. food intake, activity, water):
    measured processes, attributed after adjustment *and* the drivers,
    so they explain variation beyond the experimental design.

**Model.** Each subset is an lme4 mixed model of the hourly outcome with
the step’s variables as fixed effects and, by default, a random
intercept and day slope per animal, (1 + day \| animal). Run can be
added as a random intercept. Marginal R² does not depend on the units of
the predictors, so they are entered as measured.

**Attribution: exact conditional Shapley values on marginal R².** For a
step with p variables, every one of the 2^p subset models is fitted on a
common complete-case dataset. The value of a subset S is its Nakagawa
marginal R² (variance explained by fixed effects), relative to the model
of the earlier steps alone. Each variable’s share is its average
marginal contribution over all orders of entry:

``` math
\phi_j = \sum_{S \subseteq P \setminus \{j\}} \frac{|S|!\,(p-|S|-1)!}{p!}\left[R^2_m(S \cup \{j\}) - R^2_m(S)\right]
```

The shares sum exactly to the step’s gain in R². When a variance
component is estimated as zero, marginal R² is recomputed with zero
tolerance so the value is still defined.

**Reported quantities.**

- **R² ladder:** marginal R² after each step, and the gain per step.
- **Shares:** each φ as % of its step’s gain, and as % of the variance
  left after adjustment, φ / (1 − R² of the adjustment model).
- **Effect sizes** (`mt_driver_effects()`): from a model with all
  drivers and adjustments, the estimated difference of each treatment
  level against its control level (emmeans, treatment-vs-control), with
  95% CI and p, in outcome units. Hourly rates are also shown × 24 per
  day.

**Options.**

- **Interactions** between any two drivers or adjustment variables (e.g.
  injury × housing, diet × injury). Each becomes a sum-coded product
  column and is ranked as its own driver.
- **Split by a factor:** the whole workflow is run separately within
  each level (e.g. within each housing temperature).
- **Time windows:** the workflow is run separately in each window (e.g.
  acute vs chronic).
- **Within vs between animals** (`mt_within_between()`): each mechanism
  is split into the animal’s mean (between) and the hourly deviation
  from it (within). This separates “animals that eat more spend more”
  from “an animal spends more in hours when it eats”.
- **Bootstrap intervals:** animals are resampled with replacement, every
  model is refitted, and 2.5th and 97.5th percentile intervals are given
  for each Shapley R² and both kinds of share. The hosted beta caps this
  at 50 resamples.

**Reading the shares.** A share measures how much variation a variable
accounts for, not whether its effect is real or large. A factor with a
large effect, such as housing temperature, can take nearly all of the
explained variance while another, such as injury, has a smaller but
significant effect. The app flags when one driver dominates and suggests
moving it to adjustment or splitting by its levels.

## Mediation

**Why it exists.** Drivers shows how variance is shared; mediation asks
a directed question. How much of a treatment’s effect on EE travels with
a measured change, such as lower activity or higher food intake, and how
much remains?

**Data.** Each animal contributes one value per variable: its mean over
the selected days (and phase, or both phases averaged). Working on
animal means makes the animal the unit and avoids treating hours as
independent.

**Model** (`mt_mediation()`): product of coefficients with linear
models. Treatment levels are compared with the control level using
treatment coding. Every model adjusts for the other experimental
factors, any covariates (e.g. lean mass), and run as a fixed effect when
there are 3 or more runs.

``` math
M_k = \alpha_k + a_k T + \text{adj} + e_k \qquad Y = \gamma + c' T + \sum_k b_k M_k + \text{adj} + e \qquad Y = \gamma_0 + c\,T + \text{adj} + e_0
```

- **Total effect** = c; **direct effect** = c′; **indirect effect**
  through mediator k = a_k × b_k.
- The proportion of the total carried by each path is also reported.
- **Intervals:** animals are resampled within their treatment × factor
  cells, all models are refitted, and percentile intervals are given (up
  to 2000 resamples; capped on the hosted beta).
- **Windows and subgroups:** estimated separately in each window (e.g.
  acute and chronic) or within each level of a factor.

**Early vs late** (`mt_compare_windows()`): the window model described
under Outcomes, shown here next to mediation so effects and paths can be
read by period.

**Within vs between** (`mt_within_between()`): the same split as in
Drivers, available for mechanism variables.

**Assumptions.** Mediation describes how an effect is shared; it is not
proof of mechanism. It assumes no unmeasured variable drives both
mediator and outcome, and that treatment does not change how the
mediator relates to the outcome. When the total effect is small, the
proportions are unstable, so the kcal estimates and their intervals
should be reported rather than the shares.

## Interface and reproducibility features

These features do not change any calculation. They were added so results
can be checked, traced to individual animals, and reproduced.

| Feature                                                                        | Why it was included                                                                             |
|--------------------------------------------------------------------------------|-------------------------------------------------------------------------------------------------|
| Hover tooltips with animal ID, cage, group and value; “Show each animal” lines | Outliers can be traced to a specific animal and cage before deciding on exclusion               |
| Settings cleared when changed                                                  | The result on screen always matches the sidebar, so screenshots and exports are not mislabelled |
| CSV downloads of every table, including Shapley shares and effect sizes        | Numbers in figures and text can be checked and re-plotted                                       |
| A package function behind every tab (listed in the Guide)                      | Any app result can be rerun in a script, with the same code                                     |
| Guide tab, per-tab “How to use this tab” links, getting-started vignette       | Users can learn the methods without separate documentation                                      |
| Simulated example data (`mt_demo_files()`)                                     | The app can be tested without sharing unpublished data                                          |
| Dark and light themes                                                          | Readability; plots follow the theme                                                             |
| Feedback link to GitHub Issues                                                 | Testing by other labs                                                                           |

## Software and limitations

metaboTypeR is built on R with lme4 (mixed models), lmerTest
(Satterthwaite tests), emmeans (estimated means and contrasts),
performance (Nakagawa R²), splines (natural splines), and shiny and
bslib (app).

Limitations:

- Hourly bins limit how well the EE decomposition separates activity
  from the thermic effect of food.
- REE, basal EE and AEE are the macro’s definitions; the app does not
  recompute them from raw data.
- Shapley shares depend on which variables are entered and on how much
  each varies in the design.
- Mediation on animal means has limited power with few animals per
  group.

## References

- Tschöp MH, Speakman JR, Arch JRS, et al. (2012). A guide to analysis
  of mouse energy metabolism. *Nature Methods* 9, 57–63.
- Van Someren EJW, Swaab DF, Colenda CC, et al. (1999). Bright light
  therapy: improved sensitivity to its effects on rest-activity rhythms
  in Alzheimer patients by application of nonparametric methods.
  *Chronobiology International* 16, 505–518.

## License

MIT License
