---
title: "NEWS"
output: html_document
---

# metaboTypeR (development version)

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
