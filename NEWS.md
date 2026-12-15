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
