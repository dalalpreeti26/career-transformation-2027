# Project 01: ONC-201 Demographics Summary

## Overview
An educational R portfolio project demonstrating a clinical-data workflow: importing source datasets, deriving demographic and baseline variables, restricting the analysis population to randomized subjects, and producing descriptive summaries by treatment arm and overall.

## Objectives
- Import and inspect clinical-style CSV datasets.
- Derive a subject identifier and standardize demographic categories.
- Calculate age at informed consent and derive age groups.
- Identify randomized subjects and derive baseline height, weight, and BMI.
- Summarize continuous and categorical characteristics.
- Apply independent programming and data-quality checks.

## Tools
R; dplyr; readr; tidyr; stringr; lubridate.

## Input datasets
The scripts expect the following files under `data/raw/`:
- `dm.csv` — demographics
- `ic.csv` — informed consent
- `rand.csv` — randomization and assigned treatment
- `vsscr.csv` — screening/baseline vital signs

Do not upload real, confidential, or identifiable clinical data to this public repository. Use synthetic or explicitly authorized data only.

## Run order
1. Review `documentation/derivation_specifications.md`.
2. Place permitted input files in `data/raw/`.
3. Run `scripts/01_demographics_analysis.R`.
4. Run `qc/02_demographics_qc.R`.
5. Review generated outputs in `output/`.

## Outputs
- `output/demographics_summary.csv`
- `output/analysis_dataset.csv`

These outputs are generated when the scripts are run; they are not included as fabricated example results.

## Important assumptions and limitations
This is an educational portfolio exercise, not a validated clinical-trial submission program. The source data structure, date formats, baseline record-selection rules, treatment labels, race coding, and missing-data conventions must be confirmed against the actual study specifications before use.

The example date handling replaces an unknown birth day (`UN`) with day `01` only where the source format and study convention support that approach. This assumption must be documented and approved for the intended analysis.

The code assumes one relevant record per subject in each joined source dataset. If multiple records exist, the appropriate selection rule and join keys (potentially including site) must be established before analysis.
