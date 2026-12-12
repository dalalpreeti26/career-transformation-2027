
# Project 01: ONC-201 Demographics Summary

## Project Overview

This project demonstrates an end-to-end clinical data processing
and statistical programming workflow using R.

The objective is to transform raw clinical demographic,
informed consent, randomization and screening data into
an analysis-ready subject-level dataset and generate a
descriptive demographics summary by treatment arm and
overall study population.

## Business / Clinical Objective

In clinical trials, demographic characteristics are
summarized to describe the study population.

This project demonstrates how subject-level demographic
information can be cleaned, standardized, derived and
summarized using R.

## Technical Stack

- R
- RStudio
- dplyr
- readr
- tidyr
- stringr
- lubridate

## Data Processing Workflow

1. Import raw clinical datasets.
2. Inspect data structure and completeness.
3. Derive unique subject identifiers (USUBJID).
4. Standardize SEX, RACE and ETHNIC.
5. Derive age at informed consent.
6. Categorize subjects into age groups.
7. Identify randomized subjects.
8. Derive baseline height, weight and BMI.
9. Generate treatment-specific and overall summaries.
10. Perform quality control checks.

## Key R Programming Concepts

- Data import and data type management
- Data transformation using mutate()
- Conditional derivations using case_when()
- Dataset joins using left_join() and inner_join()
- String manipulation
- Date calculations
- Missing value handling
- Grouped descriptive statistics
- Data reshaping using pivot_longer() and pivot_wider()
- Quality control and validation

## Derived Variables

| Variable | Description |
|----------|-------------|
| USUBJID | Unique subject identifier |
| SEX | Standardized sex |
| RACE | Standardized race category |
| ETHNIC | Standardized ethnicity |
| AGE | Age at informed consent |
| AGEGR1 | Age group |
| ARM | Assigned treatment |
| HEIGHTBL | Baseline height in cm |
| WEIGHTBL | Baseline weight in kg |
| BMIBL | Baseline body mass index |

## Statistical Summary

### Continuous Variables
- Number of observations
- Mean and standard deviation
- Median
- Minimum and maximum

### Categorical Variables
- Frequency (n)
- Percentage (%)

## Project Structure

```text
Project_01_ONC201_Demographics/
|
|-- README.md
|-- scripts/
|   |-- 01_demographics_learning.R
|   |-- 02_demographics_analysis.R
|
|-- data/
|-- output/
|-- qc/
|   |-- 03_demographics_qc.R
|
|-- documentation/
    |-- derivation_specifications.md
```

## Learning Outcomes

- Practical understanding of clinical data manipulation.
- Experience working with subject-level clinical datasets.
- Understanding of demographic variable derivations.
- Practical application of descriptive statistics.
- Understanding of clinical programming QC workflows.

## Disclaimer

This is an educational portfolio project.
It is not a validated clinical trial submission program.
All datasets must be synthetic, publicly licensed or
otherwise authorized for redistribution.
