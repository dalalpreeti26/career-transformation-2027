
# =============================================================================
# PROJECT: ONC-201 Demographics Summary
# PROGRAM: 02_demographics_qc.R
# PURPOSE: Independent structural and derivation checks for analysis outputs
#
# Run from Project_01_ONC201_Demographics/ after running the analysis script.
#
# NOTE:
# This is an educational portfolio QC program, not validated
# clinical production QC.
# =============================================================================

library(dplyr)
library(readr)

# -----------------------------------------------------------------------------
# 1. INPUT FILES
# -----------------------------------------------------------------------------

analysis_file <- file.path(
  "output",
  "demographics_analysis_dataset.csv"
)

summary_file <- file.path(
  "output",
  "demographics_summary.csv"
)

if (!file.exists(analysis_file) || !file.exists(summary_file)) {
  stop(
    "Required output files are missing. ",
    "Run scripts/01_demographics_analysis.R first."
  )
}

adsl_like <- read_csv(analysis_file, show_col_types = FALSE)
summary_tbl <- read_csv(summary_file, show_col_types = FALSE)

# -----------------------------------------------------------------------------
# 2. QC 1: SUBJECT-LEVEL UNIQUENESS
# -----------------------------------------------------------------------------

qc_unique_usubjid <- (
  !anyNA(adsl_like$USUBJID) &&
    !anyDuplicated(adsl_like$USUBJID)
)

stopifnot(qc_unique_usubjid)

# -----------------------------------------------------------------------------
# 3. QC 2: REQUIRED VARIABLES
# -----------------------------------------------------------------------------

required_vars <- c(
  "USUBJID",
  "AGE",
  "AGEGR1",
  "SEX",
  "RACE",
  "ETHNIC",
  "ARM",
  "HEIGHTBL",
  "WEIGHTBL",
  "BMIBL"
)

qc_required_vars <- all(
  required_vars %in% names(adsl_like)
)

stopifnot(qc_required_vars)

# -----------------------------------------------------------------------------
# 4. QC 3: BMI DERIVATION
# -----------------------------------------------------------------------------

bmi_expected <- with(
  adsl_like,
  round(WEIGHTBL / (HEIGHTBL / 100)^2, 1)
)

bmi_compare <- (
  is.na(bmi_expected) == is.na(adsl_like$BMIBL) &
    (
      is.na(bmi_expected) |
        bmi_expected == adsl_like$BMIBL
    )
)

qc_bmi <- all(bmi_compare)

stopifnot(qc_bmi)

# -----------------------------------------------------------------------------
# 5. QC 4: AGE GROUP DERIVATION
# -----------------------------------------------------------------------------

age_group_expected <- case_when(
  is.na(adsl_like$AGE) ~ NA_character_,
  adsl_like$AGE < 65 ~ "<65",
  adsl_like$AGE >= 65 ~ ">=65"
)

age_group_compare <- (
  is.na(age_group_expected) == is.na(adsl_like$AGEGR1) &
    (
      is.na(age_group_expected) |
        age_group_expected == adsl_like$AGEGR1
    )
)

qc_age_group <- all(age_group_compare)

stopifnot(qc_age_group)

# -----------------------------------------------------------------------------
# 6. QC 5: SUMMARY STRUCTURE
# -----------------------------------------------------------------------------

required_summary_vars <- c(
  "VARIABLE",
  "STATISTIC"
)

qc_summary_columns <- all(
  required_summary_vars %in% names(summary_tbl)
)

stopifnot(qc_summary_columns)

# Expected variables in the final demographics table.
expected_summary_variables <- c(
  "AGE",
  "AGEGR1",
  "SEX",
  "RACE",
  "ETHNIC",
  "WEIGHTBL",
  "BMIBL"
)

qc_summary_variables <- (
  setequal(
    unique(summary_tbl$VARIABLE),
    expected_summary_variables
  )
)

stopifnot(qc_summary_variables)

# HEIGHTBL is used for BMI derivation but excluded from the final table.
qc_height_excluded <- !("HEIGHTBL" %in% summary_tbl$VARIABLE)

stopifnot(qc_height_excluded)

# -----------------------------------------------------------------------------
# 7. QC 6: POPULATION COUNTS
# -----------------------------------------------------------------------------

message("Analysis records: ", nrow(adsl_like))
message(
  "Distinct subjects: ",
  n_distinct(adsl_like$USUBJID)
)

print(count(adsl_like, ARM))

# -----------------------------------------------------------------------------
# 8. QC RESULTS
# -----------------------------------------------------------------------------

qc_results <- tibble(
  CHECK = c(
    "Unique and non-missing USUBJID",
    "Required analysis variables present",
    "BMI derivation",
    "Age group derivation",
    "Summary key columns present",
    "Expected summary variables present",
    "HEIGHTBL excluded from final summary"
  ),
  RESULT = c(
    qc_unique_usubjid,
    qc_required_vars,
    qc_bmi,
    qc_age_group,
    qc_summary_columns,
    qc_summary_variables,
    qc_height_excluded
  )
)

print(qc_results)

# -----------------------------------------------------------------------------
# 9. FINAL QC STATUS
# -----------------------------------------------------------------------------

if (all(qc_results$RESULT)) {
  message("QC STATUS: ALL CHECKS PASSED")
} else {
  stop("QC STATUS: ONE OR MORE CHECKS FAILED")
}

