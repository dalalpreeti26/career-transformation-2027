# =============================================================================
# PROJECT: ONC-201 Demographics Summary
# PROGRAM: 02_demographics_qc.R
# PURPOSE: Independent structural and derivation checks for the analysis output
#
# Run from Project_01_ONC201_Demographics/ after running the analysis script.
# These checks are examples and should be expanded against approved
# specifications and independently programmed expected results.
# =============================================================================

library(dplyr)
library(readr)

analysis_file <- file.path("output", "analysis_dataset.csv")
summary_file <- file.path("output", "demographics_summary.csv")

if (!file.exists(analysis_file) || !file.exists(summary_file)) {
  stop("Run scripts/01_demographics_analysis.R before running this QC script.")
}

adsl_like <- read_csv(analysis_file, show_col_types = FALSE)
summary_tbl <- read_csv(summary_file, show_col_types = FALSE)

# QC 1: Subject-level dataset should have one record per USUBJID.
qc_unique_usubjid <- !anyDuplicated(adsl_like$USUBJID)
stopifnot(qc_unique_usubjid)

# QC 2: Required derived variables should be present.
required_vars <- c(
  "USUBJID", "AGE", "AGEGR1", "ARM",
  "HEIGHTBL", "WEIGHTBL", "BMIBL"
)
stopifnot(all(required_vars %in% names(adsl_like)))

# QC 3: Recalculate BMI independently and compare non-missing values.
bmi_expected <- with(
  adsl_like,
  round(WEIGHTBL / (HEIGHTBL / 100)^2, 1)
)
bmi_compare <- is.na(bmi_expected) == is.na(adsl_like$BMIBL) &
  (is.na(bmi_expected) | bmi_expected == adsl_like$BMIBL)
qc_bmi <- all(bmi_compare)
stopifnot(qc_bmi)

# QC 4: Check age-group consistency for non-missing age.
age_group_expected <- case_when(
  is.na(adsl_like$AGE) ~ NA_character_,
  adsl_like$AGE < 65 ~ "<65",
  adsl_like$AGE >= 65 ~ ">=65"
)
qc_age_group <- all(
  is.na(age_group_expected) == is.na(adsl_like$AGEGR1) &
    (is.na(age_group_expected) | age_group_expected == adsl_like$AGEGR1)
)
stopifnot(qc_age_group)

# QC 5: Check summary output has the expected key columns.
stopifnot(all(c("VARIABLE", "STATISTIC") %in% names(summary_tbl)))

# QC 6: Report key population counts for manual comparison.
message("Analysis records: ", nrow(adsl_like))
message("Distinct subjects: ", n_distinct(adsl_like$USUBJID))
print(count(adsl_like, ARM))

# QC results
qc_results <- tibble::tibble(
  CHECK = c(
    "Unique USUBJID",
    "Required variables present",
    "BMI derivation",
    "Age group derivation",
    "Summary key columns present"
  ),
  RESULT = c(
    qc_unique_usubjid,
    all(required_vars %in% names(adsl_like)),
    qc_bmi,
    qc_age_group,
    all(c("VARIABLE", "STATISTIC") %in% names(summary_tbl))
  )
)

print(qc_results)
