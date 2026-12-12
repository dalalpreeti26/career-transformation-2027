# =============================================================================
# PROJECT: ONC-201 Demographics Summary
# PROGRAM: 01_demographics_analysis.R
# AUTHOR: Preeti Dalal
# PURPOSE: Educational clinical-style demographic data processing and summary
#
# INPUTS (expected under data/raw/):
#   dm.csv, ic.csv, rand.csv, vsscr.csv
#
# OUTPUTS:
#   output/analysis_dataset.csv
#   output/demographics_summary.csv
#
# IMPORTANT:
# This is an educational example, not a validated submission program.
# Confirm source specifications, date conventions, join keys, baseline
# selection rules, and missing-data handling before any real study use.
# =============================================================================

# 1. PACKAGES -----------------------------------------------------------------
required_packages <- c("dplyr", "readr", "tidyr", "stringr", "lubridate")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Install the following packages before running: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(lubridate)

# 2. PROJECT PATHS ------------------------------------------------------------
# This script assumes it is run from the project folder
# Project_01_ONC201_Demographics/.
input_dir <- file.path("data", "raw")
output_dir <- "output"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# 3. IMPORT SOURCE DATA --------------------------------------------------------
# Import identifiers as character to preserve leading zeros and formatting.
raw_dm <- read_csv(
  file.path(input_dir, "dm.csv"),
  col_types = cols(Subject = col_character(), SiteNumber = col_character()),
  show_col_types = FALSE
)

raw_ic <- read_csv(
  file.path(input_dir, "ic.csv"),
  col_types = cols(Subject = col_character(), SiteNumber = col_character()),
  show_col_types = FALSE
)

raw_rand <- read_csv(
  file.path(input_dir, "rand.csv"),
  col_types = cols(Subject = col_character(), SiteNumber = col_character()),
  show_col_types = FALSE
)

raw_scr <- read_csv(
  file.path(input_dir, "vsscr.csv"),
  col_types = cols(Subject = col_character(), SiteNumber = col_character()),
  show_col_types = FALSE
)

# 4. BASIC SOURCE DATA REVIEW --------------------------------------------------
message("Demographics rows: ", nrow(raw_dm))
message("Distinct demographic subjects: ", n_distinct(raw_dm$Subject))
print(glimpse(raw_dm))
print(colSums(is.na(raw_dm)))

# 5. DEMOGRAPHIC DERIVATIONS ---------------------------------------------------
# USUBJID uniquely identifies a subject within the study.
dm1 <- raw_dm |>
  mutate(
    StudyId = "ONC-201",
    USUBJID = paste(StudyId, SiteNumber, Subject, sep = "-")
  )

# Standardize sex. Preserve unexpected values for review rather than
# silently converting them to missing.
dm2 <- dm1 |>
  mutate(
    SEX = case_when(
      SEX == "Female" ~ "F",
      SEX == "Male" ~ "M",
      TRUE ~ as.character(SEX)
    )
  )

# Standardize ethnicity text.
dm3 <- dm2 |>
  mutate(ETHNIC = str_to_upper(as.character(ETHNIC)))

# Derive race only when the race indicators are complete.
# This prevents missing indicator values from being treated as zero.
race_flags <- c(
  "RACEAIAN", "RACEASIA", "RACEBLK",
  "RACENHPI", "RACEWHT", "RACENR"
)

missing_race_columns <- setdiff(race_flags, names(dm3))
if (length(missing_race_columns) > 0) {
  stop("Missing race indicator columns: ",
       paste(missing_race_columns, collapse = ", "))
}

dm4 <- dm3 |>
  mutate(
    race_flags_complete = if_all(all_of(race_flags), ~ !is.na(.x)),
    NRACE = if_else(
      race_flags_complete,
      RACEAIAN + RACEASIA + RACEBLK + RACENHPI + RACEWHT + RACENR,
      NA_real_
    ),
    RACE = case_when(
      !race_flags_complete ~ NA_character_,
      NRACE > 1 ~ "MULTIPLE",
      RACEAIAN == 1 ~ "AMERICAN INDIAN OR ALASKA NATIVE",
      RACEASIA == 1 ~ "ASIAN",
      RACEBLK == 1 ~ "BLACK OR AFRICAN AMERICAN",
      RACENHPI == 1 ~ "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER",
      RACEWHT == 1 ~ "WHITE",
      RACENR == 1 ~ "NOT REPORTED",
      NRACE == 0 ~ NA_character_,
      TRUE ~ NA_character_
    )
  )

dm5 <- dm4 |>
  select(USUBJID, Subject, SiteNumber, SEX, RACE, ETHNIC, BRTHDAT)

# 6. AGE AT INFORMED CONSENT ---------------------------------------------------
# Assumption: BRTHDAT may contain a day placeholder such as UN-MMM-YYYY.
# Replacing UN with 01 is an imputation convention and must be confirmed
# against the study specification before use.
dm6 <- dm5 |>
  left_join(
    raw_ic |> select(Subject, DSSTDAT),
    by = "Subject"
  ) |>
  mutate(
    BRTHDT = dmy(str_replace(BRTHDAT, "^UN", "01")),
    ICDT = dmy(DSSTDAT),
    AGE = if_else(
      !is.na(BRTHDT) & !is.na(ICDT) & ICDT >= BRTHDT,
      floor(time_length(interval(BRTHDT, ICDT), "years")),
      NA_real_
    ),
    AGEGR1 = case_when(
      is.na(AGE) ~ NA_character_,
      AGE < 65 ~ "<65",
      AGE >= 65 ~ ">=65"
    )
  )

# 7. RANDOMIZED ANALYSIS POPULATION -------------------------------------------
# Confirm Subject is an appropriate join key and that randomization records
# are unique at the intended key level before using this join.
if (anyDuplicated(raw_rand$Subject)) {
  warning("raw_rand contains duplicate Subject values; review join cardinality.")
}

dm7 <- dm6 |>
  inner_join(
    raw_rand |> select(Subject, TRTASGN_STD),
    by = "Subject"
  )

# 8. BASELINE HEIGHT, WEIGHT AND BMI ------------------------------------------
# Confirm that raw_scr contains the intended baseline record per subject.
if (anyDuplicated(raw_scr$Subject)) {
  warning("raw_scr contains duplicate Subject values; select the correct baseline record.")
}

dm8 <- dm7 |>
  left_join(
    raw_scr |>
      select(Subject, HEIGHT, HEIGHT_UN, WEIGHT, WEIGHT_UN),
    by = "Subject"
  ) |>
  mutate(
    ARM = TRTASGN_STD,
    HEIGHTBL = case_when(
      is.na(HEIGHT) ~ NA_real_,
      HEIGHT_UN == "in" ~ round(HEIGHT * 2.54, 1),
      HEIGHT_UN == "cm" ~ round(HEIGHT, 1),
      TRUE ~ NA_real_
    ),
    WEIGHTBL = case_when(
      is.na(WEIGHT) ~ NA_real_,
      WEIGHT_UN == "LB" ~ round(WEIGHT / 2.2046, 1),
      WEIGHT_UN == "KG" ~ round(WEIGHT, 1),
      TRUE ~ NA_real_
    ),
    BMIBL = if_else(
      !is.na(HEIGHTBL) & HEIGHTBL > 0 & !is.na(WEIGHTBL),
      round(WEIGHTBL / (HEIGHTBL / 100)^2, 1),
      NA_real_
    )
  )

# Save the subject-level analysis dataset.
write_csv(dm8, file.path(output_dir, "analysis_dataset.csv"))

# 9. ADD OVERALL POPULATION ----------------------------------------------------
dm8_total <- dm8 |>
  mutate(ARM = "TOTAL")

both <- bind_rows(dm8, dm8_total)

# Treatment group population counts.
big_n <- both |>
  count(ARM, name = "N")

# 10. CONTINUOUS VARIABLE SUMMARIES --------------------------------------------
# N is variable-specific and counts non-missing observations.
cont <- both |>
  pivot_longer(
    cols = c(AGE, WEIGHTBL, BMIBL),
    names_to = "VARIABLE",
    values_to = "AVAL"
  ) |>
  summarise(
    N = sum(!is.na(AVAL)),
    MEAN_SD = if (all(is.na(AVAL))) NA_character_ else
      str_c(
        format(round(mean(AVAL, na.rm = TRUE), 1), nsmall = 1),
        " (",
        format(round(sd(AVAL, na.rm = TRUE), 2), nsmall = 2),
        ")"
      ),
    MEDIAN = if (all(is.na(AVAL))) NA_character_ else
      as.character(round(median(AVAL, na.rm = TRUE), 1)),
    MIN_MAX = if (all(is.na(AVAL))) NA_character_ else
      str_c(
        round(min(AVAL, na.rm = TRUE), 1),
        ", ",
        round(max(AVAL, na.rm = TRUE), 1)
      ),
    .by = c(ARM, VARIABLE)
  ) |>
  pivot_longer(
    cols = c(N, MEAN_SD, MEDIAN, MIN_MAX),
    names_to = "STATISTIC",
    values_to = "VALUE"
  ) |>
  mutate(VALUE = as.character(VALUE))

# 11. CATEGORICAL VARIABLE SUMMARIES -------------------------------------------
# This version excludes missing category values from category counts.
# The denominator is non-missing subjects for each variable and ARM.
# Confirm this denominator convention against the intended table specification.
cat_long <- both |>
  pivot_longer(
    cols = c(AGEGR1, SEX, RACE, ETHNIC),
    names_to = "VARIABLE",
    values_to = "CATEGORY"
  )

cat_denominators <- cat_long |>
  filter(!is.na(CATEGORY)) |>
  count(ARM, VARIABLE, name = "DENOM")

cat_tab <- cat_long |>
  filter(!is.na(CATEGORY)) |>
  count(ARM, VARIABLE, CATEGORY, name = "n") |>
  left_join(cat_denominators, by = c("ARM", "VARIABLE")) |>
  mutate(
    STATISTIC = as.character(CATEGORY),
    VALUE = str_c(
      n,
      " (",
      round(n / DENOM * 100, 1),
      ")"
    )
  ) |>
  select(ARM, VARIABLE, STATISTIC, VALUE)

# 12. COMBINE AND RESHAPE THE SUMMARY -----------------------------------------
dm_table <- bind_rows(cont, cat_tab) |>
  pivot_wider(
    names_from = ARM,
    values_from = VALUE,
    values_fill = "0"
  ) |>
  mutate(
    VARIABLE = factor(
      VARIABLE,
      levels = c("AGE", "AGEGR1", "SEX", "RACE",
                 "ETHNIC", "WEIGHTBL", "BMIBL")
    )
  ) |>
  arrange(VARIABLE, STATISTIC)

# 13. EXPORT FINAL SUMMARY -----------------------------------------------------
write_csv(dm_table, file.path(output_dir, "demographics_summary.csv"))

# 14. FINAL REVIEW -------------------------------------------------------------
print(dm_table)
glimpse(dm_table)
message("Analysis complete. Review output/ and complete the QC program.")
