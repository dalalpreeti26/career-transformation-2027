
# =============================================================================
# PROJECT       : ONC-201 Demographics Summary
# PROGRAM       : Demographics Data Processing and Summary
# AUTHOR        : Preeti Dalal
# PURPOSE       : Learning/portfolio program to derive subject-level
#                 demographics and baseline characteristics and create a
#                 descriptive summary by treatment arm and overall.
#
# IMPORTANT:
#   This is an educational portfolio program, not a validated clinical
#   production program. Confirm all derivations against the study protocol,
#   SAP, annotated CRF and table specifications before clinical use.
#
# INPUT DATA (expected under data/raw/):
#   dm.csv, ic.csv, rand.csv, vsscr.csv
#
# OUTPUT:
#   output/demographics_summary.csv
#   output/demographics_analysis_dataset.csv
# =============================================================================


# =============================================================================
# 1. ENVIRONMENT INFORMATION
# =============================================================================

R.version.string

packageVersion("dplyr")
packageVersion("readr")
packageVersion("tidyr")
packageVersion("stringr")
packageVersion("lubridate")


# =============================================================================
# 2. LOAD REQUIRED LIBRARIES
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(lubridate)


# =============================================================================
# 3. PROJECT CONFIGURATION
# =============================================================================
# Run this program with the project root as the working directory.
# The project root should contain data/ and output/ folders.
# In RStudio, open the project (.Rproj) from the project root before running.
# =============================================================================

if (!dir.exists("data/raw") && dir.exists("../data/raw")) {
  setwd("..")
}

if (!dir.exists("data/raw")) {
  stop(
    "Cannot find data/raw. Set the working directory to the ONC-201 project root."
  )
}

if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}

input_files <- c(
  "data/raw/dm.csv",
  "data/raw/ic.csv",
  "data/raw/rand.csv",
  "data/raw/vsscr.csv"
)

missing_files <- input_files[!file.exists(input_files)]

if (length(missing_files) > 0) {
  stop(
    "The following input file(s) were not found: ",
    paste(missing_files, collapse = ", ")
  )
}


# =============================================================================
# 4. IMPORT RAW CLINICAL DATASETS
# =============================================================================
# Subject and SiteNumber are identifiers, so import them as character values.
# This protects leading zeros and avoids treating identifiers as measurements.
# =============================================================================

id_col_types <- cols(
  Subject = col_character(),
  SiteNumber = col_character()
)

raw_dm <- read_csv("data/raw/dm.csv", col_types = id_col_types)
raw_ic <- read_csv("data/raw/ic.csv", col_types = id_col_types)
raw_rand <- read_csv("data/raw/rand.csv", col_types = id_col_types)
raw_scr <- read_csv("data/raw/vsscr.csv", col_types = id_col_types)


# =============================================================================
# 5. INITIAL DATA REVIEW AND KEY VALIDATION
# =============================================================================

glimpse(raw_dm)
glimpse(raw_ic)
glimpse(raw_rand)
glimpse(raw_scr)

nrow(raw_dm)
nrow(raw_ic)
nrow(raw_rand)
nrow(raw_scr)

colSums(is.na(raw_dm))

required_key_columns <- c("Subject", "SiteNumber")

source_datasets <- list(
  raw_dm = raw_dm,
  raw_ic = raw_ic,
  raw_rand = raw_rand,
  raw_scr = raw_scr
)

for (dataset_name in names(source_datasets)) {
  
  missing_keys <- setdiff(
    required_key_columns,
    names(source_datasets[[dataset_name]])
  )
  
  if (length(missing_keys) > 0) {
    stop(
      dataset_name,
      " is missing key column(s): ",
      paste(missing_keys, collapse = ", ")
    )
  }
}

# Check duplicate subject/site records in the demographic dataset.
dm_duplicates <- raw_dm |>
  count(SiteNumber, Subject) |>
  filter(n > 1)

if (nrow(dm_duplicates) > 0) {
  stop(
    "raw_dm has duplicate SiteNumber/Subject keys. Review before proceeding."
  )
}


# =============================================================================
# 6. DERIVE SUBJECT IDENTIFIER AND STANDARDIZE DEMOGRAPHIC VARIABLES
# =============================================================================

# -----------------------------------------------------------------------------
# STEP 6.1: DERIVE USUBJID
# -----------------------------------------------------------------------------

dm1 <- raw_dm |>
  mutate(
    StudyId = "ONC-201",
    USUBJID = paste(StudyId, SiteNumber, Subject, sep = "-")
  )


# -----------------------------------------------------------------------------
# STEP 6.2: STANDARDIZE SEX
# -----------------------------------------------------------------------------

dm2 <- dm1 |>
  mutate(
    SEX = case_when(
      str_to_lower(str_trim(SEX)) == "female" ~ "F",
      str_to_lower(str_trim(SEX)) == "male" ~ "M",
      TRUE ~ as.character(SEX)
    )
  )


# -----------------------------------------------------------------------------
# STEP 6.3: STANDARDIZE ETHNICITY
# -----------------------------------------------------------------------------

dm3 <- dm2 |>
  mutate(
    ETHNIC = str_to_upper(str_trim(ETHNIC))
  )


# -----------------------------------------------------------------------------
# STEP 6.4: DERIVE STANDARDIZED RACE
# -----------------------------------------------------------------------------

race_flags <- c(
  "RACEAIAN", "RACEASIA", "RACEBLK",
  "RACENHPI", "RACEWHT", "RACENR"
)

missing_race_columns <- setdiff(race_flags, names(dm3))

if (length(missing_race_columns) > 0) {
  stop(
    "raw_dm is missing race flag column(s): ",
    paste(missing_race_columns, collapse = ", ")
  )
}

dm4 <- dm3 |>
  mutate(
    across(
      all_of(race_flags),
      ~ suppressWarnings(as.numeric(as.character(.x)))
    )
  )

invalid_race_values <- dm4 |>
  summarise(
    across(
      all_of(race_flags),
      ~ any(!is.na(.x) & !.x %in% c(0, 1))
    )
  ) |>
  unlist()

if (any(invalid_race_values)) {
  stop(
    "Race flags contain values other than 0, 1 or missing. Review source data."
  )
}

dm4 <- dm4 |>
  mutate(
    NRACE = if_else(
      if_all(all_of(race_flags), ~ !is.na(.x)),
      rowSums(pick(all_of(race_flags))),
      NA_real_
    ),
    
    RACE = case_when(
      is.na(NRACE) ~ NA_character_,
      NRACE > 1 ~ "MULTIPLE",
      RACEAIAN == 1 ~ "AMERICAN INDIAN OR ALASKA NATIVE",
      RACEASIA == 1 ~ "ASIAN",
      RACEBLK == 1 ~ "BLACK OR AFRICAN AMERICAN",
      RACENHPI == 1 ~ "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER",
      RACEWHT == 1 ~ "WHITE",
      RACENR == 1 ~ "NOT REPORTED",
      TRUE ~ NA_character_
    )
  )


# -----------------------------------------------------------------------------
# STEP 6.5: SELECT REQUIRED DEMOGRAPHIC VARIABLES
# -----------------------------------------------------------------------------

dm5 <- dm4 |>
  select(
    USUBJID,
    Subject,
    SiteNumber,
    SEX,
    RACE,
    ETHNIC,
    BRTHDAT
  )

glimpse(dm5)
count(dm5, RACE, .drop = FALSE)


# =============================================================================
# 7. DERIVE AGE AT INFORMED CONSENT AND AGE GROUP
# =============================================================================
# ASSUMPTIONS TO CONFIRM:
# 1. One applicable informed-consent date per subject/site.
# 2. Source date format is day-month-year (dmy).
# 3. Replacing an unknown birth day (UN) with 01 is study-specific and must
#    be confirmed against the study rules.
# =============================================================================

if (!"DSSTDAT" %in% names(raw_ic)) {
  stop("raw_ic is missing DSSTDAT.")
}

ic_duplicates <- raw_ic |>
  count(SiteNumber, Subject) |>
  filter(n > 1)

if (nrow(ic_duplicates) > 0) {
  stop(
    paste0(
      "raw_ic contains multiple records per subject/site. Select the applicable ",
      "informed-consent record using the study rules before joining."
    )
  )
}

dm6 <- dm5 |>
  left_join(
    raw_ic |>
      select(SiteNumber, Subject, DSSTDAT),
    by = c("SiteNumber", "Subject"),
    relationship = "one-to-one"
  ) |>
  mutate(
    BRTHDT = dmy(
      str_replace(as.character(BRTHDAT), "^UN", "01")
    ),
    
    ICDT = dmy(as.character(DSSTDAT)),
    
    AGE = if_else(
      !is.na(BRTHDT) & !is.na(ICDT),
      floor(time_length(interval(BRTHDT, ICDT), "years")),
      NA_real_
    ),
    
    AGEGR1 = case_when(
      is.na(AGE) ~ NA_character_,
      AGE < 65 ~ "<65",
      AGE >= 65 ~ ">=65"
    )
  )


# =============================================================================
# 8. CONSTRUCT THE DEMOGRAPHICS ANALYSIS DATASET
# =============================================================================
# This section requires one applicable randomization record and one applicable
# baseline vital-sign record per subject/site.
# Do not select the first record arbitrarily.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 8.1: IDENTIFY RANDOMIZED SUBJECTS
# -----------------------------------------------------------------------------

if (!"TRTASGN_STD" %in% names(raw_rand)) {
  stop("raw_rand is missing TRTASGN_STD.")
}

rand_duplicates <- raw_rand |>
  count(SiteNumber, Subject) |>
  filter(n > 1)

if (nrow(rand_duplicates) > 0) {
  stop(
    paste0(
      "raw_rand contains multiple records per subject/site. Confirm the ",
      "applicable randomization record before proceeding."
    )
  )
}

dm7 <- dm6 |>
  inner_join(
    raw_rand |>
      select(SiteNumber, Subject, TRTASGN_STD),
    by = c("SiteNumber", "Subject"),
    relationship = "one-to-one"
  )



# -----------------------------------------------------------------------------
# STEP 8.2: SELECT SCREENING HEIGHT/WEIGHT RECORD
# -----------------------------------------------------------------------------
# The source dataset contains Screening records.
# For this educational project, the Screening record is used as the
# baseline measurement record.
#
# First, filter the Screening records and then check for duplicate
# subject/site combinations.
# -----------------------------------------------------------------------------

if (!"InstanceName" %in% names(raw_scr)) {
  stop("raw_scr is missing InstanceName.")
}

raw_scr_baseline <- raw_scr |>
  filter(
    str_to_lower(str_trim(InstanceName)) == "screening"
  )

# Check that every subject/site has only one Screening record.

scr_duplicates <- raw_scr_baseline |>
  count(SiteNumber, Subject) |>
  filter(n > 1)

if (nrow(scr_duplicates) > 0) {
  stop(
    "Multiple Screening records found for a subject/site. Review before proceeding."
  )
}

# Review the selected Screening records.

count(raw_scr_baseline, InstanceName)

nrow(raw_scr_baseline)




# -----------------------------------------------------------------------------
# STEP 8.3: DERIVE BASELINE HEIGHT, WEIGHT AND BMI
# -----------------------------------------------------------------------------
# Accepted units:
#   HEIGHT_UN: cm or in
#   WEIGHT_UN: kg or LB/lbs
#
# Convert measurements into:
#   HEIGHTBL = centimeters
#   WEIGHTBL = kilograms
#   BMIBL    = kg/m2
# -----------------------------------------------------------------------------

dm8 <- dm7 |>
  left_join(
    raw_scr_baseline |>
      select(
        SiteNumber, Subject,
        HEIGHT, HEIGHT_UN, WEIGHT, WEIGHT_UN
      ),
    by = c("SiteNumber", "Subject"),
    relationship = "one-to-one"
  ) |>
  mutate(
    ARM = as.character(TRTASGN_STD),
    
    HEIGHT_UN_STD = str_to_lower(
      str_trim(as.character(HEIGHT_UN))
    ),
    
    WEIGHT_UN_STD = str_to_upper(
      str_trim(as.character(WEIGHT_UN))
    ),
    
    HEIGHTBL = case_when(
      HEIGHT_UN_STD == "cm" ~ as.numeric(HEIGHT),
      HEIGHT_UN_STD == "in" ~ as.numeric(HEIGHT) * 2.54,
      TRUE ~ NA_real_
    ),
    
    WEIGHTBL = case_when(
      WEIGHT_UN_STD == "KG" ~ as.numeric(WEIGHT),
      WEIGHT_UN_STD %in% c("LB", "LBS") ~
        as.numeric(WEIGHT) / 2.2046,
      TRUE ~ NA_real_
    ),
    
    HEIGHTBL = round(HEIGHTBL, 1),
    WEIGHTBL = round(WEIGHTBL, 1),
    
    BMIBL = case_when(
      !is.na(HEIGHTBL) & HEIGHTBL > 0 &
        !is.na(WEIGHTBL) & WEIGHTBL > 0 ~
        round(WEIGHTBL / (HEIGHTBL / 100)^2, 1),
      
      TRUE ~ NA_real_
    )
  )

# Review converted measurements.

count(dm8, HEIGHT_UN, HEIGHT_UN_STD, .drop = FALSE)

count(dm8, WEIGHT_UN, WEIGHT_UN_STD, .drop = FALSE)

summary(
  select(dm8, AGE, HEIGHTBL, WEIGHTBL, BMIBL)
)



# =============================================================================
# 9. GENERATE THE DEMOGRAPHICS SUMMARY TABLE
# =============================================================================
# Categorical percentages currently use the total randomized population in
# each ARM as denominator. Confirm this against the required table shell.
# Some specifications require non-missing denominators or an explicit
# missing category.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 9.1: CREATE THE OVERALL POPULATION
# -----------------------------------------------------------------------------

dm8l <- dm8 |>
  mutate(ARM = "TOTAL")

both <- bind_rows(dm8, dm8l)


# -----------------------------------------------------------------------------
# STEP 9.2: CALCULATE TREATMENT GROUP POPULATION COUNTS
# -----------------------------------------------------------------------------

big_n <- count(both, ARM) |>
  rename(N = n)


# -----------------------------------------------------------------------------
# STEP 9.3: SUMMARIZE CONTINUOUS VARIABLES
# -----------------------------------------------------------------------------
# N is the number of non-missing observations for each continuous variable.
# If only one non-missing value exists, SD is undefined and displayed as NA.
# =============================================================================

cont <- both |>
  pivot_longer(
    cols = c(AGE, WEIGHTBL, BMIBL),
    names_to = "VARIABLE",
    values_to = "AVAL"
  ) |>
  summarise(
    N = as.character(sum(!is.na(AVAL))),
    
    MEAN_SD = if (sum(!is.na(AVAL)) == 0) {
      NA_character_
      
    } else if (sum(!is.na(AVAL)) == 1) {
      str_c(
        round(mean(AVAL, na.rm = TRUE), 1),
        " (NA)"
      )
      
    } else {
      str_c(
        round(mean(AVAL, na.rm = TRUE), 1),
        " (",
        round(sd(AVAL, na.rm = TRUE), 2),
        ")"
      )
    },
    
    MEDIAN = if (all(is.na(AVAL))) {
      NA_character_
    } else {
      as.character(round(median(AVAL, na.rm = TRUE), 1))
    },
    
    MIN_MAX = if (all(is.na(AVAL))) {
      NA_character_
    } else {
      str_c(
        round(min(AVAL, na.rm = TRUE), 1),
        ", ",
        round(max(AVAL, na.rm = TRUE), 1)
      )
    },
    
    .by = c(ARM, VARIABLE)
  ) |>
  pivot_longer(
    cols = c(N, MEAN_SD, MEDIAN, MIN_MAX),
    names_to = "STATISTIC",
    values_to = "VALUE"
  )


# -----------------------------------------------------------------------------
# STEP 9.4: SUMMARIZE CATEGORICAL VARIABLES
# -----------------------------------------------------------------------------
# Missing category values are excluded from category counts.
# The denominator is total N for the ARM; confirm this convention against
# the study table specification.
# =============================================================================

cat_tab <- both |>
  pivot_longer(
    cols = c(AGEGR1, SEX, RACE, ETHNIC),
    names_to = "VARIABLE",
    values_to = "STATISTIC"
  ) |>
  filter(!is.na(STATISTIC)) |>
  count(
    ARM,
    VARIABLE,
    STATISTIC,
    name = "n"
  ) |>
  left_join(
    big_n,
    by = "ARM",
    relationship = "many-to-one"
  ) |>
  mutate(
    VALUE = str_c(
      n,
      " (",
      round(n / N * 100, 1),
      ")"
    )
  ) |>
  select(
    ARM,
    VARIABLE,
    STATISTIC,
    VALUE
  ) |>
  arrange(VARIABLE, STATISTIC)


# -----------------------------------------------------------------------------
# STEP 9.5: COMBINE CONTINUOUS AND CATEGORICAL SUMMARIES
# -----------------------------------------------------------------------------
# Missing continuous statistics remain missing, not zero.
# =============================================================================

dm_table <- bind_rows(
  cont,
  cat_tab
) |>
  pivot_wider(
    names_from = ARM,
    values_from = VALUE
  ) |>
  mutate(
    VARIABLE = factor(
      VARIABLE,
      levels = c(
        "AGE",
        "AGEGR1",
        "SEX",
        "RACE",
        "ETHNIC",
        "WEIGHTBL",
        "BMIBL"
      )
    )
  ) |>
  arrange(VARIABLE, STATISTIC)


# =============================================================================
# 10. FINAL OUTPUT REVIEW AND EXPORT
# =============================================================================

print(dm_table)

glimpse(dm_table)

dim(dm_table)

names(dm_table)


# Check that the analysis dataset has one row per subject/site.

analysis_duplicates <- dm8 |>
  count(SiteNumber, Subject) |>
  filter(n > 1)

if (nrow(analysis_duplicates) > 0) {
  stop(
    "The final analysis dataset contains duplicate subject/site records."
  )
}


# Export the final summary and subject-level analysis dataset.

write_csv(
  dm_table,
  "output/demographics_summary.csv",
  na = ""
)

write_csv(
  dm8,
  "output/demographics_analysis_dataset.csv",
  na = ""
)

message(
  "Program completed. Review the files saved in the output folder."
)


# =============================================================================
# END OF PROGRAM
# =============================================================================



