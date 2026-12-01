# ============================================================
# 02_data_cleaning_and_exploration.R
# Project: Maternal Mortality and Its Socioeconomic and
#          Health-System Correlates in 15 Selected Countries
# Study Period: 2000–2023
# ============================================================


# 1. Setup and Data Import ------------------------------------

# 1.1 Load required packages

library(tidyverse)

# 1.2 Import raw World Bank dataset

data <- read_csv(
  "data/raw/world_bank_raw_data.csv"
)


# 2. Data Cleaning and Variable Standardization ---------------

# 2.1 Rename columns using descriptive and consistent names

data <- data |>
  rename(
    country_code = iso2c,
    country_code_iso3 = iso3c,
    maternal_mortality_ratio = mmr,
    gdp_per_capita = gdp_pc,
    female_secondary_enrollment = female_secondary,
    adolescent_fertility_rate = adolescent_fertility,
    skilled_birth_attendance = sba,
    antenatal_care_4_visits = anc4
  )

# 2.2 Inspect the renamed dataset

View(data)


# 3. Initial Data Exploration ---------------------------------

# 3.1 Examine data types and overall dataset structure

glimpse(data)

# 3.2 Examine summary statistics and column names

summary(data)
names(data)


# 4. Missing Data Assessment ----------------------------------

# 4.1 Examine the overall extent of missing data

nrow(data)
colSums(is.na(data))

# 4.2 Examine missing data in recent years (2018–2023)

recent_data <- data |>
  filter(year >= 2018)

nrow(recent_data)
colSums(is.na(recent_data))

# 4.3 Assess data availability across countries
#     throughout the full study period (2000–2023)

na_check <- data |>
  group_by(country) |>
  summarize(
    total_years = n(),
    sba_available = sum(!is.na(skilled_birth_attendance)),
    anc4_available = sum(!is.na(antenatal_care_4_visits)),
    female_enrollment_available = sum(!is.na(female_secondary_enrollment)),
    .groups = "drop"
  )

na_check

# 4.4 Assess data availability across countries
#     during the recent period (2018–2023)

na_check_recent <- recent_data |>
  group_by(country) |>
  summarize(
    total_years = n(),
    sba_available = sum(!is.na(skilled_birth_attendance)),
    anc4_available = sum(!is.na(antenatal_care_4_visits)),
    female_enrollment_available = sum(!is.na(female_secondary_enrollment)),
    .groups = "drop"
  )

na_check_recent

# 4.5 Review indicator availability to inform the selection
#     of variables for the main and supplementary analyses

indicator_availability <- recent_data |>
  summarize(
    across(
      c(
        maternal_mortality_ratio,
        gdp_per_capita,
        female_secondary_enrollment,
        adolescent_fertility_rate,
        dpt_immunization,
        health_expenditure_pc,
        skilled_birth_attendance,
        antenatal_care_4_visits
      ),
      list(
        available = ~ sum(!is.na(.x)),
        missing = ~ sum(is.na(.x)),
        completeness = ~ mean(!is.na(.x)) * 100
      )
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = c("indicator", ".value"),
    names_pattern = "(.*)_(available|missing|completeness)"
  ) |>
  arrange(desc(completeness))

indicator_availability

write_csv(
  indicator_availability,
  "outputs/tables/indicator_availability_2018_2023.csv"
)


# 5. Study Coverage and Observation Checks --------------------

# 5.1 Confirm the number of countries included in the dataset

data |>
  distinct(country)

glimpse(data)

# 5.2 Verify the study period and number of observations
#     available for each country

data |> 
  group_by(country) |>
  summarize(
    from = min(year),
    to = max(year),
    number_of_years = n_distinct(year),
    total_observations = n(),
    .groups = "drop"
  ) |>
  arrange(country)


# 6. Variable Transformation ----------------------------------

# 6.1 Calculate the natural logarithm of maternal mortality
#     ratio, retaining only positive values

data <- data |>
  mutate(
    log_mmr = if_else(
      maternal_mortality_ratio > 0,
      log(maternal_mortality_ratio),
      NA_real_
    )
  )

# 6.2 Calculate the natural logarithm of GDP per capita,
#     retaining only positive values

data <- data |>
  mutate(
    log_gdp = if_else(
      gdp_per_capita > 0,
      log(gdp_per_capita),
      NA_real_
    )
  )

# 6.3 Inspect the dataset after variable transformations

View(data)


# 7. Export Cleaned Dataset -----------------------------------

# 7.1 Save the cleaned dataset for subsequent analysis

write_csv(
  data,
  "data/cleaned/maternal_mortality_clean.csv"
)

