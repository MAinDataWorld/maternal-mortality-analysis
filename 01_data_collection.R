# ============================================================
# 01_data_collection.R
# Maternal Mortality and Its Socioeconomic and Health-System
# Correlates in 15 Selected Countries (2000–2023)
# ============================================================


# ============================================================
# 1. SETUP AND CONFIGURATION
# ============================================================

# ------------------------------------------------------------
# 1.1. Load required packages
# ------------------------------------------------------------

library(WDI)
library(tidyverse)

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/cleaned", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 1.2. Define selected countries
# ------------------------------------------------------------

countries <- c(
  "EG", "BD", "IN", "PK", "NP",
  "NG", "ET", "KE", "GH", "TZ",
  "UG", "RW", "SN", "ZA", "MW"
)


# ------------------------------------------------------------
# 1.3. Define World Bank indicators
# ------------------------------------------------------------

indicators <- c(
  mmr = "SH.STA.MMRT",
  gdp_pc = "NY.GDP.PCAP.KD",
  female_secondary = "SE.SEC.ENRR.FE",
  adolescent_fertility = "SP.ADO.TFRT",
  dpt_immunization = "SH.IMM.IDPT",
  health_expenditure_pc = "SH.XPD.CHEX.PC.CD",
  sba = "SH.STA.BRTC.ZS",
  anc4 = "SH.STA.ANV4.ZS"
)


# ============================================================
# 2. WORLD BANK DATA COLLECTION
# ============================================================

# ------------------------------------------------------------
# 2.1. Retrieve indicator data for selected countries
#      and study period (2000–2023)
# ------------------------------------------------------------

raw_data <- WDI(
  country = countries,
  indicator = indicators,
  start = 2000,
  end = 2023,
  extra = FALSE
)


# ------------------------------------------------------------
# 2.2. Inspect retrieved raw dataset
# ------------------------------------------------------------


glimpse(raw_data)
names(raw_data)
summary(raw_data)


# ============================================================
# 3. INDICATOR REFERENCE TABLE
# ============================================================

# ------------------------------------------------------------
# 3.1. Create reference table documenting selected indicators
# ------------------------------------------------------------

indicator_reference <- tibble(
  variable = c(
    "mmr",
    "gdp_pc",
    "female_secondary",
    "adolescent_fertility",
    "dpt_immunization",
    "health_expenditure_pc",
    "sba",
    "anc4"
  ),
  indicator_code = c(
    "SH.STA.MMRT",
    "NY.GDP.PCAP.KD",
    "SE.SEC.ENRR.FE",
    "SP.ADO.TFRT",
    "SH.IMM.IDPT",
    "SH.XPD.CHEX.PC.CD",
    "SH.STA.BRTC.ZS",
    "SH.STA.ANV4.ZS"
  ),
  description = c(
    "Maternal mortality ratio (per 100,000 live births)",
    "GDP per capita (constant US$)",
    "School enrolment, secondary, female (% gross)",
    "Adolescent fertility rate (births per 1,000 women aged 15 to 19)",
    "Immunization, DPT (% of children ages 12 to 23 months)",
    "Current health expenditure per capita (current US$)",
    "Births attended by skilled health staff (%)",
    "Pregnant women receiving prenatal care of at least four visits (% of pregnant women)"
  )
)



# ============================================================
# 4. SAVE COLLECTED DATA AND REFERENCE TABLE
# ============================================================

# ------------------------------------------------------------
# 4.1. Export raw World Bank dataset
# ------------------------------------------------------------

write_csv(
  raw_data,
  "data/raw/world_bank_raw_data.csv"
)


# ------------------------------------------------------------
# 4.2. Export indicator reference table
# ------------------------------------------------------------

write_csv(
  indicator_reference,
  "data/cleaned/indicator_reference.csv"
)

