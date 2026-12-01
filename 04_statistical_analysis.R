
# ============================================================
# 04. STATISTICAL ANALYSIS
# ============================================================
# Maternal Mortality and Its Socioeconomic and Health-System
# Correlates in 15 Selected Countries 
# Study period: latest available observation per country within 2018–2023
# Statistical methods:
#   1. Spearman's rank correlation
#   2. Simple linear regression
#
# Notes:
#   - Each model uses its own sample (latest available observation per
#     country, 2018–2023), so sample size and observation year differ.
#   - Results are associations in small cross-sectional samples,
#     not causal effects.
# ============================================================


# ------------------------------------------------------------
# 4.0. Load Packages and Import Data
# ------------------------------------------------------------

library(tidyverse)
library(broom)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

data <- read_csv("data/cleaned/maternal_mortality_clean.csv")

data


# ============================================================
# 4.1. Relationship 1 — GDP per Capita and Maternal Mortality
# ============================================================


## 4.1.1. Prepare the Analysis Dataset

latest_mmr_gdp <- data |>
  filter(
    year >= 2018,
    year <= 2023,
    !is.na(maternal_mortality_ratio),
    !is.na(gdp_per_capita),
    maternal_mortality_ratio > 0,
    gdp_per_capita > 0
  ) |>
  group_by(country) |>
  filter(year == max(year)) |>
  ungroup()

latest_mmr_gdp


## 4.1.2. Spearman's Rank Correlation

cor_gdp <- cor.test(
  latest_mmr_gdp$maternal_mortality_ratio,
  latest_mmr_gdp$gdp_per_capita,
  method = "spearman",
  exact = FALSE
)

cor_gdp


## 4.1.3. Visualize the Correlation — Rank Plot

gdp_correlation_plot <- latest_mmr_gdp |>
  mutate(
    gdp_rank = rank(gdp_per_capita),
    mmr_rank = rank(maternal_mortality_ratio)
  ) |>
  ggplot(aes(x = gdp_rank, y = mmr_rank)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Rank Relationship Between Maternal Mortality and GDP",
    subtitle = "Comparison of country rankings using the latest available observations from 2018–2023",
    x = "GDP per capita rank",
    y = "Maternal mortality ratio rank",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/31_gdp_correlation_rank_plot.png",
  plot = gdp_correlation_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


## 4.1.4. Simple Linear Regression

model_gdp <- lm(
  log(maternal_mortality_ratio) ~ log(gdp_per_capita),
  data = latest_mmr_gdp
)

summary(model_gdp)
tidy(model_gdp, conf.int = TRUE)
glance(model_gdp)


## 4.1.5. Visualize the Regression Model

gdp_regression_plot <- latest_mmr_gdp |>
  ggplot(aes(
    x = log(gdp_per_capita),
    y = log(maternal_mortality_ratio)
  )) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Association Between GDP per Capita and Maternal Mortality",
    subtitle = "Simple linear regression using the latest available country observations from 2018–2023",
    x = "Log GDP per capita",
    y = "Log maternal mortality ratio",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/32_gdp_regression_plot.png",
  plot = gdp_regression_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


## 4.1.6. Summarize Regression Results

gdp_results <- tibble(
  predictor = "GDP per capita",
  coefficient = tidy(model_gdp)$estimate[2],
  p_value = tidy(model_gdp)$p.value[2],
  r_squared = glance(model_gdp)$r.squared * 100,
  sample_size = glance(model_gdp)$nobs,
  significance = if_else(
    p_value < 0.05,
    "Significant",
    "Not significant"
  )
)

gdp_results


# ============================================================
# 4.2. Relationship 2 — Female Secondary Enrollment and
#      Maternal Mortality
# ============================================================


## 4.2.1. Prepare the Analysis Dataset

latest_mmr_female_enrollment <- data |>
  filter(
    year >= 2018,
    year <= 2023,
    !is.na(maternal_mortality_ratio),
    !is.na(female_secondary_enrollment),
    maternal_mortality_ratio > 0
  ) |>
  group_by(country) |>
  filter(year == max(year)) |>
  arrange(desc(maternal_mortality_ratio)) |>
  ungroup()

latest_mmr_female_enrollment


## Examine the countries included in this analysis.

latest_mmr_female_enrollment |>
  distinct(country)


## 4.2.2. Spearman's Rank Correlation

cor_female <- cor.test(
  latest_mmr_female_enrollment$maternal_mortality_ratio,
  latest_mmr_female_enrollment$female_secondary_enrollment,
  method = "spearman",
  exact = FALSE
)


## 4.2.3. Summarize Correlation Results

female_correlation_results <- tibble(
  measure = c(
    "Spearman's rho",
    "P-value",
    "Sample size",
    "Statistical significance"
  ),
  result = c(
    round(unname(cor_female$estimate), 3),
    round(cor_female$p.value, 5),
    nrow(latest_mmr_female_enrollment),
    if_else(
      cor_female$p.value < 0.05,
      "Significant",
      "Not significant"
    )
  )
)

female_correlation_results


## 4.2.4. Visualize the Correlation — Rank Plot

female_correlation_plot <- latest_mmr_female_enrollment |>
  mutate(
    female_enrollment_rank = rank(female_secondary_enrollment),
    mmr_rank = rank(maternal_mortality_ratio)
  ) |>
  ggplot(aes(
    x = female_enrollment_rank,
    y = mmr_rank
  )) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Female Secondary Enrolment and Maternal Mortality",
    subtitle = "Latest available observation, 2021–2023 (n = 13)",
    x = "Female secondary enrolment rank",
    y = "Maternal mortality ratio rank",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/33_female_enrollment_correlation_rank_plot.png",
  plot = female_correlation_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


## 4.2.5. Simple Linear Regression

model_female <- lm(
  log(maternal_mortality_ratio) ~ female_secondary_enrollment,
  data = latest_mmr_female_enrollment
)

summary(model_female)
tidy(model_female, conf.int = TRUE)
glance(model_female)


## 4.2.6. Summarize Regression Results

female_regression_results <- tibble(
  predictor = "Female secondary enrolment",
  coefficient = tidy(model_female)$estimate[2],
  p_value = tidy(model_female)$p.value[2],
  r_squared = glance(model_female)$r.squared * 100,
  sample_size = glance(model_female)$nobs,
  significance = if_else(
    p_value < 0.05,
    "Significant",
    "Not significant"
  )
)

female_regression_results


## 4.2.7. Visualize the Regression Model

female_regression_plot <- latest_mmr_female_enrollment |>
  ggplot(aes(
    x = female_secondary_enrollment,
    y = log(maternal_mortality_ratio)
  )) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Association Between Female Secondary Enrolment and Maternal Mortality",
    subtitle = "Simple linear regression using the latest available observations from 2018–2023",
    x = "Female secondary school enrolment (%)",
    y = "Log maternal mortality ratio",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/34_female_enrollment_regression_plot.png",
  plot = female_regression_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 4.3. Relationship 3 — Adolescent Fertility Rate and
#      Maternal Mortality
# ============================================================


## 4.3.1. Prepare the Analysis Dataset

latest_mmr_fertility <- data |>
  filter(
    year >= 2018,
    year <= 2023,
    !is.na(maternal_mortality_ratio),
    !is.na(adolescent_fertility_rate),
    maternal_mortality_ratio > 0
  ) |>
  group_by(country) |>
  filter(year == max(year)) |>
  ungroup()

latest_mmr_fertility


## 4.3.2. Spearman's Rank Correlation

cor_fertility <- cor.test(
  latest_mmr_fertility$maternal_mortality_ratio,
  latest_mmr_fertility$adolescent_fertility_rate,
  method = "spearman",
  exact = FALSE
)

cor_fertility


## 4.3.3. Visualize the Correlation — Rank Plot

fertility_correlation_plot <- latest_mmr_fertility |>
  mutate(
    fertility_rank = rank(adolescent_fertility_rate),
    mmr_rank = rank(maternal_mortality_ratio)
  ) |>
  ggplot(aes(
    x = fertility_rank,
    y = mmr_rank
  )) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Rank Relationship Between Adolescent Fertility and Maternal Mortality",
    subtitle = "Comparison of country rankings using the latest available observations from 2018–2023",
    x = "Adolescent fertility rate rank",
    y = "Maternal mortality ratio rank",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/35_adolescent_fertility_correlation_rank_plot.png",
  plot = fertility_correlation_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


## 4.3.4. Simple Linear Regression

model_fertility <- lm(
  log(maternal_mortality_ratio) ~ adolescent_fertility_rate,
  data = latest_mmr_fertility
)

summary(model_fertility)
tidy(model_fertility, conf.int = TRUE)
glance(model_fertility)


## 4.3.5. Visualize the Regression Model

fertility_regression_plot <- latest_mmr_fertility |>
  ggplot(aes(
    x = adolescent_fertility_rate,
    y = log(maternal_mortality_ratio)
  )) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Association Between Adolescent Fertility and Maternal Mortality",
    subtitle = "Simple linear regression using the latest available observations from 2018–2023",
    x = "Adolescent fertility rate (births per 1,000 women aged 15–19)",
    y = "Log maternal mortality ratio",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/36_adolescent_fertility_regression_plot.png",
  plot = fertility_regression_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 4.4. Relationship 4 — Health Expenditure per Capita and
#      Maternal Mortality
# ============================================================


## 4.4.1. Prepare the Analysis Dataset

latest_mmr_health <- data |>
  filter(
    year >= 2018,
    year <= 2023,
    !is.na(maternal_mortality_ratio),
    !is.na(health_expenditure_pc),
    maternal_mortality_ratio > 0,
    health_expenditure_pc > 0
  ) |>
  group_by(country) |>
  filter(year == max(year)) |>
  ungroup()

latest_mmr_health


## 4.4.2. Spearman's Rank Correlation

cor_health <- cor.test(
  latest_mmr_health$maternal_mortality_ratio,
  latest_mmr_health$health_expenditure_pc,
  method = "spearman",
  exact = FALSE
)

cor_health


## 4.4.3. Visualize the Correlation — Rank Plot

health_correlation_plot <- latest_mmr_health |>
  mutate(
    health_expenditure_rank = rank(health_expenditure_pc),
    mmr_rank = rank(maternal_mortality_ratio)
  ) |>
  ggplot(aes(
    x = health_expenditure_rank,
    y = mmr_rank
  )) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Rank Relationship Between Health Expenditure and Maternal Mortality",
    subtitle = "Comparison of country rankings using the latest available observations from 2018–2023",
    x = "Health expenditure per capita rank",
    y = "Maternal mortality ratio rank",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/37_health_expenditure_correlation_rank_plot.png",
  plot = health_correlation_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


## 4.4.4. Simple Linear Regression

model_health <- lm(
  log(maternal_mortality_ratio) ~ log(health_expenditure_pc),
  data = latest_mmr_health
)

summary(model_health)
tidy(model_health, conf.int = TRUE)
glance(model_health)


## 4.4.5. Visualize the Regression Model

health_regression_plot <- latest_mmr_health |>
  ggplot(aes(
    x = log(health_expenditure_pc),
    y = log(maternal_mortality_ratio)
  )) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Association Between Health Expenditure and Maternal Mortality",
    subtitle = "Simple linear regression using the latest available observations from 2018–2023",
    x = "Log health expenditure per capita",
    y = "Log maternal mortality ratio",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/figures/38_health_expenditure_regression_plot.png",
  plot = health_regression_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 4.5. Final Regression Results — All Indicators
# ============================================================
# Combine the key regression estimates for the four indicators
# into one summary table.
# ============================================================

regression_results <- bind_rows(
  
  tibble(
    predictor = "GDP per capita",
    coefficient = tidy(model_gdp)$estimate[2],
    lower_ci = tidy(model_gdp, conf.int = TRUE)$conf.low[2],
    upper_ci = tidy(model_gdp, conf.int = TRUE)$conf.high[2],
    p_value = tidy(model_gdp)$p.value[2],
    r_squared = glance(model_gdp)$r.squared * 100,
    sample_size = glance(model_gdp)$nobs
  ),
  
  tibble(
    predictor = "Female secondary enrolment",
    coefficient = tidy(model_female)$estimate[2],
    lower_ci = tidy(model_female, conf.int = TRUE)$conf.low[2],
    upper_ci = tidy(model_female, conf.int = TRUE)$conf.high[2],
    p_value = tidy(model_female)$p.value[2],
    r_squared = glance(model_female)$r.squared * 100,
    sample_size = glance(model_female)$nobs
  ),
  
  tibble(
    predictor = "Adolescent fertility rate",
    coefficient = tidy(model_fertility)$estimate[2],
    lower_ci = tidy(model_fertility, conf.int = TRUE)$conf.low[2],
    upper_ci = tidy(model_fertility, conf.int = TRUE)$conf.high[2],
    p_value = tidy(model_fertility)$p.value[2],
    r_squared = glance(model_fertility)$r.squared * 100,
    sample_size = glance(model_fertility)$nobs
  ),
  
  tibble(
    predictor = "Health expenditure per capita",
    coefficient = tidy(model_health)$estimate[2],
    lower_ci = tidy(model_health, conf.int = TRUE)$conf.low[2],
    upper_ci = tidy(model_health, conf.int = TRUE)$conf.high[2],
    p_value = tidy(model_health)$p.value[2],
    r_squared = glance(model_health)$r.squared * 100,
    sample_size = glance(model_health)$nobs
  )
  
) |>
  mutate(
    significance = if_else(
      p_value < 0.05,
      "Significant",
      "Not significant"
    )
  )

regression_results

write_csv(
  regression_results,
  "outputs/tables/01_final_regression_results.csv"
)


# ============================================================
# 4.6. Spearman Correlation Results — All Indicators
# ============================================================

correlation_results <- tibble(
  predictor = c(
    "GDP per capita",
    "Female secondary enrolment",
    "Adolescent fertility rate",
    "Health expenditure per capita"
  ),
  spearman_rho = c(
    unname(cor_gdp$estimate),
    unname(cor_female$estimate),
    unname(cor_fertility$estimate),
    unname(cor_health$estimate)
  ),
  p_value = c(
    cor_gdp$p.value,
    cor_female$p.value,
    cor_fertility$p.value,
    cor_health$p.value
  ),
  sample_size = c(
    nrow(latest_mmr_gdp),
    nrow(latest_mmr_female_enrollment),
    nrow(latest_mmr_fertility),
    nrow(latest_mmr_health)
  )
) |>
  mutate(
    significance = if_else(
      p_value < 0.05,
      "Significant",
      "Not significant"
    )
  )

correlation_results

write_csv(
  correlation_results,
  "outputs/tables/02_final_correlation_results.csv"
)

