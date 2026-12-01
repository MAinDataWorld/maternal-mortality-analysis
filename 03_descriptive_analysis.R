# ============================================================
# 03_descriptive_analysis.R
# Maternal Mortality and Its Socioeconomic and Health-System
# Correlates in 15 Selected Countries (2000–2023)
# ============================================================


# ============================================================
# 1. SETUP AND DATA PREPARATION
# ============================================================

library(tidyverse)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 1.1. Import cleaned data
# ------------------------------------------------------------

data <- read_csv("data/cleaned/maternal_mortality_clean.csv")

data


# ------------------------------------------------------------
# 1.2. Define indicators included in the completeness analysis
# ------------------------------------------------------------

indicator_columns <- c(
  "maternal_mortality_ratio",
  "gdp_per_capita",
  "female_secondary_enrollment",
  "adolescent_fertility_rate",
  "dpt_immunization",
  "health_expenditure_pc",
  "skilled_birth_attendance",
  "antenatal_care_4_visits"
)


# ------------------------------------------------------------
# 1.3. Define consistent plotting style
# ------------------------------------------------------------

theme_portfolio <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(face = "plain"),
    panel.grid.minor = element_blank(),
    legend.title = element_text(face = "bold")
  )


# ============================================================
# 2. MATERNAL MORTALITY RATIO (MMR)
# ============================================================

# ------------------------------------------------------------
# 2.1. Annual average maternal mortality ratio (2000–2023)
# ------------------------------------------------------------

yearly_average_mmr <- data |>
  group_by(year) |>
  summarize(
    average_mmr = mean(maternal_mortality_ratio, na.rm = TRUE),
    countries_available = sum(!is.na(maternal_mortality_ratio)),
    .groups = "drop"
  ) |>
  arrange(year)

yearly_average_mmr


# Figure 01. Annual average maternal mortality ratio

annual_average_mmr_plot <- yearly_average_mmr |>
  ggplot(aes(x = year, y = average_mmr)) +
  geom_point(size = 1.5, color = "steelblue") +
  geom_line(linewidth = 0.7, color = "steelblue") +
  labs(
    title = "Annual Average Maternal Mortality Ratio",
    subtitle = "Yearly mean across the 15 selected countries, 2000–2023",
    x = "Year",
    y = "Maternal mortality ratio (per 100,000 live births)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/01_annual_average_mmr.png",
  plot = annual_average_mmr_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Identify the years with the largest annual increase and decrease

annual_mmr_change <- yearly_average_mmr |>
  mutate(
    percentage_change = ((average_mmr - lag(average_mmr)) /
                           lag(average_mmr)) * 100
  )

largest_annual_mmr_changes <- annual_mmr_change |>
  filter(
    percentage_change == max(percentage_change, na.rm = TRUE) |
      percentage_change == min(percentage_change, na.rm = TRUE)
  )

largest_annual_mmr_changes


# ------------------------------------------------------------
# 2.2. Annual median MMR and interquartile range
# ------------------------------------------------------------

mmr_distribution <- data |>
  group_by(year) |>
  summarize(
    median_mmr = median(maternal_mortality_ratio),
    q1_mmr = quantile(maternal_mortality_ratio, 0.25),
    q3_mmr = quantile(maternal_mortality_ratio, 0.75)
  )

mmr_distribution


# ------------------------------------------------------------
# 2.3. Visualize annual median MMR and interquartile range
# ------------------------------------------------------------

annual_mmr_distribution_plot <- ggplot(
  mmr_distribution,
  aes(x = year, y = median_mmr)
) +
  geom_ribbon(
    aes(ymin = q1_mmr, ymax = q3_mmr),
    fill = "steelblue",
    alpha = 0.2
  ) +
  geom_line(color = "steelblue4", linewidth = 0.8) +
  labs(
    title = "Annual Median Maternal Mortality Ratio",
    subtitle = "Median and interquartile range across the 15 selected countries, 2000–2023",
    x = "Year",
    y = "Maternal mortality ratio (per 100,000 live births)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/02_annual_median_mmr.png",
  plot = annual_mmr_distribution_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 2.4. Maternal mortality ratio trends by country
# ------------------------------------------------------------

# Figure 03. Annual maternal mortality ratio trends by country

mmr_country_trends_plot <- data |>
  ggplot(aes(
    x = year,
    y = maternal_mortality_ratio,
    color = fct_reorder2(
      country,
      year,
      maternal_mortality_ratio
    )
  )) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "Maternal Mortality Ratio Trends by Country",
    subtitle = "Annual country-level trends across the study period, 2000–2023",
    x = "Year",
    y = "Maternal mortality ratio (per 100,000 live births)",
    color = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/03_mmr_trends_by_country.png",
  plot = mmr_country_trends_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 2.5. Country-level maternal mortality ratio summary
# ------------------------------------------------------------

country_mmr_analysis <- data |>
  group_by(country) |>
  arrange(year, .by_group = TRUE) |>
  mutate(
    annual_percentage_change = (
      (maternal_mortality_ratio - lag(maternal_mortality_ratio)) /
        lag(maternal_mortality_ratio)
    ) * 100
  )

country_mmr_summary <- country_mmr_analysis |>
  summarize(
    mmr_2000 = first(maternal_mortality_ratio),
    mmr_2023 = last(maternal_mortality_ratio),
    overall_percentage_change = (
      (last(maternal_mortality_ratio) - first(maternal_mortality_ratio)) /
        first(maternal_mortality_ratio)
    ) * 100,
    largest_annual_increase = max(annual_percentage_change, na.rm = TRUE),
    largest_annual_decrease = min(annual_percentage_change, na.rm = TRUE),
    year_of_largest_increase = paste(
      year[
        !is.na(annual_percentage_change) &
          annual_percentage_change == max(annual_percentage_change, na.rm = TRUE)
      ],
      collapse = ", "
    ),
    year_of_largest_decrease = paste(
      year[
        !is.na(annual_percentage_change) &
          annual_percentage_change == min(annual_percentage_change, na.rm = TRUE)
      ],
      collapse = ", "
    ),
    .groups = "drop"
  )

country_mmr_summary

write_csv(
  country_mmr_summary,
  "outputs/tables/01_country_mmr_summary.csv"
)


# ------------------------------------------------------------
# 2.6. Country rankings by maternal mortality ratio
# ------------------------------------------------------------

# 2.6.1. Country rankings in 2000

countries_mmr_2000 <- data |>
  filter(year == 2000) |>
  arrange(desc(maternal_mortality_ratio))

highest_five_mmr_2000 <- countries_mmr_2000 |>
  slice_head(n = 5)

lowest_five_mmr_2000 <- countries_mmr_2000 |>
  slice_tail(n = 5)

highest_five_mmr_2000
lowest_five_mmr_2000


# Figure 04. Five countries with the highest MMR in 2000

highest_mmr_2000_plot <- highest_five_mmr_2000 |>
  ggplot(aes(
    x = maternal_mortality_ratio,
    y = reorder(country, maternal_mortality_ratio)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Maternal Mortality Ratio",
    subtitle = "Countries with the highest recorded MMR in 2000",
    x = "Maternal mortality ratio (per 100,000 live births)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/04_highest_mmr_2000.png",
  plot = highest_mmr_2000_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 05. Five countries with the lowest MMR in 2000

lowest_mmr_2000_plot <- lowest_five_mmr_2000 |>
  ggplot(aes(
    x = maternal_mortality_ratio,
    y = reorder(country, desc(maternal_mortality_ratio))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Maternal Mortality Ratio",
    subtitle = "Countries with the lowest recorded MMR in 2000",
    x = "Maternal mortality ratio (per 100,000 live births)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/05_lowest_mmr_2000.png",
  plot = lowest_mmr_2000_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 2.6.2. Country rankings in 2023

countries_mmr_2023 <- data |>
  filter(year == 2023) |>
  arrange(desc(maternal_mortality_ratio))

highest_five_mmr_2023 <- countries_mmr_2023 |>
  slice_head(n = 5)

lowest_five_mmr_2023 <- countries_mmr_2023 |>
  slice_tail(n = 5)

highest_five_mmr_2023
lowest_five_mmr_2023


# Figure 06. Five countries with the highest MMR in 2023

highest_mmr_2023_plot <- highest_five_mmr_2023 |>
  ggplot(aes(
    x = maternal_mortality_ratio,
    y = reorder(country, maternal_mortality_ratio)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Maternal Mortality Ratio",
    subtitle = "Countries with the highest recorded MMR in 2023",
    x = "Maternal mortality ratio (per 100,000 live births)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/06_highest_mmr_2023.png",
  plot = highest_mmr_2023_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 07. Five countries with the lowest MMR in 2023

lowest_mmr_2023_plot <- lowest_five_mmr_2023 |>
  ggplot(aes(
    x = maternal_mortality_ratio,
    y = reorder(country, desc(maternal_mortality_ratio))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Maternal Mortality Ratio",
    subtitle = "Countries with the lowest recorded MMR in 2023",
    x = "Maternal mortality ratio (per 100,000 live births)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/07_lowest_mmr_2023.png",
  plot = lowest_mmr_2023_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 2.6.3. Average country MMR during the recent period (2018–2023)

recent_average_mmr_by_country <- data |>
  filter(year >= 2018, year <= 2023) |>
  group_by(country) |>
  summarize(
    average_mmr_2018_2023 = mean(maternal_mortality_ratio, na.rm = TRUE),
    observations_available = sum(!is.na(maternal_mortality_ratio)),
    .groups = "drop"
  ) |>
  arrange(desc(average_mmr_2018_2023))

highest_five_recent_average_mmr <- recent_average_mmr_by_country |>
  slice_head(n = 5)

lowest_five_recent_average_mmr <- recent_average_mmr_by_country |>
  slice_tail(n = 5)

recent_average_mmr_by_country

write_csv(
  recent_average_mmr_by_country,
  "outputs/tables/02_recent_average_mmr_by_country.csv"
)


# Figure 08. Five highest country averages during 2018–2023

highest_recent_average_mmr_plot <- highest_five_recent_average_mmr |>
  ggplot(aes(
    x = average_mmr_2018_2023,
    y = reorder(country, average_mmr_2018_2023)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Average Maternal Mortality Ratio",
    subtitle = "Mean MMR across available observations during 2018–2023",
    x = "Average maternal mortality ratio (per 100,000 live births)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/08_highest_recent_average_mmr.png",
  plot = highest_recent_average_mmr_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 09. Five lowest country averages during 2018–2023

lowest_recent_average_mmr_plot <- lowest_five_recent_average_mmr |>
  ggplot(aes(
    x = average_mmr_2018_2023,
    y = reorder(country, desc(average_mmr_2018_2023))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Average Maternal Mortality Ratio",
    subtitle = "Mean MMR across available observations during 2018–2023",
    x = "Average maternal mortality ratio (per 100,000 live births)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/09_lowest_recent_average_mmr.png",
  plot = lowest_recent_average_mmr_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 3. GDP PER CAPITA
# ============================================================

# ------------------------------------------------------------
# 3.1. Annual average GDP per capita (2000–2023)
# ------------------------------------------------------------

yearly_average_gdp <- data |>
  group_by(year) |>
  summarize(
    average_gdp_per_capita = mean(gdp_per_capita, na.rm = TRUE),
    countries_available = sum(!is.na(gdp_per_capita)),
    .groups = "drop"
  ) |>
  arrange(year)

yearly_average_gdp


# Figure 10. Annual average GDP per capita

annual_average_gdp_plot <- yearly_average_gdp |>
  ggplot(aes(x = year, y = average_gdp_per_capita)) +
  geom_point(size = 1.5, color = "steelblue") +
  geom_line(linewidth = 0.7, color = "steelblue") +
  labs(
    title = "Annual Average GDP per Capita",
    subtitle = "Yearly mean across the 15 selected countries, 2000–2023",
    x = "Year",
    y = "GDP per capita (constant US$)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/10_annual_average_gdp.png",
  plot = annual_average_gdp_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 3.2. GDP per capita trends by country
# ------------------------------------------------------------

# Figure 11. Annual GDP per capita trends by country

gdp_country_trends_plot <- data |>
  ggplot(aes(x = year, y = gdp_per_capita, color = fct_reorder2(
    country,
    year,
    gdp_per_capita
  )
  )) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "GDP per Capita Trends by Country",
    subtitle = "Annual country-level trends across the study period, 2000–2023",
    x = "Year",
    y = "GDP per capita (constant US$)",
    color = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio
ggsave(
  filename = "outputs/figures/11_gdp_trends_by_country.png",
  plot = gdp_country_trends_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 3.3. Average GDP per capita by country (2000–2023)
# ------------------------------------------------------------

average_gdp_by_country <- data |>
  group_by(country) |>
  summarize(
    average_gdp_per_capita = mean(gdp_per_capita, na.rm = TRUE),
    observations_available = sum(!is.na(gdp_per_capita)),
    .groups = "drop"
  ) |>
  arrange(desc(average_gdp_per_capita))

highest_five_average_gdp <- average_gdp_by_country |>
  slice_head(n = 5)

lowest_five_average_gdp <- average_gdp_by_country |>
  slice_tail(n = 5)

average_gdp_by_country


# Figure 12. Five countries with the highest average GDP per capita

highest_average_gdp_plot <- highest_five_average_gdp |>
  ggplot(aes(
    x = average_gdp_per_capita,
    y = reorder(country, average_gdp_per_capita)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Average GDP per Capita",
    subtitle = "Mean GDP per capita across available observations during 2000–2023",
    x = "Average GDP per capita (constant US$)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/12_highest_average_gdp.png",
  plot = highest_average_gdp_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 13. Five countries with the lowest average GDP per capita

lowest_average_gdp_plot <- lowest_five_average_gdp |>
  ggplot(aes(
    x = average_gdp_per_capita,
    y = reorder(country, desc(average_gdp_per_capita))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Average GDP per Capita",
    subtitle = "Mean GDP per capita across available observations during 2000–2023",
    x = "Average GDP per capita (constant US$)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/13_lowest_average_gdp.png",
  plot = lowest_average_gdp_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 3.4. Overall GDP per capita change by country (2000–2023)
# ------------------------------------------------------------

gdp_change_by_country <- data |>
  group_by(country) |>
  arrange(year, .by_group = TRUE) |>
  summarize(
    gdp_per_capita_2000 = first(gdp_per_capita),
    gdp_per_capita_2023 = last(gdp_per_capita),
    absolute_change = gdp_per_capita_2023 - gdp_per_capita_2000,
    percentage_change = (
      (gdp_per_capita_2023 - gdp_per_capita_2000) /
        gdp_per_capita_2000
    ) * 100,
    .groups = "drop"
  ) |>
  arrange(desc(percentage_change))

gdp_change_by_country


# ============================================================
# 4. FEMALE SECONDARY SCHOOL ENROLMENT
# ============================================================

# ------------------------------------------------------------
# 4.1. Annual average female secondary school enrolment
# ------------------------------------------------------------

yearly_average_female_enrollment <- data |>
  group_by(year) |>
  summarize(
    average_female_secondary_enrollment =
      mean(female_secondary_enrollment, na.rm = TRUE),
    countries_available = sum(!is.na(female_secondary_enrollment)),
    .groups = "drop"
  ) |>
  arrange(year)

yearly_average_female_enrollment


# Figure 14. Annual average female secondary school enrolment

annual_average_female_enrollment_plot <- yearly_average_female_enrollment |>
  ggplot(aes(x = year, y = average_female_secondary_enrollment)) +
  geom_point(size = 1.5, color = "steelblue") +
  geom_line(linewidth = 0.7, color = "steelblue") +
  labs(
    title = "Annual Average Female Secondary School Enrolment",
    subtitle = "Yearly mean across available country observations, 2000–2023",
    x = "Year",
    y = "Female secondary school enrolment (% gross)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/14_annual_average_female_enrollment.png",
  plot = annual_average_female_enrollment_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 4.2. Female secondary school enrolment trends by country
# ------------------------------------------------------------

# Figure 15. Female secondary school enrolment trends by country

country_order <- data |>
  filter(!is.na(female_secondary_enrollment)) |>
  mutate(
    country = fct_reorder2(
      country,
      year,
      female_secondary_enrollment
    )
  ) |>
  distinct(country) |>
  pull(country)

female_enrollment_country_trends_plot <- data |>
  ggplot(aes(
    x = year,
    y = female_secondary_enrollment,
    color = factor(country, levels = levels(country_order))
  )) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "Female Secondary School Enrollment Trends by Country",
    subtitle = "Annual country-level trends across the study period, 2000–2023",
    x = "Year",
    y = "Female secondary school enrollment (% gross)",
    color = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/15_female_enrollment_trends_by_country.png",
  plot = female_enrollment_country_trends_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 4.3. Average female secondary school enrollment by country
# ------------------------------------------------------------

average_female_enrollment_by_country <- data |>
  group_by(country) |>
  summarize(
    average_female_secondary_enrollment =
      mean(female_secondary_enrollment, na.rm = TRUE),
    observations_available = sum(!is.na(female_secondary_enrollment)),
    .groups = "drop"
  ) |>
  arrange(desc(average_female_secondary_enrollment))

highest_five_average_female_enrollment <- average_female_enrollment_by_country |>
  slice_head(n = 5)

lowest_five_average_female_enrollment <- average_female_enrollment_by_country |>
  slice_tail(n = 5)

average_female_enrollment_by_country


# Figure 16. Five countries with the highest average female enrolment

highest_average_female_enrollment_plot <- highest_five_average_female_enrollment |>
  ggplot(aes(
    x = average_female_secondary_enrollment,
    y = reorder(country, average_female_secondary_enrollment)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Average Female Secondary Enrolment",
    subtitle = "Mean female secondary school enrolment across available observations, 2000–2023",
    x = "Average female secondary school enrolment (% gross)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/16_highest_average_female_enrollment.png",
  plot = highest_average_female_enrollment_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 17. Five countries with the lowest average female enrollment

lowest_average_female_enrollment_plot <- lowest_five_average_female_enrollment |>
  ggplot(aes(
    x = average_female_secondary_enrollment,
    y = reorder(country, desc(average_female_secondary_enrollment))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Average Female Secondary Enrolment",
    subtitle = "Mean female secondary school enrolment across available observations, 2000–2023",
    x = "Average female secondary school enrolment (% gross)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/17_lowest_average_female_enrollment.png",
  plot = lowest_average_female_enrollment_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 5. ADOLESCENT FERTILITY RATE
# ============================================================

# ------------------------------------------------------------
# 5.1. Annual average adolescent fertility rate
# ------------------------------------------------------------

yearly_average_adolescent_fertility <- data |>
  group_by(year) |>
  summarize(
    average_adolescent_fertility_rate =
      mean(adolescent_fertility_rate, na.rm = TRUE),
    countries_available = sum(!is.na(adolescent_fertility_rate)),
    .groups = "drop"
  ) |>
  arrange(year)

yearly_average_adolescent_fertility


# Figure 18. Annual average adolescent fertility rate

annual_average_adolescent_fertility_plot <- yearly_average_adolescent_fertility |>
  ggplot(aes(x = year, y = average_adolescent_fertility_rate)) +
  geom_point(size = 1.5, color = "steelblue") +
  geom_line(linewidth = 0.7, color = "steelblue") +
  labs(
    title = "Annual Average Adolescent Fertility Rate",
    subtitle = "Yearly mean across available country observations, 2000–2023",
    x = "Year",
    y = "Births per 1,000 women aged 15–19",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/18_annual_average_adolescent_fertility.png",
  plot = annual_average_adolescent_fertility_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 5.2. Adolescent fertility rate trends by country
# ------------------------------------------------------------

# Figure 19. Adolescent fertility rate trends by country

adolescent_fertility_country_trends_plot <- data |>
  ggplot(aes(
    x = year,
    y = adolescent_fertility_rate,
    color = fct_reorder2(
      country,
      year,
      adolescent_fertility_rate
    )
  )) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "Adolescent Fertility Rate Trends by Country",
    subtitle = "Annual country-level trends across the study period, 2000–2023",
    x = "Year",
    y = "Births per 1,000 women aged 15–19",
    color = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/19_adolescent_fertility_trends_by_country.png",
  plot = adolescent_fertility_country_trends_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 5.3. Average adolescent fertility rate by country
# ------------------------------------------------------------

average_adolescent_fertility_by_country <- data |>
  group_by(country) |>
  summarize(
    average_adolescent_fertility_rate =
      mean(adolescent_fertility_rate, na.rm = TRUE),
    observations_available = sum(!is.na(adolescent_fertility_rate)),
    .groups = "drop"
  ) |>
  arrange(desc(average_adolescent_fertility_rate))

highest_five_average_adolescent_fertility <- average_adolescent_fertility_by_country |>
  slice_head(n = 5)

lowest_five_average_adolescent_fertility <- average_adolescent_fertility_by_country |>
  slice_tail(n = 5)

average_adolescent_fertility_by_country


# Figure 20. Five countries with the highest average adolescent fertility

highest_average_adolescent_fertility_plot <- highest_five_average_adolescent_fertility |>
  ggplot(aes(
    x = average_adolescent_fertility_rate,
    y = reorder(country, average_adolescent_fertility_rate)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Average Adolescent Fertility Rate",
    subtitle = "Mean adolescent fertility rate across available observations, 2000–2023",
    x = "Births per 1,000 women aged 15–19",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/20_highest_average_adolescent_fertility.png",
  plot = highest_average_adolescent_fertility_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 21. Five countries with the lowest average adolescent fertility

lowest_average_adolescent_fertility_plot <- lowest_five_average_adolescent_fertility |>
  ggplot(aes(
    x = average_adolescent_fertility_rate,
    y = reorder(country, desc(average_adolescent_fertility_rate))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Average Adolescent Fertility Rate",
    subtitle = "Mean adolescent fertility rate across available observations, 2000–2023",
    x = "Births per 1,000 women aged 15–19",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/21_lowest_average_adolescent_fertility.png",
  plot = lowest_average_adolescent_fertility_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 6. HEALTH-SYSTEM INDICATORS
# ============================================================

# ------------------------------------------------------------
# 6.1. DPT immunization
# ------------------------------------------------------------

# 6.1.1. Annual average DPT immunization coverage

yearly_average_dpt_immunization <- data |>
  group_by(year) |>
  summarize(
    average_dpt_immunization = mean(dpt_immunization, na.rm = TRUE),
    countries_available = sum(!is.na(dpt_immunization)),
    .groups = "drop"
  ) |>
  arrange(year)

yearly_average_dpt_immunization


# Figure 22. Annual average DPT immunization coverage

annual_average_dpt_plot <- yearly_average_dpt_immunization |>
  ggplot(aes(x = year, y = average_dpt_immunization)) +
  geom_point(size = 1.5, color = "steelblue") +
  geom_line(linewidth = 0.7, color = "steelblue") +
  labs(
    title = "Annual Average DPT Immunization Coverage",
    subtitle = "Yearly mean across available country observations, 2000–2023",
    x = "Year",
    y = "DPT immunization coverage (%)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/22_annual_average_dpt_immunization.png",
  plot = annual_average_dpt_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 6.1.2. DPT immunization trends by country

# Figure 23. Annual DPT immunization trends by country

dpt_country_trends_plot <- data |>
  ggplot(aes(x = year, y = dpt_immunization, color = fct_reorder2(
    country,
    year,
    dpt_immunization
  ))) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "DPT Immunization Coverage Trends by Country",
    subtitle = "Annual country-level trends across the study period, 2000–2023",
    x = "Year",
    y = "DPT immunization coverage (%)",
    color = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/23_dpt_immunization_trends_by_country.png",
  plot = dpt_country_trends_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 6.1.3. Average DPT immunization coverage by country (2018–2023)

recent_average_dpt_by_country <- data |>
  filter(year >= 2018, year <= 2023) |>
  group_by(country) |>
  summarize(
    average_dpt_immunization = mean(dpt_immunization, na.rm = TRUE),
    observations_available = sum(!is.na(dpt_immunization)),
    .groups = "drop"
  ) |>
  arrange(desc(average_dpt_immunization))

highest_five_recent_average_dpt <- recent_average_dpt_by_country |>
  slice_head(n = 5)

lowest_five_recent_average_dpt <- recent_average_dpt_by_country |>
  slice_tail(n = 5)

recent_average_dpt_by_country


# Figure 24. Five countries with the highest average DPT coverage

highest_recent_average_dpt_plot <- highest_five_recent_average_dpt |>
  ggplot(aes(
    x = average_dpt_immunization,
    y = reorder(country, average_dpt_immunization)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Average DPT Immunization Coverage",
    subtitle = "Mean coverage across available observations during 2018–2023",
    x = "Average DPT immunization coverage (%)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/24_highest_recent_average_dpt.png",
  plot = highest_recent_average_dpt_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 25. Five countries with the lowest average DPT coverage

lowest_recent_average_dpt_plot <- lowest_five_recent_average_dpt |>
  ggplot(aes(
    x = average_dpt_immunization,
    y = reorder(country, desc(average_dpt_immunization))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Average DPT Immunization Coverage",
    subtitle = "Mean coverage across available observations during 2018–2023",
    x = "Average DPT immunization coverage (%)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/25_lowest_recent_average_dpt.png",
  plot = lowest_recent_average_dpt_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 6.2. Current health expenditure per capita
# ------------------------------------------------------------

# 6.2.1. Annual average current health expenditure per capita

yearly_average_health_expenditure <- data |>
  group_by(year) |>
  summarize(
    average_health_expenditure_per_capita =
      mean(health_expenditure_pc, na.rm = TRUE),
    countries_available = sum(!is.na(health_expenditure_pc)),
    .groups = "drop"
  ) |>
  arrange(year)

yearly_average_health_expenditure


# Figure 26. Annual average current health expenditure per capita

annual_average_health_expenditure_plot <- yearly_average_health_expenditure |>
  ggplot(aes(x = year, y = average_health_expenditure_per_capita)) +
  geom_point(size = 1.5, color = "steelblue") +
  geom_line(linewidth = 0.7, color = "steelblue") +
  labs(
    title = "Annual Average Current Health Expenditure per Capita",
    subtitle = "Yearly mean across available country observations, 2000–2023",
    x = "Year",
    y = "Current health expenditure per capita (current US$)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/26_annual_average_health_expenditure.png",
  plot = annual_average_health_expenditure_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 6.2.2. Current health expenditure per capita trends by country

# Figure 27. Annual current health expenditure trends by country

health_expenditure_country_trends_plot <- data |>
  ggplot(aes(x = year, y = health_expenditure_pc, color = fct_reorder2(
    country,
    year,
    health_expenditure_pc
  )
  )) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "Current Health Expenditure per Capita Trends by Country",
    subtitle = "Annual country-level trends across the study period, 2000–2023",
    x = "Year",
    y = "Current health expenditure per capita (current US$)",
    color = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/27_health_expenditure_trends_by_country.png",
  plot = health_expenditure_country_trends_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 6.2.3. Average current health expenditure per capita by country (2018–2023)

recent_average_health_expenditure_by_country <- data |>
  filter(year >= 2018, year <= 2023) |>
  group_by(country) |>
  summarize(
    average_health_expenditure_per_capita =
      mean(health_expenditure_pc, na.rm = TRUE),
    observations_available = sum(!is.na(health_expenditure_pc)),
    .groups = "drop"
  ) |>
  arrange(desc(average_health_expenditure_per_capita))

highest_five_recent_average_health_expenditure <- recent_average_health_expenditure_by_country |>
  slice_head(n = 5)

lowest_five_recent_average_health_expenditure <- recent_average_health_expenditure_by_country |>
  slice_tail(n = 5)

recent_average_health_expenditure_by_country


# Figure 28. Five countries with the highest average health expenditure

highest_recent_average_health_expenditure_plot <- highest_five_recent_average_health_expenditure |>
  ggplot(aes(
    x = average_health_expenditure_per_capita,
    y = reorder(country, average_health_expenditure_per_capita)
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Highest Average Current Health Expenditure",
    subtitle = "Mean expenditure per capita across available observations during 2018–2023",
    x = "Average current health expenditure per capita (current US$)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/28_highest_recent_average_health_expenditure.png",
  plot = highest_recent_average_health_expenditure_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Figure 29. Five countries with the lowest average health expenditure

lowest_recent_average_health_expenditure_plot <- lowest_five_recent_average_health_expenditure |>
  ggplot(aes(
    x = average_health_expenditure_per_capita,
    y = reorder(country, desc(average_health_expenditure_per_capita))
  )) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Five Countries with the Lowest Average Current Health Expenditure",
    subtitle = "Mean expenditure per capita across available observations during 2018–2023",
    x = "Average current health expenditure per capita (current US$)",
    y = "Country",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/29_lowest_recent_average_health_expenditure.png",
  plot = lowest_recent_average_health_expenditure_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 7. DATASET COMPLETENESS AND MISSINGNESS
# ============================================================

# ------------------------------------------------------------
# 7.1. Overall missingness by indicator
# ------------------------------------------------------------

missingness_by_indicator <- data |>
  summarize(
    across(
      all_of(indicator_columns),
      list(
        missing_observations = ~sum(is.na(.)),
        missing_percentage = ~mean(is.na(.)) * 100
      )
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = c("indicator", ".value"),
    names_pattern = "(.*)_(missing_observations|missing_percentage)"
  ) |>
  arrange(desc(missing_percentage))

missingness_by_indicator

write_csv(
  missingness_by_indicator,
  "outputs/tables/03_missingness_by_indicator.csv"
)


# Figure 30. Percentage of missing observations by indicator

missingness_by_indicator_plot <- ggplot(
  missingness_by_indicator,
  aes(
    x = reorder(indicator, missing_percentage),
    y = missing_percentage
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Missing Data by Indicator",
    subtitle = "Percentage of missing observations across the study period, 2000–2023",
    x = "Indicator",
    y = "Missing observations (%)",
    caption = "Source: World Bank, World Development Indicators (WDI), retrieved using the WDI R package."
  ) +
  theme_portfolio

ggsave(
  filename = "outputs/figures/30_missingness_by_indicator.png",
  plot = missingness_by_indicator_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# 7.2. Data availability by country and indicator
# ------------------------------------------------------------

missingness_by_country <- data |>
  group_by(country) |>
  summarize(
    across(
      all_of(indicator_columns),
      ~sum(!is.na(.))
    ),
    .groups = "drop"
  ) |>
  arrange(country)

missingness_by_country

write_csv(
  missingness_by_country,
  "outputs/tables/04_data_availability_by_country.csv"
)


