
# Maternal Mortality and Its Socioeconomic and Health-System Correlates in 15 Selected Countries (2000–2023)

An end-to-end R project examining maternal mortality trends and their associations with selected socioeconomic and health-system indicators across 15 countries between 2000 and 2023. The project uses World Bank data and combines data collection, cleaning, descriptive analysis, visualization, and statistical analysis.

## Research Questions

1. How did the maternal mortality ratio (MMR) change across the 15 selected countries between 2000 and 2023?
2. How is MMR associated with GDP per capita, female secondary school enrolment, adolescent fertility, and health expenditure per capita?

## Data

- **Source:** World Bank, World Development Indicators (WDI).
- **Data collection:** The WDI R package.
- **Coverage:** 15 countries over 24 years (2000–2023), giving 360 country-year observations.
- **Countries:** Egypt, Bangladesh, India, Pakistan, Nepal, Nigeria, Ethiopia, Kenya, Ghana, Tanzania, Uganda, Rwanda, Senegal, South Africa, and Malawi.

The countries were selected to provide a geographically varied comparison across Africa and South Asia, including countries with different maternal mortality and socioeconomic contexts. This is an author-selected sample, not a representative sample of all low- and middle-income countries.

### Indicators

| Indicator | WDI code | Description | Analysis |
|---|---|---|---|
| Maternal mortality ratio (MMR) | `SH.STA.MMRT` | Maternal deaths per 100,000 live births (modelled estimate) | Main outcome |
| GDP per capita | `NY.GDP.PCAP.KD` | GDP per capita (constant US$) | Descriptive and regression |
| Female secondary enrolment | `SE.SEC.ENRR.FE` | Female secondary school enrolment (% gross) | Descriptive and regression |
| Adolescent fertility rate | `SP.ADO.TFRT` | Births per 1,000 women aged 15–19 | Descriptive and regression |
| Health expenditure per capita | `SH.XPD.CHEX.PC.CD` | Current health expenditure per capita (current US$) | Descriptive and regression |
| DPT immunisation | `SH.IMM.IDPT` | DPT immunisation (% of children aged 12–23 months) | Descriptive only |
| Skilled birth attendance | `SH.STA.BRTC.ZS` | Births attended by skilled health staff (%) | Excluded from main analysis |
| Antenatal care (at least 4 visits) | `SH.STA.ANV4.ZS` | Pregnant women receiving at least four antenatal visits (%) | Excluded from main analysis |

### Missing Data

MMR, GDP per capita, adolescent fertility, DPT immunisation, and health expenditure have complete coverage across the 360 observations.

Missingness affects the other indicators:

- Female secondary enrolment: approximately 24% missing across the full study period.
- Skilled birth attendance: approximately 66% missing.
- Antenatal care (at least 4 visits): approximately 71% missing.

During 2018–2023, skilled birth attendance was available for only 16 of 90 country-year observations, and antenatal care for 18 of 90. These two indicators were therefore excluded from the main statistical analysis. Female secondary enrolment was retained, although its smaller analysis sample is acknowledged.

## Project Structure

```text
maternal-mortality-analysis/
│
├── README.md
├── 01_data_collection.R
├── 02_data_cleaning_and_exploration.R
├── 03_descriptive_analysis.R
├── 04_statistical_analysis.R
│
├── data/
│   ├── raw/
│   │   └── world_bank_raw_data.csv
│   │
│   └── cleaned/
│       ├── maternal_mortality_clean.csv
│       └── indicator_reference.csv
│
└── outputs/
│   ├── figures/    38 PNG figures
│   └── tables/     7 CSV summary tables
│  
├──  maternal_mortality_report.html
├──  maternal_mortality_report.qmd
└──MMR.Rproj
```

## Analysis Workflow

| Script | Purpose |
|---|---|
| `01_data_collection.R` | Retrieves the selected indicators from the World Bank, creates an indicator reference table, and saves the raw dataset. |
| `02_data_cleaning_and_exploration.R` | Renames variables, examines the dataset, assesses missingness and indicator availability, creates logarithmic variables, and exports the cleaned dataset. |
| `03_descriptive_analysis.R` | Examines MMR trends, country comparisons, rankings, socioeconomic and health-system indicators, and data completeness. Produces 30 figures and four summary tables. |
| `04_statistical_analysis.R` | Examines associations using Spearman correlation and simple linear regression. Produces eight figures and two final statistical summary tables. |

The project produces **38 figures** and **7 CSV tables** in total.

## Methods

### 1. Data Collection and Preparation

Data were retrieved from the World Bank's World Development Indicators for the selected countries and study period. Variables were renamed using descriptive names, and the dataset was examined for completeness and consistency.

Natural logarithms were calculated for MMR and GDP per capita to prepare the variables for regression analysis.

### 2. Descriptive Analysis

The descriptive analysis examines:

- Annual mean and median MMR across the selected countries.
- The interquartile range of MMR over time.
- Individual country MMR trends from 2000 to 2023.
- Country-level changes and comparisons between 2000 and 2023.
- Country rankings by MMR.
- Recent average MMR during 2018–2023.
- Trends and country comparisons for GDP per capita, female secondary enrolment, adolescent fertility, DPT immunisation, and health expenditure.
- Missing data and indicator availability.

### 3. Statistical Analysis

Four predictors were examined separately in relation to MMR:

1. GDP per capita.
2. Female secondary school enrolment.
3. Adolescent fertility rate.
4. Health expenditure per capita.

Two statistical methods were used:

- **Spearman's rank correlation:** to examine the direction and strength of monotonic associations.
- **Simple linear regression:** to examine the relationship between each predictor and log-transformed MMR.

The regression models were:

| Predictor | Regression model |
|---|---|
| GDP per capita | `log(MMR) ~ log(GDP per capita)` |
| Female secondary enrolment | `log(MMR) ~ female secondary enrolment` |
| Adolescent fertility | `log(MMR) ~ adolescent fertility rate` |
| Health expenditure | `log(MMR) ~ log(health expenditure per capita)` |

GDP and health expenditure were log-transformed, giving log-log models. Their coefficients can be interpreted as elasticities. Female secondary enrolment and adolescent fertility were not log-transformed, giving semi-log models.

For each analysis, the dataset included each country's latest available observation between 2018 and 2023, provided both MMR and the relevant predictor were available. Each predictor therefore has its own analysis sample:

- GDP per capita: 15 countries.
- Female secondary enrolment: 13 countries.
- Adolescent fertility: 15 countries.
- Health expenditure per capita: 15 countries.

The female enrolment observations comprise 11 countries in 2023, one in 2022, and one in 2021. The other three analyses use 2023 observations for all 15 countries.

## Key Findings

### Descriptive Findings

- **MMR declined substantially.** The average MMR across the 15 countries decreased from approximately 514 in 2000 to 222 in 2023, a reduction of about 57%.
- **The median also declined.** Median MMR decreased from 480 to 170 per 100,000 live births, a reduction of approximately 65%.
- **Progress varied between countries.** Most countries experienced reductions of around 50–78%. Nigeria had the smallest reduction (approximately 13%), followed by Kenya (28%) and South Africa (33%).
- **Nigeria remained a clear outlier.** Its MMR was 993 in 2023, compared with 276 in Tanzania, the next highest country. Excluding Nigeria, the 2023 country average was approximately 167.
- **Egypt had the lowest MMR in both comparison years.** Its MMR decreased from 53 in 2000 to 17 in 2023.
- **The annual mean showed movement during 2021–2022.** It increased by approximately 7.3% in 2021 before decreasing by 14.1% in 2022. These changes should be interpreted cautiously because MMR values are modelled estimates.

The socioeconomic and health-system indicators also showed overall changes between 2000 and 2023:

- Average GDP per capita increased from approximately US$1,126 to US$1,921 (constant US$).
- Average adolescent fertility decreased from approximately 111 to 66 births per 1,000 women aged 15–19.
- Average DPT immunisation increased from approximately 68% to 88%.
- Average health expenditure increased from approximately US$32 to US$96 per capita (current US$).

### Statistical Findings

| Predictor | n | Spearman's ρ | Spearman p-value | Regression coefficient (95% CI) | Regression p-value | R² |
|---|---:|---:|---:|---:|---:|---:|
| GDP per capita (log-log) | 15 | −0.386 | 0.156 | −0.569 (−1.327, 0.189) | 0.129 | 16.8% |
| Female secondary enrolment | 13 | −0.544 | 0.055 | −0.017 (−0.038, 0.005) | 0.123 | 20.2% |
| Adolescent fertility rate | 15 | +0.468 | 0.079 | +0.013 (−0.002, 0.028) | 0.088 | 20.7% |
| Health expenditure (log-log) | 15 | −0.489 | 0.064 | −0.446 (−1.109, 0.217) | 0.170 | 14.0% |

All four associations were in the expected direction:

- Higher GDP per capita was associated with lower MMR.
- Higher female secondary enrolment was associated with lower MMR.
- Higher adolescent fertility was associated with higher MMR.
- Higher health expenditure per capita was associated with lower MMR.

However, **none of the four regression associations was statistically significant at the 5% level**. The Spearman correlations were also not statistically significant at this threshold.

The results should not be interpreted as evidence that these indicators have no relationship with maternal mortality. The small country-level samples limit statistical power, and the analysis examines each predictor separately rather than adjusting for other factors.

## Selected Figures

### Maternal Mortality Trends

![Annual median maternal mortality ratio](outputs/figures/02_annual_median_mmr.png)

![Maternal mortality ratio trends by country](outputs/figures/03_mmr_trends_by_country.png)

### Statistical Analysis

![GDP per capita and maternal mortality regression](outputs/figures/32_gdp_regression_plot.png)

![Female secondary enrolment and maternal mortality regression](outputs/figures/34_female_enrollment_regression_plot.png)

All 38 figures are available in `outputs/figures/`. The summary tables are saved in `outputs/tables/`.

## Limitations

- **Selected country sample:** The 15 countries were selected purposively and are not representative of all low- and middle-income countries.
- **Small statistical samples:** Regression analyses include only 13–15 countries, limiting statistical power.
- **Associations, not causation:** The models are simple and unadjusted. They do not establish causal relationships or account for potential confounding factors.
- **Single observation per country:** The regression analyses use the latest available observation within 2018–2023 rather than the full time series. The observation year differs for female enrolment.
- **Modelled MMR estimates:** The maternal mortality values are modelled estimates rather than direct annual counts of maternal deaths.
- **Different currency bases:** GDP per capita is measured in constant US$, whereas health expenditure is measured in current US$. Changes in health expenditure may therefore reflect inflation and exchange-rate movements as well as changes in spending.
- **Influence of high values:** Nigeria's high MMR substantially affects the overall country mean, particularly in 2023.
- **Missing data:** Skilled birth attendance and antenatal care were excluded from the main analysis because of substantial missingness. Female enrolment also has incomplete coverage.

## How to Run the Project

### 1. Install the Required Packages

Run the following command in R:

```r
install.packages(c("tidyverse", "WDI", "broom"))
```

### 2. Open the Project

Open the project folder in RStudio or set the working directory to the project root.

### 3. Check the Folder Structure

Make sure the required data and output folders exist. In particular, `outputs/tables/` should exist before running script 02, which saves an indicator-availability table.

You can create it using:

```r
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
```

### 4. Run the Scripts in Order

Run scripts 01 to 04:

1. `01_data_collection.R`
2. `02_data_cleaning_and_exploration.R`
3. `03_descriptive_analysis.R`
4. `04_statistical_analysis.R`

The raw dataset is included in the repository, so the analysis can begin with script 02 without rerunning data collection. Script 01 requires an internet connection if you want to retrieve an updated dataset.

---

**Data source:** World Bank, World Development Indicators (WDI). Maternal mortality ratio data are modelled estimates.
