# CDC BRFSS — Stroke Prevalence and Behavioral Risk Analysis
An interactive R Shiny dashboard exploring associations between stroke
prevalence and health indicators across selected U.S. states.

## Project Overview
- Study period: 2016–2025
- Geographic coverage: 12 states across four U.S. Census regions
- Population: Adults aged 18 and older
- Seven health indicators
- 720 trend observations
- 120 state-year association observations

## Health Indicators
- Stroke
- Obesity
- Heavy drinking
- Physical inactivity
- Diabetes
- Hypertension
- High blood cholesterol

## Dashboard Features

### View 1: Prevalence Trends
- Interactive health indicator, region and state filters
- Longitudinal prevalence visualizations
- 95% confidence intervals
- Regional comparisons

### View 2: Associations
- Scatterplots comparing stroke prevalence with health indicators
- Linear regression and R-squared metrics
- Regional and state-level comparisons
- Interactive filters and downloadable data

## Data Source
Centers for Disease Control and Prevention (CDC):
Behavioral Risk Factor Surveillance System (BRFSS).
[CDC BRFSS Prevalence Dataset]([https://data.cdc.gov/dttw-5yxu](https://data.cdc.gov/Behavioral-Risk-Factors/Behavioral-Risk-Factor-Surveillance-System-BRFSS-P/dttw-5yxu/data_preview))

## Technology Stack
- R
- Shiny
- ggplot2
- dplyr
- tidyr
- readxl
- readr
- writexl
- patchwork

## Running the Dashboard
Install the required R packages:

```r
install.packages(c(
  "shiny", "ggplot2", "dplyr", "tidyr",
  "readxl", "readr", "writexl", "patchwork"
))
```

Download the repository and set your R working directory
to the project folder.

If the processed datasets are not already available in the
Data folder, run:

```r
source("DataAnalysis_Final.R")
```

Then launch the application:

```r
shiny::runApp("FinalApp.R")
```

## Limitations
- The analysis uses aggregated state-level prevalence estimates.
- Observed associations do not establish causation.
- Repeated state-year observations may not be statistically independent.
- Selected states do not represent their entire Census regions.
- Some indicators have incomplete annual coverage.

## Contributors
- Aliya Shaikh
- Mansi Puthenveetil Joseph

Completed as part of STAT 663 — Statistical Graphics and
Data Visualization at George Mason University.
