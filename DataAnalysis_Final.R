# **RUN THIS FIRST BEFORE RUNNING THE APP** -- UNZIP THE FOLDER AS IS 
# Regional BRFSS Data Preparation


# Load libraries
library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(writexl)


# 1. LOAD ORIGINAL CDC DATASET
brfss_original_data <- read_excel("Data/BRFSS_Original.xlsx")

# Check original dataset
dim(brfss_original_data)
names(brfss_original_data)


# 2. SELECT STATES AND FILTER DATA: Filters out the states of interest for the app
selected_states <- c(
  "New York", "Connecticut", "Massachusetts",
  "Illinois", "Ohio", "Michigan",
  "Virginia", "Maryland", "Texas",
  "Oregon", "Washington", "Colorado"
)

brfss_app <- brfss_original_data %>%
  filter(
    Year >= 2016,
    Year <= 2025,
    Locationdesc %in% selected_states,
    Break_Out == "Overall",
    Break_Out_Category == "Overall"
  )

dim(brfss_app)



# 3. ADD REGIONS: Categorize the selected states of interest into regions. 
brfss_app <- brfss_app %>%
  mutate(
    Region = case_when(
      Locationdesc %in% c(
        "New York", "Connecticut", "Massachusetts"
      ) ~ "Northeast",
      
      Locationdesc %in% c(
        "Illinois", "Ohio", "Michigan"
      ) ~ "Midwest",
      
      Locationdesc %in% c(
        "Virginia", "Maryland", "Texas"
      ) ~ "South",
      
      Locationdesc %in% c(
        "Oregon", "Washington", "Colorado"
      ) ~ "West",
      
      TRUE ~ NA_character_
    )
  )

# Verify region assignments
brfss_app %>%
  distinct(Region, Locationdesc) %>%
  arrange(Region, Locationdesc) %>%
  print(n = Inf)



# 4. SELECT THE SEVEN INDICATORS: Health conditions of interest. 
brfss_indicators <- brfss_app %>%
  mutate(
    Indicator = case_when(
      
      Topic == "Cardiovascular Disease" &
        grepl("stroke", Question, ignore.case = TRUE) &
        Response == "Yes" ~ "Stroke",
      
      Topic == "BMI Categories" &
        grepl("^Obese", Response,
              ignore.case = TRUE) ~ "Obesity",
      
      Topic == "Exercise" &
        grepl("participate in any physical activities",
              Question, ignore.case = TRUE) &
        Response == "No" ~ "Physical Inactivity",
      
      Topic == "Heavy Drinking" &
        Response == "Meet criteria for heavy drinking" ~
        "Heavy Drinking",
      
      Topic == "Diabetes" &
        grepl("diabetes", Question, ignore.case = TRUE) &
        Response == "Yes" ~ "Diabetes",
      
      Topic == "Cholesterol High" &
        Response == "Yes" ~ "High Blood Cholesterol",
      
      Topic == "High Blood Pressure" &
        Response == "Yes" ~ "Hypertension",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Indicator))

dim(brfss_indicators)

# Inspect selected question and response definitions
brfss_indicators %>%
  count(Indicator, Topic, Question, Response) %>%
  print(n = Inf)

# 5. CHECK INDICATOR AVAILABILITY
availability <- brfss_indicators %>%
  group_by(Region, Indicator, Locationdesc, Year) %>%
  summarise(
    Rows = n(),
    Valid_Estimates = sum(!is.na(Data_value)),
    .groups = "drop"
  )

print(availability, n = Inf)

write_csv(
  availability,
  "Data/regional_indicator_availability.csv"
)


# 6. CREATE TREND DATASET
trends_data <- brfss_indicators %>%
  filter(
    !is.na(Data_value),
    !is.na(Confidence_limit_Low),
    !is.na(Confidence_limit_High)
  ) %>%
  transmute(
    Year,
    Region,
    State = Locationdesc,
    Indicator,
    Prevalence = Data_value,
    CI_Low = Confidence_limit_Low,
    CI_High = Confidence_limit_High
  ) %>%
  arrange(Region, State, Indicator, Year)



# 7. DATA CHECKS AND VERIFICATION: Check for duplicates, invalid values for the confidence intervals, Indicator coverage, and the years available.
# Important to make the Trend data set

# Check duplicates
duplicates <- trends_data %>%
  count(State, Year, Indicator) %>%
  filter(n != 1)

print(duplicates)

# Check invalid values
invalid_values <- trends_data %>%
  filter(
    is.na(Prevalence) |
      is.na(CI_Low) |
      is.na(CI_High) |
      Prevalence < 0 |
      Prevalence > 100 |
      CI_Low < 0 |
      CI_High > 100 |
      Prevalence < CI_Low |
      Prevalence > CI_High
  )

print(invalid_values)

# Check indicator coverage
indicate <- trends_data %>%
  count(Region, State, Indicator, Year)

print(indicate, n = Inf)

# Check number of available years
year_coverage <- trends_data %>%
  group_by(Region, State, Indicator) %>%
  summarise(
    Available_Years = n_distinct(Year),
    .groups = "drop"
  )

print(year_coverage, n = Inf)

# Verify checks
stopifnot(
  nrow(duplicates) == 0,
  nrow(invalid_values) == 0,
  !any(is.na(trends_data$Region))
)



# 8. CREATE ASSOCIATION DATASET
associations_data <- trends_data %>%
  select(
    Year, Region, State,
    Indicator, Prevalence
  ) %>%
  pivot_wider(
    names_from = Indicator,
    values_from = Prevalence
  ) %>%
  arrange(Region, State, Year)



# 9. FINAL DATA CHECKS
#Useful for association data set to ensure the variables match across the data.


# Dataset dimensions
dim(trends_data)
dim(associations_data)

# Records by indicator and region
trends_data %>%
  count(Region, Indicator) %>%
  print(n = Inf)

# Association observations per region
associations_data %>%
  count(Region) %>%
  print(n = Inf)

# Missing values by indicator
colSums(is.na(associations_data))

# Check duplicate association keys
stopifnot(
  nrow(associations_data) ==
    nrow(distinct(associations_data, State, Year))
)

# Check matched observations per region and indicator
risk_factors <- c(
  "Obesity",
  "Physical Inactivity",
  "Heavy Drinking",
  "Diabetes",
  "Hypertension",
  "High Blood Cholesterol"
)

matched_counts <- associations_data %>%
  pivot_longer(
    cols = all_of(risk_factors),
    names_to = "Indicator",
    values_to = "Risk_Prevalence"
  ) %>%
  filter(
    !is.na(Risk_Prevalence),
    !is.na(Stroke)
  ) %>%
  count(Region, Indicator, name = "Matched_Points")

print(matched_counts, n = Inf)



# 10. SAVE REGIONAL DATASETS: Directly moves the Trends and the associations data to the Data file **DO NOT MOVE THE FILES OUT OF THE FOLDER.. IF MOVED, THEN RUN THIS DATA ANALYSIS CODE AGAIN**


write_xlsx(
  trends_data,
  "Data/regional_trends_data.xlsx"
)

write_xlsx(
  associations_data,
  "Data/regional_associations_data.xlsx"
)