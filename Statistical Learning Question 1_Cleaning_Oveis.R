# Load required libraries
install.packages("readxl")
install.packages("dplyr")
install.packages("tidyr")
install.packages("writexl")
install.packages("stringr")
install.packages("zoo")
library(readxl)
library(dplyr)
library(tidyr)
library(writexl)
library(stringr)
library(zoo)

# Set file paths (adjust if needed)
result_path <- "C:/BI/Statistical Learning/Assignment 1 Due date May 12 on 0900 Oclock/Data_HomeEx1/Question 1/Result_AK9_Dalarna_Kum2.xlsx"
election_path <- "C:/BI/Statistical Learning/Assignment 1 Due date May 12 on 0900 Oclock/Data_HomeEx1/Question 1/Dalarna_MunicipalElectionResults.xlsx"
income_path <- "C:/BI/Statistical Learning/Assignment 1 Due date May 12 on 0900 Oclock/Data_HomeEx1/Question 1/Dalarna_AverageIncome.xlsx"
education_path <- "C:/BI/Statistical Learning/Assignment 1 Due date May 12 on 0900 Oclock/Data_HomeEx1/Question 1/Dalarna_Population_HigherEducation.xlsx"

# Clean Result Data (Math passing rates)
result_data <- read_excel(result_path)
 
result_clean <- result_data %>%
  rename_with(~gsub("\\s+", "_", .)) %>%
  mutate(
    Municipality = trimws(Municipality),
    Year = as.integer(Year)
  ) %>%
  filter(Year < 2024)  # Remove 2024

# Clean Income Data
income_data <- read_excel(income_path)

income_clean <- income_data %>%
  rename_with(~gsub("\\s+", "_", .)) %>%
  mutate(
    Municipality = trimws(Municipality),
    Year = as.integer(Year)
  ) %>%
  select(Municipality, Year, Average_income, Median_income,Income_Inequality)

# Clean Education Data
education_data <- read_excel(education_path)
education_clean <- education_data %>%
  rename_with(~gsub("\\s+", "_", .)) %>%
  mutate(
    Municipality = trimws(Municipality),
    Year = as.integer(Year)
  ) %>%
  mutate(
    Total_Higher_Edu = `post-secondary_education,_less_than_3_years_(ISCED97_4+5B)` +
      `post-secondary_education_3_years_or_more_(ISCED97_5A)`,
    Population = as.numeric(Population),
    Higher_Edu_Share = round(100 * Total_Higher_Edu / Population, 2)
  ) %>%
  select(Municipality, Year, Higher_Edu_Share)


# Clean Election Data
election_data <- read_excel(election_path)  %>%
  fill(Municipality, .direction = "down")

# Step 1: Clean and trim election data
election_clean <- election_data %>%
  rename_with(~gsub("\\s+", "_", .)) %>%
  mutate(
    Municipality = trimws(Municipality),
    Year = as.integer(Election_Year)
  ) %>%
  select(-Election_Year)

# Step : Aggregate in case multiple rows exist per Municipality-Year
  election_aggregated <- election_clean %>%
  group_by(Municipality, Year) %>%
  summarise(across(where(is.numeric), sum, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    Total_Seats = rowSums(across(where(is.numeric))),
    left_share = (`The_Green_Party` + `The_Social_Democratic_Party` + `The_Left_Party`) / Total_Seats,
    right_share = (`The_Moderate_Party` + `The_Christian_Democratic_Party` + `The_Sweden_Democrats`) / Total_Seats
  )  %>%
  select(Municipality, Year, left_share, right_share)

# Step 2: Create year range 2014???2023
expanded_election <- expand_grid(
  Municipality = unique(election_aggregated$Municipality),
  Year = 2014:2023
)


# Step 3: Assign each year to its corresponding election year
expanded_election <- expanded_election %>%
  mutate(Election_Year = case_when(
    Year %in% 2014:2017 ~ 2014,
    Year %in% 2018:2021 ~ 2018,
    Year %in% 2022:2023 ~ 2022
  ))

# Step 4: Join with actual election data using mapped year
election_filled <- expanded_election %>%
  left_join(
    election_aggregated %>% rename(Election_Year = Year),
    by = c("Municipality", "Election_Year")
  ) %>%
  select(-Election_Year)

# Merge all datasets
merged_data <- result_clean %>%
  left_join(income_clean, by = c("Municipality", "Year")) %>%
  left_join(education_clean, by = c("Municipality", "Year")) %>%
  left_join(election_filled, by = c("Municipality", "Year"))

# Optional: Check for NA values or unmatched municipalities
summary(merged_data)

# Save final dataset
write_xlsx(merged_data, "Dalarna_Cleaned_Merged_Final.xlsx")
