library(tidyverse)

# Step 1: Read your CSV file
TBDATA <- read_csv("TBDATA.csv")  

# Step 2: Replace blank cells and NA's with "N/A"
TBDATA_clean <- TBDATA %>%
  mutate(across(everything(), ~ ifelse(is.na(.) | . == "", "N/A", .)))

#Reformatting
library(dplyr)
TBDATA_clean <- TBDATA_clean %>%
  mutate(across(where(is.logical), as.character))
library(readr)
write_csv(TBDATA_clean, "TBDATA_clean.csv")
TBDATA_clean <- read_csv("TBDATA_clean.csv")

#Removing Duplicates
TBDATA_clean <- TBDATA_clean %>%
  { .[, !duplicated(as.list(.))] }
write_csv(TBDATA_clean, "TBDATA_clean.csv")


TBDATA_clean <- TBDATA_clean %>%
  mutate(CASE_MANAGER_NAME_COMBINED = coalesce(
    as.character(CASE_MANAGER_NAME_0),
    as.character(CASE_MANAGER_NAME_1)))

TBDATA_clean <- TBDATA_clean %>%
  mutate(CASE_MANAGER_PHONE_COMBINED = coalesce(
    as.character(CASE_MANAGER_PHONE_0),
    as.character(CASE_MANAGER_PHONE_1)))


library(dplyr)

TBDATA_clean <- TBDATA_clean %>%
  mutate(across(
    where(~ is.numeric(.) & max(., na.rm = TRUE) > 30000 & min(., na.rm = TRUE) > 20000),
    ~ as.Date(., origin = "1899-12-30")
  ))



# Count "N/A" per column (only in character columns)
na_string_counts <- sapply(TBDATA_clean, function(x) {
  if (is.character(x)) {
    sum(x == "N/A", na.rm = TRUE)
  } else {
    0
  }
})

# Convert to a data frame
na_string_table <- tibble::tibble(
  column = names(na_string_counts),
  na_string_count = as.integer(na_string_counts)
)

# View the table
print(na_string_table)

#Removing columns with too many missing data points all columns have 100+
library(dplyr)

TBDATA_clean <- TBDATA_clean %>%
  mutate(across(where(is.character), ~ na_if(., "N/A")))

na_over_2918 <- na_string_counts[na_string_counts > 2918]

na_table <- tibble::tibble(
  column = names(na_over_2918),
  na_count = as.integer(na_over_2918)
)

print(na_table)

TBDATA_clean <- TBDATA_clean %>%
  filter(rowSums(is.na(.)) <= 2918)

na_counts <- colSums(is.na(TBDATA_clean))
cols_to_remove <- names(na_counts[na_counts > 2918])

TBDATA_clean <- TBDATA_clean %>%
  select(-all_of(cols_to_remove))

write.csv(TBDATA_clean, "TBDATA_clean.csv", row.names = FALSE)

#count for descriptive stats
library(dplyr)

TBDATA_clean %>%
  count(RACE_0)

TBDATA_clean %>%
  count(GENDER)

TBDATA_clean %>%
  count(COUNTRY_OF_BIRTH, sort = TRUE) %>%
  print(n = Inf)

TBDATA_clean %>%
  count(CITY, sort = TRUE) %>%
  print(n = Inf)

TBDATA_clean %>%
  mutate(
    Month = format(`Create Date`, "%B"),
    Year = format(`Create Date`, "%Y")
  ) %>%
  count(Year)

TBDATA_clean %>%
  mutate(MonthYear = format(`Create Date`, "%Y-%m")) %>%
  count(MonthYear) %>%
  arrange(MonthYear) %>%
  print(n = Inf) %>%

TBDATA_clean %>%
  count(DIAGNOSIS_AGE, sort = TRUE) %>%
  print(n = Inf) %>%
  mutate(age_group = cut(DIAGNOSIS_AGE, breaks = seq(0, 100, by = 5), right = FALSE)) %>%
  group_by(age_group) %>%
  summarise(total = sum(n), .groups = "drop")

TBDATA_clean %>%
  count(DRUGS_PATIENT_ON_0, DRUGS_PATIENT_ON_1, DRUGS_PATIENT_ON_2, sort = TRUE) %>%
  print(n = Inf)



#Splitting into different cohorts for analysis 

# Automatically convert columns to appropriate types
TBDATA_clean <- type.convert(TBDATA_clean, as.is = TRUE)


TBDATA_clean <- TBDATA_clean %>%
  mutate(
    treatment_combo = paste(DRUGS_PATIENT_ON_0, DRUGS_PATIENT_ON_1, DRUGS_PATIENT_ON_2, sep = "_")) %>%

treatment_tables <- split(TBDATA_clean, TBDATA_clean$treatment_combo)

# Required libraries
library(dplyr)
library(writexl)

# Step 1: Create a classification function
classify_group <- function(drugs) {
  # Remove NAs
  drugs <- na.omit(drugs)
  unique_drugs <- unique(drugs)
  
  # Group 1: Rifampin-only (any number of repetitions, but ONLY Rifampin)
  if (length(unique_drugs) >= 1 && all(unique_drugs == "Rifampin")) {
    return("1_Rifampin_only")
  }
  
  # Group 2: Isoniazid-only (any number of repetitions, but ONLY Isoniazid)
  if (length(unique_drugs) >= 1 && all(unique_drugs == "Isoniazid")) {
    return("2_Isoniazid_only")
  }
  
  # Group 3: Isoniazid + Rifampin only
  if (all(unique_drugs %in% c("Isoniazid", "Rifampin")) && length(unique_drugs) == 2) {
    return("3_Isoniazid_Rifampin_only")
  }
  
  # Group 4: Isoniazid + Pyridoxine(B6), optionally Rifampin, but no other drugs
  if (all(unique_drugs %in% c("Isoniazid", "Pyridoxine(B6)", "Rifampin")) &&
      any(unique_drugs == "Isoniazid") && any(unique_drugs == "Pyridoxine(B6)")) {
    return("4_Isoniazid_Pyridoxine_plus_minus_Rifampin")
  }
  
  # Group 5: Other combinations (non-NA and not one of the above)
  if (length(unique_drugs) > 0) {
    return("5_Other")
  }
  
  # Group 6: All NA
  return("6_All_NA")
}

# Step 2: Apply classification to your data
TBDATA_clean <- TBDATA_clean %>%
  rowwise() %>%
  mutate(
    Treatment_Group = classify_group(c_across(starts_with("DRUGS_PATIENT_ON_")))
  ) %>%
  ungroup()

# Step 3: Split data into list of data frames by group
grouped_data <- split(TBDATA_clean, TBDATA_clean$Treatment_Group)

# Optional: shorten sheet names if any exceed Excel 31-character limit
names(grouped_data) <- substr(names(grouped_data), 1, 31)

# Step 4: Export to Excel
write_xlsx(grouped_data, path = "TB_Treatment_Groups.xlsx")

#Converting the Table to different sheets in an ex file

library(writexl)

names(treatment_tables) <- substr(names(treatment_tables), 1, 31)


write_xlsx(treatment_tables, path = "treatment_combinations.xlsx")


# Run these in R or RStudio
system("git config --global user.name 'Max Carcione'")
system("git config --global user.email 'Mdcarcione@gmail.com'")


