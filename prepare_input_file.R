##############################################################
# PREPARE_INPUT_FILES.R
#
# Reads in Excel spreadsheets provided by Scottish Government
# for use in the emissions dashboard, and combines data for
# each health board and each financial year into a single csv
# file for ingestion into the Seer platform
#
# Version Control:
#   v1: initial version (C. Hay, July 2025)
#
##############################################################


library(here)
library(dplyr)
library(readr)
library(stringr)
library(readxl)
library(purrr)

# FUNCTIONS
# *********

read_emissions_files <- function(filename, df){
  
  # read in data from all reporting sheets
  
  # * naming is not consistent but they should all contain the reporting year so look for sheets with "20" in the name
  # * variable types for a given column are different for different HBs so convert everything to character to avoid
  #   issues with binding rows
  # * filter out any columns where "Resource" is blank to remove additional text (calculation of totals) that is not
  #   needed
  
  data_temp <- tibble(sheet = excel_sheets(filename)) %>% 
    mutate(data = map(sheet, ~read_xlsx(filename, .))) %>% 
    filter(grepl("20",sheet)) %>%
    mutate(data = map(data, ~ .x %>% 
                        mutate_all(as.character))) %>%
    unnest(data) %>%
    filter(!is.na(Resource))
  
  # add identifiers for health board and reporting/financial year
  data_temp$HB <- str_extract(filename, "[^_]+(?=\\.xlsx$)")
  data_temp$`Financial Year` <- str_sub(data_temp$sheet, -7, -1)
  
  df <- bind_rows(df, data_temp)
  
  return(df)
  
}

##############################################################

# MAIN
# ****

# read in health board lookup data
HB_lookup <- read.csv(here("Data/health_board_lookup.csv"))

# list files in folder
# filename must be "carbon accounting template_<Health board>"
excel_files <- list.files(
  here("Data"),
  pattern = "carbon accounting template",
  full.names = TRUE
)

# ** STILL TO BE DONE **
# validation 
# - are the expected number of files present?
# - are the file names as expected i.e. can we identify each of the required health boards
# - are the sheets named appropriately i.e. do they contain the financial year in the sheet name
#   in the format "202x-2y"?
# - are the expected columnns present?  Are there any additional unexpected columns?

# read in data
emissions_data <- data.frame()

emissions_data <- bind_rows(lapply(excel_files, read_emissions_files, emissions_data))

# tidy up data
emissions_data <- emissions_data %>%
  # convert data columns from character to numeric
  mutate(`Consumption volume` = as.numeric(`Consumption volume`),
         `Emissions Factor - Scope 1` = as.numeric(`Emissions Factor - Scope 1`),
         `Emissions Factor - Scope 2` = as.numeric(`Emissions Factor - Scope 2`),
         `Emissions Factor - Scope 3` = as.numeric(`Emissions Factor - Scope 3`),
         `Reportable CO2e - Scope 1 - tonnes` = as.numeric(`Reportable CO2e - Scope 1 - tonnes`),
         `Reportable CO2e - Scope 2 - tonnes` = as.numeric(`Reportable CO2e - Scope 2 - tonnes`),
         `Reportable CO2e - Scope 3 - tonnes` = as.numeric(`Reportable CO2e - Scope 3 - tonnes`),
         `Total Reportable CO2e` = as.numeric(`Total Reportable CO2e`)
         ) %>%
  # rename columns
  rename("Reportable CO2e - Scope 1" = "Reportable CO2e - Scope 1 - tonnes",
         "Reportable CO2e - Scope 2" = "Reportable CO2e - Scope 2 - tonnes",
         "Reportable CO2e - Scope 3" = "Reportable CO2e - Scope 3 - tonnes",
         "Reportable CO2e - Total" = "Total Reportable CO2e") %>%
  # add health board name and code
  left_join(HB_lookup, by = "HB") %>%
  # reorder columns and drop unnecessary columns
  select(c(20,19,18,2:14))

# write final dataset to file
write.csv(emissions_data, "emissions_data.csv", row.names = FALSE, na = "")
