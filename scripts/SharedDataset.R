# Build the table that will be shared via Zenodo:

library(tidyverse)
library(readxl)
library(openxlsx)
library(writexl)

oer <- read_excel("./data/raw/DISTILLER_OER Data Extraction_20261202_greylit.xlsx")

# Author data gotten from Datarama with Author, DOI, and Year checked in
# Reference Display Options for Full Text Screening

authors <- read_excel("./data/raw/distillersr-2025-_Scott_-_OER_-_Systematic_2026-10-08-16-22-31.xlsx")  

# First merge the author data into the main dataset:
authors <- authors |> 
  distinct(Refid, .keep_all = TRUE) |> 
  select(Refid, Author, DOI)

oer <- oer |> 
  left_join(authors)

# Remove the refid for the duplicated grey lit:
oer <- oer |> 
  filter(Refid != 9998)

# Drop unwanted columns, bring identifying columns to the front:
oer <- oer |> 
  select(!(Refid:Level)) |> 
  relocate(Author, DOI)

  
# Recode values in all outcome columns together via a function:

recode_outcome <- function(metric_outcome) {
  case_when(
             metric_outcome == "Decline (statistically significant)" ~ "Decline (Statistically significant)", 
             metric_outcome == "Improvement (statistically significant)"  ~ "Improvement (Statistically significant)",
             metric_outcome == "Reported decline (not noted to be statistically significant)" ~ "Reported Decline (Not noted to be statistically significant)",
             metric_outcome == "Reported Decline (not noted to be statistically significant)" ~ "Reported Decline (Not noted to be statistically significant)",
             metric_outcome == "Reported decline (Not noted to be statistically significant)" ~ "Reported Decline (Not noted to be statistically significant)",
             metric_outcome == "Reported decline (not noted to be statistically signficant)" ~ "Reported Decline (Not noted to be statistically significant)",
             metric_outcome == "Reprted decline (not noted to be stat sig)" ~ "Reported Decline (Not noted to be statistically significant)",
             metric_outcome == "Reported Improvement (not noted to be statistically significant)" ~ "Reported Improvement (Not noted to be statistically significant)",
             metric_outcome == "Reported improvement (not noted to be statistically significant)" ~ "Reported Improvement (Not noted to be statistically significant)",
             metric_outcome == "Reported Improvement (statistically significant" ~ "Improvement (Statistically significant)",
             metric_outcome == "Reported Improvement (statistically significant)" ~ "Improvement (Statistically significant)",
             metric_outcome == "No improvement or decline NO testing that author found meaningful" ~ "No meaningful improvement or decline (no significance test)", 
             metric_outcome == "Reported improvement (not noted to be statistically significant)" ~ "Reported Improvement (Not noted to be statistically significant)",
             metric_outcome == "No improvement or decline NO testing (or slight improvement/decline that the author specifically said was not significant)" ~ "No meaningful improvement or decline (no significance test)", 
             metric_outcome == "No improvement or decline NO TESTING that the author found meaningful" ~ "No meaningful improvement or decline (no significance test)",
             .default = metric_outcome
           )
}

# Apply function across metric columns:
oer <- oer |> 
  mutate(across(c(`Reported change in course completion rate in response to OER`,
                  `Reported change in retention rates in response to OER`,
                  `Reported change in persistence in response to OER`,
                  `Reported change in GPA in response to OER`,
                  `Reported change in assignment or exam grade in response to OER`,
                  `Reported change in DFWI rates in response to OER`), 
                recode_outcome))

write_xlsx(oer, "./data/processed/OER Systematic Review Extracted Data.xlsx")
