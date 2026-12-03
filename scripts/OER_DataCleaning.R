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
  select(Refid, Author)

oer <- oer |> 
  left_join(authors)

# Renaming easy columns:
oer <- oer |> 
  rename(year = `What year was the article published?`,
         institution_type = `What is the institution type? Select all applicable`,
         discipline = `What is the subject of the class[es]?`,
         student_total_text = `Number of students?`,
         student_control_text = `Number of Students as control?`,
         student_treatment_text = `Number of students in OER experimental group?`,
         intervention = `OER Experimental Intervention`,
         metric = `Metric[s] evaluated`,
         author = `Author`,
         refid = `Refid`,
         institution_number = `Multiple institutions or single institution? (Multiple if more than one insitution looked at regardless of if they were the same or different types).`,
         course_setting = `What is the setting?`,
         num_courses = `Number of Courses`,
         subject = `What is the subject of the class[es]?`,
         covid = `Did any of the classes take place during the spring of 2020?`,
         research_method = `Research method as identified by author`)

# Make each metric the new unit of observation (giving each metric its own row): 
oer <- oer |> 
  separate_longer_delim(metric, ",")

# Trim whitespace on metrics:
oer <- oer |> 
  mutate(metric = str_trim(metric))

# Create a new metric_outcome column, populated based on the value in the 
# metric column:
oer <- oer |> 
  mutate(
    metric_outcome = case_when(
    metric == "Assignment or exam grade"     ~ `Reported change in assignment or exam grade in response to OER`,
    metric == "Course completion rates"      ~ `Reported change in course completion rate in response to OER`,
    metric == "Course grade"                 ~ `Reported change in Course Grade in response to OER`,
    metric == "DFWI rates"                   ~ `Reported change in DFWI rates in response to OER`,
    metric == "GPA"                          ~ `Reported change in GPA in response to OER`,
    metric == "Persistence rates"            ~ `Reported change in persistence in response to OER`,
    metric == "Retention rates"              ~ `Reported change in retention rates in response to OER`,
    )
  )

# Standardize capitalization and wording in outcomes:
oer <- oer |> 
  mutate(metric_outcome =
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
  )

# Create a column for a generalized outcome (not indicating whether result was significant):
oer <- oer |> 
  mutate(metric_outcome_general =
           case_when(
             metric_outcome == "Decline (Statistically significant)" ~ "Decline",
             metric_outcome == "Improvement (Statistically significant)"  ~ "Improvement",
             metric_outcome == "No improvement or decline (with testing)" ~ "No improvement or decline",
             metric_outcome == "No meaningful improvement or decline (no significance test)" ~ "No improvement or decline",
             #metric_outcome == "No improvement or decline (or slight improvement/decline that the author specifically said was not significant)" ~ "No improvement or decline",
             #metric_outcome == "No improvement or decline that the author found meaningful" ~ "No improvement or decline",
             metric_outcome == "Reported Decline (Not noted to be statistically significant)" ~ "Decline",
             metric_outcome == "Reported Improvement (Not noted to be statistically significant)" ~ "Improvement",
             .default = "Not reported"
           )
  )

# Note: There is no metric reported for the Assignment or exam grade in 
# "Comparative Analysis of an Open Educational Resource Textbook and Commercial 
# Textbook on Student Outcomes in an Online Nursing Course" by Murphys & Winter
# and it will be excluded from analysis

oer |> 
  count(metric_outcome) |> 
  arrange(desc(n))

# Standardize institution_type capitalization:
oer <- oer |> 
  mutate(institution_type =
           case_when(
             institution_type == "University or college" ~ "University or College",
             institution_type == "University" ~ "University or College",
             institution_type == "Community college" ~ "Community College",
             .default = institution_type
           )
  )

# Reduce institution type column:
oer <- oer |> 
  mutate(institution_type = 
           case_when(
             str_detect(institution_type, ",") ~ "Multiple Institutions of Mixed Types",
             .default = institution_type
           ))

oer |> 
  count(institution_type)

# Format the columns for number of students as numeric data rather than strings:
oer <- oer |> 
  mutate(student_total = as.numeric(str_remove_all(student_total_text, ",")),
         student_control = as.numeric(str_remove_all(student_control_text, ",")),
         student_treatment = as.numeric(str_remove_all(student_treatment_text, ",")))

# For easy comparison to check what gets lost, view columns side by side:
oer |> 
  filter(is.na(student_total) | is.na(student_control) | is.na(student_treatment)) |> 
  select(student_total, student_total_text, student_control, student_control_text, student_treatment, student_treatment_text) |> 
  View()
     

# Produce a dataframe for creating visualizations:
oer_viz <- oer |> 
  select(refid, author, metric, metric_outcome, metric_outcome_general, institution_type, student_treatment, student_control, student_total, institution_number, course_setting, num_courses, subject, covid, intervention, research_method)

write_xlsx(oer_viz, "./data/processed/oer_sr_vizdata.xlsx")

# Produce output table for reporting and write to Excel (with original student
# numbers for easier manual correction):
report_table <- oer |> 
  select(refid, author, institution_type, metric, metric_outcome, 
         metric_outcome_general, student_treatment, student_control, student_total,
         student_treatment_text, student_control_text, student_total_text)

wb <- createWorkbook()
addWorksheet(wb, "Sheet1")
writeData(wb, "Sheet1", report_table)

# Find runs of consecutive rows with the same refid + author
runs   <- rle(paste(report_table$refid, report_table$author))
# Add 1 to runs to skip header row:
ends   <- cumsum(runs$lengths) + 1
starts <- ends - runs$lengths + 1

# Get the indexes for the columns to merge:
merge_cols <- match(c("refid", "author", "institution_type"), names(report_table))

for (i in which(runs$lengths > 1)) {
  for (col in merge_cols) {
    mergeCells(wb, "Sheet1", cols = col, rows = starts[i]:ends[i])
  }
}

saveWorkbook(wb, "./data/processed/oer_sr_results_merged.xlsx", overwrite = TRUE)
