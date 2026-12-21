# This script is to reproduce and confirm all the stats referenced in the 
# article text.


# Setting Up the Data -----------------------------------------------------

library(tidyverse)
library(scales)
library(readxl)

oer <- read_excel("./data/processed/oer_sr_vizdata.xlsx")

# Drop rows for results that were duplicated between an article and
# grey lit:

oer <- oer |> 
  filter(refid != 9998)

# Create some categories of study size based on the number of students:
oer <- oer |> 
  mutate(student_total_grouping =
           case_when(
             student_total < 150 ~ "Small (< 150)",
             student_total > 150 & student_total < 2500 ~ "Medium (> 150 and < 2500)",
             student_total > 2500 ~ "Large (> 2500)",
             .default = NA
           ))


# Create a table filtered just to statistically tested results:
oer_sig <- oer |> 
  filter(metric_outcome %in% c("No improvement or decline (with testing)",
                               "Decline (Statistically significant)",
                               "Improvement (Statistically significant)"))


# Confirming Numbers from Article -----------------------------------------

# Overall results:

# How many unique studies do we have?
oer |> 
  distinct(refid) |> 
  nrow()

oer_sig |> 
  distinct(refid) |> 
  nrow()

# How many unique metrics?
oer |> 
  nrow()

oer_sig |> 
  nrow()

# How many instances of improvement/no change/decline?
oer |> 
  count(metric_outcome_general) |> 
  mutate(percent = tibble::num((n / sum(n)) * 100, digits = 2))

oer_sig |> 
  count(metric_outcome_general) |> 
  mutate(percent = tibble::num((n / sum(n)) * 100, digits = 2))


# Student Success Outcomes: 
oer |> 
  group_by(metric, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = metric) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Metric` = metric) |> 
  select(Metric, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

oer_sig |> 
  group_by(metric, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = metric) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Metric` = metric) |> 
  select(Metric, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)


# Among the 34 studies examining OER effects on DFWI rates, the same number of 
# studies, 14, found that OER improved DFWI rates and that it had no positive 
# or negative changes. When observing the studies which conducted significance 
# testing, the same pattern emerged with 12 studies each. The number of articles 
# which identified a decline in DFWI rates dropped when significance testing was 
# applied, from six in 34 studies to one in 25 studies.  

34 * 41.18 * .01 
25 * 48.00 * .01
34 * 17.65 * .01 
25 * 4.00 * .01

# Among the 33 studies examining OER effects on assignment or exam grades, 
# 24 identified no difference between the OER assigned group and non OER groups. 
33 * 72.73  * 0.01

# The 16 studies examining the effect of OER on course completion included only 
# four studies which indicated a positive impact on course completion (30.77% in
# the significance testing group), with 12 finding no difference at all (69.23% 
# in the significance testing group).
16 * 25.00 * 0.01
16 * 75.00 * 0.01

# Nine articles examined the effect of OER on students' GPA. These results were 
# mixed, with two indicating a positive effect of OER, four indicating no 
# difference, and three indicating a possible detrimental effect on GPA. 
9 * 22.22 * 0.01
9 * 44.44 * 0.01
9 * 33.33 * 0.01

# Among the three studies examining OER effects on retention rates, all (100%) 
# identified improved retention rates in the OER treatment group.


# Institution Type:

# Number of studies for each type:
oer |> 
  group_by(institution_type) |> 
  summarize(studies = n_distinct(refid)) |> 
  mutate(percent = (tibble::num((studies / sum(studies)) * 100, digits = 2)))

oer |> 
  group_by(institution_type, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = institution_type) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Institution Type` = institution_type) |> 
  select(`Institution Type`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

oer_sig |> 
  group_by(institution_type, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = institution_type) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Institution Type` = institution_type) |> 
  select(`Institution Type`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

# Evaluating OER adoption and student success metrics within a single course was
# the predominant study design, accounting for 90 (56.60%) of the metrics 
# evaluated. Studies incorporating data from multiple courses accounted for 67 
# (42.14%) of the metrics. One study (.63%) also evaluated multiple courses, 
# but rather than courses with mixed disciplines, it focused on an entire 
# academic program. 
oer |> 
  count(course_setting) |> 
  mutate(percent = tibble::num((n / sum(n)) * 100, digits = 2))

10.06 + 31.45 + 0.63


# Discipline:

# 28 studies (29.17%) were within STEM disciplines, 26 (27.08%) in 
# Social Sciences, 17 (17.71%) studies did not specify a discipline or were in an 
# uncategorized discipline, 12 (12.50%) evaluated courses in multiple 
# disciplines, seven (7.29%) were within Health Science disciplines, and six 
# (6.25%) were in Fine Arts and Humanities disciplines.

# Collapse multiple disciplines into their own category:
oer <- oer |> 
  mutate(subject_single = case_when(
    str_detect(subject, ",") ~ "Multiple Disciplines",
    str_detect(subject, ";") ~ "Multiple Disciplines",
    str_detect(subject, "Other") ~ "Other/Unspecified",
    subject == "Unspecified" ~ "Other/Unspecified",
    is.na(subject) ~ "Other/Unspecified",
    .default = subject
  ))

oer_sig <- oer_sig |> 
  mutate(subject_single = case_when(
    str_detect(subject, ",") ~ "Multiple Disciplines",
    str_detect(subject, ";") ~ "Multiple Disciplines",
    str_detect(subject, "Other") ~ "Other/Unspecified",
    subject == "Unspecified" ~ "Other/Unspecified",
    is.na(subject) ~ "Other/Unspecified",
    .default = subject
  ))

# Number of studies for each subject:
oer |> 
  group_by(subject_single) |> 
  summarize(studies = n_distinct(refid)) |> 
  mutate(percent = (tibble::num((studies / sum(studies)) * 100, digits = 2)))

oer |> 
  group_by(subject_single, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = tibble::num((n / sum(n)) * 100, digits = 2)) |> 
  arrange(desc(n)) |>
  ungroup() |> 
  mutate(n = sum(n), .by = subject_single) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Subject` = subject_single) |> 
  select(`Subject`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

oer_sig |> 
  group_by(subject_single, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = tibble::num((n / sum(n)) * 100, digits = 2)) |> 
  arrange(desc(n)) |>
  ungroup() |> 
  mutate(n = sum(n), .by = subject_single) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Subject` = subject_single) |> 
  select(`Subject`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

# Not easily able to grab subdisciplines at this point so will be passing on
# on confirming that table. 


# Study Size: 

# Number of studies at each size:
oer |> 
  group_by(student_total_grouping) |> 
  summarize(studies = n_distinct(refid)) |> 
  mutate(percent = (tibble::num((studies / sum(studies)) * 100, digits = 2)))

oer |> 
  group_by(student_total_grouping, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(student_total_grouping)) |>
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = student_total_grouping) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Study Size` = student_total_grouping) |> 
  select(`Study Size`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

oer_sig |> 
  group_by(student_total_grouping, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(student_total_grouping)) |>
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = student_total_grouping) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Study Size` = student_total_grouping) |> 
  select(`Study Size`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

# For example, 12 of 37 (32.43%) metrics examined for large studies were DFWI 
# rates, compared to just 12 of 65 (18.46%) of metrics for medium studies or 3 
# of 33 (9.1%) of small studies.

oer |> 
  filter(student_total_grouping == "Large (> 2500)") |> 
  count(metric)

oer |> 
  filter(student_total_grouping == "Medium (> 150 and < 2500)") |> 
  count(metric)

oer |> 
  filter(student_total_grouping == "Small (< 150)") |> 
  count(metric)


# COVID:

# Number of studies:
oer |> 
  group_by(covid) |> 
  summarize(studies = n_distinct(refid)) |> 
  mutate(percent = (tibble::num((studies / sum(studies)) * 100, digits = 2)))

oer_sig |> 
  group_by(covid) |> 
  summarize(studies = n_distinct(refid)) |> 
  mutate(percent = (tibble::num((studies / sum(studies)) * 100, digits = 2)))

oer |> 
  group_by(covid, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(covid)) |>
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = covid) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Experiment Period Included Spring 2020` = covid) |> 
  select(`Experiment Period Included Spring 2020`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)

oer_sig |> 
  group_by(covid, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(covid)) |>
  mutate(percent = (tibble::num((n / sum(n)) * 100, digits = 2))) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = covid) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Experiment Period Included Spring 2020` = covid) |> 
  select(`Experiment Period Included Spring 2020`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)
