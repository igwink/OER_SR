library(tidyverse)
library(scales)
library(readxl)

oer <- read_excel("./data/processed/oer_sr_vizdata.xlsx")

# Drop row(s) with no metric outcome:

oer <- oer |> 
  filter(!is.na(metric_outcome))

# Create some categories of study size based on the number of students:
oer <- oer |> 
  mutate(student_total_grouping =
           case_when(
             student_total < 150 ~ "Small (< 150)",
             student_total >= 150 & student_total <= 2500 ~ "Medium (150 to 2500)",
             student_total > 2500 ~ "Large (> 2500)",
             .default = NA
           ))


# Create a table filtered just to statistically tested results:
oer_sig <- oer |> 
  filter(metric_outcome %in% c("No improvement or decline (with testing)",
                               "Decline (Statistically significant)",
                               "Improvement (Statistically significant)"))

oer |> 
  count(metric) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/metrics_all.csv")

oer_sig |> 
  count(metric) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/metrics_sig.csv")

# Results by metric:
oer |> 
  group_by(metric, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = metric) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Metric` = metric) |> 
  select(Metric, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`) |> 
  write_csv("./figures/tables/metrics_outcomes_all.csv")

oer_sig |> 
  group_by(metric, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = metric) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Metric` = metric) |> 
  select(Metric, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`) |> 
  write_csv("./figures/tables/metrics_outcomes_sig.csv")

# Results by institution type:
oer |> 
  count(institution_type) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/institution_all.csv")

oer_sig |> 
  count(institution_type) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/institution_sig.csv")

oer |> 
  group_by(institution_type, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = institution_type) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Institution Type` = institution_type) |> 
  select(`Institution Type`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)|> 
  write_csv("./figures/tables/institution_outcomes_all.csv")

oer_sig |> 
  group_by(institution_type, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = institution_type) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Institution Type` = institution_type) |> 
  select(`Institution Type`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)|> 
  write_csv("./figures/tables/institution_outcomes_sig.csv")

# By discipline:

# First collapse multiples into their own category:
oer <- oer |> 
  mutate(subject = case_when(
    str_detect(subject, ",") ~ "Multiple Disciplines",
    str_detect(subject, ";") ~ "Multiple Disciplines",
    str_detect(subject, "Other") ~ "Other/Unspecified",
    subject == "Unspecified" ~ "Other/Unspecified",
    is.na(subject) ~ "Other/Unspecified",
    .default = subject
  ))

oer_sig <- oer_sig |> 
  mutate(subject = case_when(
    str_detect(subject, ",") ~ "Multiple Disciplines",
    str_detect(subject, ";") ~ "Multiple Disciplines",
    str_detect(subject, "Other") ~ "Other/Unspecified",
    subject == "Unspecified" ~ "Other/Unspecified",
    is.na(subject) ~ "Other/Unspecified",
    .default = subject
  ))

oer |> 
  count(subject) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  arrange(desc(n)) |> 
  write_csv("./figures/tables/subject_all.csv")

oer_sig |> 
  count(subject) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  arrange(desc(n)) |> 
  write_csv("./figures/tables/subject_sig.csv")

oer |> 
  group_by(subject, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  arrange(desc(n)) |>
  ungroup() |> 
  mutate(n = sum(n), .by = subject) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Subject` = subject) |> 
  select(`Subject`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)|> 
  write_csv("./figures/tables/subject_outcomes_all.csv")

oer_sig |> 
  group_by(subject, metric_outcome_general) |> 
  summarize(n = n()) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  arrange(desc(n)) |>
  ungroup() |> 
  mutate(n = sum(n), .by = subject) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Subject` = subject) |> 
  select(`Subject`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`)|> 
  write_csv("./figures/tables/subject_outcomes_sig.csv")


# Study size: 
oer |> 
  count(student_total_grouping) |> 
  filter(!is.na(student_total_grouping)) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/studysize_all.csv")

oer_sig |> 
  count(student_total_grouping) |> 
  filter(!is.na(student_total_grouping)) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/studysize_sig.csv")

oer |> 
  group_by(student_total_grouping, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(student_total_grouping)) |>
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = student_total_grouping) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Study Size` = student_total_grouping) |> 
  select(`Study Size`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`) |> 
  write_csv("./figures/tables/studysize_outcomes_all.csv")

oer_sig |> 
  group_by(student_total_grouping, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(student_total_grouping)) |>
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = student_total_grouping) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Study Size` = student_total_grouping) |> 
  select(`Study Size`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`) |> 
  write_csv("./figures/tables/studysize_outcomes_sig.csv")

# COVID:
oer |> 
  count(covid) |> 
  filter(!is.na(covid)) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/covid_all.csv")

oer_sig |> 
  count(covid) |> 
  filter(!is.na(covid)) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  write_csv("./figures/tables/covid_sig.csv")

oer |> 
  group_by(covid, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(covid)) |>
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = covid) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Experiment Period Included Spring 2020` = covid) |> 
  select(`Experiment Period Included Spring 2020`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`) |> 
  write_csv("./figures/tables/covid_outcomes_all.csv")

oer_sig |> 
  group_by(covid, metric_outcome_general) |> 
  summarize(n = n()) |> 
  filter(!is.na(covid)) |>
  mutate(percent = (n / sum(n)) * 100) |> 
  ungroup() |> 
  mutate(n = sum(n), .by = covid) |> 
  pivot_wider(names_from = metric_outcome_general, values_from = percent, values_fill = 0) |> 
  rename(`N` = n, `% No Improvement or Decline` = `No improvement or decline`,
         `% Improvement` = Improvement, `% Decline` = Decline, `Experiment Period Included Spring 2020` = covid) |> 
  select(`Experiment Period Included Spring 2020`, N, `% Improvement`, `% No Improvement or Decline`, `% Decline`) |> 
  write_csv("./figures/tables/covid_outcomes_sig.csv")


# Count the number of times metrics were used grouped by study size
# (filtering out NA values where number of students is not known):
oer |> 
  group_by(student_total_grouping, metric) |> 
  summarize(n = n()) |> 
  filter(!is.na(student_total_grouping)) |> 
  ggplot(aes(x = student_total_grouping, y = metric, fill = n)) +
  geom_tile() +
  labs(
    title = "Count of Metrics Measured Grouped by Study Size",
    fill = "Count of studies",
    x = "Study Size",
    y = "Metric"
  ) +
  scale_y_discrete(labels = label_wrap(15)) +
  scale_x_discrete(labels = label_wrap(15)) +
  geom_text(aes(label = n), color = "white")
