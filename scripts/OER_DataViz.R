library(tidyverse)
library(scales)
library(readxl)




oer <- read_excel("./data/processed/oer_sr_vizdata.xlsx")

# Drop row(s) with not metric outcome:

oer <- oer |> 
  filter(!is.na(metric_outcome))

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

# Count the number of times metrics were used grouped by study size:
oer |> 
  group_by(student_total_grouping, metric) |> 
  summarize(n = n()) |> 
  ggplot(aes(x = student_total_grouping, y = metric, fill = n)) +
  geom_tile() +
  labs(
    title = "Count of metric measured grouped by study size",
    fill = "Count of studies"
  ) +
  scale_y_discrete(labels = label_wrap(15)) +
  scale_x_discrete(labels = label_wrap(10)) +
  geom_text(aes(label = n), color = "white")

# Count the total number of metrics evaluated per study grouped by size:
# Do the grouping in two steps: First group to get a table with the number of
# metrics in each study and its student size, then group a second time to get
# the number of studies that measured each number of metrics, grouped by 
# student size:
oer |> 
  group_by(refid, student_total_grouping) |> 
  summarize(num_metrics= n()) |> 
  ungroup() |> 
  group_by(student_total_grouping, num_metrics) |> 
  summarize(num_studies = n()) |> 
  ggplot(aes(x = student_total_grouping, y = num_metrics, fill = num_studies)) +
  geom_tile() +
  labs(
    title = "Number of metrics measured grouped by student number",
    fill = "Count of studies"
  ) +
  scale_x_discrete(labels = label_wrap(10)) +
  geom_text(aes(label = num_studies), color = "white")

# General count of results by metric measured (coarse groupings):
ggplot(oer, aes(y = metric, fill = metric_outcome_general)) +
  labs(
    title = "Count of study outcome by metric measured",
    fill = "Outcome"
    ) +
  geom_bar(position = position_dodge(preserve = "single")) +
  scale_y_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            hjust = -0.4)

# Count of results of significance-tested results only:
ggplot(oer_sig, aes(y = metric, fill = metric_outcome_general)) +
labs(
  title = "Count of study outcome by metric measured",
  subtitle = "Significance-tested results only",
  fill = "Outcome"
  ) +
  geom_bar(position = position_dodge(preserve = "single")) +
  scale_y_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            hjust = -0.4)



# Count of results by setting (all):
ggplot(oer, aes(y = institution_type, fill = metric_outcome_general)) +
  labs(
    title = "Count of study outcome by institution type",
    subtitle = "All results",
    fill = "Outcome"
  ) +
  geom_bar(position = position_dodge(preserve = "single")) +
  scale_y_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            hjust = -0.4)

# Count of results by setting (sig-tested):
ggplot(oer_sig, aes(y = institution_type, fill = metric_outcome_general)) +
  labs(
    title = "Count of study outcome by institution type",
    subtitle = "Significance-tested results only",
    fill = "Outcome"
  ) +
  geom_bar(position = position_dodge(preserve = "single")) +
  scale_y_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            hjust = -0.4)

# Side by side bars for outcomes:
ggplot(oer, aes(x = metric, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome by metric measured",
    subtitle = "All results",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)

ggplot(oer_sig, aes(x = metric, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome by metric measured",
    subtitle = "Significance-tested results only",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)

# Comparison of outcomes by course setting (single or multiple)
# (filtering out low results):
oer |> 
  filter(n() > 1, .by = course_setting) |> 
  ggplot(aes(x = course_setting, fill = metric_outcome_general)) +
    geom_bar(position = position_dodge(preserve = "single")) +
    labs(
      title = "Count of study outcome by Course Setting",
      subtitle = "All results",
      fill = "Outcome"
    ) +
    scale_x_discrete(labels = label_wrap(15)) +
    scale_fill_discrete(labels = label_wrap(15)) +
    geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)

oer_sig |> 
  filter(n() > 1, .by = course_setting) |> 
  ggplot(aes(x = course_setting, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome by Course Setting",
    subtitle = "Significance-tested results only",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)

# Comparison of outcomes by total number of students (all studies with student counts):
oer |> 
  filter(!is.na(student_total_grouping)) |> 
  ggplot(aes(x = student_total_grouping, fill = metric_outcome_general)) +
    geom_bar(position = position_dodge(preserve = "single")) +
    labs(
      title = "Count of study outcome by Total Number of Students",
      subtitle = "All results",
      fill = "Outcome"
    ) +
    scale_x_discrete(labels = label_wrap(15)) +
    scale_fill_discrete(labels = label_wrap(15)) +
    geom_text(stat = "count", aes(label = after_stat(count)),
              position = position_dodge(width = 0.9, preserve = "single"),
              vjust = -0.4)

oer_sig |> 
  filter(!is.na(student_total_grouping)) |> 
  ggplot(aes(x = student_total_grouping, fill = metric_outcome_general)) +
    geom_bar(position = position_dodge(preserve = "single")) +
    labs(
      title = "Count of study outcome by Total Number of Students",
      subtitle = "Significance-tested results only",
      fill = "Outcome"
    ) +
    scale_x_discrete(labels = label_wrap(15)) +
    scale_fill_discrete(labels = label_wrap(15)) +
    geom_text(stat = "count", aes(label = after_stat(count)),
              position = position_dodge(width = 0.9, preserve = "single"),
              vjust = -0.4)

# Comparison of outcome by disciplines (for the biggest subject categories):
oer |> 
  count(subject) |> 
  arrange(desc(n))

oer |> 
  filter(subject %in% c("Social Sciences", "Fine arts/humanities", "STEM", "Health Sciences", "Other : Business")) |> 
  ggplot(aes(x = subject, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome by Discipline",
    subtitle = "All results",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)

oer_sig |> 
  filter(subject %in% c("Social Sciences", "Fine arts/humanities", "STEM", "Health Sciences", "Other : Business")) |> 
  ggplot(aes(x = subject, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome by Discipline",
    subtitle = "Significance-tested results only",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)


# Comparison of outcomes for studies that took place during Spring 2020:
ggplot(oer, aes(x = covid, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome, Spring 2020 coverage",
    subtitle = "All results",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)

ggplot(oer_sig, aes(x = covid, fill = metric_outcome_general)) +
  geom_bar(position = position_dodge(preserve = "single")) +
  labs(
    title = "Count of study outcome, Spring 2020 coverage",
    subtitle = "Significance-tested results only",
    fill = "Outcome"
  ) +
  scale_x_discrete(labels = label_wrap(15)) +
  scale_fill_discrete(labels = label_wrap(15)) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            position = position_dodge(width = 0.9, preserve = "single"),
            vjust = -0.4)


# Scratchwork:
oer |> 
  filter(student_total_grouping == "Large (> 2500)" & metric == "DFWI rates") |> 
  count(metric_outcome_general)

oer |> 
  filter(institution_type == "Multiple Institutions of Mixed Types") |> 
  View()

# How many studies took place during early COVID?
oer |> 
  filter(covid == "Yes") |> 
  distinct(refid) |> 
  nrow()

oer |> 
  filter(covid == "No") |> 
  distinct(refid) |> 
  nrow()

oer_sig |> 
  filter(covid == "Yes") |> 
  distinct(refid) |> 
  nrow()

oer_sig |> 
  filter(covid == "No") |> 
  distinct(refid) |> 
  nrow()

oer |> count(covid)

oer |> 
  group_by(metric_outcome) |> 
  summarize (n = n()) |> 
  ungroup() |> 
  mutate(prop = mean())

oer |> 
  count(metric_outcome_general) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  View()

oer_sig |> 
  count(metric_outcome_general) |> 
  mutate(percent = (n / sum(n)) * 100) |> 
  View()

# How many studies applied significance testing?
oer_sig |> 
  distinct(refid) |> 
  nrow()

# How many studies total?
oer |> 
  distinct(refid) |> 
  nrow()

