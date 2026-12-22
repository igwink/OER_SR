# A one-off file for the last adjustments to the reporting table that 
# gets included in the article:

library(tidyverse)
library(openxlsx)

wb <- loadWorkbook("./data/processed/Final Table for Article.xlsx")

oer <- read.xlsx(wb, sheet = "Sheet1", skipEmptyRows = FALSE, skipEmptyCols = FALSE)

oer |> 
  distinct(metric_outcome)

oer <- oer |> 
  mutate(metric_outcome =
           case_when(
             metric_outcome == "Decline (Statistically significant)" ~ "Decline (statistically significant)",
             metric_outcome == "Reported Decline (Not noted to be statistically significant)" ~ "Reported decline (no significance testing)",
             metric_outcome == "Improvement (Statistically significant)" ~ "Improvement (statistically significant)",
             metric_outcome == "Reported Improvement (Not noted to be statistically significant)" ~ "Reported improvement (no significance testing)",
             metric_outcome == "No improvement or decline (with testing)" ~ "No change (with significance testing)",
             metric_outcome == "No meaningful improvement or decline (no significance test)" ~ "No change (no significance testing)",
           ))

writeData(wb, "Sheet1", x = oer$metric_outcome,
          startCol = which(names(oer) == "metric_outcome"), startRow = 2)

saveWorkbook(wb, "./data/processed/Final Table for Article.xlsx", overwrite = TRUE)
