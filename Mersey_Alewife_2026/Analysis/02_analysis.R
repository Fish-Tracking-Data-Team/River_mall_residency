library(tidyverse)
library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyr)
library(stats)
library(ggbreak)
library(data.table)

source("~/Fish Tracking/Fish-Tracking-Data-Team/TelemetryHelpeR/R/Functions.R")

detections <- readRDS("Mersey_Alewife_2026/Data_Processed/det.rds")

# ------------------------------------------------------------
# ANALYSIS SETTINGS
# ------------------------------------------------------------

data <- detections

# Fish to remove from analysis; use character(0) if none
#remove_fish <- c("A69-9004-10724", "A69-9002-3548")
remove_fish <- character(0)

###Required for GGSAVE Function
output_dir <- "Mersey_Alewife_2026_Output"

# ------------------------------------------------------------
# LOAD AND PREPARE DATA
# ------------------------------------------------------------

data <- read_telemetry_csv(data_file)

analysis_data <- data %>%
  filter(!`Full ID` %in% remove_fish)

message("Analysis includes ", n_distinct(analysis_data$`Full ID`), " fish and ",
        scales::comma(nrow(analysis_data)), " detections.")

if (length(remove_fish) > 0) {
  message("Removed fish: ", paste(remove_fish, collapse = ", "))
}
