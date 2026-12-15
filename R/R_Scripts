

# ============================================================
# Storm Pulse Through a Synthetic Watershed
# Main R analysis script
# ============================================================


# ============================================================
# PHASE 0 — PACKAGES AND PROJECT SETUP
# ============================================================

library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)
library(sf)
library(igraph)
library(patchwork)
library(gifski)

setwd("C:/Users/tperry9335/Desktop/watershed_project")

getwd()

list.files("data")

file.exists("data/LLR_Precip_1hr.csv")
file.exists("data/SF_full_discharge.csv")


# ============================================================
# PHASE 1 — IMPORT AND PREPARE RAW DATA
# ============================================================

# ---- Import raw data ----

precip_raw <- read_csv(
  "data/LLR_Precip_1hr.csv",
  show_col_types = FALSE
)

discharge_raw <- read_csv(
  "data/SF_full_discharge.csv",
  show_col_types = FALSE
)


# ---- Standardize precipitation ----

# p01i is precipitation in inches.
# Convert inches to millimeters.

precip_clean <- precip_raw %>%
  transmute(
    time = parse_date_time(
      valid,
      orders = "mdy HM",
      tz = "UTC"
    ),
    precip_mm = p01i * 25.4
  )


# ---- Standardize discharge ----

# Convert cubic feet per second to cubic meters per second.

discharge_clean <- discharge_raw %>%
  transmute(
    time = ymd_hms(
      format(time, "%Y-%m-%d %H:%M:%S"),
      tz = "UTC"
    ),
    discharge_m3s = discharge_cfs * 0.028316846592
  )


# ---- Basic data checks ----

precip_clean %>%
  summarise(
    duplicate_times = sum(duplicated(time)),
    missing_times = sum(is.na(time)),
    missing_precipitation = sum(is.na(precip_mm)),
    minimum_precip_mm = min(precip_mm, na.rm = TRUE),
    maximum_precip_mm = max(precip_mm, na.rm = TRUE)
  )

discharge_clean %>%
  summarise(
    duplicate_times = sum(duplicated(time)),
    missing_times = sum(is.na(time)),
    missing_discharge = sum(is.na(discharge_m3s)),
    minimum_discharge_m3s = min(discharge_m3s, na.rm = TRUE),
    maximum_discharge_m3s = max(discharge_m3s, na.rm = TRUE)
  )


# ============================================================
# PHASE 2 — SELECT AND PREPARE THE STORM EVENT
# ============================================================

# The selected event is December 19–25, 2025 UTC.

event_start <- ymd_hms(
  "2025-12-19 00:00:00",
  tz = "UTC"
)

event_end <- ymd_hms(
  "2025-12-25 23:59:59",
  tz = "UTC"
)

event_precip_raw <- precip_clean %>%
  filter(
    time >= event_start,
    time <= event_end
  )

event_discharge_raw <- discharge_clean %>%
  filter(
    time >= event_start,
    time <= event_end
  )

range(event_precip_raw$time, na.rm = TRUE)
range(event_discharge_raw$time, na.rm = TRUE)

nrow(event_precip_raw)
nrow(event_discharge_raw)

write_csv(
  event_precip_raw,
  "data/event_precip_raw.csv"
)

write_csv(
  event_discharge_raw,
  "data/event_discharge_raw.csv"
)


# ---- Create hourly precipitation table ----

# Three precipitation reports occur per hour.
# Retain the last report for each hour.

precip_hourly <- event_precip_raw %>%
  mutate(
    hour = floor_date(time, unit = "hour")
  ) %>%
  group_by(hour) %>%
  arrange(time, .by_group = TRUE) %>%
  summarise(
    precip_mm = last(precip_mm),
    precip_reports = n(),
    .groups = "drop"
  ) %>%
  rename(time = hour)

# ---- Create hourly discharge table ----

# Four discharge reports generally occur per hour.
# We calculate the mean of the available discharge observations.

discharge_hourly <- event_discharge_raw %>%
  mutate(
    time = floor_date(time, unit = "hour")
  ) %>%
  group_by(time) %>%
  summarise(
    discharge_m3s = mean(discharge_m3s, na.rm = TRUE),
    discharge_reports = n(),
    .groups = "drop"
  )


# ---- Check for incomplete hourly periods ----

incomplete_precipitation_hours <- precip_hourly %>%
  filter(precip_reports < 3)

incomplete_discharge_hours <- discharge_hourly %>%
  filter(discharge_reports < 4)

incomplete_precipitation_hours
incomplete_discharge_hours


# ---- Combine precipitation and discharge ----

event <- precip_hourly %>%
  full_join(
    discharge_hourly,
    by = "time"
  ) %>%
  arrange(time) %>%
  select(
    time,
    precip_mm,
    precip_reports,
    discharge_m3s,
    discharge_reports
  )


# ---- Inspect the clean event table ----

names(event)
glimpse(event)


# ---- Check for missing and negative values ----

event_quality_check <- event %>%
  summarise(
    missing_precip = sum(is.na(precip_mm)),
    missing_discharge = sum(is.na(discharge_m3s)),
    negative_precip = sum(precip_mm < 0, na.rm = TRUE),
    negative_discharge = sum(discharge_m3s < 0, na.rm = TRUE)
  )

event_quality_check


# ---- Save the clean hourly event table ----

write_csv(
  event,
  "data/event.csv"
)

file.exists("data/event.csv")




# ---- Plot hourly precipitation ----

precipitation_plot <- ggplot(
  event,
  aes(
    x = time,
    y = precip_mm
  )
) +
  geom_col(
    width = 3000,
    fill = "steelblue"
  ) +
  labs(
    title = "Selected precipitation event",
    subtitle = "December 19–25, 2025 UTC",
    x = "Time UTC",
    y = "Precipitation (mm)"
  ) +
  theme_minimal()

precipitation_plot


# ---- Plot observed discharge ----

discharge_plot <- ggplot(
  event,
  aes(
    x = time,
    y = discharge_m3s
  )
) +
  geom_line(
    color = "darkgreen",
    linewidth = 0.8
  ) +
  labs(
    title = "Observed discharge response",
    subtitle = "December 19–25, 2025 UTC",
    x = "Time UTC",
    y = "Discharge (m³/s)"
  ) +
  theme_minimal()

discharge_plot
