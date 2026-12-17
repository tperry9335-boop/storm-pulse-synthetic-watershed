library(dplyr)
library(lubridate)
library(readr)

# Output folder
output_folder <- "/Users/taylor/Desktop/watershed_project/Storm_Analysis_Results"

dir.create(
  output_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

# Keep only the period where both datasets overlap
overlap_start <- max(
  min(q_data$timestamp, na.rm = TRUE),
  min(p_data$utc_time, na.rm = TRUE)
)

overlap_end <- min(
  max(q_data$timestamp, na.rm = TRUE),
  max(p_data$utc_time, na.rm = TRUE)
)

p_overlap <- p_data %>%
  filter(
    utc_time >= overlap_start,
    utc_time <= overlap_end
  ) %>%
  arrange(utc_time)

q_overlap <- q_data %>%
  filter(
    timestamp >= overlap_start,
    timestamp <= overlap_end
  ) %>%
  arrange(timestamp)

# Keep only positive rainfall observations
rain_data <- p_overlap %>%
  filter(
    !is.na(precipitation),
    precipitation > 0
  ) %>%
  arrange(utc_time)

if (nrow(rain_data) == 0) {
  stop("No positive precipitation observations were found.")
}

# Calculate time between positive rainfall observations
rain_data$gap_hours <- c(
  Inf,
  as.numeric(
    diff(rain_data$utc_time),
    units = "hours"
  )
)

# A new storm begins after 24 dry hours
rain_data$event_id <- cumsum(
  rain_data$gap_hours > 24
)

# Create the precipitation-event inventory
event_summary <- rain_data %>%
  group_by(event_id) %>%
  summarise(
    event_start = min(utc_time),
    event_end = max(utc_time),
    total_precip_in = sum(
      precipitation,
      na.rm = TRUE
    ),
    peak_precip_in_hr = max(
      precipitation,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(total_precip_in))

# Display the largest events
print(
  event_summary %>%
    slice_head(n = 15)
)

# Save the full storm inventory
write_csv(
  event_summary,
  file.path(
    output_folder,
    "Revised_Storm_Inventory.csv"
  )
)

# Save a simple rainfall quality-control table
rainfall_QA <- p_overlap %>%
  summarise(
    precipitation_rows = n(),
    positive_observations = sum(
      precipitation > 0,
      na.rm = TRUE
    ),
    missing_precipitation = sum(
      is.na(precipitation)
    ),
    first_precipitation_time = min(
      utc_time,
      na.rm = TRUE
    ),
    last_precipitation_time = max(
      utc_time,
      na.rm = TRUE
    )
  )

write_csv(
  rainfall_QA,
  file.path(
    output_folder,
    "Rainfall_QA.csv"
  )
)

cat(
  "Candidate events identified:",
  nrow(event_summary),
  "\n"
)

cat(
  "Files saved in:",
  output_folder,
  "\n"
)





# ============================================================
# SOUTH FORK EEL RIVER STORM ANALYSIS
# ============================================================

library(dplyr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(readr)
library(scales)

# ------------------------------------------------------------
# 1. FILES AND OUTPUT FOLDER
# ------------------------------------------------------------

precip_file <- "/Users/taylor/Desktop/watershed_project/data/LLR_Precip_1hr.csv"

discharge_file <- "/Users/taylor/Desktop/watershed_project/data/SF_full_discharge.csv"

output_folder <- "/Users/taylor/Desktop/watershed_project/Storm_Analysis_Results"

dir.create(
  output_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

# Watershed area from your delineation
area_km2 <- 641.61
area_m2 <- area_km2 * 1000000

# Storm definition
dry_hours <- 24

# Discharge response window after rainfall ends
response_hours <- 48


# ------------------------------------------------------------
# 2. IMPORT PRECIPITATION DATA
# ------------------------------------------------------------

p_raw <- read.csv(
  precip_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

p_data <- data.frame(
  local_time = as.POSIXct(
    p_raw$valid,
    format = "%m/%d/%Y %H:%M",
    tz = "America/Los_Angeles"
  ),
  precipitation = as.numeric(p_raw$p01i)
)

p_data$utc_time <- with_tz(
  p_data$local_time,
  tzone = "UTC"
)

p_data <- p_data %>%
  filter(
    !is.na(utc_time),
    !is.na(precipitation)
  ) %>%
  arrange(utc_time)


# ------------------------------------------------------------
# 3. IMPORT DISCHARGE DATA
# ------------------------------------------------------------

q_raw <- read.csv(
  discharge_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

q_data <- data.frame(
  timestamp = ymd_hms(
    q_raw$time,
    tz = "UTC"
  ),
  discharge = as.numeric(q_raw$discharge_cfs)
)

q_data <- q_data %>%
  filter(
    !is.na(timestamp),
    !is.na(discharge)
  ) %>%
  arrange(timestamp) %>%
  distinct(timestamp, .keep_all = TRUE)


# ------------------------------------------------------------
# 4. CHECK THE DATA
# ------------------------------------------------------------

cat("Precipitation range:\n")
print(range(p_data$utc_time))

cat("\nDischarge range:\n")
print(range(q_data$timestamp))

cat("\nPositive precipitation observations:\n")
print(sum(p_data$precipitation > 0))

cat("\nMaximum discharge:\n")
print(max(q_data$discharge))


# ------------------------------------------------------------
# 5. MATCH THE OVERLAPPING STUDY PERIOD
# ------------------------------------------------------------

overlap_start <- max(
  min(p_data$utc_time),
  min(q_data$timestamp)
)

overlap_end <- min(
  max(p_data$utc_time),
  max(q_data$timestamp)
)

p_overlap <- p_data %>%
  filter(
    utc_time >= overlap_start,
    utc_time <= overlap_end
  ) %>%
  arrange(utc_time)

q_overlap <- q_data %>%
  filter(
    timestamp >= overlap_start,
    timestamp <= overlap_end
  ) %>%
  arrange(timestamp)


# ------------------------------------------------------------
# 6. RAINFALL QUALITY CONTROL
# ------------------------------------------------------------

rainfall_QA <- data.frame(
  precipitation_rows = nrow(p_overlap),
  positive_observations = sum(
    p_overlap$precipitation > 0,
    na.rm = TRUE
  ),
  missing_values = sum(
    is.na(p_overlap$precipitation)
  ),
  minimum_precipitation = min(
    p_overlap$precipitation,
    na.rm = TRUE
  ),
  maximum_precipitation = max(
    p_overlap$precipitation,
    na.rm = TRUE
  ),
  first_observation_UTC = min(
    p_overlap$utc_time
  ),
  last_observation_UTC = max(
    p_overlap$utc_time
  )
)

write_csv(
  rainfall_QA,
  file.path(
    output_folder,
    "Rainfall_QA.csv"
  )
)

# Find gaps between rainfall observations
rainfall_gaps <- p_overlap %>%
  arrange(utc_time) %>%
  mutate(
    gap_hours = as.numeric(
      difftime(
        utc_time,
        lag(utc_time),
        units = "hours"
      )
    )
  ) %>%
  filter(
    !is.na(gap_hours),
    gap_hours > 1
  )

write_csv(
  rainfall_gaps,
  file.path(
    output_folder,
    "Rainfall_Gap_Recovery.csv"
  )
)


# ------------------------------------------------------------
# 7. IDENTIFY INDEPENDENT PRECIPITATION EVENTS
# ------------------------------------------------------------

rain_data <- p_overlap %>%
  filter(
    precipitation > 0
  ) %>%
  arrange(utc_time)

if (nrow(rain_data) == 0) {
  stop("No positive precipitation observations were found.")
}

rain_data$gap_hours <- c(
  Inf,
  as.numeric(
    diff(rain_data$utc_time),
    units = "hours"
  )
)

rain_data$event_id <- cumsum(
  rain_data$gap_hours > dry_hours
)

event_summary <- rain_data %>%
  group_by(event_id) %>%
  summarise(
    event_start = min(utc_time),
    event_end = max(utc_time),
    total_precip_in = sum(
      precipitation,
      na.rm = TRUE
    ),
    peak_precip_in_hr = max(
      precipitation,
      na.rm = TRUE
    ),
    peak_precip_time = utc_time[
      which.max(precipitation)
    ],
    duration_hours = as.numeric(
      difftime(
        max(utc_time),
        min(utc_time),
        units = "hours"
      )
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(total_precip_in))

write_csv(
  event_summary,
  file.path(
    output_folder,
    "Revised_Storm_Inventory.csv"
  )
)

cat(
  "\nNumber of precipitation events:",
  nrow(event_summary),
  "\n"
)


# ------------------------------------------------------------
# 8. INTEGRATION FUNCTION
# ------------------------------------------------------------

integrate_trapezoid <- function(time_seconds, values) {
  
  if (length(values) < 2) {
    return(NA_real_)
  }
  
  sum(
    (
      head(values, -1) +
        tail(values, -1)
    ) / 2 *
      diff(time_seconds),
    na.rm = TRUE
  )
}


# ------------------------------------------------------------
# 9. CALCULATE EVERY PRECIPITATION EVENT
# ------------------------------------------------------------

event_results <- vector(
  "list",
  nrow(event_summary)
)

curve_results <- vector(
  "list",
  nrow(event_summary)
)

rain_curve_results <- vector(
  "list",
  nrow(event_summary)
)

for (i in seq_len(nrow(event_summary))) {
  
  event_id <- event_summary$event_id[i]
  
  event_start <- event_summary$event_start[i]
  event_end <- event_summary$event_end[i]
  
  # Response period extends beyond rainfall end
  response_end <- event_end + hours(response_hours)
  
  # Do not overlap the next rainfall event
  if (i < nrow(event_summary)) {
    
    next_event_start <- event_summary$event_start[i + 1]
    
    response_end <- min(
      response_end,
      next_event_start
    )
  }
  
  # Rainfall observations for this event
  p_event <- p_overlap %>%
    filter(
      utc_time >= event_start,
      utc_time <= event_end
    ) %>%
    arrange(utc_time)
  
  # Discharge observations for event and response
  q_event <- q_overlap %>%
    filter(
      timestamp >= event_start,
      timestamp <= response_end
    ) %>%
    arrange(timestamp)
  
  if (nrow(p_event) == 0 || nrow(q_event) < 2) {
    next
  }
  
  # Peak precipitation
  peak_rain_index <- which.max(
    p_event$precipitation
  )
  
  peak_rain <- p_event$precipitation[
    peak_rain_index
  ]
  
  peak_rain_time <- p_event$utc_time[
    peak_rain_index
  ]
  
  # Peak discharge after the precipitation peak
  q_after_rain <- q_event %>%
    filter(
      timestamp >= peak_rain_time
    )
  
  if (nrow(q_after_rain) == 0) {
    next
  }
  
  peak_q_index <- which.max(
    q_after_rain$discharge
  )
  
  peak_q <- q_after_rain$discharge[
    peak_q_index
  ]
  
  peak_q_time <- q_after_rain$timestamp[
    peak_q_index
  ]
  
  # Lag time
  lag_hours <- as.numeric(
    difftime(
      peak_q_time,
      peak_rain_time,
      units = "hours"
    )
  )
  
  # Total rainfall
  total_precip <- sum(
    p_event$precipitation,
    na.rm = TRUE
  )
  
  # Estimate baseflow using the median discharge
  # during the six hours before rainfall began
  pre_event_q <- q_overlap %>%
    filter(
      timestamp < event_start,
      timestamp >= event_start - hours(6)
    )
  
  if (nrow(pre_event_q) > 0) {
    baseflow <- median(
      pre_event_q$discharge,
      na.rm = TRUE
    )
  } else {
    baseflow <- q_event$discharge[1]
  }
  
  # Discharge above estimated baseflow
  direct_runoff <- pmax(
    q_event$discharge - baseflow,
    0
  )
  
  # Integrate discharge volume in cubic meters
  q_time_seconds <- as.numeric(
    q_event$timestamp
  )
  
  direct_runoff_volume_m3 <- integrate_trapezoid(
    q_time_seconds,
    direct_runoff
  ) * 0.0283168
  
  total_discharge_volume_m3 <- integrate_trapezoid(
    q_time_seconds,
    q_event$discharge
  ) * 0.0283168
  
  # Rainfall volume in cubic meters
  precipitation_volume_m3 <- (
    total_precip * 0.0254 * area_m2
  )
  
  # Runoff ratio
  runoff_ratio <- direct_runoff_volume_m3 /
    precipitation_volume_m3
  
  # Status
  status <- "OK"
  
  if (lag_hours < 0) {
    status <- "Negative lag"
  }
  
  if (runoff_ratio > 1) {
    status <- paste(
      status,
      "Runoff ratio above 1"
    )
  }
  
  # Store calculations
  event_results[[i]] <- data.frame(
    event_id = event_id,
    event_start = event_start,
    event_end = event_end,
    response_end = response_end,
    duration_hours = as.numeric(
      difftime(
        event_end,
        event_start,
        units = "hours"
      )
    ),
    total_precip_in = total_precip,
    peak_precip_in_hr = peak_rain,
    peak_precip_time = peak_rain_time,
    baseflow_cfs = baseflow,
    peak_q_cfs = peak_q,
    peak_q_time = peak_q_time,
    lag_hours = lag_hours,
    direct_runoff_volume_m3 =
      direct_runoff_volume_m3,
    total_discharge_volume_m3 =
      total_discharge_volume_m3,
    precipitation_volume_m3 =
      precipitation_volume_m3,
    runoff_ratio = runoff_ratio,
    status = status
  )
  
  # Prepare discharge curve for plotting
  curve_results[[i]] <- data.frame(
    event_id = event_id,
    hours_from_event_start = as.numeric(
      difftime(
        q_event$timestamp,
        event_start,
        units = "hours"
      )
    ),
    discharge = q_event$discharge
  )
  
  # Prepare precipitation bars for plotting
  rain_curve_results[[i]] <- data.frame(
    event_id = event_id,
    hours_from_event_start = as.numeric(
      difftime(
        p_event$utc_time,
        event_start,
        units = "hours"
      )
    ),
    precipitation = p_event$precipitation
  )
}

# Combine all event calculations
all_event_results <- bind_rows(
  event_results
)

all_q_curves <- bind_rows(
  curve_results
)

all_rain_curves <- bind_rows(
  rain_curve_results
)

# Remove impossible calculations
all_event_results <- all_event_results %>%
  filter(
    is.finite(runoff_ratio),
    is.finite(lag_hours)
  )

# Save all-event calculations
write_csv(
  all_event_results,
  file.path(
    output_folder,
    "All_Event_Calculations.csv"
  )
)

write_csv(
  all_event_results,
  file.path(
    output_folder,
    "Final_All_Event_Calculations.csv"
  )
)


# ------------------------------------------------------------
# 10. SELECT THE TOP FIVE EVENTS
# ------------------------------------------------------------

top5 <- all_event_results %>%
  arrange(desc(total_precip_in)) %>%
  slice_head(n = 5) %>%
  mutate(
    event_label = paste(
      "Event",
      row_number()
    )
  )

write_csv(
  top5,
  file.path(
    output_folder,
    "Top_5_Event_Calculations.csv"
  )
)

write_csv(
  top5,
  file.path(
    output_folder,
    "Final_Top_5_Event_Calculations.csv"
  )
)

cat("\nTOP FIVE EVENTS:\n")
print(top5)


# ------------------------------------------------------------
# 11. SUMMARY STATISTICS AND VECTORS
# ------------------------------------------------------------

runoff_ratios <- all_event_results$runoff_ratio

lag_times <- all_event_results$lag_hours

summary_statistics <- data.frame(
  total_events = nrow(all_event_results),
  mean_lag_hours = mean(
    lag_times,
    na.rm = TRUE
  ),
  median_lag_hours = median(
    lag_times,
    na.rm = TRUE
  ),
  mean_runoff_ratio = mean(
    runoff_ratios,
    na.rm = TRUE
  ),
  median_runoff_ratio = median(
    runoff_ratios,
    na.rm = TRUE
  ),
  negative_lags = sum(
    lag_times < 0,
    na.rm = TRUE
  ),
  runoff_ratios_above_one = sum(
    runoff_ratios > 1,
    na.rm = TRUE
  )
)

write_csv(
  summary_statistics,
  file.path(
    output_folder,
    "Summary_Statistics.csv"
  )
)

write_csv(
  summary_statistics,
  file.path(
    output_folder,
    "Final_Summary_Statistics.csv"
  )
)

saveRDS(
  list(
    runoff_ratios = runoff_ratios,
    lag_times = lag_times,
    event_results = all_event_results
  ),
  file.path(
    output_folder,
    "Event_Vectors.rds"
  )
)

saveRDS(
  list(
    runoff_ratios = runoff_ratios,
    lag_times = lag_times,
    event_results = all_event_results
  ),
  file.path(
    output_folder,
    "Final_Event_Vectors.rds"
  )
)

print(summary_statistics)


# ------------------------------------------------------------
# 12. PREPARE GRAPH DATA
# ------------------------------------------------------------

top_ids <- top5$event_id

top_q_curves <- all_q_curves %>%
  filter(event_id %in% top_ids) %>%
  left_join(
    top5 %>%
      select(
        event_id,
        event_label
      ),
    by = "event_id"
  )

top_rain_curves <- all_rain_curves %>%
  filter(event_id %in% top_ids) %>%
  left_join(
    top5 %>%
      select(
        event_id,
        event_label
      ),
    by = "event_id"
  )

other_q_curves <- all_q_curves %>%
  filter(!event_id %in% top_ids)

other_rain_curves <- all_rain_curves %>%
  filter(!event_id %in% top_ids)

event_colors <- c(
  "Event 1" = "#E41A1C",
  "Event 2" = "#377EB8",
  "Event 3" = "#4DAF4A",
  "Event 4" = "#984EA3",
  "Event 5" = "#FF7F00"
)

legend_labels <- paste0(
  top5$event_label,
  " | ",
  format(
    top5$event_start,
    "%Y-%m-%d"
  ),
  " | P = ",
  round(
    top5$total_precip_in,
    2
  ),
  " in | Peak Q = ",
  round(
    top5$peak_q_cfs,
    0
  ),
  " cfs | Lag = ",
  round(
    top5$lag_hours,
    2
  ),
  " h | C = ",
  round(
    top5$runoff_ratio,
    3
  )
)

names(legend_labels) <- top5$event_label


# ------------------------------------------------------------
# 13. TOP-FIVE OVERLAPPING HYDROGRAPH
# ------------------------------------------------------------

top_q_graph <- ggplot(
  top_q_curves,
  aes(
    x = hours_from_event_start,
    y = discharge,
    color = event_label,
    group = event_id
  )
) +
  geom_line(
    linewidth = 1
  ) +
  scale_color_manual(
    values = event_colors,
    labels = legend_labels
  ) +
  scale_x_continuous(
    breaks = seq(
      0,
      max(top_q_curves$hours_from_event_start),
      by = 24
    )
  ) +
  labs(
    title = "South Fork Eel River — Top Five Precipitation Events",
    subtitle = paste(
      "Mean lag:",
      round(
        mean(lag_times, na.rm = TRUE),
        2
      ),
      "hours | Mean runoff ratio:",
      round(
        mean(runoff_ratios, na.rm = TRUE),
        3
      )
    ),
    x = NULL,
    y = "Discharge (cfs)",
    color = "Storm event"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_blank(),
    legend.position = "bottom"
  )

top_rain_graph <- ggplot(
  top_rain_curves,
  aes(
    x = hours_from_event_start,
    y = precipitation,
    color = event_label
  )
) +
  geom_segment(
    aes(
      xend = hours_from_event_start,
      y = 0,
      yend = -precipitation
    ),
    linewidth = 0.8
  ) +
  scale_y_continuous(
    trans = "reverse"
  ) +
  scale_color_manual(
    values = event_colors,
    guide = "none"
  ) +
  labs(
    x = "Hours from event start",
    y = "Precipitation (in)"
  ) +
  theme_minimal()

top_hydrograph <- top_q_graph / top_rain_graph

print(top_hydrograph)

ggsave(
  file.path(
    output_folder,
    "Top_5_Hydrograph.png"
  ),
  top_hydrograph,
  width = 14,
  height = 10,
  dpi = 300
)


# ------------------------------------------------------------
# 14. ALL-EVENT HYDROGRAPH
# ------------------------------------------------------------

all_q_graph <- ggplot() +
  geom_line(
    data = other_q_curves,
    aes(
      x = hours_from_event_start,
      y = discharge,
      group = event_id
    ),
    color = "grey70",
    linewidth = 0.25,
    alpha = 0.7
  ) +
  geom_line(
    data = top_q_curves,
    aes(
      x = hours_from_event_start,
      y = discharge,
      color = event_label,
      group = event_id
    ),
    linewidth = 1
  ) +
  scale_color_manual(
    values = event_colors,
    labels = legend_labels
  ) +
  labs(
    title = "South Fork Eel River — All Precipitation Events",
    subtitle = paste(
      "Events:",
      nrow(all_event_results),
      "| Mean lag:",
      round(
        mean(lag_times, na.rm = TRUE),
        2
      ),
      "hours | Mean runoff ratio:",
      round(
        mean(runoff_ratios, na.rm = TRUE),
        3
      )
    ),
    x = NULL,
    y = "Discharge (cfs)",
    color = "Top five events"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_blank(),
    legend.position = "bottom"
  )

all_rain_graph <- ggplot() +
  geom_segment(
    data = other_rain_curves %>%
      filter(precipitation > 0),
    aes(
      x = hours_from_event_start,
      xend = hours_from_event_start,
      y = 0,
      yend = -precipitation,
      group = event_id
    ),
    color = "grey65",
    linewidth = 0.3
  ) +
  geom_segment(
    data = top_rain_curves %>%
      filter(precipitation > 0),
    aes(
      x = hours_from_event_start,
      xend = hours_from_event_start,
      y = 0,
      yend = -precipitation,
      color = event_label
    ),
    linewidth = 0.8
  ) +
  scale_y_continuous(
    trans = "reverse"
  ) +
  scale_color_manual(
    values = event_colors,
    guide = "none"
  ) +
  labs(
    x = "Hours from event start",
    y = "Precipitation (in)"
  ) +
  theme_minimal()

all_hydrograph <- all_q_graph / all_rain_graph

print(all_hydrograph)

ggsave(
  file.path(
    output_folder,
    "All_Events_Hydrograph.png"
  ),
  all_hydrograph,
  width = 14,
  height = 10,
  dpi = 300
)


# ------------------------------------------------------------
# 15. RUNOFF-RATIO HISTOGRAM
# ------------------------------------------------------------

hist_graph <- ggplot(
  all_event_results,
  aes(x = runoff_ratio)
) +
  geom_histogram(
    bins = 15,
    fill = "steelblue",
    color = "black"
  ) +
  geom_vline(
    xintercept = mean(
      runoff_ratios,
      na.rm = TRUE
    ),
    color = "red",
    linewidth = 1.2
  ) +
  annotate(
    "text",
    x = mean(
      runoff_ratios,
      na.rm = TRUE
    ),
    y = Inf,
    label = paste(
      "Mean runoff ratio =",
      round(
        mean(runoff_ratios, na.rm = TRUE),
        3
      )
    ),
    vjust = 1.5,
    hjust = -0.05,
    color = "red"
  ) +
  labs(
    title = "South Fork Eel River — Runoff Ratio Distribution",
    subtitle = paste(
      "Events:",
      nrow(all_event_results),
      "| Mean lag:",
      round(
        mean(lag_times, na.rm = TRUE),
        2
      ),
      "hours"
    ),
    x = "Runoff ratio",
    y = "Number of precipitation events"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

print(hist_graph)

ggsave(
  file.path(
    output_folder,
    "Runoff_Ratio_Histogram.png"
  ),
  hist_graph,
  width = 12,
  height = 8,
  dpi = 300
)


# ------------------------------------------------------------
# 16. SAVE THE R ENVIRONMENT
# ------------------------------------------------------------

save.image(
  file.path(
    output_folder,
    "SF_Eel_Storm_Analysis.RData"
  )
)

cat("\n========================================\n")
cat("ANALYSIS COMPLETE\n")
cat("========================================\n")
cat("Output folder:\n")
cat(output_folder, "\n\n")

print(
  list.files(
    output_folder
  )
)


library(ggplot2)
library(lubridate)
library(patchwork)

# ------------------------------------------------------------
# DECEMBER 19–25, 2025 EVENT
# ------------------------------------------------------------

start_pacific <- as.POSIXct(
  "2025-12-19 00:00:00",
  tz = "America/Los_Angeles"
)

# December 26 at midnight is exclusive,
# so all of December 25 is included.
end_pacific <- as.POSIXct(
  "2025-12-26 00:00:00",
  tz = "America/Los_Angeles"
)

start_time <- with_tz(start_pacific, "UTC")
end_time <- with_tz(end_pacific, "UTC")

# Select the 168-hour event window
q_one <- q_data %>%
  filter(
    timestamp >= start_time,
    timestamp < end_time
  ) %>%
  arrange(timestamp)

p_one <- p_data %>%
  filter(
    utc_time >= start_time,
    utc_time < end_time
  ) %>%
  arrange(utc_time)

if (nrow(q_one) == 0) {
  stop("No discharge data found.")
}

if (nrow(p_one) == 0) {
  stop("No precipitation data found.")
}

# Hours from midnight on December 19
q_one$hours <- as.numeric(
  difftime(
    q_one$timestamp,
    start_time,
    units = "hours"
  )
)

p_one$hours <- as.numeric(
  difftime(
    p_one$utc_time,
    start_time,
    units = "hours"
  )
)

# ------------------------------------------------------------
# EVENT CALCULATIONS
# ------------------------------------------------------------

# Total precipitation
total_precip <- sum(
  p_one$precipitation,
  na.rm = TRUE
)

# Peak precipitation
peak_rain_index <- which.max(
  p_one$precipitation
)

peak_rain <- p_one$precipitation[
  peak_rain_index
]

peak_rain_time <- p_one$utc_time[
  peak_rain_index
]

peak_rain_hours <- p_one$hours[
  peak_rain_index
]

# Find discharge after the rainfall peak
q_after_rain <- q_one %>%
  filter(
    timestamp >= peak_rain_time
  )

if (nrow(q_after_rain) == 0) {
  stop("No discharge observations occurred after the rainfall peak.")
}

# Peak discharge after rainfall peak
peak_q_index <- which.max(
  q_after_rain$discharge
)

peak_q <- q_after_rain$discharge[
  peak_q_index
]

peak_q_time <- q_after_rain$timestamp[
  peak_q_index
]

peak_q_hours <- as.numeric(
  difftime(
    peak_q_time,
    start_time,
    units = "hours"
  )
)

# Lag time
lag_hours <- as.numeric(
  difftime(
    peak_q_time,
    peak_rain_time,
    units = "hours"
  )
)

# Print event statistics
event_details <- data.frame(
  event_start = "2025-12-19",
  event_end = "2025-12-25",
  total_precip_in = total_precip,
  peak_rain_in_hr = peak_rain,
  peak_rain_time_Pacific = format(
    with_tz(
      peak_rain_time,
      "America/Los_Angeles"
    ),
    "%Y-%m-%d %H:%M"
  ),
  peak_q_cfs = peak_q,
  peak_q_time_Pacific = format(
    with_tz(
      peak_q_time,
      "America/Los_Angeles"
    ),
    "%Y-%m-%d %H:%M"
  ),
  lag_hours = lag_hours
)

print(event_details)

# ------------------------------------------------------------
# DISCHARGE GRAPH
# ------------------------------------------------------------

q_graph <- ggplot(
  q_one,
  aes(
    x = hours,
    y = discharge
  )
) +
  geom_area(
    fill = "lightblue",
    alpha = 0.6
  ) +
  geom_line(
    color = "navy",
    linewidth = 0.8
  ) +
  geom_point(
    aes(
      x = peak_q_hours,
      y = peak_q
    ),
    color = "red",
    size = 3
  ) +
  labs(
    title = "South Fork Eel River — December 19–25, 2025",
    subtitle = paste(
      "Total precipitation:",
      round(total_precip, 2), "in",
      "| Peak Q:",
      round(peak_q, 0), "cfs",
      "| Peak-to-peak lag:",
      round(lag_hours, 2), "hours"
    ),
    x = NULL,
    y = "Discharge (cfs)"
  ) +
  scale_x_continuous(
    limits = c(0, 168),
    breaks = seq(0, 168, by = 12)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

# ------------------------------------------------------------
# PRECIPITATION GRAPH
# ------------------------------------------------------------

rain_graph <- ggplot(
  p_one,
  aes(x = hours)
) +
  geom_segment(
    aes(
      xend = hours,
      y = 0,
      yend = -precipitation
    ),
    color = "darkorange",
    linewidth = 0.8
  ) +
  geom_point(
    aes(
      x = peak_rain_hours,
      y = -peak_rain
    ),
    color = "black",
    size = 3
  ) +
  scale_y_continuous(
    limits = c(
      -max(p_one$precipitation, na.rm = TRUE) * 1.15,
      0
    ),
    labels = function(x) {
      abs(x)
    }
  ) +
  scale_x_continuous(
    limits = c(0, 168),
    breaks = seq(0, 168, by = 12)
  ) +
  labs(
    x = "Hours from December 19, 2025 at midnight",
    y = "Precipitation (in)"
  ) +
  theme_minimal()

# ------------------------------------------------------------
# COMBINE THE GRAPHS
# ------------------------------------------------------------

dec19_25_hydrograph <- q_graph / rain_graph

print(dec19_25_hydrograph)

# ------------------------------------------------------------
# SAVE THE GRAPH AND EVENT TABLE
# ------------------------------------------------------------

ggsave(
  filename = file.path(
    output_folder,
    "December_19_25_2025_Hydrograph.png"
  ),
  plot = dec19_25_hydrograph,
  width = 14,
  height = 10,
  dpi = 300,
  bg = "white"
)

write.csv(
  event_details,
  file.path(
    output_folder,
    "December_19_25_2025_Event_Details.csv"
  ),
  row.names = FALSE
)

list.files(output_folder)
