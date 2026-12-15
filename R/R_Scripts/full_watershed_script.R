# ============================================================
# Storm Pulse Through a Synthetic Watershed
# Rebuild: Phase 2 and Phase 4
# ============================================================

# ---- 1. Packages ----

library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)


setwd("C:/Users/tperry9335/Desktop/watershed_project")

getwd()

list.files("data")

file.exists("data/LLR_Precip_1hr.csv")

file.exists("data/SF_full_discharge.csv")


# ---- 2. Import raw data ----

precip_raw <- read_csv(
  "data/LLR_Precip_1hr.csv",
  show_col_types = FALSE
)

discharge_raw <- read_csv(
  "data/SF_full_discharge.csv",
  show_col_types = FALSE
)

# ---- 3. Standardize precipitation ----
# p01i is hourly precipitation in inches.
# Convert inches to millimeters using 25.4 mm per inch.

precip_clean <- precip_raw %>%
  transmute(
    time = parse_date_time(
      valid,
      orders = "mdy HM",
      tz = "UTC"
    ),
    precip_mm = p01i * 25.4
  )

# ---- 4. Standardize discharge ----
# Convert cubic feet per second to cubic meters per second.

discharge_clean <- discharge_raw %>%
  transmute(
    time = ymd_hms(
      format(time, "%Y-%m-%d %H:%M:%S"),
      tz = "UTC"
    ),
    discharge_m3s = discharge_cfs * 0.028316846592
  )

# ---- 5. Basic data checks ----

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

# ---- 6. Select the December 20–24, 2025 event window ----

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

# Check event ranges and row counts

range(event_precip_raw$time, na.rm = TRUE)
range(event_discharge_raw$time, na.rm = TRUE)

nrow(event_precip_raw)
nrow(event_discharge_raw)

# Save raw event subsets

write_csv(
  event_precip_raw,
  "data/event_precip_raw.csv"
)

write_csv(
  event_discharge_raw,
  "data/event_discharge_raw.csv"
)

# ---- 7. Create hourly precipitation table ----
# Three precipitation reports occur per hour.
# We retain the last hourly report rather than summing repeated
# hourly values.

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

# ---- 8. Create hourly discharge table ----
# Four discharge reports generally occur per hour.
# We calculate the mean of the available observations.

discharge_hourly <- event_discharge_raw %>%
  mutate(
    hour = floor_date(time, unit = "hour")
  ) %>%
  group_by(hour) %>%
  summarise(
    discharge_m3s = mean(discharge_m3s, na.rm = TRUE),
    discharge_reports = n(),
    .groups = "drop"
  ) %>%
  rename(time = hour)

# ---- 9. Inspect incomplete hourly periods ----

precip_hourly %>%
  filter(precip_reports < 3)

discharge_hourly %>%
  filter(discharge_reports < 4)

# ---- 10. Create the clean hourly event table ----

event <- precip_hourly %>%
  full_join(discharge_hourly, by = "time") %>%
  arrange(time) %>%
  select(
    time,
    precip_mm,
    discharge_m3s
  )

# Inspect the event table

names(event)
glimpse(event)

# Check for missing and negative values

event %>%
  summarise(
    missing_precip = sum(is.na(precip_mm)),
    missing_discharge = sum(is.na(discharge_m3s)),
    negative_precip = sum(precip_mm < 0, na.rm = TRUE),
    negative_discharge = sum(discharge_m3s < 0, na.rm = TRUE)
  )

# Save the clean event table

write_csv(
  event,
  "data/event.csv"
)

# ---- 11. Plot the selected event ----

ggplot(event, aes(x = time, y = precip_mm)) +
  geom_col(width = 2400, fill = "steelblue") +
  labs(
    title = "Selected precipitation event: December 19–25, 2025",
    x = "Time UTC",
    y = "Precipitation (mm)"
  ) +
  theme_minimal()

ggplot(event, aes(x = time, y = discharge_m3s)) +
  geom_line() +
  labs(
    title = "Selected discharge response: December 19–25, 2025",
    x = "Time UTC",
    y = "Discharge (m³/s)"
  ) +
  theme_minimal()

# ---- 12. Calculate effective precipitation ----
# Basin-wide runoff coefficient from the Dunne and Leopold
# woodland/loamy-soil category.

runoff_coefficient <- 0.30

runoff_coefficient >= 0 &&
  runoff_coefficient <= 1

event_with_effective_precipitation <- event %>%
  mutate(
    effective_precipitation_mm =
      runoff_coefficient * precip_mm
  )

# ---- 13. Check effective precipitation ----

event_with_effective_precipitation %>%
  summarise(
    coefficient = runoff_coefficient,
    total_precipitation_mm =
      sum(precip_mm, na.rm = TRUE),
    total_effective_precipitation_mm =
      sum(effective_precipitation_mm, na.rm = TRUE),
    maximum_effective_precipitation_mm =
      max(effective_precipitation_mm, na.rm = TRUE)
  )

event_with_effective_precipitation %>%
  slice_max(
    effective_precipitation_mm,
    n = 1,
    with_ties = FALSE
  ) %>%
  select(
    time,
    precip_mm,
    effective_precipitation_mm
  )

event_with_effective_precipitation %>%
  summarise(
    negative_effective_precipitation =
      sum(
        effective_precipitation_mm < 0,
        na.rm = TRUE
      ),
    effective_exceeds_precipitation =
      sum(
        effective_precipitation_mm > precip_mm,
        na.rm = TRUE
      )
  )

# ---- 14. Inspect first rows and save Phase 4 output ----

head(event_with_effective_precipitation)

write_csv(
  event_with_effective_precipitation,
  "data/event_with_effective_precipitation.csv"
)

file.exists(
  "data/event_with_effective_precipitation.csv"
)







install.packages("sf")


library(sf)
library(dplyr)

reaches <- st_read(
  "data/synthetic_network.gpkg",
  layer = "synthetic_reaches",
  quiet = FALSE
)

names(reaches)
glimpse(reaches)

st_crs(reaches)
unique(st_geometry_type(reaches))




reaches %>%
  summarise(
    number_of_reaches = n(),
    unique_reach_ids = n_distinct(reach_id),
    minimum_length_m = min(length_m, na.rm = TRUE),
    maximum_length_m = max(length_m, na.rm = TRUE),
    minimum_strahler_order = min(strahler_order, na.rm = TRUE),
    maximum_strahler_order = max(strahler_order, na.rm = TRUE),
    missing_from_node = sum(is.na(from_node)),
    missing_to_node = sum(is.na(to_node))
  )


nrow(reaches)

unique(st_geometry_type(reaches))

names(reaches)

sum(!st_is_valid(reaches))

install.packages("igraph")
library(igraph)
library(dplyr)
library(sf)



reach_attributes <- reaches %>%
  st_drop_geometry()

edges <- reach_attributes %>%
  transmute(
    from = as.character(from_node),
    to = as.character(to_node)
  )

network_graph <- graph_from_data_frame(
  edges,
  directed = TRUE
)

is_dag(network_graph)



from_nodes <- unique(as.character(reach_attributes$from_node))
to_nodes <- unique(as.character(reach_attributes$to_node))

headwater_nodes <- setdiff(from_nodes, to_nodes)
outlet_nodes <- setdiff(to_nodes, from_nodes)

length(headwater_nodes)
length(outlet_nodes)


headwater_reaches <- reach_attributes %>%
  filter(
    as.character(from_node) %in% headwater_nodes
  ) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

outlet_reaches <- reach_attributes %>%
  filter(
    as.character(to_node) %in% outlet_nodes
  ) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

headwater_reaches
outlet_reaches





reach_attributes %>%
  filter(reach_id == 625) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

alpha <- 0.001


reach_attributes <- reach_attributes %>%
  mutate(
    travel_time_hr = alpha * length_m
  )







topological_nodes <- as_ids(
  topo_sort(network_graph, mode = "out")
)

node_cumulative_time <- setNames(
  rep(0, vcount(network_graph)),
  V(network_graph)$name
)

reach_cumulative_time <- rep(
  NA_real_,
  nrow(reach_attributes)
)

for (node in topological_nodes) {
  
  outgoing_reaches <- which(
    as.character(reach_attributes$from_node) == node
  )
  
  if (length(outgoing_reaches) == 0) {
    next
  }
  
  for (i in outgoing_reaches) {
    
    downstream_node <- as.character(
      reach_attributes$to_node[i]
    )
    
    reach_cumulative_time[i] <-
      node_cumulative_time[node] +
      reach_attributes$travel_time_hr[i]
    
    node_cumulative_time[downstream_node] <-
      max(
        node_cumulative_time[downstream_node],
        reach_cumulative_time[i]
      )
  }
}

reach_attributes <- reach_attributes %>%
  mutate(
    cumulative_travel_time_hr =
      reach_cumulative_time
  )



reach_attributes %>%
  summarise(
    missing_cumulative_times =
      sum(is.na(cumulative_travel_time_hr)),
    shortest_travel_time_hr =
      min(cumulative_travel_time_hr),
    longest_travel_time_hr =
      max(cumulative_travel_time_hr)
  )



reach_attributes %>%
  slice_max(
    cumulative_travel_time_hr,
    n = 1,
    with_ties = FALSE
  ) %>%
  select(
    reach_id,
    strahler_order,
    length_m,
    travel_time_hr,
    cumulative_travel_time_hr
  )




library(dplyr)
library(lubridate)
library(readr)

event_signal <- event_with_effective_precipitation %>%
  select(
    time,
    effective_precipitation_mm
  )

reach_timing <- reach_attributes %>%
  select(
    reach_id,
    strahler_order,
    cumulative_travel_time_hr
  ) %>%
  mutate(
    join_key = 1L
  )

pulse_table <- event_signal %>%
  select(time) %>%
  mutate(
    join_key = 1L
  ) %>%
  inner_join(
    reach_timing,
    by = "join_key",
    relationship = "many-to-many"
  ) %>%
  select(-join_key) %>%
  mutate(
    source_time =
      time - duration(
        cumulative_travel_time_hr,
        units = "hours"
      ),
    source_hour =
      floor_date(source_time, unit = "hour")
  ) %>%
  left_join(
    event_signal %>%
      rename(
        source_hour = time,
        pulse_value = effective_precipitation_mm
      ),
    by = "source_hour"
  ) %>%
  mutate(
    pulse_state = case_when(
      source_time < min(event_signal$time) ~
        "not_arrived",
      source_time > max(event_signal$time) ~
        "post_event",
      is.na(pulse_value) ~
        "no_source",
      pulse_value > 0 ~
        "active",
      TRUE ~
        "inactive"
    )
  ) %>%
  select(
    time,
    reach_id,
    strahler_order,
    cumulative_travel_time_hr,
    source_time,
    pulse_value,
    pulse_state
  )


glimpse(pulse_table)
nrow(pulse_table)
pulse_table %>% count(pulse_state)





peak_event <- event_with_effective_precipitation %>%
  slice_max(
    effective_precipitation_mm,
    n = 1,
    with_ties = FALSE
  )

peak_event %>%
  select(
    time,
    precip_mm,
    effective_precipitation_mm
  )





dir.create("figures", showWarnings = FALSE)

display_time <- ymd_hms(
  "2025-12-19 18:00:00",
  tz = "UTC"
)

pulse_map <- reaches %>%
  left_join(
    pulse_table %>%
      filter(time == display_time) %>%
      select(
        reach_id,
        pulse_value,
        pulse_state
      ),
    by = "reach_id"
  )

pulse_plot <- ggplot(pulse_map) +
  geom_sf(
    aes(color = pulse_state),
    linewidth = 0.25
  ) +
  scale_color_manual(
    values = c(
      active = "red",
      inactive = "steelblue",
      not_arrived = "grey80",
      post_event = "grey60",
      no_source = "black"
    ),
    na.value = "grey80"
  ) +
  labs(
    title = "Synthetic watershed pulse state",
    subtitle = "Display time: 2025-12-19 18:00 UTC",
    color = "Pulse state"
  ) +
  theme_minimal()

pulse_plot

ggsave(
  filename = "figures/pulse_test_2025-12-19_1800.png",
  plot = pulse_plot,
  width = 8,
  height = 6,
  dpi = 300
)

file.exists(
  "figures/pulse_test_2025-12-19_1800.png"
)


















install.packages(c(
  "gganimate",
  "patchwork",
  "gifski"
))


library(ggplot2)
library(gganimate)
library(patchwork)
library(gifski)
library(sf)
library(dplyr)
library(lubridate)




st_layers("data/synthetic_network.gpkg")



gage <- st_read(
  "data/synthetic_network.gpkg",
  layer = "gage_point",
  quiet = TRUE
)




nrow(gage)
st_crs(gage)






gage <- gage %>%
  st_transform(
    crs = st_crs(reaches)
  )

st_crs(gage)






ggplot() +
  geom_sf(
    data = reaches,
    color = "grey70",
    linewidth = 0.2
  ) +
  geom_sf(
    data = gage,
    color = "red",
    size = 3
  ) +
  theme_minimal()





install.packages("patchwork")
library(patchwork)
library(ggplot2)
library(dplyr)
library(lubridate)




peak_row <- event_with_effective_precipitation %>%
  slice_max(
    effective_precipitation_mm,
    n = 1,
    with_ties = FALSE
  )

display_time <- peak_row$time



pulse_map_frame <- reaches %>%
  left_join(
    pulse_table %>%
      filter(time == display_time) %>%
      select(
        reach_id,
        pulse_state,
        pulse_value
      ),
    by = "reach_id"
  )






network_plot <- ggplot() +
  geom_sf(
    data = pulse_map_frame,
    aes(
      linewidth = factor(strahler_order)
    ),
    color = "grey75"
  ) +
  geom_sf(
    data = pulse_map_frame %>%
      filter(pulse_state == "active"),
    aes(
      linewidth = factor(strahler_order)
    ),
    color = "red"
  ) +
  geom_sf(
    data = gage,
    color = "black",
    fill = "yellow",
    shape = 21,
    size = 3
  ) +
  scale_linewidth_manual(
    values = c(
      "1" = 0.15,
      "2" = 0.25,
      "3" = 0.40,
      "4" = 0.60,
      "5" = 0.85,
      "6" = 1.10,
      "7" = 1.40
    ),
    name = "Strahler order"
  ) +
  labs(
    title = "Synthetic watershed pulse",
    subtitle = paste("Time:", display_time),
    caption = "Red = active lagged pulse; gray = muted network; yellow/black = gage"
  ) +
  theme_void()





peak_discharge <- event_with_effective_precipitation %>%
  slice_max(
    discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

hydrograph_plot <- ggplot(
  event_with_effective_precipitation,
  aes(x = time, y = discharge_m3s)
) +
  geom_line(color = "black") +
  geom_vline(
    xintercept = as.numeric(display_time),
    linetype = "dashed",
    color = "red"
  ) +
  geom_point(
    data = peak_discharge,
    color = "blue",
    size = 2
  ) +
  labs(
    title = "Observed discharge",
    x = "Time UTC",
    y = "Discharge (m³/s)",
    caption = "Dashed line = animation time; blue point = observed peak discharge"
  ) +
  theme_minimal()






precipitation_plot <- ggplot(
  event_with_effective_precipitation,
  aes(x = time, y = precip_mm)
) +
  geom_col(
    fill = "steelblue",
    width = 2400
  ) +
  geom_vline(
    xintercept = as.numeric(display_time),
    linetype = "dashed",
    color = "red"
  ) +
  geom_point(
    data = peak_row,
    color = "darkblue",
    size = 2
  ) +
  labs(
    title = "Hourly precipitation",
    x = "Time UTC",
    y = "Precipitation (mm)",
    caption = "Dashed line = animation time; blue point = maximum precipitation"
  ) +
  theme_minimal()





composite_frame <- network_plot /
  hydrograph_plot /
  precipitation_plot +
  plot_layout(
    heights = c(1.4, 1, 1)
  )

composite_frame

ggsave(
  "figures/composite_frame_peak.png",
  composite_frame,
  width = 10,
  height = 12,
  dpi = 300
)







composite_frame <- network_plot |
  (hydrograph_plot / precipitation_plot) +
  plot_layout(
    widths = c(1.2, 1)
  )

composite_frame

ggsave(
  "figures/composite_frame_peak.png",
  composite_frame,
  width = 12,
  height = 7,
  dpi = 300
)



getwd()

list.files("data")

list.files("outputs")

list.files("figures")

exists("reaches")
exists("gage")
exists("pulse_table")
exists("event_with_effective_precipitation")

file.exists("figures/pulse_test_2025-12-19_1800.png")














make_frame <- function(display_time) {
  
  pulse_map_frame <- reaches %>%
    left_join(
      pulse_table %>%
        filter(time == display_time) %>%
        select(
          reach_id,
          pulse_value,
          pulse_state
        ),
      by = "reach_id"
    )
  
  peak_discharge <- event_with_effective_precipitation %>%
    slice_max(
      discharge_m3s,
      n = 1,
      with_ties = FALSE
    )
  
  peak_precipitation <- event_with_effective_precipitation %>%
    slice_max(
      precip_mm,
      n = 1,
      with_ties = FALSE
    )
  
  network_plot <- ggplot() +
    geom_sf(
      data = pulse_map_frame,
      aes(
        linewidth = factor(strahler_order)
      ),
      color = "grey75"
    ) +
    geom_sf(
      data = pulse_map_frame %>%
        filter(pulse_state == "active"),
      aes(
        linewidth = factor(strahler_order)
      ),
      color = "#1F78B4"
    ) +
    geom_sf(
      data = gage,
      color = "black",
      fill = "yellow",
      shape = 21,
      size = 3
    ) +
    scale_linewidth_manual(
      values = c(
        "1" = 0.15,
        "2" = 0.25,
        "3" = 0.40,
        "4" = 0.60,
        "5" = 0.85,
        "6" = 1.10,
        "7" = 1.40
      ),
      name = "Strahler order"
    ) +
    labs(
      title = "Synthetic watershed pulse",
      subtitle = paste(
        "Time:",
        format(display_time, "%Y-%m-%d %H:%M UTC")
      ),
      caption = "Gray = network; blue = active pulse; yellow/black = gage"
    ) +
    theme_void()
  
  hydrograph_plot <- ggplot(
    event_with_effective_precipitation,
    aes(x = time, y = discharge_m3s)
  ) +
    geom_line(color = "black") +
    geom_vline(
      xintercept = as.numeric(display_time),
      linetype = "dashed",
      color = "red"
    ) +
    geom_point(
      data = peak_discharge,
      color = "blue",
      size = 2
    ) +
    labs(
      title = "Observed discharge",
      x = "Time UTC",
      y = "Discharge (m³/s)"
    ) +
    theme_minimal()
  
  precipitation_plot <- ggplot(
    event_with_effective_precipitation,
    aes(x = time, y = precip_mm)
  ) +
    geom_col(
      fill = "steelblue",
      width = 2400
    ) +
    geom_vline(
      xintercept = as.numeric(display_time),
      linetype = "dashed",
      color = "red"
    ) +
    geom_point(
      data = peak_precipitation,
      color = "darkblue",
      size = 2
    ) +
    labs(
      title = "Hourly precipitation",
      x = "Time UTC",
      y = "Precipitation (mm)"
    ) +
    theme_minimal()
  
  network_plot |
    (hydrograph_plot / precipitation_plot) +
    plot_layout(widths = c(1.2, 1))
}


display_times <- sort(
  unique(event_with_effective_precipitation$time)
)

test_frame <- make_frame(display_times[1])

test_frame


ggsave(
  "figures/animation_test_frame.png",
  test_frame,
  width = 12,
  height = 7,
  dpi = 150
)





dir.create(
  "figures/animation_frames",
  showWarnings = FALSE,
  recursive = TRUE
)






display_times <- sort(
  unique(event_with_effective_precipitation$time)
)

frame_files <- character(length(display_times))

for (i in seq_along(display_times)) {
  
  frame_files[i] <- sprintf(
    "figures/animation_frames/frame_%03d.png",
    i
  )
  
  frame_plot <- make_frame(display_times[i])
  
  ggsave(
    filename = frame_files[i],
    plot = frame_plot,
    width = 12,
    height = 7,
    dpi = 120
  )
  
  message(
    "Created frame ",
    i,
    " of ",
    length(display_times)
  )
}



sum(file.exists(frame_files))
length(frame_files)





getwd()

frame_files <- list.files(
  "figures/animation_frames",
  pattern = "^frame_[0-9]+\\.png$",
  full.names = TRUE
)

frame_files <- sort(frame_files)

length(frame_files)
head(frame_files)
tail(frame_files)

install.packages("gifski")

gifski::gifski(
  png_files = frame_files,
  gif_file = "figures/storm_pulse_animation.gif",
  width = 1200,
  height = 700,
  delay = 0.15,
  loop = TRUE
)



file.exists("figures/storm_pulse_animation.gif")

getwd()

dir.exists("figures")

list.files(
  "figures",
  recursive = TRUE,
  full.names = TRUE
)


setwd("C:/Users/tperry9335/Desktop/watershed_project")

getwd()

list.files(
  recursive = TRUE,
  pattern = "frame_.*\\.png$",
  full.names = TRUE
)


frame_files <- list.files(
  "figures/animation_frames",
  pattern = "^frame_[0-9]+\\.png$",
  full.names = TRUE
)

length(frame_files)


gifski::gifski(
  png_files = sort(frame_files),
  gif_file = "figures/storm_pulse_animation.gif",
  width = 1200,
  height = 700,
  delay = 0.15,
  loop = TRUE
)






file.exists("README.md")
file.exists("index.qmd")
file.exists("index.html")
file.exists("figures/storm_pulse_animation.gif")



list.files(
  recursive = TRUE,
  full.names = TRUE
)

file.exists(".gitignore")
