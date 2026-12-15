


# ============================================================
# PHASE 4 — ROUTE THE STORM PULSE
# ============================================================

# This is an effective travel-time model.
# It is not a measurement of physical water velocity.
#
# alpha is a watershed-level modeling assumption:
# travel time = alpha × reach length


# ---- Inspect the gage/outlet reach ----

gage_reach <- reach_attributes %>%
  filter(reach_id == 625) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

gage_reach

# ---- Calculate travel time for each reach ----

alpha <- 0.001

reach_attributes <- reach_attributes %>%
  mutate(
    travel_time_hr = alpha * length_m
  )


# ---- Order the network from upstream to downstream ----

topological_nodes <- as_ids(
  topo_sort(
    network_graph,
    mode = "out"
  )
)


# ---- Calculate cumulative travel time ----

# Each node begins with zero travel time.
# Downstream nodes retain the greatest upstream travel time.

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


# ---- Check cumulative travel times ----

travel_time_summary <- reach_attributes %>%
  summarise(
    missing_cumulative_times =
      sum(is.na(cumulative_travel_time_hr)),
    shortest_travel_time_hr =
      min(cumulative_travel_time_hr),
    longest_travel_time_hr =
      max(cumulative_travel_time_hr)
  )

travel_time_summary


# ---- Identify the longest network path ----

longest_network_path <- reach_attributes %>%
  slice_max(
    order_by = cumulative_travel_time_hr,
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

longest_network_path


# ============================================================
# CREATE THE REACH-LEVEL PULSE TABLE
# ============================================================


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


# Create every combination of event time and reach.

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
    # Source time is the earlier event time that reaches this reach
    # after the cumulative travel-time delay.
    source_time =
      time - duration(
        cumulative_travel_time_hr,
        units = "hours"
      ),
    
    source_hour =
      floor_date(
        source_time,
        unit = "hour"
      )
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


# ---- Inspect the pulse table ----

glimpse(pulse_table)

nrow(pulse_table)

pulse_table %>%
  count(pulse_state)


# ---- Save smaller pulse-table products ----

dir.create(
  "outputs",
  showWarnings = FALSE
)

pulse_table %>%
  count(
    time,
    pulse_state
  ) %>%
  write_csv(
    "outputs/pulse_state_summary.csv"
  )

pulse_table %>%
  slice_head(
    n = 10000
  ) %>%
  write_csv(
    "outputs/reach_pulse_table_sample.csv"
  )
