
# ============================================================
# PHASE 6 — CREATE THE ANIMATION PANELS
# ============================================================

library(ggplot2)
library(gganimate)
library(patchwork)
library(gifski)
library(sf)
library(dplyr)
library(lubridate)


# ---- Import the gage point ----

gage <- st_read(
  "data/synthetic_network.gpkg",
  layer = "gage_point",
  quiet = TRUE
)

# Match the gage CRS to the stream-network CRS.

gage <- gage %>%
  st_transform(
    crs = st_crs(reaches)
  )

st_crs(gage)


# ---- Select the display time ----

peak_precipitation <- event_with_effective_precipitation %>%
  slice_max(
    order_by = effective_precipitation_mm,
    n = 1,
    with_ties = FALSE
  )

display_time <- peak_precipitation$time


# ---- Add pulse information to the network ----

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


# ============================================================
# PANEL 1 — SYNTHETIC NETWORK
# ============================================================

network_plot <- ggplot() +
  
  # Entire network in gray.
  geom_sf(
    data = pulse_map_frame,
    aes(
      linewidth = factor(strahler_order)
    ),
    color = "grey75"
  ) +
  
  # Active lagged pulse in blue.
  geom_sf(
    data = pulse_map_frame %>%
      filter(pulse_state == "active"),
    aes(
      linewidth = factor(strahler_order)
    ),
    color = "#1F78B4"
  ) +
  
  # Gage location.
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
    guide = "none"
  ) +
  
  labs(
    title = "Synthetic watershed pulse",
    subtitle = paste(
      "Display time:",
      format(
        display_time,
        "%Y-%m-%d %H:%M UTC"
      )
    ),
    caption = "Gray = synthetic network | Blue = active lagged pulse | Yellow/black = gage"
  ) +
  
  theme_void() +
  theme(
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )


# ============================================================
# PANEL 2 — OBSERVED DISCHARGE
# ============================================================

peak_discharge <- event_with_effective_precipitation %>%
  slice_max(
    order_by = discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

hydrograph_plot <- ggplot(
  event_with_effective_precipitation,
  aes(
    x = time,
    y = discharge_m3s
  )
) +
  geom_line(
    color = "darkgreen",
    linewidth = 0.8
  ) +
  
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
    caption = "Dashed line = display time | Blue point = observed peak discharge"
  ) +
  
  theme_minimal() +
  theme(
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )


# ============================================================
# PANEL 3 — HOURLY PRECIPITATION
# ============================================================

precipitation_plot <- ggplot(
  event_with_effective_precipitation,
  aes(
    x = time,
    y = precip_mm
  )
) +
  geom_col(
    fill = "steelblue",
    width = 3000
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
    y = "Precipitation (mm)",
    caption = "Dashed line = display time | Blue point = maximum precipitation"
  ) +
  
  theme_minimal() +
  theme(
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )


# ============================================================
# COMBINE THE THREE PANELS
# ============================================================

composite_frame <- (
  network_plot |
    (hydrograph_plot / precipitation_plot)
) +
  plot_layout(
    widths = c(1.2, 1)
  )


composite_frame


# ---- Save the test frame ----

dir.create(
  "figures",
  showWarnings = FALSE
)

ggsave(
  filename = "figures/composite_frame_peak.png",
  plot = composite_frame,
  width = 12,
  height = 7,
  dpi = 300
)


file.exists(
  "figures/composite_frame_peak.png"
)



# ============================================================
# PHASE 6 — CREATE THE ANIMATION
# ============================================================


# ---- Animation settings ----

pulse_color_limit <- max(
  event_with_effective_precipitation$effective_precipitation_mm,
  na.rm = TRUE
)

display_times <- sort(
  unique(event_with_effective_precipitation$time)
)

total_frames <- length(display_times)

dir.create(
  "figures",
  showWarnings = FALSE
)

dir.create(
  "figures/animation_frames",
  showWarnings = FALSE,
  recursive = TRUE
)


# ---- Identify event peaks ----

peak_discharge <- event_with_effective_precipitation %>%
  slice_max(
    order_by = discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

peak_precipitation <- event_with_effective_precipitation %>%
  slice_max(
    order_by = precip_mm,
    n = 1,
    with_ties = FALSE
  )


# ============================================================
# FUNCTION TO CREATE ONE COMPOSITE FRAME
# ============================================================

make_frame <- function(display_time) {
  
  # ---- Add pulse status to the network ----
  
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
  
  # ---- Calculate frame information ----
  
  active_count <- sum(
    pulse_map_frame$pulse_state == "active",
    na.rm = TRUE
  )
  
  active_percent <- 100 *
    active_count /
    nrow(pulse_map_frame)
  
  frame_number <- match(
    display_time,
    display_times
  )
  
  
  # ==========================================================
  # PANEL 1 — NETWORK
  # ==========================================================
  
  network_plot <- ggplot() +
    
    # Muted synthetic stream network.
    geom_sf(
      data = pulse_map_frame,
      aes(
        linewidth = factor(strahler_order)
      ),
      color = "grey75"
    ) +
    
    # Active lagged pulse.
    geom_sf(
      data = pulse_map_frame %>%
        filter(pulse_state == "active"),
      aes(
        color = pulse_value,
        linewidth = factor(strahler_order)
      )
    ) +
    
    # Gage location.
    geom_sf(
      data = gage,
      color = "black",
      fill = "yellow",
      shape = 21,
      size = 3
    ) +
    
    scale_color_gradientn(
      colors = c(
        "#08306B",
        "#2171B5",
        "#6BAED6",
        "#DEEBF7"
      ),
      limits = c(0, pulse_color_limit),
      oob = scales::squish,
      name = "Lagged effective\nprecipitation (mm)",
      guide = guide_colorbar(
        direction = "horizontal",
        title.position = "top",
        title.hjust = 0.5,
        label.position = "bottom",
        barwidth = grid::unit(6.5, "cm"),
        barheight = grid::unit(0.35, "cm"),
        ticks = TRUE
      )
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
      guide = "none"
    ) +
    
    labs(
      title = "Modeled Storm Pulse",
      subtitle = paste0(
        "Active reaches: ",
        format(active_count, big.mark = ","),
        " (",
        round(active_percent, 1),
        "%)"
      )
    ) +
    
    theme_void()
  
  
  # ==========================================================
  # PANEL 2 — OBSERVED DISCHARGE
  # ==========================================================
  
  hydrograph_plot <- ggplot(
    event_with_effective_precipitation,
    aes(
      x = time,
      y = discharge_m3s
    )
  ) +
    geom_line(
      color = "#276749",
      linewidth = 0.8
    ) +
    geom_vline(
      xintercept = as.numeric(display_time),
      linetype = "dashed",
      color = "#B22222"
    ) +
    geom_point(
      data = peak_discharge,
      color = "#276749",
      size = 2
    ) +
    labs(
      title = "Observed Discharge",
      subtitle = "USGS gage 11475800",
      x = "Time UTC",
      y = "Discharge (m³/s)"
    ) +
    theme_minimal()
  
  
  # ==========================================================
  # PANEL 3 — HOURLY PRECIPITATION
  # ==========================================================
  
  precipitation_plot <- ggplot(
    event_with_effective_precipitation,
    aes(
      x = time,
      y = precip_mm
    )
  ) +
    geom_col(
      fill = "#3182BD",
      width = 3000
    ) +
    geom_vline(
      xintercept = as.numeric(display_time),
      linetype = "dashed",
      color = "#B22222"
    ) +
    geom_point(
      data = peak_precipitation,
      color = "#08306B",
      size = 2
    ) +
    labs(
      title = "Hourly Precipitation",
      x = "Time UTC",
      y = "Precipitation (mm)"
    ) +
    theme_minimal()
  
  
  # ==========================================================
  # COMBINE THE THREE PANELS
  # ==========================================================
  
  left_panel <- (
    network_plot /
      patchwork::guide_area()
  ) +
    plot_layout(
      heights = c(1, 0.18),
      guides = "collect"
    )
  
  right_panel <- (
    hydrograph_plot /
      precipitation_plot
  )
  
  composite_frame <- (
    left_panel |
      right_panel
  ) +
    plot_layout(
      widths = c(1.35, 1)
    ) +
    plot_annotation(
      title = "South Fork Eel River",
      subtitle = paste0(
        "December 19–25, 2025 Storm Pulse | ",
        format(
          display_time,
          "%Y-%m-%d %H:%M UTC"
        ),
        " | Window hour ",
        frame_number,
        " of ",
        total_frames
      ),
      caption = paste0(
        "Taylor Perry | GEOG 576 | ",
        "Gray = synthetic network | ",
        "Blue gradient = modeled runoff pulse | ",
        "Yellow/black = gage | ",
        "Travel-time coefficient = 0.001 hr/m"
      )
    ) &
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(size = 8),
      legend.text = element_text(size = 7),
      plot.title = element_text(
        size = 20,
        face = "bold",
        color = "#234A63"
      ),
      plot.subtitle = element_text(size = 11),
      plot.caption = element_text(
        hjust = 0,
        size = 8
      ),
      plot.caption.position = "plot"
    )
  
  return(composite_frame)
}


# ============================================================
# CREATE AND SAVE ONE TEST FRAME
# ============================================================

test_frame <- make_frame(
  display_times[1]
)

test_frame


ggsave(
  filename = "figures/animation_test_colorbar.png",
  plot = test_frame,
  width = 12,
  height = 7,
  dpi = 150
)

file.exists(
  "figures/animation_test_colorbar.png"
)


# ============================================================
# CREATE ALL ANIMATION FRAMES
# ============================================================

frame_files <- character(
  length(display_times)
)

for (i in seq_along(display_times)) {
  
  frame_files[i] <- sprintf(
    "figures/animation_frames/frame_%03d.png",
    i
  )
  
  frame_plot <- make_frame(
    display_times[i]
  )
  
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
    total_frames
  )
}


sum(file.exists(frame_files))
length(frame_files)


# ============================================================
# ASSEMBLE THE GIF
# ============================================================

frame_files <- list.files(
  "figures/animation_frames",
  pattern = "^frame_[0-9]+\\.png$",
  full.names = TRUE
)

frame_files <- sort(frame_files)

gifski::gifski(
  png_files = frame_files,
  gif_file = "figures/storm_pulse_animation.gif",
  width = 1200,
  height = 700,
  delay = 0.15,
  loop = TRUE
)

file.exists(
  "figures/storm_pulse_animation.gif"
)


# ============================================================
# SAVE PULSE-TABLE OUTPUTS
# ============================================================

dir.create(
  "outputs",
  showWarnings = FALSE
)

readr::write_csv(
  pulse_table,
  "outputs/reach_pulse_table.csv.gz"
)

pulse_table %>%
  count(
    time,
    pulse_state
  ) %>%
  readr::write_csv(
    "outputs/pulse_state_summary.csv"
  )

pulse_table %>%
  slice_head(
    n = 10000
  ) %>%
  readr::write_csv(
    "outputs/reach_pulse_table_sample.csv"
  )

file.exists(
  "outputs/reach_pulse_table.csv.gz"
)
