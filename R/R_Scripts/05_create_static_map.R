
# ============================================================
# PHASE 5: CREATE A STATIC PULSE MAP
# ============================================================


peak_event <- event_with_effective_precipitation %>%
  slice_max(
    order_by = effective_precipitation_mm,
    n = 1,
    with_ties = FALSE
  ) %>%
  select(
    time,
    precip_mm,
    effective_precipitation_mm
  )

peak_event


dir.create(
  "figures",
  showWarnings = FALSE
)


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


pulse_plot <- ggplot(
  pulse_map
) +
  geom_sf(
    aes(color = pulse_state),
    linewidth = 0.25
  ) +
  scale_color_manual(
    values = c(
      active = "#1F78B4",
      inactive = "grey75",
      not_arrived = "grey85",
      post_event = "grey85",
      no_source = "grey85"
    ),
    na.value = "grey85"
  ) +
  labs(
    title = "Synthetic watershed pulse state",
    subtitle = paste(
      "Display time:",
      format(
        display_time,
        "%Y-%m-%d %H:%M UTC"
      )
    ),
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

