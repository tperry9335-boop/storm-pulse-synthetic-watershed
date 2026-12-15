# ============================================================
# PHASE 2 : CALCULATE EFFECTIVE PRECIPITATION
# ============================================================

# Basin-wide runoff coefficient.
# This is a modeling assumption, not an observed measurement.

runoff_coefficient <- 0.30

runoff_coefficient >= 0 &&
  runoff_coefficient <= 1


# Effective precipitation is calculated as:
# runoff coefficient × precipitation

event_with_effective_precipitation <- event %>%
  mutate(
    effective_precipitation_mm =
      runoff_coefficient * precip_mm
  )


# ---- Summarize effective precipitation ----

effective_precipitation_summary <- event_with_effective_precipitation %>%
  summarise(
    coefficient = runoff_coefficient,
    total_precipitation_mm =
      sum(precip_mm, na.rm = TRUE),
    total_effective_precipitation_mm =
      sum(
        effective_precipitation_mm,
        na.rm = TRUE
      ),
    maximum_effective_precipitation_mm =
      max(
        effective_precipitation_mm,
        na.rm = TRUE
      )
  )

effective_precipitation_summary


# ---- Find the maximum effective precipitation timestep ----

maximum_effective_precipitation_time <-
  event_with_effective_precipitation %>%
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

maximum_effective_precipitation_time


# ---- Check effective precipitation values ----

effective_precipitation_quality_check <-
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

effective_precipitation_quality_check


# ---- Inspect and save Phase 4 output ----

head(event_with_effective_precipitation)

write_csv(
  event_with_effective_precipitation,
  "data/event_with_effective_precipitation.csv"
)

file.exists(
  "data/event_with_effective_precipitation.csv"
)
