# Storm Pulse Through a Synthetic Watershed

A reproducible graduate hydrology GIS project modeling the movement of one storm pulse through the watershed upstream of USGS gage 11475800.

## Author

Taylor Perry

## Study area

South Fork Eel River near Leggett, California

USGS gage: 11475800

## Project question

How can a precipitation pulse be represented as effective precipitation and routed through a DEM-derived synthetic stream network using a simple length-based travel-time model?

## Selected storm event

```text
December 19–25, 2025 UTC
```

## Key results

| Metric | Result |
|---|---:|
| Synthetic stream reaches | 11,278 |
| Strahler order range | 1–7 |
| Basin-wide runoff coefficient | 0.30 |
| Effective travel-time coefficient | 0.001 hr/m |
| Longest modeled travel time | 74.96 hr |
| Maximum effective precipitation | 3.43 mm |
| Maximum effective precipitation time | 2025-12-19 18:00 UTC |

## Methods

Precipitation and discharge data were prepared in RStudio.

Precipitation was converted from inches to millimeters. Discharge was converted from cubic feet per second to cubic meters per second.

Effective precipitation was calculated as:

```text
effective precipitation = runoff coefficient × precipitation
```

A basin-wide runoff coefficient of `0.30` was used as a documented modeling assumption.

The synthetic stream network was prepared in ArcGIS Pro. Reaches were classified using Strahler stream order, and reach length was calculated from projected network geometry in meters.

Pulse travel time was calculated as:

```text
reach travel time = 0.001 hours per meter × reach length
```

This is an effective travel-time model, not a measurement of physical water velocity.

## Animation

The three-panel animation includes:

1. synthetic stream network and lagged pulse;
2. observed discharge hydrograph;
3. hourly precipitation bars.

Gray lines represent the synthetic network. Blue lines represent active lagged pulse reaches. Line width represents Strahler stream order.

[View the storm pulse animation](figures/storm_pulse_animation.gif)

## Report

[View the complete Quarto HTML report](index.html)

## Repository structure

```text
watershed_project/
├─ data/
├─ figures/
├─ outputs/
├─ R/
├─ .gitignore
├─ README.md
├─ index.qmd
└─ index.html
```

## Data and outputs

The repository includes processed event data, effective-precipitation results, the synthetic network GeoPackage, pulse-routing summaries, figures, and the final animation.

Large intermediate files and animation frames are excluded from the GitHub repository when appropriate.

## Reproducibility

Open the RStudio project from the repository root before running the scripts.

The analysis uses relative project paths. The main software and tools are:

- R
- RStudio
- ArcGIS Pro
- Quarto
- `readr`
- `dplyr`
- `lubridate`
- `ggplot2`
- `sf`
- `igraph`
- `patchwork`
- `gifski`

## Assumptions and limitations

This first version does not include:

- physical water velocity;
- Manning-based channel calculations;
- flood depth;
- two-dimensional inundation;
- subbasin-specific rainfall;
- sophisticated infiltration;
- multiple storms;
- return-interval analysis;
- modeled absolute discharge for every reach.

The observed discharge hydrograph and modeled network pulse are different quantities. The animation shows lagged relative effective precipitation rather than calibrated reach-scale discharge.

## Archive and project links

- [GitHub repository](https://github.com/tperry9335-boop/storm-pulse-synthetic-watershed)
- [GitHub Pages report](https://tperry9335-boop.github.io/storm-pulse-synthetic-watershed/)
- [Zenodo archive and DOI](https://doi.org/10.5281/zenodo.25214872)

## Citation

Perry, Taylor. *Storm Pulse Through a Synthetic Watershed*. Zenodo.  
[https://doi.org/10.5281/zenodo.25214872](https://doi.org/10.5281/zenodo.25214872)
