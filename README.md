# Storm Pulse Through a Synthetic Watershed

Author: Taylor Perry  
Course: GEOG 576

## Project overview

This project models the movement of one storm pulse through a synthetic watershed using precipitation, observed discharge, effective precipitation, and a DEM-derived stream network.

The project combines RStudio for hydrologic analysis and animation with ArcGIS Pro for preparation of the synthetic stream network.

## Study area

The study area is the watershed upstream of USGS gage 11475800 on the South Fork Eel River near Leggett, California.

## Project question

How can a simple length-based travel-time model illustrate the downstream propagation of a storm pulse through a DEM-derived stream network?

The model is an illustrative timing model. It is not a calibrated hydraulic simulation.

## Selected storm event

The selected event covers:

```text
December 19–25, 2025 UTC
```

This project analyzes one storm event only.

## Data and methods

Precipitation was converted from inches to millimeters:

```text
1 inch = 25.4 millimeters
```

Discharge was converted from cubic feet per second to cubic meters per second.

The event data were aggregated to hourly timesteps. All event times are reported in UTC.

## Effective precipitation

Effective precipitation was calculated using one basin-wide runoff coefficient:

```text
runoff coefficient = 0.30
```

The calculation was:

```text
effective precipitation = runoff coefficient × precipitation
```

The coefficient is a modeling assumption, not an observed measurement.

## Synthetic stream network

The stream network was prepared in ArcGIS Pro using existing Fill-derived DEM products.

Network characteristics include:

- 11,278 synthetic reaches;
- Strahler stream orders from 1 through 7;
- reach lengths calculated from projected stream geometry;
- NAD 1983 / UTM Zone 10N coordinate system;
- upstream and downstream node fields.

## Pulse travel-time model

The model uses:

```text
alpha = 0.001 hours per meter
```

Reach travel time was calculated as:

```text
reach travel time = alpha × reach length
```

The longest cumulative modeled travel time was approximately:

```text
74.96 hours
```

This is an effective travel-time assumption. It is not a measurement of physical water velocity.

## Key result

The maximum hourly effective precipitation was:

```text
3.43 mm
```

It occurred at:

```text
2025-12-19 18:00 UTC
```

The observed discharge hydrograph represents measured flow at the gage. The network pulse represents lagged modeled effective precipitation. These are different quantities.

## Storm pulse animation

The animation contains:

1. the synthetic network and lagged modeled pulse;
2. the observed discharge hydrograph;
3. hourly precipitation bars.

[View storm pulse animation](Quarto_Report/SF_Eel_River_Storm_Pulse_Animation.gif)

## Repository structure

```text
storm-pulse-synthetic-watershed/
├─ data/
├─ figures/
├─ outputs/
├─ R_Scripts/
├─ index.html
├─ index.qmd
├─ .zenodo.json
└─ README.md
```

## Reproducibility

The analysis was conducted using RStudio, R, and ArcGIS Pro.

Run the R scripts in numerical order from the project root. The scripts use relative paths to the `data`, `outputs`, and `figures` folders.

GitHub does not run the R code. The Quarto report is rendered locally in RStudio, and the resulting `index.html` file is uploaded to GitHub Pages.

## Limitations

This first version does not include:

- physical water-velocity calculations;
- Manning-based channel calculations;
- flood depth;
- two-dimensional inundation;
- subbasin rainfall inputs;
- sophisticated infiltration;
- multiple storms;
- return-interval analysis;
- modeled absolute discharge for every reach.

The effective precipitation and travel-time coefficients are simplified modeling assumptions.

## Project links

[Complete Quarto report](https://tperry9335-boop.github.io/storm-pulse-synthetic-watershed/Quarto_Report/Storm_pulse_routing_in_the_SF_Eel_River_Watershed.html)

[Storm pulse animation](Quarto_Report/SF_Eel_River_Storm_Pulse_Animation.gif)

[GitHub repository](https://github.com/tperry9335-boop/storm-pulse-synthetic-watershed)

[Zenodo archive and DOI](https://zenodo.org/records/25311307)
