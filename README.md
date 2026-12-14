# Storm Pulse Through a Synthetic Watershed

## Project overview

This project models the movement of a storm pulse through a synthetic watershed using precipitation, observed discharge, effective precipitation, and a DEM-derived stream network.

## Study area

The study area is the watershed upstream of USGS gage 11475800, South Fork Eel River near Leggett, California.

## Selected event

The selected storm window is:

```text
December 19–25, 2025 UTC

## Methods

Precipitation was converted from inches to millimeters. Discharge was converted from cubic feet per second to cubic meters per second.

Effective precipitation was calculated using a basin-wide runoff coefficient of:

```text
0.30
```

The synthetic network was prepared in ArcGIS Pro and classified using Strahler stream order.

Pulse travel time was modeled using:

```text
travel time = 0.001 hours per meter × reach length
```

This is an effective travel-time assumption, not a measurement of physical water velocity.

## Animation

The three-panel animation includes:

1. the synthetic network and lagged pulse;
2. the observed discharge hydrograph;
3. hourly precipitation bars.

The final animation is located at:

```text
figures/storm_pulse_animation.gif
```

## Project structure

```text
watershed_project/
├─ data/
├─ figures/
├─ outputs/
├─ R/
├─ index.qmd
├─ index.html
└─ README.md
```

## Limitations

This first version does not include physical velocity calculations, flood depth, two-dimensional inundation, subbasin rainfall inputs, sophisticated infiltration, or modeled absolute discharge for every reach.


## Archive

The project archive is available through Zenodo:

[https://doi.org/10.5281/zenodo.25214872](https://doi.org/10.5281/zenodo.25214872)
