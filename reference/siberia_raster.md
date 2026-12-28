# Bison vignette Siberia raster

A `raster` dataset defining the grid cells of the Siberia study region
in a temporally dynamic manner for the bison example vignette.

## Usage

``` r
siberia_raster
```

## Format

A *raster::RasterStack* object:

- dimensions:

  21 rows by 180 columns by 1001 layers

- resolution:

  2 by 2 degree grid cells

- crs:

  WGS84 latitude longitude

- extent:

  longitude -180 to 180 degrees; latitude 42 to 84 degrees

- values:

  region defined by 913 cells with value of 1, surrounded by non-region
  `NA` values

## Source

TBA
