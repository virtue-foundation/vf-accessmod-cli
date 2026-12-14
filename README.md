# vf-accessmod-cli

A GUI-less rewrite of the WHO's [Accessmod 5](https://github.com/unige-geohealth/accessmod) software for use in the Virtue Foundation's Healthcare Analytics pipeline. Contains command line only scripts as well as a Flask based rest API for use in containers.

_This software is a modified version of the World Health Organization's "Accessmod ver, 5" software. This software is not the product of, is not provided by, and is not endorsed or affiliated with, the World Health Organization. The original AccessMod ver. 5 software is © the World Health Organization.

## Engines

The accessibility and coverage analyses have two engines. The container's `ACCESSMOD_ENGINE`
environment variable chooses one; requests, output files and their names are the same (`native`
writes one file more, below).

- `grass` (default): the R scripts over GRASS.
- `native`: the in-memory engine in `src/native` (Python, numba). It does the anisotropic
  analysis without the knight's move; a request for the isotropic analysis or the knight's move
  runs on the R scripts whatever the setting. Land cover merging has its own setting, below.

`native` writes the same travel-time raster, speed raster, population left, catchments and zonal
statistics as `grass`, cell for cell (checked against stored production results of Rwanda,
Burundi, Lesotho, Togo and Senegal, where coverage took 42 to 149 s against 413 to 2,445 s).
Known differences: two reporting columns of the capacity table (`amPopCoveredPercent`,
`amCorrPopTime`) agree to about nine digits, the `*report.txt` and log files of the R scripts
are not written. R's extended-precision steps are done in whole-number arithmetic, so the results
are the same on any machine.

`native`'s coverage analysis also writes `<name>_catchment_count_<subset>.tif`: how many
catchments cover each cell, on the population left's grid. It is the analytics pipeline's
flattened catchment raster as the pipeline burns it from the catchment file (same values, data
type, no-data value -1 and grid), so the pipeline can take it instead of burning hundreds of
large polygons. `grass` does not write it; the pipeline then burns the catchments as before.

In the coverage analysis `native` searches several facilities' travel times at once, one thread
per processor unless `ACCESSMOD_THREADS` says otherwise (fewer when memory is short); the results
do not depend on the number of threads.

`ACCESSMOD_LANDCOVER_ENGINE` chooses the engine of the land cover merge (`/merge_landcover`):
`grass` (default, `mergeLandCover.R`) or `native` (`src/native/landcover.py`). `native` writes
the same `<name>_merged_landcover.tif`: same values, data type, no-data value and grid. It
follows the GRASS 8.4 sources of each step (`v.to.rast -d` for roads and rivers, `v.to.rast`
areas for lakes, both page by page as v.to.rast's default 300 MB makes them, `r.patch` under
the inverted barrier mask, the bridge cleaning, `r.out.gdal`'s type and no-data choice). On
Mongolia's stored 2023 inputs and merged output (GRASS 7.8.7, 512 M cells, 100,762 roads,
91,467 rivers, 1,584 lakes) it gives the stored result cell for cell, with the same data type,
no-data value and geotransform, in 8 s on a laptop. Not written: the R script's `_report.txt`
and log files.

`ACCESSMOD_COVERAGE_DIRECTION` sets the travel direction of the coverage analysis for both
engines: `to` the facilities (default, as in AccessMod 5) or `from` them. Up to v2.0.0 the
coverage analysis always travelled from the facilities, because the script compared `"toHF"`
with `"toHf"`; `from` reproduces those results. On the five countries above the national
coverage moves by 0.01 point at most; small zones move more where capacity is short.

## Testing

### Pre-commit hooks

Run all linters and formatters (styler, lintr, ruff):

    uv run pre-commit run --all-files

### Python tests (pytest)

From repo root — no GRASS required:

    uv run pytest

### R pure-helper tests (testthat)

Runs inside the env container where testthat is installed:

    Rscript tests/run.R

Covers the pure R helper functions in `src/functions.R` (string/parse helpers
that don't need a GRASS session)._
