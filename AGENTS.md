# AGENTS.md

Guidance for agents working in `vf-accessmod-cli`. GUI-less, containerized port of WHO AccessMod 5 for the Virtue Foundation healthcare analytics pipeline.

## Stack

- **Python Flask API** (`src/app.py`) that spawns **R scripts** as `Rscript` subprocesses. No JS frontend.
- **R** scripts run inside a **GRASS GIS 7.8.7** session (`rgrass`), with a custom C module `r.walk.accessmod` and a patched `r.reclass`.
- No `package.json`. Linters/formatters run via pre-commit hooks (`.pre-commit-config.yaml`): R `style-files` (styler) + `lintr`, Python `ruff` + `ruff-format`. They auto-fix in place; re-stage after hooks reformat. Don't invent commands that don't exist.

## Two-image Docker architecture (don't confuse them)

1. **Base env image** — `build-env-image/Dockerfile` builds `ghcr.io/virtue-foundation/vf-accessmod-cli_env:main`:
   - Compiles GRASS 7.8.7 from source (`--without-wxwidgets`, no GUI), applies `patches/`, and builds `modules/r.walk.accessmod` against it.
   - Installs R packages from `requirements_r.txt` (space-separated, one per line, installed via `build-env-image/build_r_packages.sh`) and Python deps from `pyproject.toml`/`uv.lock` via `uv pip install --system`.
   - Sets all `AM5_*` / `GISBASE` / `GISDBASE` / `GRASS_*` env vars and exposes `grass` / `grass78`.
2. **App image** — root `Dockerfile`, `FROM` the env image above. Copies `src/`, runs `flask run --host=0.0.0.0` from `/workspaces/vf-accessmod-cli/src`.

CI (`.github/workflows/`): the env-image workflow runs manually (`workflow_dispatch`) or on pushes to `main` affecting `build-env-image/**`, `requirements_r.txt`, `pyproject.toml`, `uv.lock` — no PR trigger to avoid wasted compute. The app-image workflow fires on pushes to `main`/`staging`/`dev-*` and `v*.*.*` tags. If you change an R/Python dependency or the GRASS build, you must update the env image, not just the app image.

## Local dev

Run inside the env container (devcontainer uses the same env image); GRASS and R are not installable on a bare host without the full build. `config.R` initializes a GRASS session on load — it expects `GISBASE` / `GISDBASE` env vars to already be set (they are, in the env image).

## Testing

- **Python** (Flask app): `uv run pytest` from repo root. Tests in `tests/` (`test_allowed_file.py`, `test_file_path_handler.py`, `test_job_runner.py`). `tests/conftest.py` adds `src/` to `sys.path`.
- **R unit tests** (pure helpers in `src/functions.R`): `Rscript -e 'library(testthat); test_dir("tests/testthat", reporter="summary")'` from repo root. These need no GRASS session. The full runner `Rscript tests/run.R` also runs `tests/integration/test_grass_session.R`, which **requires a live GRASS session** (env container only) and will abort on a bare host.
- **R linters** (`style-files`, `lintr`) and `ruff` run via pre-commit hooks on commit.
- The R entrypoints (`accessibilityAnalysis.R`, `geoCoverageAnalysis.R`, `mergeLandCover.R`) are **not** covered by unit tests — only integration-tested inside the GRASS container.

## Two engines

- `ACCESSMOD_ENGINE` (container environment): `grass` (default, the R scripts) or `native` (`src/native`, Python + numba, no GRASS). `app.py`'s `selected_engine` / `_analysis_command` choose per request; the knight's move and the isotropic analysis always go to R. Both engines take the **same command-line options** (`src/run_native.py accessibility|coverage|landcover ...` mirrors the R scripts), so a new flag goes into the R `make_option` list, the Python builder **and** `src/native/*.py`'s `main()`.
- `src/native` reproduces the R engine's results cell for cell, including its quirks (numbers passing through 15-digit text, the way R reads and writes a number, R's extended-precision `cumsum`, facility order by `cat` read as text, the lowest zone number where admin polygons overlap). Each is commented where it is reproduced; do not "simplify" them without re-running the comparison against stored results.
- Outputs: both engines write the same files, except that `native`'s coverage analysis also writes `<name>_catchment_count_<subset>.tif` (catchments covering each cell, when there are catchments; `coverage.write_count`). It must equal what the analytics pipeline's `VectorOverlapCountRasterizer(dtype="int16").rasterize_file` burns from the catchment file onto the population-left raster: that raster's rasterio `meta` (its float type, no compression), no-data value -1 where the population left has no data. The pipeline uses the file when present and burns the catchments when absent (`grass`, older images). The count is added on each catchment's window as its mask is made; no full-grid array per facility.
- `ACCESSMOD_COVERAGE_DIRECTION`: `to` (default) or `from`; passed to either engine as `--direction`.
- `ACCESSMOD_LANDCOVER_ENGINE`: `grass` (default, `mergeLandCover.R`) or `native` (`src/native/landcover.py`, `run_native.py landcover`, same options as the R script). It follows the GRASS 8.4.2 sources step by step, quirks included: `v.to.rast -d`'s `dense_line` truncates towards zero (a line less than a cell north or west of a page is drawn in its first row or column) and draws one page of rows at a time (300 MB of CELL rows), so a line on a page's last row is drawn on the next page's first row too; polygons fill cells whose centre is inside (`G_plot_polygon`), holes no data, the union where polygons overlap; the grid's edges pass through GRASS's eight-decimal header. `tests/test_native_landcover.py` pins each rule; checked cell for cell against Mongolia's stored 2023 merge.
- `ACCESSMOD_THREADS`: threads of the in-memory engine's coverage analysis (default: one per processor). Travel times are searched in threads, each on the window a traveller can cover in the time limit (`coverage.Reach`, `reach_radius`); the population is shared out one facility at a time, the per-cell work in compiled routines (`traveltime.band_sums`, `take`); catchment polygons are drawn in separate processes (one per four threads, forked before any thread starts, Linux only), because drawing them is Python work that would hold up every thread. Results must not depend on the thread count: `tests/test_native_engine.py` checks it.
- `tests/test_native_engine.py` skips where numba / rasterio / geopandas are not installed (the env image has them once rebuilt from `pyproject.toml`).

## App runtime conventions (`src/app.py`)

- Endpoints: `POST /merge_landcover`, `POST /accessibility_analysis`, `POST /coverage_analysis`, `GET /check`, `GET|POST /file_transfer`.
- **One job at a time.** `@single_job_only` raises if a job is already running; `JobRunner` tracks `running`/`error`/`last_endpoint`. Poll `/check` for completion.
- Job handlers start a background `Thread` that calls `Rscript <script>.R ...` and return `202` immediately. Non-zero R exit sets `error=True`.
- All region data lives under `/geodata/<region_string[0:3]>/<region_string>_<file>`. `FilePathHandler(region_string)` is the single source for these paths — reuse it rather than hardcoding.
- Allowed upload extensions: `.csv`, `.tif`, `.img`, `.geojson`.

## R script conventions

- `accessibilityAnalysis.R`, `geoCoverageAnalysis.R`, `mergeLandCover.R` are the three entrypoints invoked by `app.py`. Each uses `optparse`; `app.py`'s `_add_common_arguments` / `_add_accessibility_arguments` build the CLI, so changing a flag requires updating **both** the R `make_option` list and the Python builder.
- `--name` (region string), `--output_dir`, and `--debug_print` are added to every script by `_add_common_arguments`.
- Shared helpers: `functions.R` (general, incl. the log helpers), `functions-geo.R` (GRASS/geo). `init_session.R` initializes the GRASS session and is sourced by each entrypoint **after** `config.R`. `config.R` holds all paths/classes and loads `dictionary/classes.json` — edit dictionary JSON, not the R that reads it.
- **Logging convention** (all three entrypoints, structurally identical): `open_startup_logs(name)` diverts stdout/stderr to `../logs/<name>_*.log` before validation; after the `--output_dir` is known, `migrate_to_run_logs(output_dir, .errCon)` reopens the sinks as `<output_dir>/output_log.txt` / `<output_dir>/error_log.txt`. Both helpers live in `functions.R`.

## Things that are easy to get wrong

- `requirements_r.txt` is **space-separated package names**, not pip-style. `build_r_packages.sh` reads it line by line (the `while IFS=" "` loop tolerates the single-token-per-line form). Don't reformat it.
- The app image's `ENTRYPOINT` is `flask run --host=0.0.0.0`; there is no separate WSGI server. `FLASK_APP` is intentionally not set — Flask auto-discovers `app.py` in the WORKDIR.
- `accessmod-changes.md` is the upstream AccessMod changelog (reference), not this project's changelog.
- `/geodata` and `grassdb/` are runtime data dirs (gitignored); never commit contents.
