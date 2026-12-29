# Rsequoia2 (development version)
- Simplified PDF Cadastral Matrice can be converted to `Rsequoia2` xlsx matrice
- New "positionnal" parser for PDF Cadastral Matrice
- If not all ua inside an ug can be autocorrected, user is force to do it manually
- In menu, continue UA aggregation even if an individual aggregation fails.
- Remove superseded mnhn layer and add new one (carthagene, zpf_rb)

## v0.0.12
- Refactor menu with new "free mode" (any gis file)
- Generate matrice generation from gis file
- Better error handling when reading lidar tile #124
- Add `SEQ_AME_poly` when aggregating UA
- Add support to download BD Foret V2
- Add support to station and associated guide
- Add support to download climate

## v0.0.11
- Harmonized `cli` message across `Rsequoia2`
- Harmonized documentation across `Rsequoia2`

## v0.0.10
- rethink lidar download since IGN add specific tiles metadata WFS layer
- further check when reading matrice to avoid empty rows in insee, section or 
number field

## v0.0.9
- bug fix for mnhn layer : more robust for loop and update available layers

## v0.0.8
- bug fix for macOS : normalize string for any accent
- road fully inside parca set `"PRIVE"` to false by default

## v0.0.7
- Write matrice for `menu_rp` and `menu_pm` even if IDU are invalid
- Remove BDP support
- Better parca UI
- Auto correction of fully overlapped cadastral parcels
- New product `"v.cad.etalab.poly"` which is raw downloaded parca

## v0.0.6
- SEQ_FORET_point only return centroid of the biggest envelope

## v0.0.5
- Rework and reorganize sequoia2 menu (#77)
- Add tables in summary :
  - PLT_STR 
  - PLT_TYPE_RICH_STR 
  - PLT_TYPE_RICH_STR_ESS
  - PF_PLT_TYPE_RICH_STR

## v0.0.4
- Add new `DGD_SOUMIS` field and rename `BOISE` to `DGD_BOISE`
- Replace `ua_to_wooded()` and `seq_wooded()` with `ua_to_occupation()` and `seq_occupation()`
- Add UA consistency checks for DGD occupation:
  - force `DGD_BOISE = FALSE` when `DGD_SOUMIS = FALSE`
  - warn when non-wooded surfaces submitted to DGD exceed 10%

## v0.0.3
- Add custom formula capabilities in total row of synthese tables
- Add `seq_cache_clear()`
- Improve robustness and speed of MNH/MNT downloads
- Disable MNS LIDAR product download by default

### Added

- Implemented package-wide cache configuration support;
  - Added cache configuration through `inst/config/seq_caches.yaml`
  - New helpers in `config-cache.R`;
- Added LIDAR support:
  - `download_lidar()` downloads LIDAR tiles in parallel and stores them in cache;
  - `get_lidar()` loads cached LIDAR tiles, then crops and masks them around an area;
  - `seq_lidar()` integrates LIDAR processing into the Sequoia workflow.
- Added shade raster generation:
  - `get_shade()` computes multi-orientation hillshade rasters;
  - `seq_terrain()` now generates shade rasters from MNH data.
- Added `seq_dir_rename()` to rename a Sequoia folder and its associated layer.
- Added package version display in the `sequoia2()` menu.
- Added "ask for help" action in the `sequoia2()` menu.
- Added `unit` argument to `get_slope()` with support for `"degrees"`, `"radians"` and `"percent"`.
- Added human-readable field labels in xlsx generated with `seq_summary()`

### Changed

- Replaced `download_brgm()` with more explicit download helpers:
  - `download_bdcharm50()`;
  - `download_carhab()`.
- Split the former `seq_elevation()` workflow into:
  - `seq_rgealti()` for classic RGE ALTI raster data;
  - `seq_terrain()` for terrain derivatives such as slope, aspect and shade.
- Updated the `sequoia2()` altimetry workflow to try LIDAR data first, with fallback to classic WMS raster data.
- Refactored `seq_summary()` for clearer progress messages, improved table styling and more robust value calculations.
- Extended `seq_summary()` with new summary tables.

### Fixed

- Fixed slope unit handling to ensure percentage slope is correctly calculated.
- Abort summary generation when `cor_area` is missing, or contains only zero/`NA` values.

### Removed

- Removed SCAN support to comply with IGN diffusion rules.
