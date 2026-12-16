# Changelog <!--! {#changelog} -->

<!--! \tableofcontents -->

All notable changes to **FORCES** will be documented in this file.

## v0.12.1 - 2026-12
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.12.0...v0.12.1) for details.

### Enhancements and Changes

* Added a GitHub Actions workflow that builds and runs the FORCES examples on Linux,
  manylinux, macOS, and Windows. [!204](https://git.ufz.de/chs/forces/-/merge_requests/204)

### Fixes

* Fixed real string conversion builds with GNU Fortran 11 and LLVM Flang on Windows ARM64.
  Formatted reads use the caller’s floating-point trap settings. [!203](https://git.ufz.de/chs/forces/-/merge_requests/203)
* Updated the bundled CMake scripts to v3.1, which fixes NetCDF-C discovery on repeated
  configuration when the NetCDF-C package config is unavailable. [!204](https://git.ufz.de/chs/forces/-/merge_requests/204)

## v0.12.0 - 2026-12
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.11.3...v0.12.0) for details.

### Enhancements and Changes

* `mo_grid`, `mo_grid_scaler` ([186](https://git.ufz.de/chs/forces/-/merge_requests/186), [187](https://git.ufz.de/chs/forces/-/merge_requests/187))
  * added `get_offset` and support for signed integer fine-cell offsets when scaling aligned grids
  * added `llcorner` and `dims` to grid derivation for explicit cropping and inactive padding, plus `mask_extent` to size a derived grid from active cells
  * validated alignment, source coverage, and periodic longitude bounds for shifted and derived grids
  * improved equal-resolution copies between grids with different masks, extents, offsets, or y orientations by gathering directly from packed source data

* `mo_tdigest`, `mo_tdigest_grid` ([184](https://git.ufz.de/chs/forces/-/merge_requests/184))
  * added mergeable weighted t-digests for streaming CDF and quantile estimates, with scalar and batch queries
  * added grid-backed collections with independent or shared digests, packed and full-grid operations, and OpenMP support for bulk queries and one-to-one updates
  * added optional NetCDF checkpoints and a grid quantile-mapping example

* `mo_string`, `mo_string_conversion`, `mo_kind` ([195](https://git.ufz.de/chs/forces/-/merge_requests/195))
  * added variable-length strings with elemental array operations, formatted output, and allocation transfer
  * added checked conversions for intrinsic values and date/time types, with per-value status and diagnostics
  * added portable kind molds for use with generic interfaces

* `mo_csv` ([196](https://git.ufz.de/chs/forces/-/merge_requests/196))
  * added string-backed CSV tables with named-column lookup, configurable dialects, and support for quoted fields, embedded line endings, and empty fields
  * retained table contents on failed reads and validated table shape before replacing output files

* `mo_rng` and optimization ([193](https://git.ufz.de/chs/forces/-/merge_requests/193))
  * added caller-owned xoshiro256** streams with deterministic seeding, uniform and Gaussian draws, and serializable state
  * migrated DDS, MDDS, simulated annealing, MCMC, and SCE to explicit streams

* multi-objective optimization ([191](https://git.ufz.de/chs/forces/-/merge_requests/191))
  * added `mo_padds::padds`, the Pareto Archived Dynamically Dimensioned Search of Asadzadeh & Tolson (2013), with random, crowding-distance, Monte Carlo hypervolume, and exact hypervolume selection (default)
  * returned the non-dominated archive and a compromise solution, with optional evaluation history and Pareto output
  * added hypervolume, non-dominance, and compromise helpers plus the `multi_optimizee` and `multi_function_optimizee` types

* `mo_sensitivity` ([199](https://git.ufz.de/chs/forces/-/merge_requests/199))
  * added `oat_jacobian` for one-at-a-time sensitivity analysis of one or several objectives using bound-aware forward or central differences and relative, absolute, or range-based increments
  * added composite scaled sensitivity, PEST-compatible composite sensitivity, and sensitivity ranking

* scoped diagnostics and logging ([188](https://git.ufz.de/chs/forces/-/merge_requests/188))
  * added `mo_message::def_log_scope` and `scope=` for `[scope]` plain diagnostics, plus `mo_forces_message` wrappers that default library diagnostics to `forces`
  * formatted opt-in logging as `[scope][LEVEL]`, made all scopes visible by default, and let FATAL bypass scope filters while honoring quiet levels, rank selection, and explicit `show=`
  * applied global show flags only to plain output, honored explicit `show=` in both modes, and routed logged messages through the logger's units and advancing records
  * enabled message logging after successful CLI parsing and added `--log-file path` to overwrite a log file, with longer record support and stdout/stderr fallback on open failure
  * kept CLI help and version on plain stdout and standardized fatal diagnostics on `ERROR STOP 1`

* documentation and coverage reporting ([185](https://git.ufz.de/chs/forces/-/merge_requests/185), [192](https://git.ufz.de/chs/forces/-/merge_requests/192))
  * added versioned Read the Docs HTML and PDF builds with hosted search and published `forces.tag` for downstream Doxygen cross-references
  * organized modules into functional topics, expanded API and example documentation, and improved overload navigation, source links, and dark-mode styling
  * moved GitLab Pages documentation to the `main` site root, retained coverage as CI artifacts, and added normalized LCOV/Cobertura and GitHub/Coveralls reporting
  * documented development workflows and required pFUnit for coverage builds

* CI and EVE toolchains ([194](https://git.ufz.de/chs/forces/-/merge_requests/194), [200](https://git.ufz.de/chs/forces/-/merge_requests/200))
  * grouped compiler, OpenMP, and example jobs by toolchain, and preferred merge-request pipelines for branches with an open merge request
  * updated EVE module loads and split compiler checks into a default `standard` matrix and a `full` release-validation matrix

* licensing and attribution ([201](https://git.ufz.de/chs/forces/-/merge_requests/201))
  * clarified `LGPL-3.0-or-later` for FORCES and CC BY 4.0 for the logo, collected donor notices, and updated citation guidance
  * rederived Model I linear regression from the NIST least-squares formulas and documented the provenance of the namelist scanner

### Fixes

* `mo_anneal` ([190](https://git.ufz.de/chs/forces/-/merge_requests/190))
  * counted every objective call toward `nITERmax`, with one extension of 10% of the original target, rounded up, if the best cost improves in the chain that reaches it
  * restored early convergence with reheating disabled and reported evaluation counts for completed and partial chains

* `mo_dds`, `mo_sce`, `mo_mcmc` ([193](https://git.ufz.de/chs/forces/-/merge_requests/193), [198](https://git.ufz.de/chs/forces/-/merge_requests/198))
  * evaluated DDS and SCE objectives locally when `comm` is omitted in MPI-enabled builds and added focused MPI CI checks
  * corrected SCE checkpoint and history handling and fixed races in MCMC diagnostics under OpenMP

* `mo_nml` ([201](https://git.ufz.de/chs/forces/-/merge_requests/201))
  * fixed Intel Fortran namelist positioning with advancing reads and documented that the group header must fit in the first 1024 characters of a record

* Fortran tooling and compiler checks ([188](https://git.ufz.de/chs/forces/-/merge_requests/188), [197](https://git.ufz.de/chs/forces/-/merge_requests/197))
  * corrected `mo_utils` generic interface declarations for `fortls`
  * enabled full IEEE mode for NAG test executables and generated pFUnit drivers

### Compatibility Notes

* equal-resolution `mo_grid_scaler` ([187](https://git.ufz.de/chs/forces/-/merge_requests/187))
  * `fine_grid` is now the target and `coarse_grid` is the source. `id_map(target_id)` returns a source packed ID, with `nodata_i8` for a missing match even when filling supplies a target value.
  * `coarse_ij` maps target indices to the source, `coarse_bounds` returns target bounds for a source cell, `offset` is the source origin relative to the target in cells, and `n_subcells` is source-sized with counts of zero or one.
  * For the reverse direction on coincident grids, `grid_t%gen_id_map` maps source IDs to target IDs with a zero sentinel.

* random streams ([193](https://git.ufz.de/chs/forces/-/merge_requests/193))
  * fixed seeds produce new optimization trajectories. SCE and MCMC checkpoints containing XOR4096 state require the FORCES version that wrote them.
  * move `get_timeseed` imports from the removed `mo_xor4096` module to `mo_rng` and replace direct `xor4096` and `xor4096g` calls with `rng_t%uniform` and `rng_t%normal` after initializing a stream.

* `mo_kind` ([195](https://git.ufz.de/chs/forces/-/merge_requests/195))
  * removed the unused quad-precision exports `qp` and `qpc`

## v0.11.3 - 2026-09
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.11.2...v0.11.3) for details.

### Enhancements and Changes

* spatial and time-series types ([181](https://git.ufz.de/chs/forces/-/merge_requests/181))
  * added explicit `destroy` methods for grids, point sets, grid scalers, nearest-neighbor regridders, and time-series resamplers
  * reset owned data, cached mappings, and borrowed references on destruction and before reinitialization
  * removed `FINAL` procedures from `dag` and `branching`; their explicit `destroy` methods remain available

### Fixes

* `mo_grid`, `mo_grid_helper` ([182](https://git.ufz.de/chs/forces/-/merge_requests/182))
  * made regular-grid nearest-cell selection use a consistent distance tolerance and stable cell-ID ordering for near ties
  * improved great-circle distance precision for very close points and periodic longitudes

## v0.11.2 - 2026-09
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.11.1...v0.11.2) for details.

### Enhancements and Changes

* NetCDF time axes ([174](https://git.ufz.de/chs/forces/-/merge_requests/174))
  * added support for center-stamped time axes without explicit bounds
  * inferred bounds for regular fixed, monthly, and yearly center-stamped axes and added stricter validation of time coordinates and bounds

* contributors ([175](https://git.ufz.de/chs/forces/-/merge_requests/175))
  * added Ehsan Modiri to `AUTHORS` and the Zenodo metadata

* `mo_errormeasures` ([176](https://git.ufz.de/chs/forces/-/merge_requests/176))
  * added single- and double-precision `JDKGE` and `JDKGEweighted` for rank-1 time series
  * combined modified KGE components with a Jensen-Shannon divergence term on log-transformed flows, including configurable component weights and time-step-aware histogram binning

* NetCDF I/O ([177](https://git.ufz.de/chs/forces/-/merge_requests/177))
  * added CF `scale_factor` and `add_offset` packing and unpacking for grid and point input/output
  * added packing metadata discovery and validation, missing-value and valid-range handling, integer conversion checks, and parallel conversion for large arrays

* `mo_grid` ([179](https://git.ufz.de/chs/forces/-/merge_requests/179))
  * added `grid_t%gen_id_map` to map packed source-grid cell IDs to packed target-grid cell IDs for matching grid geometries
  * added optional coverage and fill assertions for differing active-cell masks

### Fixes

* NetCDF time axes ([173](https://git.ufz.de/chs/forces/-/merge_requests/173))
  * fixed time-step inference for bounded singleton axes, including monthly and yearly intervals

* `mo_dag` ([178](https://git.ufz.de/chs/forces/-/merge_requests/178))
  * prevented the DAG sorting partition from swapping an array element with itself

## v0.11.1 - 2026-08
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.11.0...v0.11.1) for details.

### Enhancements and Changes

* spatial subsetting and grid scaling ([167](https://git.ufz.de/chs/forces/-/merge_requests/167))
  * added polygon masks for grids and point sets
  * extended grid and point copying with spatial subsetting, including bounding-box grid cropping and source selection outputs
  * optimized grid-scaler initialization, equal-resolution packing, regridder repacking, and cleanup passes

* `mo_errormeasures` ([169](https://git.ufz.de/chs/forces/-/merge_requests/169))
  * added modified `KGEprime`, non-parametric `KGEnp`, and adjustable `KGEweighted` Kling-Gupta efficiency measures for single- and double-precision rank-1/rank-2/rank-3 arrays
  * used averaged ranks for tied values in the `KGEnp` Spearman correlation and added focused pFUnit coverage

* CMake configuration ([170](https://git.ufz.de/chs/forces/-/merge_requests/170))
  * added `FORCES_OpenMP_LINK_PUBLIC` to optionally propagate OpenMP usage requirements to downstream targets
  * added `FORCES_ENABLE_HEAP_ARRAYS` for compiler-generated arrays with Intel Fortran and LLVM Flang

### Fixes

* `mo_grid_scaler` ([171](https://git.ufz.de/chs/forces/-/merge_requests/171))
  * fixed equal-resolution scaling to honor class-fraction, variance, and standard-deviation operators instead of treating them as identity operations

## v0.11.0 - 2026-06
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.10.0...v0.11.0) for details.

### Enhancements and Changes

* `mo_points`, `mo_points_io`, `mo_points_regridder`, `mo_timeseries` ([164](https://git.ufz.de/chs/forces/-/merge_requests/164))
  * added first-class support for data on unstructured point locations through the new `points_t` geometry type
  * added NetCDF I/O for static point variables, temporal point slices, and station-style time series
  * added nearest-neighbor mappings between grids and points, points and grids, and independent point sets
  * added reusable `time_t` and `resampler_t` utilities for CF-style time axes, interval aggregation, instant interpolation, and rank-1/rank-2 time-series resampling
  * added point examples and pFUnit coverage for point I/O, regridding, and time-series handling

* shared NetCDF/time I/O utilities ([164](https://git.ufz.de/chs/forces/-/merge_requests/164))
  * added `mo_netcdf_utils` with shared variable metadata helpers and NetCDF time-axis parsing
  * moved generic time-step and timestamp constants plus time value helpers to `mo_datetime`
  * exposed `time_axis()` on grid and point input datasets to return parsed NetCDF time axes
  * kept `mo_grid_io` compatibility exports for moved public helper names

* `mo_grid`, `mo_grid_helper`, `mo_grid_scaler` ([165](https://git.ufz.de/chs/forces/-/merge_requests/165))
  * added mask-border and connected-component helpers for active grid masks, including periodic spherical x wrapping
  * added `grid_t%copy_to` and `grid_t%fill_ids` for efficient same-geometry mask changes, y-direction differences, and nearest border fallback
  * extended `grid_t%is_matching` with optional mask and y-direction comparison controls
  * added `grid_t%uncovered_mask` and `grid_t%unfilled_mask` to detect cross-resolution mask gaps
  * added optional `scaler_t%init(fill_missing, use_index_distance)` support to fill equal-resolution, upscaling, and downscaling target gaps from nearest valid results or donor cells
  * normalized scaler area/count weights over contributing active fine cells and added public `cell_fraction`, `minloc`, and `maxloc` helpers
  * added a matching-grid fast path to `nearest_regridder_t` using `fill_ids`
  * added examples and pFUnit coverage for grid mask filling, scaler gap filling, matching-grid regridding, and normalized weights

## v0.10.0 - 2026-05
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.9.2...v0.10.0) for details.

### Enhancements and Changes

* `mo_os` ([154](https://git.ufz.de/chs/forces/-/merge_requests/154), [157](https://git.ufz.de/chs/forces/-/merge_requests/157))
  * refactored OS-specific routines to use a small cross-platform C backend
  * added helpers for converting paths to Windows and native OS representations
  * improved Windows path handling so UNC-style paths are preserved and plain drive-relative paths such as `C:` are not treated as absolute

* CMake / compiler support ([155](https://git.ufz.de/chs/forces/-/merge_requests/155), [156](https://git.ufz.de/chs/forces/-/merge_requests/156), [161](https://git.ufz.de/chs/forces/-/merge_requests/161))
  * force-synced CTest's `BUILD_TESTING` option from `FORCES_BUILD_TESTING` for top-level builds and added `FORCES_TESTING_ENABLED` as the internal testing gate
  * added support for the LLVM-based `flang` compiler
  * aligned compiler-specific flags with CMake build-type defaults and added Windows IntelLLVM handling with MSVC-style options

* `mo_netcdf_wrapper`, `mo_mcmc` ([158](https://git.ufz.de/chs/forces/-/merge_requests/158), [159](https://git.ufz.de/chs/forces/-/merge_requests/159))
  * replaced the remaining production `mo_ncwrite::dump_netcdf` use in `mo_mcmc` with a focused writer built directly on `mo_netcdf_wrapper`
  * preserved the legacy MCMC temporary NetCDF layout with `x`, `y`, unlimited `time`, and `var(x, y, time)` for downstream mHM compatibility
  * exposed scalar `ncw_def_var` through the generic interface
  * added `ncw_delete` and standalone NetCDF-4 variable property setters for chunking, deflate, Fletcher32, and endian handling
  * added group and dimension listing helpers including `ncw_inq_grps`, group path lookup/inquiry, and `ncw_inq_dimids`

* derived-type array handling ([160](https://git.ufz.de/chs/forces/-/merge_requests/160))
  * added public `add_var(vars, new_var)` helper for `type(var)` arrays
  * replaced derived-type constructor self-appends in affected code with `tmp` plus `move_alloc` to avoid ifx internal compiler errors with allocatable components
  * updated examples and grid I/O tests to use the new helper

### Fixes

* `mo_mcmc` ([162](https://git.ufz.de/chs/forces/-/merge_requests/162))
  * initialized skipped-burn-in restart diagnostics before writing `restartnml1` when `stepsize_in` is provided
  * added defensive initialization in `mcmc_stddev_dp`
  * fixed the convergence diagnostic so a tiny `W` alone marks the chain as not converged instead of dividing by zero

* `mo_netcdf_wrapper`, `mo_mcmc` ([158](https://git.ufz.de/chs/forces/-/merge_requests/158))
  * fixed oversized slice-vector compatibility by deriving the C slice rank from the actual NetCDF variable rank and validating ignored trailing entries
  * replaced the C wrapper `strncpy` use with bounded `strlen`/`memcpy` plus explicit NUL termination
  * changed missing-NetCDF MCMC `tmp_file` handling from an error to a warning so no-NetCDF optimization builds can continue

### Compatibility Notes

* `mo_ncread` and `mo_ncwrite` were removed as public modules ([158](https://git.ufz.de/chs/forces/-/merge_requests/158))
  * use `mo_netcdf_wrapper`, `mo_netcdf`, or focused higher-level module writers for NetCDF I/O
  * the MCMC public API is unchanged and its temporary NetCDF file layout remains compatible with the previous `dump_netcdf_3d_dp` output

## v0.9.2 - 2026-04
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.9.1...v0.9.2) for details.

### Fixes

* `mo_netcdf_wrapper` ([152](https://git.ufz.de/chs/forces/-/merge_requests/152))
  * fix `ncw_put_att_0d_char` to pass the actual C-string payload length `len_trim(values)` instead of `len(values)`
  * fix `ncw_get_att_0d_char` to query attribute length first and allocate a sufficiently large C buffer before `nc_get_att_text`

## v0.9.1 - 2026-04
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.9.0...v0.9.1) for details.

### Enhancements and Changes

* `mo_grid_io`, `mo_netcdf` ([149](https://git.ufz.de/chs/forces/-/merge_requests/149))
  * optimized grid NetCDF writes by adding a no-fill write mode and shared scratch-buffer handling
  * added and integrated wrapper support so no-fill control is available through FORCES NetCDF paths
  * extended tests for NetCDF wrapper/grid I/O behavior around the new write path

* thread-safety / compiler robustness (`src/CMakeLists.txt`, `mo_xor4096`, `mo_errormeasures`, `mo_netcdf`) ([147](https://git.ufz.de/chs/forces/-/merge_requests/147))
  * hardened thread-safety by making affected routines explicitly `recursive` to avoid compiler-introduced implicit `save` state
  * adjusted build handling to support this thread-safe behavior consistently
  * updated `mo_netcdf` function declarations to use explicit `result(...)` names for Intel 19 compatibility with recursive procedures

### Fixes

* `mo_grid_io`, `mo_grid_scaler`, `mo_grid`, `mo_dag` ([148](https://git.ufz.de/chs/forces/-/merge_requests/148))
  * fixed large-grid packed input handling to prevent overflow and stack-pressure issues on very large domains
  * replaced critical large local temporaries with allocatable/assumed-shape buffers in affected paths
  * improved robustness of large-buffer interfaces used by grid scaling and related routines

## v0.9.0 - 2026-04
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.8.0...v0.9.0) for details.

### Enhancements and Changes

* `mo_netcdf`, `mo_ncread`, `mo_ncwrite`, `mo_netcdf_wrapper` ([130](https://git.ufz.de/chs/forces/-/merge_requests/130), [132](https://git.ufz.de/chs/forces/-/merge_requests/132))
  * removed the `netcdf-fortran` dependency and replaced it with a FORCES-owned wrapper built directly on top of `netcdf-c`
  * kept the existing high-level FORCES NetCDF API intact while moving production code away from `use netcdf`
  * preserved FORCES NetCDF semantics such as 1-based slicing indices and current dimension ordering
  * added a small C companion layer for selected `netcdf-c` functionality
  * added 64-bit NetCDF dimension/index support through additive `*64` methods
  * `NcGroup` now provides `setDimension64`
  * `NcDimension` now provides `getLength64`
  * `NcVariable` now provides `getShape64`, `setData64`, `getData64`, and `readInto64`
  * tightened wrapper-side validation and contiguity requirements for rank>0 buffers passed via `c_loc`

* `mo_grid`, `mo_spatial_index`, `mo_grid_scaler`, `mo_grid_helper`, `mo_grid_constants` ([131](https://git.ufz.de/chs/forces/-/merge_requests/131), [136](https://git.ufz.de/chs/forces/-/merge_requests/136), [137](https://git.ufz.de/chs/forces/-/merge_requests/137), [139](https://git.ufz.de/chs/forces/-/merge_requests/139), [140](https://git.ufz.de/chs/forces/-/merge_requests/140))
  * added `grid_t%closest_cell_id_by_axes` for fast nearest-cell lookup on axis-aligned grids
  * reworked `grid_closest_cell_id_by_axes` to avoid large local/thread-private temporaries that caused failures on huge grids with OpenMP
  * added a reusable KD-tree based spatial index for Cartesian and spherical coordinates
  * added exact and batched nearest-active-cell search support for large and irregular grids
  * added `grid_t%build_spatial_index`
  * added `grid_t%in_cell(i,j,x,y,aux)` for regular and auxiliary-grid containment checks
  * added `grid_t%is_matching(other[, tol, aux])` to compare grids
  * added a dedicated `nearest_regridder_t` for arbitrary nearest-neighbor remapping
  * target-mask derivation for nearest-neighbor remapping is now based on source-cell containment
  * refactored grid-independent helpers into `mo_grid_helper`
  * added shared grid selector constants in `mo_grid_constants`
  * restored compatibility-facing exports in `mo_grid` for `data_t`, `mask_from_var`, and `data_from_var`
  * fixed coarse-weight calculation in the scaler so empty coarse cells no longer trigger division-by-zero

* `mo_grid_scaler`, `mo_orderpack` ([127](https://git.ufz.de/chs/forces/-/merge_requests/127), [138](https://git.ufz.de/chs/forces/-/merge_requests/138))
  * added a new `up_median` upscaling operator
  * median upscaling is available for floating-point output and supports both `dp -> dp` and `i4 -> dp`
  * made `mo_orderpack` thread-safe by removing global state from median-related routines
  * marked the affected routines as `recursive` for safer OpenMP use on older compilers

* `mo_grid_io`, `mo_grid` ([108](https://git.ufz.de/chs/forces/-/merge_requests/108), [113](https://git.ufz.de/chs/forces/-/merge_requests/113), [118](https://git.ufz.de/chs/forces/-/merge_requests/118), [123](https://git.ufz.de/chs/forces/-/merge_requests/123), [126](https://git.ufz.de/chs/forces/-/merge_requests/126), [128](https://git.ufz.de/chs/forces/-/merge_requests/128))
  * added `ref_time` to input and output datasets for unit reference
  * clarified `start_time` semantics so it now represents the start of the time frame in the file
  * made the optional `timestamp` handling consistent in `input_dataset%init` and related routines
  * passed tolerance from initialization down to the respective functions
  * `input%time_index` now returns `0` when the requested time matches the file start time, preventing out-of-bounds chunk reads
  * added restart-oriented grid I/O via `grid_t%to_restart` and `grid_t%from_restart`
  * restart files can now include additional grid information for faster setup
  * removed `area` and `mask` arguments from `to_netcdf`
  * added `allow_static` to `type(var)` so temporal inputs can optionally accept static variables on read-in
  * kept `static` as the authoritative flag for output handling and strict validation
  * added optional NetCDF output controls `cache_size` and `static_contiguous`
  * when `cache_size` is set, output datasets derive chunk sizes from the cache budget and pass chunk/cache settings to NetCDF
  * static output variables can now optionally be written as contiguous storage

* `mo_dag` ([104](https://git.ufz.de/chs/forces/-/merge_requests/104))
  * added `n_roots`, `n_leaves`, `roots`, and `leaves` methods to the DAG type
  * updated `traverse` so traversal starts at leaves when traversing down and at roots otherwise

* `mo_message`, `mo_logging` ([120](https://git.ufz.de/chs/forces/-/merge_requests/120), [125](https://git.ufz.de/chs/forces/-/merge_requests/125))
  * added `mo_message::use_log` to route messages through the logging module
  * added `log_redirect_to_file(log_file_path[, append])` to redirect log output to a file

* `mo_errormeasures` ([141](https://git.ufz.de/chs/forces/-/merge_requests/141))
  * added Spatial Efficiency (SPAEF) and Classification Accuracy (CA) metrics
  * added support for the new objective functions 35 to 47 based on SPAEF and CA

* CI / CMake / compiler support ([134](https://git.ufz.de/chs/forces/-/merge_requests/134), [143](https://git.ufz.de/chs/forces/-/merge_requests/143), [144](https://git.ufz.de/chs/forces/-/merge_requests/144))
  * fixed NAG+OpenMP support
  * adjusted atomic capture usage for NAG requirements
  * fixed OpenMP link handling
  * increased the minimum CMake version to 3.18 for the required `LINK_LANGUAGE` generator expression
  * added `FORCES_ENABLE_NATIVE` CMake option to enable HPC/local optimized code
  * added `RelWithDebInfo` build support for faster run/debug cycles with backtraces and debug logging
  * added CI test jobs for NAG v7.2 on DS3
  * added CI test jobs for GNU v13.3 on DS3
  * moved build configuration to FORCES-owned top-level cache options such as `FORCES_BUILD_TESTING`, `FORCES_WITH_COVERAGE`, `FORCES_WITH_NETCDF`, `FORCES_WITH_MPI`, `FORCES_WITH_OpenMP`, `FORCES_WITH_OPTIMIZATION`, and `FORCES_ENABLE_NATIVE`
  * made testing opt-in through `FORCES_BUILD_TESTING`
  * switched coverage setup to target-scoped coverage flags with GNU-only validation at configure time
  * updated the vendored `cmake/` helper subtree to `cmake-fortran-scripts` v3.0
  * updated `README.md`, `cmake/README.md`, and `.gitlab-ci.yml` to document and use the new `FORCES_*` options
  * changed the OpenMP link on `forces` from `PUBLIC` to `PRIVATE`, so downstream targets no longer inherit OpenMP compile flags implicitly
  * kept pFUnit discovery non-fatal and quiet when tests are enabled but `PFUNIT` is not installed
  * removed `-fp-model=precise` and `-fprotect-parens` for Intel release builds to allow better optimization
  * added `-fcheck=no-array-temps` for GNU debug builds to suppress excessive runtime warnings for array temporaries
  * adjusted CMake+NAG+OpenMP handling by only adding `-openmp` and removing `-gline` in debug mode

### Fixes

* `mo_glob` ([121](https://git.ufz.de/chs/forces/-/merge_requests/121))
  * fixed matching of empty strings against non-trivial glob patterns
  * empty text is now handled separately to avoid substring bound errors

* `mo_dag` ([115](https://git.ufz.de/chs/forces/-/merge_requests/115))
  * fixed OpenMP atomic capture statements that did not follow the OpenMP rules in the updated DAG traversal code

* tests / numerical robustness ([143](https://git.ufz.de/chs/forces/-/merge_requests/143))
  * updated tests to be less dependent on exact floating-point optimizer trajectories
  * improved tolerance-based floating-point comparisons in `mo_corr`, `mo_percentile`, and `mo_errormeasures`
  * removed non-portable subnormal relational assertions in `mo_utils`

* `mo_percentile`, `mo_grid` ([143](https://git.ufz.de/chs/forces/-/merge_requests/143))
  * fixed a mode-3 index-selection issue in `mo_percentile` that could flip the selected index under aggressive Intel optimization in single precision
  * fixed `grid_map_longitude_for_domain` so periodic upper-bound ties no longer rely on `modulo(..., 360)`

## v0.8.0 - 2025-11
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.7.1...v0.8.0) for details.

### Enhancements and Changes
- `mo_dag` ([100](https://git.ufz.de/chs/forces/-/merge_requests/100))
  - Refactored the DAG module around a new abstract dag_base and added a branching specialization for river-style graphs, aligning terminology on sources/targets, adding traversal handlers, adjacency accessors, and cleanup (destroy) utilities in src/mo_dag.f90.
  - Improved ordering helpers with an explicit order_t%to_root flag, a new order%sort, and a fixed order%reverse for odd level counts; root/leaf level sorts now parallelize with OpenMP and prefix sums for faster scheduling.
  - Added an OpenMP-enabled prefix_sum helper for i8 with shift/start heuristics plus example examples/04_utils/01_prefix_sum.f90 and coverage in src/pf_tests/test_mo_utils.pf; DAG code now uses it for offset building.
  - Updated DAG examples (including new examples/02_dag/02_branching.f90) and expanded src/pf_tests/test_mo_dag.pf to cover branching, traversal, and order direction.
- `mo_grid_io` ([96](https://git.ufz.de/chs/forces/-/merge_requests/96))
  - rewrote mo_grid_io in FYPP so all kind/rank combinations are emitted from a single template, which also let us extend the codebase to layered variables without duplicating logic
  - layered support now includes metadata propagation, z-axis creation, per-layer buffers, and dedicated read/write paths in both output and input datasets
  - introduced id-based update/read APIs with cached var_index helpers, reused in the existing name-based entry points
  - normal reads now call the new non-allocating `readInto` from `mo_netcdf`
  - layered writes stream each slice with explicit start/cnt
  - input_time_index uses a bounds-checked binary search
- `mo_grid` and `mo_grid_scaler`: OpenMP optimizations ([97](https://git.ufz.de/chs/forces/-/merge_requests/97))
  - Reworked src/mo_grid.F90 for performance and API cleanup: removed the unused layered_grid_t (breaking), introduced a data_t container plus mask_from_var/data_from_var helpers to read data without extra copies, added gen_grid/check_factor/coarse_ij utilities, optional mask/area NetCDF outputs, new area-count upscaling mode, OpenMP pack/unpack implementations for all integer kinds, faster mask/cell-id bookkeeping, and periodic/grid-generation fixes.
  - Upgraded src/mo_grid_scaler.f90 for OpenMP-aware grid mapping: validated scaling factors, added cacheable coarse bounds/indices APIs, new weight modes (area vs. count) and coarse_weights, a no-scaling fast path for equal resolutions, generalized downscale_nearest/split over packed/unpacked inputs, and added minloc/maxloc helpers; init now accepts optional weight_mode/cache_bounds (API change).
  - Updated examples and pfunit suites (examples/01_grids/01_regridding.f90, src/pf_tests/test_mo_grid.pf, src/pf_tests/test_mo_grid_scaler.pf) to cover new data container flows, pack/unpack variants, weight-count paths, extra downscaling modes, and tightened tolerances.
- `mo_logging` ([99](https://git.ufz.de/chs/forces/-/merge_requests/99), [101](https://git.ufz.de/chs/forces/-/merge_requests/101))
  - Simplified `mo_logging`:
    - Strip color/terminal detection from `mo_logging`, remove hostname/formatting helpers, and rewrite `logl` to always emit level tags (new `log_text` macro disables them case-by-case) with allocatable strings and Windows-aware `strip_path`.
    - introduced scope tags (`log_scope_filter`, `scope_*` macros)
    - added CSV filtering for tags (with simple globbing support)
    - scope names print before [LEVEL]
    - Propagate `-ffree-line-length-none` as a PUBLIC flag for gfortran targets via `src/CMakeLists.txt` so long log strings compile cleanly.
    - update `mo_cli` options/APIs to match new logging features
    - remove `mo_logging` dependencies from `mo_message`, and drop unused formatting arguments.
  - Expanded `logging.h`:
    - Update macros (`log_write`, `log_plain`, etc.) plus CLI options/APIs to match, remove `mo_logging` dependencies from `mo_message`, and drop unused formatting arguments.
    - `scope_*` macros
    - fine-level aliases for subtrace (`log_fine` family)
    - disabled debug and trace logging now produce write lines starting with "if(.false.)" to let the compiler optimizer remove them (NAG and maybe other pre-processors don't support comment writing with macros)
  - updated logging example (`examples/03_log/01_logging_cli.F90`) with scope logging examples
- `mo_cli` ([101](https://git.ufz.de/chs/forces/-/merge_requests/101))
  - add `--log-scope` to logger options and add a default scope argument
  - `--` separator handling
  - allow empty argument in options
- `mo_os` ([95](https://git.ufz.de/chs/forces/-/merge_requests/95))
  - add `path_cwd`
  - also replace single '\' in path_to_posix
- `mo_glob` ([102](https://git.ufz.de/chs/forces/-/merge_requests/102))
  - Minimal globbing implementation supporting wildcards `"?"` and "`*`"

## v0.7.1 - 2025-09
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.7.0...v0.7.1) for details.

### Bugfixes
- GCC15: procedure pointers should be called with positional arguments ([93](https://git.ufz.de/chs/forces/-/merge_requests/93))
- doc: make all examples visible in the documentation ([92](https://git.ufz.de/chs/forces/-/merge_requests/92))


## v0.7.0 - 2025-09
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.6.1...v0.7.0) for details.

### Enhancements
- added examples folder ([80](https://git.ufz.de/chs/forces/-/merge_requests/80))
- add `mo_dag`: a Directed Acyclic Graph implementation motivated by the routing module of mHM derived from https://github.com/jacobwilliams/daglib ([89](https://git.ufz.de/chs/forces/-/merge_requests/89))
- add `mo_list`: a generic linked list implementation derived from https://github.com/jacobwilliams/flist ([88](https://git.ufz.de/chs/forces/-/merge_requests/88))
- reworked optimization routines: added `mo_optimizee` to provide an abstract base class for optimization targets ([81](https://git.ufz.de/chs/forces/-/merge_requests/81), [83](https://git.ufz.de/chs/forces/-/merge_requests/83), [85](https://git.ufz.de/chs/forces/-/merge_requests/85))
- add `mo_polynomial`: module to deal with polynomials like evaluation, root finding or derivation ([82](https://git.ufz.de/chs/forces/-/merge_requests/82))
- add `mo_grid`: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80), [89](https://git.ufz.de/chs/forces/-/merge_requests/89))
  - added `grid_t` class to hold a uniform grid definition
    - single cell-size
    - Cartesian and Spherical grid support
    - aux-coordinates support
    - support for periodic spherical grids (along lon-axis)
    - NetCDF in/out routines
    - ascii grid in/out routines
    - aux-coords upscaling support (lat-lon coordinates estimated from fine grid by averaging)
    - derive coarse/fine grids based on target resolution or scaling factor
    - supports flipping y-axis (top-down or bottom-up)
- add `mo_grid_io`: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80))
  - handlers for netcdf files based on a grid (`input_dataset`, `output_dataset`)
  - uses `datetime` to select data on time dimension
- add `mo_grid_scaler`: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80))
  - regridder implementation based on grid type
  - can be used for up and down scaling
  - wide range of scaling operators provided
- `mo_message`: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80))
  - add `warn_message` as 3rd option
- `mo_utils`: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80), [89](https://git.ufz.de/chs/forces/-/merge_requests/89))
  - add `flip` and `flipped` for sp/dp/i4/i8 for 1-4 dims
  - add `optval` as helper function for most data types to set default values from optional values (`internal_val = optval(val, default)`)
  - add support for `i8` integers in swap
- `mo_datetime`: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80), [86](https://git.ufz.de/chs/forces/-/merge_requests/86), [89](https://git.ufz.de/chs/forces/-/merge_requests/89))
  - added `decode_cf_time_units`: convert cf time units to a reference `datatime` and a `timedelta` (`"hours since 1990-06-01 12:00"`)
  - added `delta_from_string`: cf string for time delta (like `"hours"`) to `timedelta` (like `timedelta(hours=1)`)
  - add `<step>_start`, `next_new_<step>` and `previous_new_<step>` where step can be year/month/week/day/hour/minute
  - add `add` and `sub` for in-place addition and subtraction of `timedelta`
  - faster date/time comparison (no intermediate type instances)
  - better conversion from string
  - allow 'T' as time separator
  - allow missing entries (e.g. no second given)
- CI/CMake: ([80](https://git.ufz.de/chs/forces/-/merge_requests/80), [89](https://git.ufz.de/chs/forces/-/merge_requests/89))
  - added language `C` to CMake project to catch error when NetCDF is linked against HDF5 (e.g. libnetcdf 4.9.3 on conda forge ([Pull Request](https://github.com/conda-forge/libnetcdf-feedstock/pull/207))) and triggers the FindHDF5 script of CMake which tries to compile a test C program
  - cleaned up compile flags in CMake
  - added explicit support for IntelLLVM
  - add debug jobs for all intel compilers in CI
  - added `FORCES_EXE` option to CMake to compile a singe executable linked against forces

### Changes
- `mo_orderpack`: use `i8` for indexing variables to be able to use huge arrays ([90](https://git.ufz.de/chs/forces/-/merge_requests/90))
- `mo_io`: use plain `read(u,*)` in `loadtxt` to read floats ([89](https://git.ufz.de/chs/forces/-/merge_requests/89))

### Bugfixes
- `mo_logging`: set stderr as default unit ([87](https://git.ufz.de/chs/forces/-/merge_requests/87))


## v0.6.1 - 2024-03
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.6.0...v0.6.1) for details.

### Enhancements
- updates related to the merge of mLM into mHM ([78](https://git.ufz.de/chs/forces/-/merge_requests/78))
  - `mo_temporal_aggregation`: add day2mon_sum; make mon_avg intent(out)
  - `mo_timer`: increase max_timers to 500
  - `mo_optimization_utils`: added reservoir/ lake volume as optional argument to eval_interface
  - `mo_message`: cleanup; add t11..t16 optionals
  - `mo_dds`: Added 'dds_results.out.current' output file
  - `mo_constants`: add ONETHIRD
- updated the CI workflow ([77](https://git.ufz.de/chs/forces/-/merge_requests/77))
  - added doc template
  - refactored coverage job
  - removed unsupported toolchains
  - added new toolchains for intel and conda


## v0.6.0 - 2023-07
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.5.0...v0.6.0) for details.

### Enhancements
- added `mo_datetime` ([76](https://git.ufz.de/chs/forces/-/merge_requests/76))
  - This module provides four types to deal with date and time:
    1. `puredate` : containing year, month and day
    2. `puretime` : containing hour, minute and second
    3. `datetime` : combination of date and time
    4. `timedelta` : difference between two datetimes (or dates) in days and (sub-day) seconds
  - these type can be used in arithmetic operations (+, -, *, /) and can be compared (<, >, <=, >=, ==, /=) where it makes sense


## v0.5.0 - 2023-03
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.4.0...v0.5.0) for details.

### Enhancements
- added capability of conditional compilation ([60](https://git.ufz.de/chs/forces/-/merge_requests/60)). Two cmake options were added, that are enabled by default:
  - `-DFORCES_WITH_OPTIMIZATION=[ON|OFF]`: include all modules used for optimization (sce, mcmc, anneal, dds, errormeasures, likelihood, opt_functions, cost, optimization_types, optimization_utils)
  - `-DFORCES_WITH_NETCDF=[ON|OFF]`: include all modules using NetCDF (netcdf, ncwrite, ncread)
    - Here, `mo_mcmc` throws an error if you want to have a `tmp_file` written out.
    - This option can be used to drop the NetCDF dependency, if netcdf io is not needed for your program

- mo_os ([73](https://git.ufz.de/chs/forces/-/merge_requests/73))
  - added `change_dir` to have a compiler independent `chdir` routine
  - added `get_cwd` to have a compiler independent `getcwd` routine
  - added path constants `curdir`, `pardir`, `sep`, `extsep`, `linesep` and `devnull`
  - added `path_dirname` and `path_basename` (`path_split`'s head and tail)
  - added `path_root` and `path_ext` (`path_splitext`'s root and ext)
  - added `path_stem` (final path component without suffix)
  - added `path_isabs` and `path_isroot` checking functions
  - added `path_normpath` to normalize path
  - added `path_abspath` to get absolute path
  - added `path_parts` subroutine to split path into all components
  - added `path_as_posix` function to replace `\\` with `/` in given path

- mo_string_utils ([73](https://git.ufz.de/chs/forces/-/merge_requests/73))
  - added optional `strip` argument to `startswith`
  - added `endswith` function

### changes

- mo_os ([73](https://git.ufz.de/chs/forces/-/merge_requests/73))
  - `path_splitext`:
    - don't check for folder
    - ignore leading dots in tail of path
    - made root and ext optional
  - `path_split`:
    - remove trailing '/' from head unleass it is root (e.g. '/' or '//' or '///' and so on)
    - made head and tail optional
  - converted `path_[exists|isfile|isdir]` to lowlevel functions
    - original subroutines are now called `check_path_[exists|isfile|isdir]`


## v0.4.0 - 2023-01
- See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.3.2...v0.4.0) for details.

### Enhancements
- mo_poly: added mo_poly.fypp replacement for mo_poly functions ([55](https://git.ufz.de/chs/forces/-/merge_requests/55))
- mo_poly: added new routines and tests ([55](https://git.ufz.de/chs/forces/-/merge_requests/55))
  - `orientpoly` (calculate orientation of coords in polygon),
  - `mod_pole` (modify coords of grid to include poles on Cartesian coord system) and
  - `mod_shift` (shift longitude values by 180 degrees)
- documentation updates ([58](https://git.ufz.de/chs/forces/-/merge_requests/58), [66](https://git.ufz.de/chs/forces/-/merge_requests/66))
- license clarifications ([66](https://git.ufz.de/chs/forces/-/merge_requests/66))
- mo_message enhancements ([40](https://git.ufz.de/chs/forces/-/merge_requests/40))
  - add global switches in `mo_message` to turn of printing with `message` and `error_message`
    - `SHOW_MSG = .true.`
    - `SHOW_ERR = .true.`
    - `message` and `error_message` got a new argument `show`, defaulting to the global setting
  - add switch to `error_message` to control raising stop error:
    - `raise=[.true.|.false.]` with `.true.` by default
- mo_sentinel: added module for sentinel handling ([64](https://git.ufz.de/chs/forces/-/merge_requests/64))
  - routines to set, get and check sentinels for all types
    ```fortran
    value = get_sentinel(mold)
    call set_sentinel(value)
    state = check_sentinel(value)
    ```
- mo_logging: added logging module based on the [flogging](https://github.com/DaanVanVugt/flogging) project of Daan van Vugt ([63](https://git.ufz.de/chs/forces/-/merge_requests/63))
  - integration with mo_cli to set log-level from command line

### Changes
- mo_os refactoring ([72](https://git.ufz.de/chs/forces/-/merge_requests/72))
  - changed signatures `(path, answer, verbose, raise)` for path_exists, path_isfile and path_isdir
  - respect show_msg and show_err from mo_message
  - simplify inquire logic

### Bugfixes
- mo_kernel: fix for openmp usage (only use openmp if compiled with openmp support) ([59](https://git.ufz.de/chs/forces/-/merge_requests/59))


## v0.3.2 - 2022-06
See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.3.1...v0.3.2) for details.

### Bugfixes
- CMake: prevent altering CMAKE_MODULE_PATH to not interfere with down-stream packages ([57](https://git.ufz.de/chs/forces/-/merge_requests/57))


## v0.3.1 - 2022-05
See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.3.0...v0.3.1) for details.

### Enhancements
- added linking example to README ([aa7ebf31](https://git.ufz.de/chs/forces/-/commit/aa7ebf3173c1529bd07a679839669574ee06b2bd))
- added Changelog ([50](https://git.ufz.de/chs/forces/-/merge_requests/50))

### Bugfixes
- CMake: fix source collection for mo_netcdf if preprocessed ([c2430f5b](https://git.ufz.de/chs/forces/-/commit/c2430f5ba234449f475d9a287239d84171a6fb41))


## v0.3.0 - 2022-04
See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.2.0...v0.3.0) for details.

### Enhancements
- mo_utils: added is_close and short circuits for exact equality check ([46](https://git.ufz.de/chs/forces/-/merge_requests/46))
- mo_eckhardt_filter: add Eckhardt filter and BFI optimization option ([47](https://git.ufz.de/chs/forces/-/merge_requests/47))

### Changes
- update dependencies (cmake-fortran-scripts v1.6, doxygen-awesome v2.0.3) ([49](https://git.ufz.de/chs/forces/-/merge_requests/49))

### Bugfixes
- resolve many compiler warnings ([43](https://git.ufz.de/chs/forces/-/merge_requests/43))


## v0.2.0 - 2022-01
See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.1.1...v0.2.0) for details.

### Enhancements
- mo_kind: add option to use iso_fortran_env; added qp ([44](https://git.ufz.de/chs/forces/-/merge_requests/44))
- Update documentation strings for modules and functions ([40](https://git.ufz.de/chs/forces/-/merge_requests/40))
- include SMI dependencies ([42](https://git.ufz.de/chs/forces/-/merge_requests/42))
- mo_netcdf: feature to read all attributes of a given netcdf type ([38](https://git.ufz.de/chs/forces/-/merge_requests/38))
- mo_utils: implement ieee arithmetic ([37](https://git.ufz.de/chs/forces/-/merge_requests/37))

### Changes
- Remove mo_finish ([36](https://git.ufz.de/chs/forces/-/merge_requests/36))
- convert all tests to pFUnit tests ([32](https://git.ufz.de/chs/forces/-/merge_requests/32))

### Bugfixes
- CI: Minor fixes ([45](https://git.ufz.de/chs/forces/-/merge_requests/45))


## v0.1.1 - 2021-11
See the git [diff](https://git.ufz.de/chs/forces/-/compare/v0.1.0...v0.1.1) for details.

### Enhancements
- CMake: add traceback flag for debug mode in gfortran and NAG
- add mo_cli: module for building command line interfaces
- add coverage site

### Changes
- FPP/CPP: rename files to be pre-processed to `*.F90`, so pre-processing is done automatically

### Bugfixes
- refactored mo_message.F90


## v0.1.0 - 2021-05
See the git [diff](https://git.ufz.de/chs/forces/-/commits/v0.1.0/) for details.

First version of the lightweight fork of the CHS Fortran library.

### Enhancements
- mo_message: added `error_message`
- added mo_os: file system interactions
- added sorting routines for character arrays
- added setCoordinate routine to mo_netcdf.fypp
- updated CMake workflow
- added version.txt and version_date.txt like for mHM
- added first pfUnit tests
- added `cmake` and `hpc-module-loads` folder as subrepos from CHS repos
- added doxygen documentation
- remove pre-processor directives for unsupported compilers

### Changes
- removed redundant functions in mo_utils.f90 (greaterthan, lessthan)
- removed numerical recipes code
- adopted `mo_netcdf`
- added i8 write_dimension routine to allow for writing i8 weights to netcdf file
- extended mo_netcdf's setDimension functionality to also account for boundaries and attributes directly
- merged folders common and common_mHM_mRM
- based all eps and nodata references on mo_constants
- mo_restart now handles dimension bounds in a more correct way
- moved `nodata_dp` and `eps_dp` to `mo_constants`
- merged lib from mHM and MPR and mo_netcdf
- adapted license and readme file
