# Examples <!--! {#forces_examples} -->

These standalone Fortran programs show how to use FORCES modules in an
application. Run them to try individual library features, or use them as
starting points for your own programs.

<!--!
\cond REPOSITORY_MARKDOWN
-->

## Choose an example

<!-- [example-scopes] -->
| Folder | Scope |
| --- | --- |
| `01_grids` | Regrid elevation and other gridded fields, write static and time-varying variables, map between grids by nearest neighbour, and fill cells from the border of a DEM. |
| `02_dag` | Build and sort directed acyclic graphs (DAGs). Traverse a branching network in levels from its leaves or roots. |
| `03_log` | Configure log levels and file redirection from the command line with `mo_cli` and the logging macros. |
| `04_utils` | Compare prefix sums and cumulative sums, convert variable-length strings to typed values, and read named columns from a CSV table. |
| `05_points` | Read gauge coordinates, map the nearest gauge to grid cells, store station time series, and resample daily interval means to hourly values. |
| `06_tdigest` | Query a weighted distribution and apply quantile mapping between model and reference samples for each grid cell. |
<!-- [example-scopes] -->

<!--!
\endcond
-->

<!--!
\tableofcontents

\section examples_grids Structured grids
\ref examples/01_grids "examples/01_grids"

\snippet{doc} doc/directories.dox example-grids

\section examples_dag Directed acyclic graphs
\ref examples/02_dag "examples/02_dag"

\snippet{doc} doc/directories.dox example-dag

\section examples_log Logging
\ref examples/03_log "examples/03_log"

\snippet{doc} doc/directories.dox example-log

\section examples_utils Array, string, and CSV utilities
\ref examples/04_utils "examples/04_utils"

\snippet{doc} doc/directories.dox example-utils

\section examples_points Point data and time series
\ref examples/05_points "examples/05_points"

\snippet{doc} doc/directories.dox example-points

\section examples_tdigest T-digests and quantile mapping
\ref examples/06_tdigest "examples/06_tdigest"

\snippet{doc} doc/directories.dox example-tdigest
-->

## Build and run

<!-- [example-build] -->
From the repository root, set `FORCES_EXE` to the example source and run the
resulting `main` executable. For example, to compare prefix and cumulative sums:

```bash
cmake -S . -B build_example -DFORCES_EXE=examples/04_utils/01_prefix_sum.f90
cmake --build build_example --parallel
./build_example/main
```

Keep the repository root as the working directory when running a program that
reads fixtures. The grid and point examples in `01_grids` and `05_points` use
NetCDF and require `FORCES_WITH_NETCDF=ON`. The prefix-sum example also reports
timings for larger arrays when built with `FORCES_WITH_OpenMP=ON`.
<!-- [example-build] -->
