# Cmake Fortran Scripts

Cmake scripts for Fortran Projects at CHS

## Cmake Modules

These modules provide different functions and macros to be used in `CMakeLists.txt` files.

To use a module, you either need to update the cmake module path (assuming these files are in a top-level folder called `cmake/`):

    list(APPEND CMAKE_MODULE_PATH ${PROJECT_SOURCE_DIR}/cmake)

and then include the module by name, e.g.:

    include(CPM)

or include the module directly by path (relative to the `CMakeLists.txt` file)

    include(cmake/CPM.cmake)

For package finders (e.g. YAC or NetCDF) you **need** to update the cmake module path.

### `fortranpreprocessor.cmake`

Draws inspiration from https://github.com/fortran-lang/stdlib/blob/master/cmake/stdlib.cmake (MIT license)
to handle `fypp` pre-processor.

Functions:
- `fypp_f90`: preprocess `.fypp` sources to `.f90`
- `fypp_f90pp`: preprocess `.fypp` sources to `.F90` so compiler preprocessing still applies

Can be included with:
```cmake
include(fortranpreprocessor)
```

Typical usage:
```cmake
find_program(FYPP fypp)
set(fypp_sources src/foo.fypp)
set(fypp_pp_sources src/bar.fypp)

fypp_f90("${fyppFlags}" "${fypp_sources}" generated_f90_sources)
fypp_f90pp("${fyppFlags}" "${fypp_pp_sources}" generated_F90_sources)

target_sources(my_target PRIVATE
  ${generated_f90_sources}
  ${generated_F90_sources}
)
```

### `CodeCoverage.cmake`

Copied from: https://github.com/bilke/cmake-modules/blob/a4486bd/CodeCoverage.cmake (Copyright Lars Bilke, BSD 3-Clause license, see file)

Can be included and set up with:
```cmake
include(CodeCoverage)
append_coverage_compiler_flags_to_target(PROJECT)
SETUP_TARGET_FOR_COVERAGE_LCOV(
  NAME PROJECT_coverage_CI
  EXECUTABLE PROJECT
  DEPENDENCIES PROJECT
  GENHTML_ARGS -t "PROJECT coverage"
)
```

### `FindPackageWrapper.cmake`

FindPackage scripts from a the cmake module path can differe in child projects and my work differently.
To use a local cmake module path to find a package for you cmake project you can use the provided macro.
This macro will temporarily reset the module path to the given one, call `find_package` with the provided arguments and then reset the module path.

Can be used like:
```cmake
include(FindPackageWrapper.cmake)
find_package_wrapper(${YOUR_MODULE_PATH} NetCDF COMPONENTS Fortran QUIET)
```

### `FindNetCDF.cmake`

Can be used like:
```cmake
find_package(NetCDF COMPONENTS Fortran)
target_link_libraries(<target> PUBLIC NetCDF::NetCDF_Fortran)
```

To specify a particular NetCDF library, use

    cmake -DNetCDF_ROOT=/path/to/netcdf -B build

or set environment variable `NetCDF_ROOT=/path/to/netcdf`.

### `FindYAC.cmake`

Can be used like:
```cmake
find_package(YAC)
target_link_libraries(<target> PUBLIC YAC::YAC)
```

To specify a particular YAC library, use

    cmake -DYAC_ROOT=/path/to/yac -B build

or set environment variable `YAC_ROOT=/path/to/yac`.

### `FindESMF.cmake`

Copied from: https://github.com/esmf-org/esmf/blob/v8.9.1/cmake/FindESMF.cmake (Copyright (c) 2002-2023 University Corporation for Atmospheric Research, Massachusetts Institute of Technology, Geophysical Fluid Dynamics Laboratory, University of Michigan, National Centers for Environmental Prediction, Los Alamos National Laboratory, Argonne National Laboratory, NASA Goddard Space Flight Center. All rights reserved., NCSA license, see file)

Uses `ESMFMKFILE` to find the filepath of `esmf.mk`. If this is NOT set, then this
module will attempt to find `esmf.mk`. If `ESMFMKFILE` exists, then
ESMF_FOUND=TRUE and all ESMF makefile variables will be set in the global
scope. Optionally, set ESMF_MKGLOBALS to a string list to filter makefile
variables. For example, to globally scope only ESMF_LIBSDIR and ESMF_APPSDIR
variables, use this CMake command in CMakeLists.txt:

```cmake
set(ESMF_MKGLOBALS "LIBSDIR" "APPSDIR")
```

Set `ESMFMKFILE` as defined by system env variable. If it's not explicitly set
try to find `esmf.mk` file in default locations (`ESMF_ROOT`, `CMAKE_PREFIX_PATH`,
etc)

Can be used like:
```cmake
find_package(ESMF REQUIRED)
target_link_libraries(<target> PUBLIC ESMF)
```

### `version.cmake`

Provides a function to read version and date from given files `version.txt` and (optional) `version_date.txt`.

Can be included and used with (`PROJECT_VER_DEV` will hold the development version string):
```cmake
include(version)
get_version(PROJECT)
project(my_project VERSION ${PROJECT_VER})
```

This will populate `PROJECT_VER`, `PROJECT_VER_DEV`, and `PROJECT_DATE`.
By default, `version.txt` and `version_date.txt` are read from `${CMAKE_SOURCE_DIR}`, which also works before `project()` is called.
You can override the lookup directory explicitly:
```cmake
get_version(PROJECT SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/cmake")
```

If a development version was found (e.g. `1.0.0-dev0`), it will try to determine the latest git commit short hash and add it (e.g. `1.0.0-dev0+02d7e12`).
If there is no `version_date.txt` file or a development version was found, the script will try to determine the latest git commit date or use the current date.
`PROJECT_VER` will hold the simple version to be used with cmakes `project` command (e.g. `1.0.0`).
A prefixed `v` in the version will be ignored.

### `CPM.cmake` (v0.43.2)

Copied from the [v0.43.2 release](https://github.com/cpm-cmake/CPM.cmake/releases/tag/v0.43.2) (Copyright Lars Melchior and contributors, MIT license, see file)

CPM.cmake is a CMake script that adds dependency management capabilities to CMake.
It's built as a thin wrapper around CMake's [FetchContent](https://cmake.org/cmake/help/latest/module/FetchContent.html)
module that adds version control, caching, a simple API [and more](#comparison-to-pure-fetchcontent--externalproject).

Can be used like:
```cmake
include(CPM)
CPMAddPackage("https://git.ufz.de/chs/forces.git@0.3.2")
target_link_libraries(<project> PUBLIC forces)
```

## Adding to your project

In order to add these files to your project, you can either just copy the desired files or use
[git-subrepo](https://github.com/ingydotnet/git-subrepo) to add this repository as a folder:
```bash
git subrepo clone --branch=main --force https://git.ufz.de/chs/cmake-fortran-scripts.git cmake
```
You should replace `main` with a specific tag (like `v1.8`) to use a released version.

## License

MIT License (MIT)

Copyright (c) 2020 - 2026 CHS Developers
