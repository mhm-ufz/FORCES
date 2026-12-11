# HPC Fortran Module Loads

Module load scripts on HPC Clusters for Fortran Projects at CHS.

[Changelog](CHANGELOG.md)

## Toolchains at EVE

All these scripts will load:

- the respective compilers and set `FC`, `F77`, `CC` and `CXX` env-var (optional MPI support)
- the netCDF libraries for the selected toolchain (the `foss/2024a` and `foss/2025b` scripts load netCDF-C only)
- CMake
- standalone fypp 3.2 for the module-based toolchains
- pFUnit - Fortran unit testing framework

### Usage

Source one script for your toolchain. Choose an `MPI` variant to use MPI compiler wrappers.

- Conda environment with GNU Compilers, Python and all dependencies for Documentation, Unit-Testing and Coverage:
  ```bash
  source eve.chs-conda01 # Python 3.10, GNU  9.4
  source eve.chs-conda02 # Python 3.11, GNU 12.3
  source eve.chs-conda03 # Python 3.12, GNU 13.3
  source eve.chs-conda04 # Python 3.13, GNU 14.2
  source eve.chs-conda05 # Python 3.14, GNU 15
  source eve.chs-conda06 # Python 3.15, GNU 16
  ```
- GNU compilers (`foss` toolchains)
  ```bash
  source eve.foss2020b     # GNU 10.2
  source eve.foss2020bMPI

  source eve.foss2022b     # GNU 12.2
  source eve.foss2022bMPI

  source eve.foss2024a     # GNU 13.3
  source eve.foss2024aMPI

  source eve.foss2025b     # GNU 14.3
  source eve.foss2025bMPI

  source eve.foss2026b     # GNU 15.3
  source eve.foss2026bMPI
  ```
- Intel compilers (`iomkl` and `intel` toolchains). Intel oneAPI is the default for `intel/2023b`.
  ```bash
  source eve.iomkl2020b            # Intel 19.1.3
  source eve.iomkl2020bMPI

  source eve.intel2023b            # Intel oneAPI 2023.2.0
  source eve.intel2023bMPI

  source eve.intel2023b-classic    # Intel classic 2021.10.0
  source eve.intel2023bMPI-classic

  source eve.intel2026b            # Intel oneAPI 2026.1
  source eve.intel2026bMPI
  ```
- NAG Fortran 7.2 compiler (`NAGfor/7.2` + `gompi/2024a` Toolchain):
  ```bash
  source eve.nagfor72
  ```
- LLVM 20.1.8 compiler (`lfoss/2025b` Toolchain):
  ```bash
  source eve.lfoss2025b # or
  source eve.lfoss2025bMPI
  ```

### Intel 2026b and pFUnit

The `intel/2026b` loaders provide Intel Fortran (`ifx`) 2026.1 and
`pFUnit/4.23.0_intel2026b`. Upstream pFUnit reports an incompatibility
between `ifx` 2026.1 and its gFTL dependency. [pFUnit 4.23.0 compiler support](https://github.com/Goddard-Fortran-Ecosystem/pFUnit/tree/v4.23.0#supported-compilers)

Use `-DCMAKE_BUILD_TYPE=Debug` for pFUnit test builds on this stack to avoid
issues in Release mode.

## Toolchains at Juwels

All these scripts will load:

- the respective fortran compiler and set `FC` env-var
- netCDF-Fortran
- CMake

### Usage

- GNU compiler with MPI
  ```bash
  source juwels.gfortranMPI
  ```
- Intel compiler with MPI
  ```bash
  source juwels.intelMPI
  ```

## Toolchains on Atos

All these scripts will load:

- the respective fortran compiler and set `FC` env-var
- MPI
- netCDF-Fortran parallel
- CMake

## Toolchain on Levante

This script will load the following modules on [Levante](https://docs.dkrz.de/doc/levante/index.html) at [DKRZ](https://www.dkrz.de):

```bash
source levante.gfortran112
```

- git
- gfortran 11.2 compiler and set `FC` env-var
- netCDF-Fortran 4.5.3
- CMake (build tools)

## Toolchain on LUMI

This script will load the following modules on [LUMI](https://www.lumi-supercomputer.eu/):

```bash
source lumi.gfortran112
```

- gfortran 11.2 compiler and set `FC` env-var
- netCDF-Fortran
- CMake (build tools)

## License

MIT License (MIT)

Copyright (c) 2020 - 2026 CHS Developers
