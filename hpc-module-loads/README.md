# HPC Fortran Module Loads

Module load scripts on HPC Clusters for Fortran Projects at CHS.

## Toolchains at EVE

All these scripts will load:

- the respective compilers and set `FC`, `F77`, `CC` and `CXX` env-var (optional MPI support)
- the netCDF libraries for the selected toolchain (the `foss/2024a` and `foss/2025b` scripts load netCDF-C only)
- CMake
- standalone fypp 3.2 for the module-based toolchains
- pFUnit - Fortran unit testing framework

### Usage
- Conda environment with GNU Compilers, Python and all dependencies for Documentation, Unit-Testing and Coverage:
  ```bash
  source eve.chs-conda01 # Python 3.10, GNU  9.4
  source eve.chs-conda02 # Python 3.11, GNU 12.3
  source eve.chs-conda03 # Python 3.12, GNU 13.3
  source eve.chs-conda04 # Python 3.13, GNU 14.2
  source eve.chs-conda05 # Python 3.14, GNU 15
  source eve.chs-conda06 # Python 3.15, GNU 16
  ```
- GNU 10.2 compiler (`foss/2020b` Toolchain):
  ```bash
  source eve.foss2020b # or
  source eve.foss2020bMPI
  ```
- GNU 12.2 compiler (`foss/2022b` Toolchain):
  ```bash
  source eve.foss2022b # or
  source eve.foss2022bMPI
  ```
- GNU 13.3 compiler (`foss/2024a` Toolchain):
  ```bash
  source eve.foss2024a # or
  source eve.foss2024aMPI
  ```
- Intel 19.1.3 compiler (`iomkl/2020b` Toolchain):
  ```bash
  source eve.intel2020b # or
  source eve.intel2020bMPI
  ```
- Intel classic 2021.10.0 compiler (`intel/2023b` Toolchain):
  ```bash
  source eve.intel2023b-classic # or
  source eve.intel2023bMPI-classic
  ```
- Intel oneAPI 2023.2.0 compiler (`intel/2023b` Toolchain):
  ```bash
  source eve.intel2023b-llvm # or
  source eve.intel2023bMPI-llvm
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
- GNU 14.3 compiler (`foss/2025b` Toolchain):
  ```bash
  source eve.foss2025b # or
  source eve.foss2025bMPI
  ```
- GNU 15.3 compiler (`foss/2026b` Toolchain):
  ```bash
  source eve.foss2026b # or
  source eve.foss2026bMPI
  ```
- Intel oneAPI 2026.1 compiler (`intel/2026b` Toolchain):
  ```bash
  source eve.intel2026b # or
  source eve.intel2026bMPI
  ```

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
