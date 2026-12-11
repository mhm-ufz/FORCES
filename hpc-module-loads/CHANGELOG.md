# Changelog

## v3.0 - 2026-12-11

[Compare v2.5.1 to v3.0](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.5.1...v3.0)

### Enhancements and changes

- Add EVE loaders for CHS Conda 0.5 and 0.6. [!17](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/17)
- Add serial and MPI loaders for `foss/2025b`, `foss/2026b`, and `intel/2026b`. Extend the EVE CI smoke tests to cover the new and renamed scripts. [!18](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/18)
- Use standalone `fypp/3.2` in place of `python_env_mpr` and pin CMake and netCDF module versions in the EVE module-based loaders. Projects that use other Python packages from `python_env_mpr` need to provide those dependencies separately.
- The `foss/2024a` and `foss/2025b` loaders provide netCDF-C only.

### Breaking changes

Update the script names in downstream `source` commands. [!18](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/18)

| Previous loaders | New loaders |
| --- | --- |
| `eve.gfortran102`, `eve.gfortran102MPI` | `eve.foss2020b`, `eve.foss2020bMPI` |
| `eve.gfortran122`, `eve.gfortran122MPI` | `eve.foss2022b`, `eve.foss2022bMPI` |
| `eve.gfortran133`, `eve.gfortran133MPI` | `eve.foss2024a`, `eve.foss2024aMPI` |
| `eve.intel2020b`, `eve.intel2020bMPI` | `eve.iomkl2020b`, `eve.iomkl2020bMPI` |
| `eve.intel2023b-llvm`, `eve.intel2023bMPI-llvm` | `eve.intel2023b`, `eve.intel2023bMPI` |

- The unsuffixed `intel/2023b` loaders select Intel oneAPI. Use the `-classic` loaders for Intel Classic.
- Remove the dedicated `eve.nagfor72-omp` loader. [!18](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/18)

### Known issues

- The Intel 2026b stack can fail pFUnit tests in Release builds. Use a Debug build for pFUnit tests on this stack. [Details](README.md#intel-2026b-and-pfunit)

## v2.5.1 - 2026-04-30

[Compare v2.5 to v2.5.1](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.5...v2.5.1)

- Add netCDF-Fortran and load netCDF-C explicitly in both LLVM `lfoss/2025b` loaders. [!16](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/16)

## v2.5 - 2026-04-30

[Compare v2.4 to v2.5](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.4...v2.5)

- Add serial and MPI LLVM `lfoss/2025b` loaders and CI jobs. [!15](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/15)

## v2.4 - 2026-03-27

[Compare v2.3 to v2.4](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.3...v2.4)

- Add GNU 13.3 loaders for `foss/2024a` and a NAG Fortran 7.2 loader with OpenMP-enabled pFUnit. [!14](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/14)

## v2.3 - 2026-03-27

[Compare v2.2 to v2.3](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.2...v2.3)

- Add the EVE NAG Fortran 7.2 loader and CI job. [!13](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/13)

## v2.2 - 2024-12-13

[Compare v2.1 to v2.2](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.1...v2.2)

- Add EVE loaders and CI jobs for CHS Conda 0.3 and 0.4. Remove redundant compiler environment assignments from the older Conda loaders. [!12](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/12)

## v2.1 - 2024-02-20

[Compare v2.0 to v2.1](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v2.0...v2.1)

- Add serial and MPI loaders and CI jobs for the Classic and oneAPI variants of EVE `intel/2023b`. [!10](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/10)

## v2.0 - 2023-12-12

[Compare v1.10 to v2.0](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.10...v2.0)

- Introduce GitLab CI smoke tests for the EVE loaders and remove unsupported EVE loaders. [!9](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/9)

## v1.10 - 2023-07-26

[Compare v1.9 to v1.10](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.9...v1.10)

- Add the EVE CHS Conda 0.2 loader.

## v1.9 - 2023-05-26

[Compare v1.8 to v1.9](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.8...v1.9)

- Add GNU 12.2 loaders for `foss/2022b`, adjust the NAG module version, and export `F77`, `CC`, and `CXX` in EVE loaders. [!8](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/8)

## v1.8 - 2023-05-26

[Compare v1.7 to v1.8](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.7...v1.8)

- Add GNU Fortran 11.2 loaders for Levante and LUMI. [!7](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/7) · [!6](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/6)

## v1.7 - 2023-04-19

[Compare v1.6 to v1.7](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.6...v1.7)

- Add Atos loaders for AMD, GNU, and Intel programming environments. [!5](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/5)

## v1.6 - 2022-12-15

[Compare v1.5 to v1.6](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.5...v1.6)

- Switch the project license to MIT and add the AUTHORS file.

## v1.5 - 2022-01-13

[Compare v1.4.2 to v1.5](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.4.2...v1.5)

- Add serial and MPI Intel loaders for EVE `iomkl/2020b`.

## v1.4.2 - 2022-01-13

[Compare v1.4.1 to v1.4.2](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.4.1...v1.4.2)

- Fix the pFUnit module name in the EVE GNU 7.3 loaders.

## v1.4.1 - 2022-01-13

[Compare v1.4 to v1.4.1](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.4...v1.4.1)

- Update pFUnit versions in the EVE GNU 7.3, 8.3, and 10.2 loaders. [!4](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/4)

## v1.4 - 2021-11-29

[Compare v1.3.1 to v1.4](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.3.1...v1.4)

- Add the EVE CHS Conda 0.1 loader. [!3](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/3)
- Remove manual `EBROOT` variable assignments from the EVE loaders. [!2](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/2)

## v1.3.1 - 2021-07-14

[Compare v1.3 to v1.3.1](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.3...v1.3.1)

- Load `python_env_mpr` before `foss/2020b` in the EVE GNU 10.2 loaders to avoid picking up the wrong XZ library.

## v1.3 - 2021-07-13

[Compare v1.2 to v1.3](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.2...v1.3)

- Update pFUnit for the EVE GNU 10.2 loaders. [EVE software issue #239](https://git.ufz.de/it/eve/software/-/issues/239)

## v1.2 - 2021-04-01

[Compare v1.1 to v1.2](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.1...v1.2)

- Add serial and MPI loaders for GNU 6.4 on EVE. [!1](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/merge_requests/1)

## v1.1 - 2021-03-31

[Compare v1.0 to v1.1](https://git.ufz.de/chs/HPC-Fortran-module-loads/-/compare/v1.0...v1.1)

- Add the LGPLv3 license.

## v1.0 - 2021-03-30

- Initial release with module loaders for EVE and JUWELS.
