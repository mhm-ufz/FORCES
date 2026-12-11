# LICENSE <!--! {#license} -->

<!--! \tableofcontents -->

## COPYRIGHT

This file is part of the UFZ CHS Fortran library for Computational Environmental Systems (FORCES).


## COPYRIGHT HOLDERS

 Copyright(c) 2005-2026, the CHS Developers, Sabine Attinger: All rights reserved.

The code is a property of:

> The Department Computational Hydrosystems (CHS) at the
> Helmholtz-Zentrum fuer Umweltforschung GmbH - UFZ<br/>
> Registered Office: Leipzig<br/>
> Registration Office: Amtsgericht Leipzig<br/>
> Trade Register: Nr. B 4703

The chronological list of FORCES developers is provided in the AUTHORS file.

FORCES is free software. You may redistribute it and/or modify it under
the GNU Lesser General Public License as published by the Free Software
Foundation, either version 3 or, at your option, any later version
(`LGPL-3.0-or-later`).

This program is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
See the GNU General Public License for more details.

The source distribution includes the [GNU LGPL v3](COPYING.LESSER) and the
[GNU GPL v3](COPYING), whose terms the LGPL incorporates.


## FORCES logo

The [FORCES logo](doc/figures/Forces.png) is available under the
[Creative Commons Attribution 4.0 International license](https://creativecommons.org/licenses/by/4.0/)
(CC BY 4.0). When sharing the logo or an adaptation, credit FORCES (UFZ),
link to the license, and indicate any changes.


## Contact

- mHM Admins (E-mail: mhm-admin@ufz.de)
- Project Leader: Prof. Dr. Luis Samaniego (E-mail: luis.samaniego@ufz.de)
- Stephan Thober (E-mail: stephan.thober@ufz.de)
- Sebastian Müller (E-mail: sebastian.mueller@ufz.de)
- Supervisor: Prof. Dr. Sabine Attinger (E-mail: sabine.attinger@ufz.de)

> Department Computational Hydrosystems (CHS)<br/>
> Helmholtz Centre for Environmental Research - UFZ<br/>
> Permoserstr. 15<br/>
> 04318 Leipzig, Germany


## Redistribution

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

-  Redistributions of source code must retain the above
   copyright notice, this list of conditions, the following disclaimer
   and the modification conditions.
-  Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions, the following disclaimer and the
   modification conditions in the documentation and/or other materials
   provided with the distribution.
-  Neither the name of Helmholtz-Zentrum fuer Umweltforschung GmbH -
   UFZ, nor the names of its contributors may be used to endorse or
   promote products derived from this software without specific prior
   written permission.
-  Redistributions of source code are allowed for research purposes
   ONLY. For commercial applications you need to consult the contact
   persons of the Department Computational Hydrosystems (CHS)
   at the UFZ.


## Modification

If the software is modified to produce derivative works, such modified
software should be clearly marked, so as not to confuse it with the
version available from UFZ.

We request to include the following notice in any derivative work
based on FORCES. Please include the following lines at every location
of the derivative code where pieces of the original FORCES code
have been taken:

```fortran
!> \note The following lines have been obtained from the FORCES source (https://git.ufz.de/chs/forces)
!! - gitversion:        < Provide git version of the original source >
!! - origin:            < Provide the name of the original subroutine >
!! - lines:             < Provide from-to lines in the original subroutine >
!! - authors:           < Provide the complete list of original authors >
!! - modifications:     < Indicate in detail your contribution >
!! - date_modification: < Indicate the date of the modification >
!> \copyright (c) 2005 - today, CHS-Developers (CHS)
```

> **NOTE**
> Failure to provide this information in derivative works
> constitutes a breach of the FORCES Copyright.
> < .. > information need to be provided by any developer using
> the original code of FORCES.


## Breach of the Copyright

The following are the potential causes for the Breach of FORCES Copyright.

-   Deletion of the original copyright in the derived codes.
-   Improper citation of the used material in the derived codes.
    See the notice above.
-   Deletion of the original author's list and the development history
    (partially or in totality).
-   Changing any paragraph of the GNU licence provided.
-   Not inclusion of the GNU licence in the derived code.
-   Not citing the suggested papers in any written work that is based on
    the FORCES code or derived software.

If the derived FORCES code has breached the Copyright, the Copyright Holders
will request the repository provider (e.g., GitHub) to take down the
respective code following the corresponding guidelines. In the case of GitHub,
this is specified at

https://docs.github.com/en/site-policy/content-removal-policies/dmca-takedown-policy


## Disclaimer of Warranty

THERE IS NO WARRANTY FOR THIS SOFTWARE, TO THE EXTENT PERMITTED BY
APPLICABLE LAW. EXCEPT WHEN OTHERWISE STATED IN WRITING THE
HELMHOLTZ-ZENTRUM FUER UMWELTFORSCHUNG GMBH - UFZ AND CONTRIBUTORS
PROVIDE THIS SOFTWARE "AS IS" WITHOUT WARRANTY OF ANY KIND, EITHER
EXPRESSED OR IMPLIED, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE.
THE ENTIRE RISK AS TO THE QUALITY AND PERFORMANCE OF THE SOFTWARE IS
WITH YOU. SHOULD THE SOFTWARE PROVE DEFECTIVE, YOU ASSUME THE COST OF
ALL NECESSARY SERVICING, REPAIR OR CORRECTION.


## Limitation of Liability

IN NO EVENT UNLESS REQUIRED BY APPLICABLE LAW OR AGREED TO IN WRITING
WILL THE HELMHOLTZ-ZENTRUM FUER UMWELTFORSCHUNG GMBH - UFZ AND
CONTRIBUTORS OR ANY OTHER PARTY WHO MODIFIES AND/OR CONVEYS THE
SOFTWARE AS PERMITTED BY GNU GENERAL PUBLIC LICENSE, BE LIABLE FOR
DAMAGES, INCLUDING ANY GENERAL, SPECIAL, INCIDENTAL OR CONSEQUENTIAL
DAMAGES ARISING OUT OF THE USE OR INABILITY TO USE THE SOFTWARE
(INCLUDING BUT NOT LIMITED TO LOSS OF DATA, OR DATA BEING RENDERED
INACCURATE OR LOSSES SUSTAINED BY THE USER OR THIRD PARTIES OR A
FAILURE OF THE SOFTWARE TO OPERATE WITH ANY OTHER PROGRAMS),  EVEN IF
ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.


## Used and included libraries

See [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) for donor notices,
license texts and source provenance.

- `doxygen-awesome-css` (`doc/doxygen-awesome-css/`)
  - purpose: documentation formatting
  - sources: https://github.com/jothepro/doxygen-awesome-css
  - authors: jothepro
  - license: MIT License (included)

- `cmake-fortran-scripts` (`cmake/`)
  - purpose: cmake scripts
  - sources: https://git.ufz.de/chs/cmake-fortran-scripts
  - authors: CHS Developers
  - license: MIT License (included)

- `HPC-Fortran-module-loads` (`hpc-module-loads/`)
  - purpose: module load scripts
  - sources: https://git.ufz.de/chs/HPC-Fortran-module-loads
  - authors: CHS Developers
  - license: MIT License (included)

- `flogging` (`src/mo_logging.F90`, `include/logging.h`)
  - purpose: basis for the logging module
  - sources: https://github.com/DaanVanVugt/flogging
  - authors: Daan van Vugt
  - license: MIT License (included)

- `xoshiro256**` (`src/mo_rng.f90`)
  - purpose: basis for explicit-state pseudo-random number generation
  - sources: https://prng.di.unimi.it/xoshiro256starstar.c
  - authors: David Blackman, Sebastiano Vigna
  - license: CC0 1.0 public-domain dedication (included in source)

- [SplitMix64](https://prng.di.unimi.it/splitmix64.c) seeds the generator in
  `src/mo_rng.f90`. Sebastiano Vigna published the reference under a
  public-domain dedication with permission and warranty terms.

- `daglib` (`src/mo_dag.f90`)
  - purpose: A directed acyclic graph implementation.
  - sources: https://github.com/jacobwilliams/daglib
  - authors: Jacob Williams
  - license: BSD 3-Clause License (included)

- `flist` (`src/mo_list.f90`)
  - purpose: A generic list implementation.
  - sources: https://github.com/jacobwilliams/flist
  - authors: Jacob Williams
  - license: BSD 3-Clause License (included)

- `jams-fortran`
  - purpose: FORCES is a minimal fork of the jams-fortran library that was formerly developed at the CHS department
  - sources: https://github.com/mcuntz/jams_fortran
  - authors: Matthias Cuntz, Juliane Mai, Stephan Thober
  - license: MIT License

- [Fortran stdlib](https://github.com/fortran-lang/stdlib) supplies MIT-licensed
  code used in `src/mo_io.f90` and `src/common.fypp`.

- [PNPOLY](https://wrfranklin.org/Research/Short_Notes/pnpoly.html) by
  W. Randolph Franklin is used by `inpoly` in `src/mo_poly.fypp` and `src/mo_poly.f90`
  under Franklin's published terms.

- [t-digest](https://github.com/tdunning/t-digest) by Ted Dunning and contributors
  provides the Apache-2.0 merging reference adapted in `src/mo_tdigest.F90`.

- [nml-tools](https://github.com/MuellerSeb/nml-tools) by Sebastian Müller
  provides MIT-licensed code adapted in `src/mo_nml.f90`.

- `src/mo_opt_functions.f90` implements standard optimization test functions.
  The routine documentation cites the literature and the donor notices record
  implementation credits and license terms.

- Michel Olagnon's ORDERPACK 2.0 provides routines in `src/mo_orderpack.f90`.
  The QuickBeam guide describes the upstream library as public-domain Fortran utilities.

- `src/mo_sce.F90` implements the SCE-UA algorithm described by
  [Duan, Sorooshian and Gupta (1992)](https://doi.org/10.1029/91WR02985).

- The simplex search in `src/mo_nelmin.f90` follows R. O'Neill's ASA047.
  [John Burkardt's MIT-licensed Fortran 77 listing](https://people.sc.fsu.edu/~jburkardt/f77_src/asa047/asa047.f)

Note: FORCES includes an independent NetCDF wrapper built on `netcdf-c`. It preserves parts of the familiar
`nf90`-style behavior associated with Unidata's `netcdf-fortran`, but does not bundle, link against, or depend on
`netcdf-fortran`.
