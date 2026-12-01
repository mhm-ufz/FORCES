!> \file mo_kind.F90
!> \copybrief mo_kind

!> \brief Define number representations
!> \details This module declares the desired ranges and precisions of the number representations,
!! such as single precision or double precision, 32-bit or 64-bit integer, etc.
!! The mold parameters provide typed exemplars for kind-specific generic interfaces.
!> \copyright GNU Lesser General Public License http://www.gnu.org/licenses/
!> \changelog
!> - Sebastian Mueller, Jan 2022
!!   - added option for ISO_FORTRAN ENV
!!   - added quad precision for real and complex
!> \authors Juliane Mai, Matthias Cuntz
!> \date 2011-2014
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_core
MODULE mo_kind

#ifdef FORCES_WITH_ISO_FORTRAN_ENV
  use, intrinsic :: iso_fortran_env, only: &
    int8, int16, int32, int64, real32, real64
#else
  use, intrinsic :: iso_c_binding,   only: &
    int8    => c_int8_t, &
    int16   => c_short, &     ! c_int16_t
    int32   => c_int, &       ! c_int32_t
    int64   => c_long_long, & ! c_int64_t
    real32  => c_float, &
    real64  => c_double
#endif

  IMPLICIT NONE

  !> 1 Byte Integer Kind
  INTEGER, PARAMETER :: i1  = int8
  !> 2 Byte Integer Kind
  INTEGER, PARAMETER :: i2  = int16
  !> 4 Byte Integer Kind
  INTEGER, PARAMETER :: i4  = int32
  !> 8 Byte Integer Kind
  INTEGER, PARAMETER :: i8  = int64
  !> Single Precision Real Kind
  INTEGER, PARAMETER :: sp  = real32
  !> Double Precision Real Kind
  INTEGER, PARAMETER :: dp  = real64
  !> Single Precision Complex Kind
  INTEGER, PARAMETER :: spc = real32
  !> Double Precision Complex Kind
  INTEGER, PARAMETER :: dpc = real64
  !> Logical Kind
  INTEGER, PARAMETER :: lgt = KIND(.true.)

  integer(i1), parameter :: mold_i1 = 0_i1 !< 8-bit integer type selector
  integer(i2), parameter :: mold_i2 = 0_i2 !< 16-bit integer type selector
  integer(i4), parameter :: mold_i4 = 0_i4 !< 32-bit integer type selector
  integer(i8), parameter :: mold_i8 = 0_i8 !< 64-bit integer type selector
  real(sp), parameter :: mold_sp = 0.0_sp !< Single-precision real type selector
  real(dp), parameter :: mold_dp = 0.0_dp !< Double-precision real type selector
  complex(spc), parameter :: mold_spc = (0.0_sp, 0.0_sp) !< Single-precision complex type selector
  complex(dpc), parameter :: mold_dpc = (0.0_dp, 0.0_dp) !< Double-precision complex type selector
  logical(lgt), parameter :: mold_lgt = .false._lgt !< Logical type selector
  character(0), parameter :: mold_char = '' !< Default character type selector

END MODULE mo_kind
