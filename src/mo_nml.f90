!> \file mo_nml.f90
!> \copybrief mo_nml

!> \brief Open, close and position namelist files.
!> \details The file search uses the formatted record scan from nml-tools.
!! It supports caller-supplied units and can start at the current file position.
!> \changelog
!! - Jan 2011, Matthias Cuntz adapted the original ECHAM5 code for gfortran and i4.
!!   Original ECHAM5 code by L. Kornblueh, MPI-MET, Hamburg, March 2001.
!! - Dec 2011, the histories of open_nml, close_nml and position_nml credit
!!   Matthias Cuntz for their ECHAM5 adaptations.
!! - Jan 2013, Matthias Cuntz added an explicit unit for close_nml and reordered
!!   the first and status arguments of position_nml.
!! - Nov 2013, Luis Samaniego updated the comparison syntax in open_nml.
!! - Dec 2026, replaced the former ECHAM5 implementation using nml-tools
!!   (https://github.com/MuellerSeb/nml-tools) as the reference.
!> \authors Matthias Cuntz
!> \date Jan 2011
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!! See the \ref third_party_notices "nml-tools MIT notice" for the adapted code.
!> \ingroup f_io
module mo_nml

  ! Upstream notice for nml-tools.
  ! MIT License
  !
  ! Copyright (c) 2026 Sebastian Müller
  !
  ! Permission is hereby granted, free of charge, to any person obtaining a copy
  ! of this software and associated documentation files (the "Software"), to deal
  ! in the Software without restriction, including without limitation the rights
  ! to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
  ! copies of the Software, and to permit persons to whom the Software is
  ! furnished to do so, subject to the following conditions:
  !
  ! The above copyright notice and this permission notice shall be included in all
  ! copies or substantial portions of the Software.
  !
  ! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  ! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  ! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
  ! AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  ! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
  ! OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
  ! SOFTWARE.

  use, intrinsic :: iso_fortran_env, only: iostat_end
  use mo_forces_message, only: error_message, message
  use mo_kind, only: i4
  use mo_string_utils, only: tolower

  implicit none
  private
  public :: open_nml, close_nml, position_nml, nunitnml
  public :: POSITIONED, MISSING, LENGTH_ERROR, READ_ERROR

  integer(i4), parameter :: POSITIONED = 0_i4 !< Positioned at the named group.
  integer(i4), parameter :: MISSING = 1_i4 !< The named group was not found.
  integer(i4), parameter :: LENGTH_ERROR = 2_i4 !< The requested group name exceeds the supported length.
  integer(i4), parameter :: READ_ERROR = 3_i4 !< The file could not be read or repositioned.
  integer, parameter :: max_name_length = 256
  integer, parameter :: record_prefix_length = 1024
  character(len=*), parameter :: blanks = ' ' // achar(9)
  character(len=*), parameter :: name_chars = 'abcdefghijklmnopqrstuvwxyz0123456789_'

  !> Default unit remembered by open_nml and reset by close_nml without an explicit unit.
  integer, save :: nunitnml = -1

contains

  !> \brief Open a namelist file on the caller's unit and remember that unit as the default.
  subroutine open_nml(file, unit, quiet)
    character(len=*), intent(in) :: file !< Namelist file path.
    integer, intent(in) :: unit !< Caller-supplied Fortran unit.
    logical, optional, intent(in) :: quiet !< Suppress the opening message if true. Defaults to false.

    integer :: io_status
    logical :: suppress_message

    suppress_message = .false.
    if (present(quiet)) suppress_message = quiet
    if (.not. suppress_message) call message('    This is namelist ', trim(file))

    open(unit=unit, file=file, iostat=io_status, status='old', action='read', delim='apostrophe')
    if (io_status /= 0) call error_message('OPEN_NML: Could not open namelist file ', trim(file))
    nunitnml = unit
  end subroutine open_nml

  !> \brief Close the specified unit or close and forget the default unit.
  subroutine close_nml(unit)
    integer, optional, intent(in) :: unit !< Fortran unit to close. When absent, uses nunitnml.

    integer :: close_unit, io_status

    close_unit = nunitnml
    if (present(unit)) close_unit = unit
    if (close_unit < 0) call error_message('CLOSE_NML: No namelist file opened.')

    close(unit=close_unit, iostat=io_status)
    if (io_status /= 0) call error_message('CLOSE_NML: Could not close namelist file.')
    if (.not. present(unit)) nunitnml = -1
  end subroutine close_nml

  !> \brief Leave the matching namelist group ready for the next read.
  !! The group header, including the character following the name, must fit in
  !! the first 1024 characters of the record. Values may extend beyond that prefix.
  !! A missing group returns MISSING when status is supplied and raises an error otherwise.
  !! Invalid lengths and I/O failures raise an error.
  subroutine position_nml(name, unit, status, first)
    character(len=*), intent(in) :: name !< Case-insensitive group name, without the leading ampersand.
    integer, optional, intent(in) :: unit !< Fortran unit to search. When absent, uses nunitnml.
    integer(i4), optional, intent(out) :: status !< POSITIONED, MISSING, LENGTH_ERROR, or READ_ERROR.
    logical, optional, intent(in) :: first !< Rewind before searching if true. Defaults to true.

    integer :: search_unit, io_status, start, after_name
    logical :: from_start
    character(len=record_prefix_length) :: record
    character(len=:), allocatable :: group

    if (len_trim(name) > max_name_length) then
      if (present(status)) status = LENGTH_ERROR
      call error_message('POSITION_NML: namelist /', trim(name), '/ LENGTH_ERROR')
      return
    end if

    search_unit = nunitnml
    if (present(unit)) search_unit = unit
    from_start = .true.
    if (present(first)) from_start = first
    io_status = 0
    if (from_start) rewind(unit=search_unit, iostat=io_status)

    group = '&' // tolower(name)
    if (io_status == 0) then
      do
        read(search_unit, '(a)', pad='yes', iostat=io_status) record
        if (io_status /= 0) exit

        start = verify(record, blanks)
        if (start == 0) cycle
        after_name = start + len(group)
        if (after_name > len(record)) cycle
        if (tolower(record(start:after_name-1)) /= group) cycle
        if (scan(tolower(record(after_name:after_name)), name_chars) /= 0) cycle

        backspace(unit=search_unit, iostat=io_status)
        if (io_status /= 0) exit
        if (present(status)) status = POSITIONED
        return
      end do
    end if

    if (io_status == iostat_end) then
      if (present(status)) then
        status = MISSING
        return
      end if
      call error_message('POSITION_NML: namelist /', trim(name), '/ MISSING')
    else
      if (present(status)) status = READ_ERROR
      call error_message('POSITION_NML: namelist /', trim(name), '/ READ_ERROR')
    end if
  end subroutine position_nml

end module mo_nml
