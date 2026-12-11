!> \file    04_utils/02_strings.f90
!> \copydoc string_values
!> \sa \ref 04_utils/02_strings.f90 "Full example with source code"

!> \example 04_utils/02_strings.f90
!> \details \copydoc string_values

!> \brief Store variable-length labels and convert text to integers.
!> \details Creates labels and numeric text in memory and prints each label and its
!! converted value to standard output. It requires the FORCES library and no input files.
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
program string_values
  use mo_forces_message, only: error_message
  use mo_kind, only: i4
  use mo_string, only: string, STRING_OK

  implicit none

  type(string) :: labels(2), fields(2)
  integer(i4) :: ids(2)
  integer :: stat(2), i
  character(80) :: errmsg(2)

  labels = [string('most frequent'), string('rare')]
  fields = [string('0042'), string('7')]
  call fields%get(ids, stat=stat, errmsg=errmsg)
  do i = 1, size(labels)
    if (stat(i) /= STRING_OK) call error_message(labels(i)%str(), ': ', trim(errmsg(i)))
    write(*, '(dt,1x,i0)') labels(i), ids(i)
  end do
end program string_values
