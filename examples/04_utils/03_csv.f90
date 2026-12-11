!> \file 04_utils/03_csv.f90
!> \copydoc csv_soil_columns
!> \sa \ref 04_utils/03_csv.f90 "Full example with source code"

!> \example 04_utils/03_csv.f90
!> \details \copydoc csv_soil_columns

!> \brief Read typed columns from a CSV lookup table.
!> \details Run from the repository root. Reads examples/04_utils/data/soil.csv
!! and prints the soil IDs and the clay and sand percentages to standard output.
!! Requires the FORCES library.
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
program csv_soil_columns
  use mo_csv, only: csv_table
  use mo_forces_message, only: error_message
  use mo_kind, only: i4, dp
  use mo_string, only: STRING_OK

  implicit none

  type(csv_table) :: soil
  integer(i4), allocatable :: ids(:)
  real(dp), allocatable :: percentages(:, :)
  integer, allocatable :: field_stat(:, :)
  integer(i4) :: id_col, cols(2), row

  ! Read the first record as the header, then look up the columns by name.
  call soil%read('examples/04_utils/data/soil.csv')
  id_col = soil%col_index('soil_id')
  cols = soil%col_index(['clay', 'sand'])

  ! Match the result and status arrays to the shapes of the selected slices.
  allocate(ids(soil%nrows()))
  allocate(percentages(soil%nrows(), size(cols)))
  allocate(field_stat(soil%nrows(), size(cols)))

  ! A scalar column index selects a vector. The two column indices in cols select a matrix.
  ! The elemental string getter converts each field and returns a status per percentage.
  call soil%data(:, id_col)%get(ids)
  call soil%data(:, cols)%get(percentages, stat=field_stat)
  if (any(field_stat /= STRING_OK)) call error_message('Invalid clay or sand percentage in soil.csv')

  write(*, '(a)') 'Soil ID   Clay (%)   Sand (%)'
  do row = 1_i4, soil%nrows()
    write(*, '(i7,2(1x,f10.2))') ids(row), percentages(row, :)
  end do
end program csv_soil_columns
