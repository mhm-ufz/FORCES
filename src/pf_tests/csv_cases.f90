program csv_cases
  use mo_csv, only: csv_table, CSV_ERR_HEADER
  use mo_kind, only: i4

  implicit none
  character(*), parameter :: example = 'examples/04_utils/data/soil.csv'
  type(csv_table) :: table
  character(200) :: errmsg
  character(7) :: mode
  integer(i4) :: number, numbers(2)
  integer :: stat

  call get_command_argument(1, value=mode, status=stat)
  if (stat /= 0) stop 2
  call table%read(example)
  select case (mode)
  case ('fatal')
    number = table%col_index('missing')
    stop 2
  case ('recover')
    numbers = table%col_index(['clay   ', 'missing'], errmsg=errmsg)
    if (any(numbers /= -1_i4) .or. len_trim(errmsg) == 0) stop 2
    number = table%col_index('missing', stat=stat)
    if (number /= -1_i4 .or. stat /= CSV_ERR_HEADER) stop 2
  case default
    stop 2
  end select
end program csv_cases
