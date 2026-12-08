program string_cases
  use mo_kind, only: dp
  use mo_string, only: string

  implicit none

  character(32) :: which, errmsg
  type(string) :: text
  real(dp) :: value

  call get_command_argument(1, which)
  text = 'invalid'
  select case (which)
  case ('string-fatal-get')
    call text%get(value)
    stop 2
  case ('string-recover-get')
    call text%get(value, errmsg=errmsg)
    if (errmsg /= 'invalid syntax') stop 2
  case default
    stop 2
  end select
end program string_cases
