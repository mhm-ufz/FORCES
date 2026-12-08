!> \file mo_string_conversion.f90
!> \copydoc mo_string_conversion

!> \brief Checked conversions between default character and intrinsic scalar values.
!> \details These subroutines always return a status and use optional caller-owned diagnostic buffers.
!! Parsing ignores surrounding ASCII spaces and tabs. Integer and real inputs use decimal syntax.
!! Real conversions use nearest rounding and accept finite values only. A nonzero
!! input rounded to zero yields a range error. Subnormals are retained when supported
!! under the caller's underflow mode.
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_core
module mo_string_conversion
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: ieee_exceptions, only: ieee_all, ieee_get_flag, ieee_get_halting_mode, ieee_set_flag, &
    ieee_set_halting_mode, ieee_support_flag, ieee_support_halting
  use mo_kind, only: i1, i2, i4, i8, sp, dp, lgt
  use mo_string_utils, only: tolower

  implicit none
  private

  integer, parameter, public :: STRING_OK = 0         !< Conversion succeeded.
  integer, parameter, public :: STRING_ERR_SYNTAX = 1 !< Input does not match the target grammar.
  integer, parameter, public :: STRING_ERR_RANGE = 2  !< Value is outside the supported numeric or calendar range.
  integer, parameter, public :: STRING_ERR_FORMAT = 3 !< An internal formatting operation failed.
  integer, parameter, public :: STRING_ERR_ALLOC = 4  !< An explicit result allocation failed.

  character(*), parameter :: ascii_space = ' ' // achar(9)
  character(*), parameter :: digits = '0123456789'

  !> \class real_exception_state
  !> \brief Per-call snapshot of the supported IEEE exceptions.
  type :: real_exception_state
    logical :: raised(size(ieee_all)) !< Exception flags on entry.
    logical :: halting(size(ieee_all)) !< Modes that had halting enabled on entry.
  end type real_exception_state

  public :: parse_value, format_value, copy_text, ascii_token_bounds, string_status_message

  !> \brief Parse a complete token into the requested type and kind.
  interface parse_value
    module procedure parse_value_i1
    module procedure parse_value_i2
    module procedure parse_value_i4
    module procedure parse_value_i8
    module procedure parse_value_sp
    module procedure parse_value_dp
    module procedure parse_value_lgt
  end interface parse_value

  !> \brief Format a scalar value as an exact-length character allocation.
  interface format_value
    module procedure format_value_i1
    module procedure format_value_i2
    module procedure format_value_i4
    module procedure format_value_i8
    module procedure format_value_sp
    module procedure format_value_dp
    module procedure format_value_lgt
  end interface format_value

contains

  !> \brief Return the diagnostic associated with a conversion status.
  pure function string_status_message(stat) result(message)
    integer, intent(in) :: stat !< Conversion status.
    character(48) :: message

    select case (stat)
    case (STRING_OK)
      message = ''
    case (STRING_ERR_SYNTAX)
      message = 'invalid syntax'
    case (STRING_ERR_RANGE)
      message = 'value out of range'
    case (STRING_ERR_FORMAT)
      message = 'formatting failed'
    case (STRING_ERR_ALLOC)
      message = 'text allocation failed'
    case default
      message = 'unknown conversion error'
    end select
  end function string_status_message

  !> \brief Locate the first and last characters beyond surrounding ASCII spaces and tabs.
  pure subroutine ascii_token_bounds(text, first, last)
    character(*), intent(in) :: text !< Input character sequence.
    integer, intent(out) :: first !< First token position, or 1 for an empty token.
    integer, intent(out) :: last !< Last token position, or 0 for an empty token.

    first = verify(text, ascii_space)
    last = verify(text, ascii_space, back=.true.)
    if (first == 0) first = 1
  end subroutine ascii_token_bounds

  !> \brief Copy characters into a checked exact-length allocation, including empty text.
  pure subroutine copy_text(text, value, stat)
    character(*), intent(in) :: text !< Characters to copy.
    character(:), allocatable, intent(out) :: value !< Allocated copy on success, unallocated on failure.
    integer, intent(out) :: stat !< Conversion status.
    integer :: alloc_stat

    allocate(character(len(text)) :: value, stat=alloc_stat)
    stat = STRING_ERR_ALLOC
    if (alloc_stat /= 0) return
    value(:) = text
    stat = STRING_OK
  end subroutine copy_text

  !> \brief Return the first position after an optional leading sign.
  pure integer function skip_sign(text, first) result(next)
    character(*), intent(in) :: text !< Token being inspected.
    integer, intent(in) :: first !< Starting position.

    next = first
    if (first > len(text)) return
    if (text(first:first) == '+' .or. text(first:first) == '-') next = first + 1
  end function skip_sign

  !> \brief Return the first position after a consecutive run of decimal digits.
  pure integer function skip_digits(text, first) result(next)
    character(*), intent(in) :: text !< Token being inspected.
    integer, intent(in) :: first !< Starting position.

    next = first
    do while (next <= len(text))
      if (index(digits, text(next:next)) == 0) exit
      next = next + 1
    end do
  end function skip_digits

  !> \brief Check a real token and report whether its significand contains a nonzero digit.
  pure subroutine real_syntax(text, valid, nonzero)
    character(*), intent(in) :: text !< Token with surrounding whitespace removed.
    logical, intent(out) :: valid !< Whether the entire token matches decimal real syntax.
    logical, intent(out) :: nonzero !< Whether the significand represents a nonzero magnitude.
    integer :: first, point, next, exponent
    logical :: has_digit

    valid = .false.
    nonzero = .false.
    first = skip_sign(text, 1)
    next = skip_digits(text, first)
    has_digit = next > first
    if (next <= len(text)) then
      if (text(next:next) == '.') then
        point = next
        next = skip_digits(text, point + 1)
        has_digit = has_digit .or. next > point + 1
      end if
    end if
    if (.not. has_digit) return
    nonzero = scan(text(first:next-1), '123456789') /= 0
    if (next <= len(text)) then
      if (index('eEdD', text(next:next)) == 0) return
      exponent = skip_sign(text, next + 1)
      next = skip_digits(text, exponent)
      if (next == exponent) return
    end if
    valid = next > len(text)
  end subroutine real_syntax

  !> \brief Parse one i1 value with a mandatory conversion status.
  pure elemental subroutine parse_value_i1(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    integer(i1), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last
    integer :: start, next, io_stat

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    start = skip_sign(text(:last), first)
    next = skip_digits(text(:last), start)
    if (next > start .and. next > last) then
      read(text(first:last), *, iostat=io_stat) value
      stat = STRING_ERR_RANGE
      if (io_stat == 0) stat = STRING_OK
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_i1

  !> \brief Format one i1 value with a mandatory conversion status.
  pure subroutine format_value_i1(value, text, stat, errmsg)
    integer(i1), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(32) :: scratch
    integer :: io_stat

    write(scratch, '(i0)', iostat=io_stat) value
    stat = STRING_ERR_FORMAT
    if (io_stat == 0) call copy_text(trim(scratch), text, stat)
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_i1

  !> \brief Parse one i2 value with a mandatory conversion status.
  pure elemental subroutine parse_value_i2(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    integer(i2), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last
    integer :: start, next, io_stat

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    start = skip_sign(text(:last), first)
    next = skip_digits(text(:last), start)
    if (next > start .and. next > last) then
      read(text(first:last), *, iostat=io_stat) value
      stat = STRING_ERR_RANGE
      if (io_stat == 0) stat = STRING_OK
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_i2

  !> \brief Format one i2 value with a mandatory conversion status.
  pure subroutine format_value_i2(value, text, stat, errmsg)
    integer(i2), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(32) :: scratch
    integer :: io_stat

    write(scratch, '(i0)', iostat=io_stat) value
    stat = STRING_ERR_FORMAT
    if (io_stat == 0) call copy_text(trim(scratch), text, stat)
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_i2

  !> \brief Parse one i4 value with a mandatory conversion status.
  pure elemental subroutine parse_value_i4(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    integer(i4), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last
    integer :: start, next, io_stat

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    start = skip_sign(text(:last), first)
    next = skip_digits(text(:last), start)
    if (next > start .and. next > last) then
      read(text(first:last), *, iostat=io_stat) value
      stat = STRING_ERR_RANGE
      if (io_stat == 0) stat = STRING_OK
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_i4

  !> \brief Format one i4 value with a mandatory conversion status.
  pure subroutine format_value_i4(value, text, stat, errmsg)
    integer(i4), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(32) :: scratch
    integer :: io_stat

    write(scratch, '(i0)', iostat=io_stat) value
    stat = STRING_ERR_FORMAT
    if (io_stat == 0) call copy_text(trim(scratch), text, stat)
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_i4

  !> \brief Parse one i8 value with a mandatory conversion status.
  pure elemental subroutine parse_value_i8(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    integer(i8), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last
    integer :: start, next, io_stat

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    start = skip_sign(text(:last), first)
    next = skip_digits(text(:last), start)
    if (next > start .and. next > last) then
      read(text(first:last), *, iostat=io_stat) value
      stat = STRING_ERR_RANGE
      if (io_stat == 0) stat = STRING_OK
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_i8

  !> \brief Format one i8 value with a mandatory conversion status.
  pure subroutine format_value_i8(value, text, stat, errmsg)
    integer(i8), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(32) :: scratch
    integer :: io_stat

    write(scratch, '(i0)', iostat=io_stat) value
    stat = STRING_ERR_FORMAT
    if (io_stat == 0) call copy_text(trim(scratch), text, stat)
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_i8

  !> \brief Parse one sp value with a mandatory conversion status.
  pure elemental subroutine parse_value_sp(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    real(sp), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last
    integer :: start, io_stat, flag
    logical :: valid, nonzero
    type(real_exception_state) :: state

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    call real_syntax(text(first:last), valid, nonzero)
    if (valid) then
      if (nonzero) then
        ! Change halting modes in the I/O procedure itself. A procedure's modes are restored on return.
        state%raised = .false.
        state%halting = .false.
        do flag = 1, size(ieee_all)
          if (ieee_support_flag(ieee_all(flag))) call ieee_get_flag(ieee_all(flag), state%raised(flag))
          if (ieee_support_halting(ieee_all(flag))) then
            call ieee_get_halting_mode(ieee_all(flag), state%halting(flag))
            if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .false.)
          end if
        end do
        read(text(first:last), *, iostat=io_stat, decimal='point', round='nearest') value
        stat = STRING_ERR_RANGE
        if (io_stat == 0) then
          if (ieee_is_finite(value)) then
            if (value /= 0.0_sp) stat = STRING_OK
          end if
        end if
        ! Restore caller flags before re-enabling any caller traps.
        do flag = 1, size(ieee_all)
          if (ieee_support_flag(ieee_all(flag))) call ieee_set_flag(ieee_all(flag), state%raised(flag))
        end do
        do flag = 1, size(ieee_all)
          if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .true.)
        end do
      else
        ! A zero significand stays zero even if the exponent is outside the runtime's integer range.
        value = 0.0_sp
        if (text(first:first) == '-') value = -0.0_sp
        stat = STRING_OK
      end if
    else
      start = skip_sign(text(:last), first)
      select case (tolower(text(start:last)))
      case ('nan', 'inf', 'infinity')
        stat = STRING_ERR_RANGE
      end select
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_sp

  !> \brief Format one sp value with a mandatory conversion status.
  pure subroutine format_value_sp(value, text, stat, errmsg)
    real(sp), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(32) :: scratch
    integer :: io_stat
    integer :: flag
    type(real_exception_state) :: state

    ! Change halting modes in the I/O procedure itself. A procedure's modes are restored on return.
    state%raised = .false.
    state%halting = .false.
    do flag = 1, size(ieee_all)
      if (ieee_support_flag(ieee_all(flag))) call ieee_get_flag(ieee_all(flag), state%raised(flag))
      if (ieee_support_halting(ieee_all(flag))) then
        call ieee_get_halting_mode(ieee_all(flag), state%halting(flag))
        if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .false.)
      end if
    end do
    stat = STRING_ERR_RANGE
    if (ieee_is_finite(value)) then
      write(scratch, '(es16.8e2)', iostat=io_stat, decimal='point', round='nearest') value
      stat = STRING_ERR_FORMAT
      if (io_stat == 0) then
        if (index(scratch, '*') == 0) call copy_text(trim(adjustl(scratch)), text, stat)
      end if
    end if
    ! Restore caller flags before re-enabling any caller traps.
    do flag = 1, size(ieee_all)
      if (ieee_support_flag(ieee_all(flag))) call ieee_set_flag(ieee_all(flag), state%raised(flag))
    end do
    do flag = 1, size(ieee_all)
      if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .true.)
    end do
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_sp

  !> \brief Parse one dp value with a mandatory conversion status.
  pure elemental subroutine parse_value_dp(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    real(dp), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last
    integer :: start, io_stat, flag
    logical :: valid, nonzero
    type(real_exception_state) :: state

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    call real_syntax(text(first:last), valid, nonzero)
    if (valid) then
      if (nonzero) then
        ! Change halting modes in the I/O procedure itself. A procedure's modes are restored on return.
        state%raised = .false.
        state%halting = .false.
        do flag = 1, size(ieee_all)
          if (ieee_support_flag(ieee_all(flag))) call ieee_get_flag(ieee_all(flag), state%raised(flag))
          if (ieee_support_halting(ieee_all(flag))) then
            call ieee_get_halting_mode(ieee_all(flag), state%halting(flag))
            if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .false.)
          end if
        end do
        read(text(first:last), *, iostat=io_stat, decimal='point', round='nearest') value
        stat = STRING_ERR_RANGE
        if (io_stat == 0) then
          if (ieee_is_finite(value)) then
            if (value /= 0.0_dp) stat = STRING_OK
          end if
        end if
        ! Restore caller flags before re-enabling any caller traps.
        do flag = 1, size(ieee_all)
          if (ieee_support_flag(ieee_all(flag))) call ieee_set_flag(ieee_all(flag), state%raised(flag))
        end do
        do flag = 1, size(ieee_all)
          if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .true.)
        end do
      else
        ! A zero significand stays zero even if the exponent is outside the runtime's integer range.
        value = 0.0_dp
        if (text(first:first) == '-') value = -0.0_dp
        stat = STRING_OK
      end if
    else
      start = skip_sign(text(:last), first)
      select case (tolower(text(start:last)))
      case ('nan', 'inf', 'infinity')
        stat = STRING_ERR_RANGE
      end select
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_dp

  !> \brief Format one dp value with a mandatory conversion status.
  pure subroutine format_value_dp(value, text, stat, errmsg)
    real(dp), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(32) :: scratch
    integer :: io_stat
    integer :: flag
    type(real_exception_state) :: state

    ! Change halting modes in the I/O procedure itself. A procedure's modes are restored on return.
    state%raised = .false.
    state%halting = .false.
    do flag = 1, size(ieee_all)
      if (ieee_support_flag(ieee_all(flag))) call ieee_get_flag(ieee_all(flag), state%raised(flag))
      if (ieee_support_halting(ieee_all(flag))) then
        call ieee_get_halting_mode(ieee_all(flag), state%halting(flag))
        if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .false.)
      end if
    end do
    stat = STRING_ERR_RANGE
    if (ieee_is_finite(value)) then
      write(scratch, '(es24.16e3)', iostat=io_stat, decimal='point', round='nearest') value
      stat = STRING_ERR_FORMAT
      if (io_stat == 0) then
        if (index(scratch, '*') == 0) call copy_text(trim(adjustl(scratch)), text, stat)
      end if
    end if
    ! Restore caller flags before re-enabling any caller traps.
    do flag = 1, size(ieee_all)
      if (ieee_support_flag(ieee_all(flag))) call ieee_set_flag(ieee_all(flag), state%raised(flag))
    end do
    do flag = 1, size(ieee_all)
      if (state%halting(flag)) call ieee_set_halting_mode(ieee_all(flag), .true.)
    end do
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_dp

  !> \brief Parse one lgt value with a mandatory conversion status.
  pure elemental subroutine parse_value_lgt(text, value, stat, errmsg)
    character(*), intent(in) :: text !< Input character sequence.
    logical(lgt), intent(out) :: value !< Parsed value, usable on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: first, last

    call ascii_token_bounds(text, first, last)
    stat = STRING_ERR_SYNTAX
    select case (tolower(text(first:last)))
    case ('true', '.true.')
      value = .true._lgt
      stat = STRING_OK
    case ('false', '.false.')
      value = .false._lgt
      stat = STRING_OK
    end select
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine parse_value_lgt

  !> \brief Format one lgt value with a mandatory conversion status.
  pure subroutine format_value_lgt(value, text, stat, errmsg)
    logical(lgt), intent(in) :: value !< Value to format.
    character(:), allocatable, intent(out) :: text !< Exact-length result on success.
    integer, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.

    if (value) then
      call copy_text('true', text, stat)
    else
      call copy_text('false', text, stat)
    end if
    if (present(errmsg)) errmsg = string_status_message(stat)
  end subroutine format_value_lgt

end module mo_string_conversion
