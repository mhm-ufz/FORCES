!> \file mo_string.f90
!> \copybrief mo_string

!> \brief Variable-length strings with value semantics and checked typed conversions.
!> \details A default-declared or cleared string has length zero. Character content is
!! preserved exactly, and lengths and positions refer to default character elements.
!! Intrinsic assignment between strings copies their values with independent storage.
!! Character construction, operators, and most bindings apply element by element to arrays.
!! The scalar `%str()` function returns an exact copy as allocatable default character.
!! Typed conversion supports integers, single- and double-precision reals, logicals,
!! and FORCES `puredate`, `puretime`, and `datetime` values. Real and logical conversion follows mo_string_conversion.
!! Enabled floating-point traps can interrupt real conversions before they return a status.
!! Use `write(unit, '(DT)') value` to write the exact text. List-directed output
!! uses character formatting. Namelist output and DT options report an I/O error.
!! \par Public re-exports
!! - \ref mo_string_conversion::string_ok "STRING_OK"
!! - \ref mo_string_conversion::string_err_syntax "STRING_ERR_SYNTAX"
!! - \ref mo_string_conversion::string_err_range "STRING_ERR_RANGE"
!! - \ref mo_string_conversion::string_err_format "STRING_ERR_FORMAT"
!! - \ref mo_string_conversion::string_err_alloc "STRING_ERR_ALLOC"
!! \par Example
!! \ref 04_utils/02_strings.f90 "Store variable-length labels and convert text to integers"
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_core
module mo_string
  use mo_datetime, only: puredate, puretime, datetime, date_is_valid, time_is_valid, datetime_is_valid, &
    parse_date, parse_time, parse_datetime
  use mo_forces_message, only: error_message
  use mo_kind, only: i1, i2, i4, i8, sp, dp, lgt
  use mo_string_conversion, only: copy_text, format_value, parse_value, string_status_message, &
    STRING_OK, STRING_ERR_SYNTAX, STRING_ERR_RANGE, STRING_ERR_FORMAT, STRING_ERR_ALLOC
  use mo_string_utils, only: tolower, toupper

  implicit none
  private

  public :: string, STRING_OK, STRING_ERR_SYNTAX, STRING_ERR_RANGE, STRING_ERR_FORMAT, STRING_ERR_ALLOC

  !> \brief Owns an exact-length character value.
  !> \details Checked typed getters and setters accept optional stat and errmsg outputs.
  !! Either output enables recovery. On success stat is zero and errmsg is blank.
  !! On failure with both outputs omitted, the FORCES error handler terminates execution.
  !! A diagnostic buffer is supplied by the caller and is blank-padded or truncated
  !! by character assignment. An allocatable actual buffer must already be allocated.
  !! For an elemental array call every supplied output conforms to the input shape.
  type :: string
    private
    character(:), allocatable :: raw !< Owned text. An unallocated component represents empty text.
  contains
    procedure, public :: str => string_str
    procedure, public :: len => string_len
    procedure, public :: len_trim => string_len_trim
    procedure, public :: is_empty => string_is_empty
    procedure, public :: clear => string_clear
    procedure, public :: move_from => string_move_from
    procedure, public :: move_to => string_move_to
    procedure, public :: trim => string_trim
    procedure, public :: adjustl => string_adjustl
    procedure, public :: adjustr => string_adjustr
    procedure, public :: to_lower => string_to_lower
    procedure, public :: to_upper => string_to_upper
    procedure, public :: substring => string_substring

    procedure, private :: string_get_char, string_set_char
    procedure, private :: string_get_i1, string_set_i1
    procedure, private :: string_get_i2, string_set_i2
    procedure, private :: string_get_i4, string_set_i4
    procedure, private :: string_get_i8, string_set_i8
    procedure, private :: string_get_sp, string_set_sp
    procedure, private :: string_get_dp, string_set_dp
    procedure, private :: string_get_lgt, string_set_lgt
    procedure, private :: string_get_puredate, string_set_puredate
    procedure, private :: string_get_puretime, string_set_puretime
    procedure, private :: string_get_datetime, string_set_datetime
    !> \brief Copy the exact text or convert it to the type and kind of the supplied result.
    generic, public :: get => string_get_char, string_get_i1, string_get_i2, string_get_i4, string_get_i8, &
      string_get_sp, string_get_dp, string_get_lgt, string_get_puredate, string_get_puretime, string_get_datetime
    !> \brief Replace the text with exact character input or the formatted value of a typed input.
    generic, public :: set => string_set_char, string_set_i1, string_set_i2, string_set_i4, string_set_i8, &
      string_set_sp, string_set_dp, string_set_lgt, string_set_puredate, string_set_puretime, string_set_datetime
    !> \brief Assign exact default-character text to a string.
    generic, public :: assignment(=) => string_set_char

    procedure, private :: string_write_formatted
    !> \brief Write the string using a DT edit descriptor or list-directed output.
    generic, public :: write(formatted) => string_write_formatted

    procedure, private :: string_equals_char, string_equals_string
    !> \brief Compare with character text or another string, optionally including trailing blanks.
    generic, public :: equals => string_equals_char, string_equals_string
    procedure, private :: string_index_char, string_index_string
    !> \brief Find the position of a substring.
    generic, public :: index => string_index_char, string_index_string
    procedure, private :: string_scan_char, string_scan_string
    !> \brief Find a character from the supplied set.
    generic, public :: scan => string_scan_char, string_scan_string
    procedure, private :: string_verify_char, string_verify_string
    !> \brief Find a character outside the supplied set.
    generic, public :: verify => string_verify_char, string_verify_string
    procedure, private :: string_eq_string_string, string_eq_string_char
    procedure, private, pass(rhs) :: string_eq_char_string
    !> \brief Compare text with at least one string operand using intrinsic character comparison rules.
    generic, public :: operator(==) => string_eq_string_string, string_eq_string_char, string_eq_char_string
    procedure, private :: string_ne_string_string, string_ne_string_char
    procedure, private, pass(rhs) :: string_ne_char_string
    !> \brief Compare text with at least one string operand using intrinsic character comparison rules.
    generic, public :: operator(/=) => string_ne_string_string, string_ne_string_char, string_ne_char_string
    procedure, private :: string_lt_string_string, string_lt_string_char
    procedure, private, pass(rhs) :: string_lt_char_string
    !> \brief Compare text with at least one string operand using intrinsic character comparison rules.
    generic, public :: operator(<) => string_lt_string_string, string_lt_string_char, string_lt_char_string
    procedure, private :: string_le_string_string, string_le_string_char
    procedure, private, pass(rhs) :: string_le_char_string
    !> \brief Compare text with at least one string operand using intrinsic character comparison rules.
    generic, public :: operator(<=) => string_le_string_string, string_le_string_char, string_le_char_string
    procedure, private :: string_gt_string_string, string_gt_string_char
    procedure, private, pass(rhs) :: string_gt_char_string
    !> \brief Compare text with at least one string operand using intrinsic character comparison rules.
    generic, public :: operator(>) => string_gt_string_string, string_gt_string_char, string_gt_char_string
    procedure, private :: string_ge_string_string, string_ge_string_char
    procedure, private, pass(rhs) :: string_ge_char_string
    !> \brief Compare text with at least one string operand using intrinsic character comparison rules.
    generic, public :: operator(>=) => string_ge_string_string, string_ge_string_char, string_ge_char_string
    procedure, private :: string_concat_string_string, string_concat_string_char
    procedure, private, pass(rhs) :: string_concat_char_string
    !> \brief Concatenate text with at least one string operand.
    generic, public :: operator(//) => string_concat_string_string, string_concat_string_char, string_concat_char_string
  end type string

  !> \brief Build a string from exact character text.
  interface string
    module procedure string_from_char
  end interface string

contains

  !> \brief Construct a string from default character.
  pure elemental function string_from_char(text) result(value)
    character(*), intent(in) :: text !< Exact text to copy, including trailing blanks.
    type(string) :: value

    value%raw = text
  end function string_from_char

  !> \brief Set a string from default character.
  pure elemental subroutine string_set_char(this, text)
    class(string), intent(inout) :: this
    character(*), intent(in) :: text !< Exact text to copy, including trailing blanks.

    this%raw = text
  end subroutine string_set_char

  !> \brief Return the actual character length.
  pure elemental integer function string_len(this) result(length)
    class(string), intent(in) :: this

    length = 0
    if (allocated(this%raw)) length = len(this%raw)
  end function string_len

  !> \brief Return the character length without trailing blanks.
  pure elemental integer function string_len_trim(this) result(length)
    class(string), intent(in) :: this

    length = 0
    if (allocated(this%raw)) length = len_trim(this%raw)
  end function string_len_trim

  !> \brief Test whether the actual character length is zero.
  pure elemental logical function string_is_empty(this)
    class(string), intent(in) :: this

    string_is_empty = string_len(this) == 0
  end function string_is_empty

  !> \brief Release the stored text.
  pure elemental subroutine string_clear(this)
    class(string), intent(inout) :: this

    if (allocated(this%raw)) deallocate(this%raw)
  end subroutine string_clear

  !> \brief Return the string as allocated default character, including for empty text.
  pure function string_str(this) result(text)
    class(string), intent(in) :: this
    character(:), allocatable :: text

    if (allocated(this%raw)) then
      text = this%raw
    else
      text = ''
    end if
  end function string_str

  !> \brief Write the string using the parent's formatted unit.
  subroutine string_write_formatted(this, unit, iotype, v_list, iostat, iomsg)
    class(string), intent(in) :: this
    integer, intent(in) :: unit !< Unit supplied by the parent write statement.
    character(*), intent(in) :: iotype !< Formatting mode supplied by the parent write statement.
    integer, intent(in) :: v_list(:) !< Optional DT edit descriptor parameters.
    integer, intent(out) :: iostat !< I/O status returned to the parent write statement.
    character(*), intent(inout) :: iomsg !< Diagnostic on failure.

    if (iotype == 'DT' .and. size(v_list) == 0) then
      write(unit, '(a)', iostat=iostat, iomsg=iomsg) this%str()
    else if (iotype == 'LISTDIRECTED') then
      write(unit, *, iostat=iostat, iomsg=iomsg) this%str()
    else
      iostat = 1
      iomsg = 'string output supports plain DT and list-directed formatting'
    end if
  end subroutine string_write_formatted

  !> \brief Return the text as a character expression safe for intrinsic operations.
  pure function string_text(this) result(text)
    class(string), intent(in) :: this
    character(string_len(this)) :: text

    if (allocated(this%raw)) then
      text = this%raw
    else
      text = ''
    end if
  end function string_text

  !> \brief Copy exact text to an allocatable scalar, with checked allocation.
  subroutine string_get_char(this, value, stat, errmsg)
    class(string), intent(in) :: this
    character(:), allocatable, intent(out) :: value !< Allocated text on success, unallocated on failure.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    if (allocated(this%raw)) then
      call copy_text(this%raw, value, code)
    else
      call copy_text('', value, code)
    end if
    call string_report_status('string%get', code, stat, errmsg)
  end subroutine string_get_char

  !> \brief Replace stored text by transferring the caller's allocation.
  pure subroutine string_move_from(this, buffer)
    class(string), intent(inout) :: this
    character(:), allocatable, intent(inout) :: buffer !< Source allocation, unallocated on return.

    call move_alloc(buffer, this%raw)
  end subroutine string_move_from

  !> \brief Replace the caller's allocation by transferring the stored text.
  pure subroutine string_move_to(this, buffer)
    class(string), intent(inout) :: this
    character(:), allocatable, intent(out) :: buffer !< Receives the allocation, which may be unallocated.

    call move_alloc(this%raw, buffer)
  end subroutine string_move_to

  !> \brief Apply the intrinsic trim operation to the stored characters.
  pure elemental function string_trim(this) result(value)
    class(string), intent(in) :: this
    type(string) :: value

    if (allocated(this%raw)) value%raw = trim(this%raw)
  end function string_trim

  !> \brief Apply the intrinsic adjustl operation to the stored characters.
  pure elemental function string_adjustl(this) result(value)
    class(string), intent(in) :: this
    type(string) :: value

    if (allocated(this%raw)) value%raw = adjustl(this%raw)
  end function string_adjustl

  !> \brief Apply the intrinsic adjustr operation to the stored characters.
  pure elemental function string_adjustr(this) result(value)
    class(string), intent(in) :: this
    type(string) :: value

    if (allocated(this%raw)) value%raw = adjustr(this%raw)
  end function string_adjustr

  !> \brief Convert ASCII letter case, preserving the original length and other characters.
  pure elemental function string_to_lower(this) result(value)
    class(string), intent(in) :: this
    type(string) :: value

    if (.not. allocated(this%raw)) return
    value%raw = this%raw
    value%raw(:) = tolower(this%raw)
  end function string_to_lower

  !> \brief Convert ASCII letter case, preserving the original length and other characters.
  pure elemental function string_to_upper(this) result(value)
    class(string), intent(in) :: this
    type(string) :: value

    if (.not. allocated(this%raw)) return
    value%raw = this%raw
    value%raw(:) = toupper(this%raw)
  end function string_to_upper

  !> \brief Extract the intersection of an inclusive range and the stored character positions.
  pure elemental function string_substring(this, first, last) result(value)
    class(string), intent(in) :: this
    integer, intent(in) :: first !< First one-based position requested.
    integer, intent(in) :: last !< Last one-based position requested.
    type(string) :: value
    integer :: lower, upper

    if (.not. allocated(this%raw)) return
    lower = max(1, first)
    upper = min(len(this%raw), last)
    if (lower <= upper) value%raw = this%raw(lower:upper)
  end function string_substring

  !> \brief Compare with character text using exact equality by default.
  pure elemental logical function string_equals_char(this, other, exact) result(equal)
    class(string), intent(in) :: this
    character(*), intent(in) :: other !< Character text to compare.
    logical, optional, intent(in) :: exact !< True for exact text, false for blank-padded comparison.
    logical :: compare_length

    compare_length = .true.
    if (present(exact)) compare_length = exact
    equal = .false.
    if (compare_length) then
      if (string_len(this) /= len(other)) return
    end if
    equal = string_text(this) == other
  end function string_equals_char

  !> \brief Compare with another string using exact equality by default.
  pure elemental logical function string_equals_string(this, other, exact) result(equal)
    class(string), intent(in) :: this
    class(string), intent(in) :: other !< String to compare.
    logical, optional, intent(in) :: exact !< True for exact text, false for blank-padded comparison.

    equal = string_equals_char(this, string_text(other), exact)
  end function string_equals_string

  !> \brief Apply intrinsic index to the stored characters.
  pure elemental integer function string_index_char(this, substring, back) result(position)
    class(string), intent(in) :: this
    character(*), intent(in) :: substring !< Search argument to pass to intrinsic index.
    logical, optional, intent(in) :: back !< Search from the end when true, default false.

    position = index(string_text(this), substring, back=back)
  end function string_index_char

  !> \brief Apply intrinsic index to the stored characters.
  pure elemental integer function string_index_string(this, substring, back) result(position)
    class(string), intent(in) :: this
    class(string), intent(in) :: substring !< Search argument to pass to intrinsic index.
    logical, optional, intent(in) :: back !< Search from the end when true, default false.

    position = index(string_text(this), string_text(substring), back=back)
  end function string_index_string

  !> \brief Apply intrinsic scan to the stored characters.
  pure elemental integer function string_scan_char(this, set, back) result(position)
    class(string), intent(in) :: this
    character(*), intent(in) :: set !< Search argument to pass to intrinsic scan.
    logical, optional, intent(in) :: back !< Search from the end when true, default false.

    position = scan(string_text(this), set, back=back)
  end function string_scan_char

  !> \brief Apply intrinsic scan to the stored characters.
  pure elemental integer function string_scan_string(this, set, back) result(position)
    class(string), intent(in) :: this
    class(string), intent(in) :: set !< Search argument to pass to intrinsic scan.
    logical, optional, intent(in) :: back !< Search from the end when true, default false.

    position = scan(string_text(this), string_text(set), back=back)
  end function string_scan_string

  !> \brief Apply intrinsic verify to the stored characters.
  pure elemental integer function string_verify_char(this, set, back) result(position)
    class(string), intent(in) :: this
    character(*), intent(in) :: set !< Search argument to pass to intrinsic verify.
    logical, optional, intent(in) :: back !< Search from the end when true, default false.

    position = verify(string_text(this), set, back=back)
  end function string_verify_char

  !> \brief Apply intrinsic verify to the stored characters.
  pure elemental integer function string_verify_string(this, set, back) result(position)
    class(string), intent(in) :: this
    class(string), intent(in) :: set !< Search argument to pass to intrinsic verify.
    logical, optional, intent(in) :: back !< Search from the end when true, default false.

    position = verify(string_text(this), string_text(set), back=back)
  end function string_verify_string

  !> \brief Apply == to string and string operands.
  pure elemental function string_eq_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) == string_text(rhs)
  end function string_eq_string_string

  !> \brief Apply == to string and char operands.
  pure elemental function string_eq_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) == rhs
  end function string_eq_string_char

  !> \brief Apply == to char and string operands.
  pure elemental function string_eq_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = lhs == string_text(rhs)
  end function string_eq_char_string

  !> \brief Apply /= to string and string operands.
  pure elemental function string_ne_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) /= string_text(rhs)
  end function string_ne_string_string

  !> \brief Apply /= to string and char operands.
  pure elemental function string_ne_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) /= rhs
  end function string_ne_string_char

  !> \brief Apply /= to char and string operands.
  pure elemental function string_ne_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = lhs /= string_text(rhs)
  end function string_ne_char_string

  !> \brief Apply < to string and string operands.
  pure elemental function string_lt_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) < string_text(rhs)
  end function string_lt_string_string

  !> \brief Apply < to string and char operands.
  pure elemental function string_lt_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) < rhs
  end function string_lt_string_char

  !> \brief Apply < to char and string operands.
  pure elemental function string_lt_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = lhs < string_text(rhs)
  end function string_lt_char_string

  !> \brief Apply <= to string and string operands.
  pure elemental function string_le_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) <= string_text(rhs)
  end function string_le_string_string

  !> \brief Apply <= to string and char operands.
  pure elemental function string_le_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) <= rhs
  end function string_le_string_char

  !> \brief Apply <= to char and string operands.
  pure elemental function string_le_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = lhs <= string_text(rhs)
  end function string_le_char_string

  !> \brief Apply > to string and string operands.
  pure elemental function string_gt_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) > string_text(rhs)
  end function string_gt_string_string

  !> \brief Apply > to string and char operands.
  pure elemental function string_gt_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) > rhs
  end function string_gt_string_char

  !> \brief Apply > to char and string operands.
  pure elemental function string_gt_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = lhs > string_text(rhs)
  end function string_gt_char_string

  !> \brief Apply >= to string and string operands.
  pure elemental function string_ge_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) >= string_text(rhs)
  end function string_ge_string_string

  !> \brief Apply >= to string and char operands.
  pure elemental function string_ge_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    logical :: value

    value = string_text(lhs) >= rhs
  end function string_ge_string_char

  !> \brief Apply >= to char and string operands.
  pure elemental function string_ge_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    logical :: value

    value = lhs >= string_text(rhs)
  end function string_ge_char_string

  !> \brief Apply // to string and string operands.
  pure elemental function string_concat_string_string(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    type(string) :: value

    value%raw = string_text(lhs) // string_text(rhs)
  end function string_concat_string_string

  !> \brief Apply // to string and char operands.
  pure elemental function string_concat_string_char(lhs, rhs) result(value)
    class(string), intent(in) :: lhs !< Left operand.
    character(*), intent(in) :: rhs !< Right operand.
    type(string) :: value

    value%raw = string_text(lhs) // rhs
  end function string_concat_string_char

  !> \brief Apply // to char and string operands.
  pure elemental function string_concat_char_string(lhs, rhs) result(value)
    character(*), intent(in) :: lhs !< Left operand.
    class(string), intent(in) :: rhs !< Right operand.
    type(string) :: value

    value%raw = lhs // string_text(rhs)
  end function string_concat_char_string

  !> \brief Get one checked i1 value from the stored text.
  impure elemental subroutine string_get_i1(this, value, stat, errmsg)
    class(string), intent(in) :: this
    integer(i1), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (i1)', code, stat, errmsg)
  end subroutine string_get_i1

  !> \brief Format one i1 value, preserving stored text on failure.
  impure elemental subroutine string_set_i1(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    integer(i1), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (i1)', code, stat, errmsg)
  end subroutine string_set_i1

  !> \brief Get one checked i2 value from the stored text.
  impure elemental subroutine string_get_i2(this, value, stat, errmsg)
    class(string), intent(in) :: this
    integer(i2), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (i2)', code, stat, errmsg)
  end subroutine string_get_i2

  !> \brief Format one i2 value, preserving stored text on failure.
  impure elemental subroutine string_set_i2(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    integer(i2), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (i2)', code, stat, errmsg)
  end subroutine string_set_i2

  !> \brief Get one checked i4 value from the stored text.
  impure elemental subroutine string_get_i4(this, value, stat, errmsg)
    class(string), intent(in) :: this
    integer(i4), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (i4)', code, stat, errmsg)
  end subroutine string_get_i4

  !> \brief Format one i4 value, preserving stored text on failure.
  impure elemental subroutine string_set_i4(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    integer(i4), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (i4)', code, stat, errmsg)
  end subroutine string_set_i4

  !> \brief Get one checked i8 value from the stored text.
  impure elemental subroutine string_get_i8(this, value, stat, errmsg)
    class(string), intent(in) :: this
    integer(i8), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (i8)', code, stat, errmsg)
  end subroutine string_get_i8

  !> \brief Format one i8 value, preserving stored text on failure.
  impure elemental subroutine string_set_i8(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    integer(i8), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (i8)', code, stat, errmsg)
  end subroutine string_set_i8

  !> \brief Get one checked sp value from the stored text.
  impure elemental subroutine string_get_sp(this, value, stat, errmsg)
    class(string), intent(in) :: this
    real(sp), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (sp)', code, stat, errmsg)
  end subroutine string_get_sp

  !> \brief Format one sp value, preserving stored text on failure.
  impure elemental subroutine string_set_sp(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    real(sp), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (sp)', code, stat, errmsg)
  end subroutine string_set_sp

  !> \brief Get one checked dp value from the stored text.
  impure elemental subroutine string_get_dp(this, value, stat, errmsg)
    class(string), intent(in) :: this
    real(dp), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (dp)', code, stat, errmsg)
  end subroutine string_get_dp

  !> \brief Format one dp value, preserving stored text on failure.
  impure elemental subroutine string_set_dp(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    real(dp), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (dp)', code, stat, errmsg)
  end subroutine string_set_dp

  !> \brief Get one checked lgt value from the stored text.
  impure elemental subroutine string_get_lgt(this, value, stat, errmsg)
    class(string), intent(in) :: this
    logical(lgt), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_value(string_text(this), value, code)
    call string_report_status('string%get (lgt)', code, stat, errmsg)
  end subroutine string_get_lgt

  !> \brief Format one lgt value, preserving stored text on failure.
  impure elemental subroutine string_set_lgt(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    logical(lgt), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    call format_value(value, text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (lgt)', code, stat, errmsg)
  end subroutine string_set_lgt

  !> \brief Get one checked puredate value from the stored text.
  impure elemental subroutine string_get_puredate(this, value, stat, errmsg)
    class(string), intent(in) :: this
    type(puredate), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_date(string_text(this), value, code)
    call string_report_status('string%get (puredate)', code, stat, errmsg)
  end subroutine string_get_puredate

  !> \brief Format one puredate value, preserving stored text on failure.
  impure elemental subroutine string_set_puredate(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    type(puredate), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    code = STRING_ERR_RANGE
    if (date_is_valid(value)) call copy_text(value%str(), text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (puredate)', code, stat, errmsg)
  end subroutine string_set_puredate

  !> \brief Get one checked puretime value from the stored text.
  impure elemental subroutine string_get_puretime(this, value, stat, errmsg)
    class(string), intent(in) :: this
    type(puretime), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_time(string_text(this), value, code)
    call string_report_status('string%get (puretime)', code, stat, errmsg)
  end subroutine string_get_puretime

  !> \brief Format one puretime value, preserving stored text on failure.
  impure elemental subroutine string_set_puretime(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    type(puretime), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    code = STRING_ERR_RANGE
    if (time_is_valid(value)) call copy_text(value%str(), text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (puretime)', code, stat, errmsg)
  end subroutine string_set_puretime

  !> \brief Get one checked datetime value from the stored text.
  impure elemental subroutine string_get_datetime(this, value, stat, errmsg)
    class(string), intent(in) :: this
    type(datetime), intent(out) :: value !< Parsed value, usable on success.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer :: code

    call parse_datetime(string_text(this), value, code)
    call string_report_status('string%get (datetime)', code, stat, errmsg)
  end subroutine string_get_datetime

  !> \brief Format one datetime value, preserving stored text on failure.
  impure elemental subroutine string_set_datetime(this, value, stat, errmsg)
    class(string), intent(inout) :: this
    type(datetime), intent(in) :: value !< Value to format.
    integer, optional, intent(out) :: stat !< Conversion status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(:), allocatable :: text
    integer :: code

    code = STRING_ERR_RANGE
    if (datetime_is_valid(value)) call copy_text(value%str(), text, code)
    if (code == STRING_OK) call move_alloc(text, this%raw)
    call string_report_status('string%set (datetime)', code, stat, errmsg)
  end subroutine string_set_datetime

  !> \brief Apply the public diagnostic policy to a checked conversion status.
  subroutine string_report_status(operation, code, stat, errmsg)
    character(*), intent(in) :: operation !< Operation and target kind for fatal diagnostics.
    integer, intent(in) :: code !< Status from the checked conversion.
    integer, optional, intent(out) :: stat !< Caller status output.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer.

    if (present(stat)) stat = code
    if (present(errmsg)) errmsg = string_status_message(code)
    if (code /= STRING_OK .and. .not. (present(stat) .or. present(errmsg))) &
      call error_message(operation, ': ', trim(string_status_message(code)))
  end subroutine string_report_status

end module mo_string
