!> \file mo_csv.f90
!> \copydoc mo_csv

!> \brief Read and write rectangular CSV tables as arrays of strings.
!> \details Reading uses the first retained record as the header by default. Pass
!! `header=.false.` to read every retained record as data.
!!
!! Files contain default-character bytes. The reader accepts LF, CRLF, and CR,
!! strips one leading UTF-8 BOM, skips empty records, and preserves decoded fields exactly.
!! Fields may be quoted at their start and contain doubled quotes and embedded line endings.
!! After a closing quote, only a delimiter, record ending, or EOF is legal.
!! Whitespace and comment characters are ordinary text.
!!
!! The writer emits LF and uses minimal quoting, also protecting a sole empty field
!! and leading BOM bytes in a field.
!! Output is written directly to the destination and an I/O failure may leave it incomplete.
!!
!! Use ordinary Fortran slicing to select fields, and the elemental string getters
!! and setters to work with typed values.
!!
!! Checked operations accept a default-integer scalar stat and an assumed-length scalar
!! character errmsg. Either output enables recovery without logging. On success they
!! return \ref CSV_OK and blanks, respectively. If both are omitted, failures terminate via the
!! FORCES error handler. Diagnostic buffers are padded or truncated by character assignment
!! and must already be allocated when passed as deferred-length allocatable character.
!!
!! \par Example
!! \ref 04_utils/03_csv.f90 "Read typed columns from a CSV lookup table"
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_io
module mo_csv
  use mo_forces_message, only: error_message
  use mo_kind, only: i4, i8
  use mo_string, only: string, STRING_OK

  implicit none
  private

  public :: csv_table, csv_dialect

  !> \name CSV Return Codes
  !> \brief Values returned through the optional stat argument of checked CSV operations.
  !!@{
  integer, parameter, public :: CSV_OK = 0             !< Operation succeeded.
  integer, parameter, public :: CSV_ERR_IO = 1         !< File or stream operation failed.
  integer, parameter, public :: CSV_ERR_DIALECT = 2    !< Invalid delimiter or quote character.
  integer, parameter, public :: CSV_ERR_SYNTAX = 3     !< Malformed quoting.
  integer, parameter, public :: CSV_ERR_SHAPE = 4      !< Shape is inconsistent or unsuitable for the operation.
  integer, parameter, public :: CSV_ERR_HEADER = 6     !< Missing header or missing or ambiguous name.
  integer, parameter, public :: CSV_ERR_ALLOC = 8      !< Explicit allocation or representable size limit.
  integer, parameter, public :: CSV_ERR_STATE = 9      !< Data array is unallocated.
  !!@}

  integer, parameter :: chunk_size = 65536
  integer, parameter :: field_start = 0, unquoted = 1, quoted = 2, after_quote = 3
  character, parameter :: lf = achar(10), cr = achar(13), tab = achar(9)
  character(*), parameter :: bom = char(239) // char(187) // char(191)

  !> \class csv_dialect
  !> \brief Distinct printable ASCII delimiter and quote characters. The delimiter can also be tab.
  type :: csv_dialect
    character :: delimiter = ',' !< Separates fields outside quotes.
    character :: quotechar = '"' !< Delimits quoted fields and is doubled to escape itself.
  end type csv_dialect

  !> \class csv_table
  !> \brief Owns decoded CSV data and an optional separate header.
  !> \details Both arrays are public and can be sliced, allocated, or assigned directly.
  !! For example, assign `string(['clay', 'sand'])` to the header to allocate it with two names.
  !! Allocate `data(nrows, ncols)` and fill its fields to construct a table for write.
  !!
  !! A successful read replaces both arrays. Clear releases both allocations. Headerless
  !! tables have an unallocated header. Initialized empty tables have data of shape (0,0),
  !! and header-only tables have shape (0,ncols).
  !!
  !! Use col_index with a matching header and a one-based data column axis to resolve
  !! names into subscripts. It accepts scalar and vector names of either default
  !! character or type(string), so another table's header can be passed directly.
  type :: csv_table
    type(string), allocatable :: data(:, :) !< Owned fields in (row, column) order.
    type(string), allocatable :: header(:) !< Owned header names, allocated when present.
  contains
    procedure :: read => csv_table_read
    procedure :: write => csv_table_write
    procedure :: clear => csv_table_clear
    procedure :: nrows => csv_table_nrows
    procedure :: ncols => csv_table_ncols
    procedure, private :: csv_table_col_index_char, csv_table_col_index_string
    procedure, private :: csv_table_col_indices_char, csv_table_col_indices_string
    !> \brief Resolve scalar or vector column names supplied as character or string.
    generic :: col_index => csv_table_col_index_char, csv_table_col_index_string, &
      csv_table_col_indices_char, csv_table_col_indices_string
  end type csv_table

  !> \class csv_failure
  !> \brief Internal status and optional detail for a single operation.
  type :: csv_failure
    integer :: code = CSV_OK
    logical :: describe = .false.
    character(1024) :: detail = ''
  end type csv_failure

  !> \class csv_record
  !> \brief Owns decoded fields while a record is being assembled.
  type :: csv_record
    type(string), allocatable :: cells(:)
  end type csv_record

contains

  !> \brief Release the current CSV data and header.
  subroutine csv_table_clear(this)
    class(csv_table), intent(inout) :: this

    if (allocated(this%data)) deallocate(this%data)
    if (allocated(this%header)) deallocate(this%header)
  end subroutine csv_table_clear

  !> \brief Return the count of data rows, excluding the header.
  pure integer(i4) function csv_table_nrows(this) result(count)
    class(csv_table), intent(in) :: this

    count = 0_i4
    if (allocated(this%data)) count = size(this%data, dim=1, kind=i4)
  end function csv_table_nrows

  !> \brief Return the count of columns, including in a header-only table.
  pure integer(i4) function csv_table_ncols(this) result(count)
    class(csv_table), intent(in) :: this

    count = 0_i4
    if (allocated(this%data)) count = size(this%data, dim=2, kind=i4)
  end function csv_table_ncols

  !> \brief Return the 1-based column for a unique name, or -1 on recoverable failure.
  integer(i4) function csv_table_col_index_char(this, name, stat, errmsg) result(column)
    class(csv_table), intent(in) :: this
    character(*), intent(in) :: name !< Case-sensitive name. Trailing ASCII blanks are ignored.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    type(csv_failure) :: failure

    failure%describe = present(errmsg) .or. .not. present(stat)
    column = -1_i4
    call csv_validate_table(this, need_header=.true., failure=failure)
    if (failure%code == CSV_OK) call csv_lookup(this%header, name, column, failure)
    call csv_report(failure, 'csv_table%col_index', stat, errmsg)
  end function csv_table_col_index_char

  !> \brief Resolve a scalar string name with the same rules as a character name.
  integer(i4) function csv_table_col_index_string(this, name, stat, errmsg) result(column)
    class(csv_table), intent(in) :: this
    type(string), intent(in) :: name !< Case-sensitive name. Trailing ASCII blanks are ignored.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.

    column = csv_table_col_index_char(this, name%str(), stat, errmsg)
  end function csv_table_col_index_string

  !> \brief Resolve a vector of character names in the supplied order.
  function csv_table_col_indices_char(this, name, stat, errmsg) result(columns)
    class(csv_table), intent(in) :: this
    character(*), intent(in) :: name(:) !< Case-sensitive names in requested order, including duplicates.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer(i4) :: columns(size(name, kind=i8))

    columns = csv_table_col_indices_string(this, string(name), stat, errmsg)
  end function csv_table_col_indices_char

  !> \brief Return 1-based columns in name order, or an array of -1 on recoverable failure.
  function csv_table_col_indices_string(this, name, stat, errmsg) result(columns)
    class(csv_table), intent(in) :: this
    type(string), intent(in) :: name(:) !< Case-sensitive names in requested order, including duplicates.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    integer(i4) :: columns(size(name, kind=i8))
    type(csv_failure) :: failure
    integer(i8) :: i

    failure%describe = present(errmsg) .or. .not. present(stat)
    call csv_validate_table(this, need_header=.true., failure=failure)
    if (failure%code == CSV_OK) then
      do i = 1_i8, size(name, kind=i8)
        call csv_lookup(this%header, name(i)%str(), columns(i), failure)
        if (failure%code /= CSV_OK) exit
      end do
    end if
    if (failure%code /= CSV_OK) columns = -1_i4
    call csv_report(failure, 'csv_table%col_index', stat, errmsg)
  end function csv_table_col_indices_string

  !> \brief Resolve a unique name in a validated header, ignoring trailing blanks.
  pure subroutine csv_lookup(header, name, column, failure)
    type(string), intent(in) :: header(:) !< Header in file column order.
    character(*), intent(in) :: name !< Requested header name.
    integer(i4), intent(out) :: column !< Unique index or -1.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    integer(i8) :: c

    column = -1_i4
    do c = 1_i8, size(header, kind=i8)
      if (trim(header(c)%str()) /= trim(name)) cycle
      if (column > 0_i4) then
        column = -1_i4
        failure%code = CSV_ERR_HEADER
        if (failure%describe) failure%detail = 'ambiguous column name ' // csv_preview(name)
        return
      end if
      column = int(c, i4)
    end do
    if (column < 0_i4) then
      failure%code = CSV_ERR_HEADER
      if (failure%describe) failure%detail = 'unknown column name ' // csv_preview(name)
    end if
  end subroutine csv_lookup

  !> \brief Read a table and replace the old state only on success.
  subroutine csv_table_read(this, filename, header, dialect, stat, errmsg)
    class(csv_table), intent(inout) :: this
    character(*), intent(in) :: filename !< Input CSV path.
    logical, optional, intent(in) :: header !< Use the first retained record as names. Defaults to true.
    type(csv_dialect), optional, intent(in) :: dialect !< Input delimiters and quoting. Defaults to comma and double quote.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    type(csv_table) :: loaded
    type(csv_failure) :: failure
    type(csv_dialect) :: rules
    integer :: unit, ios
    character(512) :: io_detail
    logical :: with_header

    failure%describe = present(errmsg) .or. .not. present(stat)
    with_header = .true.
    if (present(header)) with_header = header
    if (present(dialect)) rules = dialect
    call csv_validate_dialect(rules, failure)

    if (failure%code == CSV_OK) then
      open(newunit=unit, file=filename, status='old', access='stream', form='unformatted', action='read', &
        iostat=ios, iomsg=io_detail)
      if (ios == 0) then
        call csv_parse(unit, rules, with_header, loaded, failure)
        close(unit, iostat=ios, iomsg=io_detail)
        if (failure%code == CSV_OK .and. ios /= 0) call csv_set_failure(failure, CSV_ERR_IO, io_detail)
      else
        call csv_set_failure(failure, CSV_ERR_IO, io_detail)
      end if
    end if

    if (failure%code == CSV_OK) then
      call move_alloc(loaded%data, this%data)
      call move_alloc(loaded%header, this%header)
    end if
    call csv_report(failure, 'csv_table%read', stat, errmsg, filename)
  end subroutine csv_table_read

  !> \brief Parse a stream into owned rows, then transfer fields to rectangular storage.
  subroutine csv_parse(unit, rules, with_header, table, failure)
    integer, intent(in) :: unit !< Open unformatted stream unit.
    type(csv_dialect), intent(in) :: rules !< Validated delimiter and quoting rules.
    logical, intent(in) :: with_header !< Treat the first retained record as the header.
    type(csv_table), intent(inout) :: table !< Temporary table for parsed results.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    type(csv_record), allocatable :: records(:)
    type(csv_record) :: record
    character(:), allocatable :: chunk, field
    integer(i4) :: field_length, num_fields, num_records, width
    integer :: state, ios, nbytes, first, pos
    integer(i8) :: remaining, line, record_line
    logical :: at_start, previous_cr, crlf_tail
    character :: byte
    character(512) :: io_detail

    inquire(unit=unit, size=remaining, iostat=ios, iomsg=io_detail)
    if (ios /= 0) then
      call csv_set_failure(failure, CSV_ERR_IO, io_detail)
      return
    end if
    if (remaining < 0_i8) then
      call csv_set_failure(failure, CSV_ERR_IO, 'input stream size is unavailable')
      return
    end if
    allocate(character(chunk_size) :: chunk, stat=ios)
    if (ios /= 0) then
      call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not allocate the input buffer')
      return
    end if

    line = 1_i8
    record_line = 1_i8
    num_fields = 0_i4
    num_records = 0_i4
    field_length = 0_i4
    width = 0_i4
    state = field_start
    at_start = .true.
    previous_cr = .false.

    do while (remaining > 0_i8)
      nbytes = int(min(remaining, int(chunk_size, i8)))
      read(unit, iostat=ios, iomsg=io_detail) chunk(:nbytes)
      if (ios /= 0) then
        call csv_set_failure(failure, CSV_ERR_IO, io_detail)
        return
      end if
      remaining = remaining - int(nbytes, i8)
      first = 1
      if (at_start .and. nbytes >= len(bom)) then
        if (chunk(:len(bom)) == bom) first = 1 + len(bom)
      end if
      at_start = .false.

      do pos = first, nbytes
        byte = chunk(pos:pos)
        crlf_tail = previous_cr .and. byte == lf
        previous_cr = byte == cr

        if (state /= quoted) then
          if (byte == cr .or. byte == lf) then
            if (crlf_tail) cycle
            call csv_finish_record(field, field_length, record, num_fields, state, record_line, &
              records, num_records, width, failure)
            if (failure%code /= CSV_OK) return
            state = field_start
            line = line + 1_i8
            record_line = line
            cycle
          end if
          if (byte == rules%delimiter) then
            call csv_finish_field(field, field_length, record%cells, num_fields, width, failure)
            if (failure%code /= CSV_OK) return
            state = field_start
            cycle
          end if
        end if

        select case (state)
        case (field_start)
          if (byte == rules%quotechar) then
            state = quoted
          else
            call csv_append_byte(field, field_length, byte, failure)
            state = unquoted
          end if
        case (unquoted)
          if (byte == rules%quotechar) then
            call csv_record_failure(failure, CSV_ERR_SYNTAX, record_line, num_records, 'quote in unquoted field')
          else
            call csv_append_byte(field, field_length, byte, failure)
          end if
        case (quoted)
          if (byte == rules%quotechar) then
            state = after_quote
          else
            call csv_append_byte(field, field_length, byte, failure)
            if (byte == cr .or. (byte == lf .and. .not. crlf_tail)) line = line + 1_i8
          end if
        case (after_quote)
          if (byte == rules%quotechar) then
            call csv_append_byte(field, field_length, byte, failure)
            state = quoted
          else
            call csv_record_failure(failure, CSV_ERR_SYNTAX, record_line, num_records, 'unexpected byte after closing quote')
          end if
        end select
        if (failure%code /= CSV_OK) return
      end do
    end do

    if (state == quoted) then
      call csv_record_failure(failure, CSV_ERR_SYNTAX, record_line, num_records, 'unterminated quoted field')
      return
    end if
    call csv_finish_record(field, field_length, record, num_fields, state, record_line, &
      records, num_records, width, failure)
    if (failure%code /= CSV_OK) return
    call csv_store_records(records, num_records, width, with_header, table, failure)
  end subroutine csv_parse

  !> \brief Append one byte, expanding the reusable field buffer geometrically.
  subroutine csv_append_byte(field, length, byte, failure)
    character(:), allocatable, intent(inout) :: field !< Field buffer, including unused capacity.
    integer(i4), intent(inout) :: length !< Number of occupied bytes.
    character, intent(in) :: byte !< Next decoded byte.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    character(:), allocatable :: larger
    integer(i4) :: capacity
    integer :: ios

    capacity = 0_i4
    if (allocated(field)) capacity = len(field, kind=i4)
    if (length == capacity) then
      if (.not. csv_can_append(capacity, failure)) return
      allocate(character(csv_grow(capacity, 128_i4)) :: larger, stat=ios)
      if (ios /= 0) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not grow the field buffer')
        return
      end if
      if (length > 0_i4) larger(:length) = field(:length)
      call move_alloc(larger, field)
    end if
    length = length + 1_i4
    field(length:length) = byte
  end subroutine csv_append_byte

  !> \brief Add an exact-length field to the current record.
  subroutine csv_finish_field(field, length, cells, num_fields, width, failure)
    character(:), allocatable, intent(inout) :: field !< Field buffer, including unused capacity.
    integer(i4), intent(inout) :: length !< Occupied bytes, reset on success.
    type(string), allocatable, intent(inout) :: cells(:) !< Record fields, including unused capacity.
    integer(i4), intent(inout) :: num_fields !< Number of occupied fields.
    integer(i4), intent(in) :: width !< Known table width, zero while parsing the first record.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    type(string), allocatable :: larger(:)
    character(:), allocatable :: exact
    integer(i4) :: capacity, initial, c
    integer :: ios

    capacity = 0_i4
    if (allocated(cells)) capacity = size(cells, kind=i4)
    if (num_fields == capacity) then
      if (.not. csv_can_append(capacity, failure)) return
      initial = width
      if (initial == 0_i4) initial = 8_i4
      allocate(larger(csv_grow(capacity, initial)), stat=ios)
      if (ios /= 0) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not grow the field list')
        return
      end if
      do c = 1_i4, num_fields
        call csv_move_cell(cells(c), larger(c))
      end do
      call move_alloc(larger, cells)
    end if

    if (allocated(field)) then
      if (len(field, kind=i4) == length) call move_alloc(field, exact)
    end if
    if (.not. allocated(exact)) then
      allocate(character(length) :: exact, stat=ios)
      if (ios /= 0) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not store a field')
        return
      end if
      if (length > 0_i4) exact(:) = field(:length)
    end if
    num_fields = num_fields + 1_i4
    call cells(num_fields)%move_from(exact)
    length = 0_i4
  end subroutine csv_finish_field

  !> \brief Close the current record, excluding genuinely blank records.
  subroutine csv_finish_record(field, length, record, num_fields, state, line, records, num_records, width, failure)
    character(:), allocatable, intent(inout) :: field !< Field buffer.
    integer(i4), intent(inout) :: length !< Occupied bytes, reset on success.
    type(csv_record), intent(inout) :: record !< Record being assembled.
    integer(i4), intent(inout) :: num_fields !< Occupied fields, reset on success.
    integer, intent(in) :: state !< Parser state at the boundary.
    integer(i8), intent(in) :: line !< Physical starting line.
    type(csv_record), allocatable, intent(inout) :: records(:) !< Parsed records, including unused capacity.
    integer(i4), intent(inout) :: num_records !< Number of retained records.
    integer(i4), intent(inout) :: width !< Width of the first retained record.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    type(csv_record), allocatable :: larger(:)
    integer(i4) :: capacity, r
    integer :: ios

    if (state == field_start .and. num_fields == 0_i4) return
    call csv_finish_field(field, length, record%cells, num_fields, width, failure)
    if (failure%code /= CSV_OK) return

    if (num_records == 0_i4) width = num_fields
    if (num_fields /= width) then
      failure%code = CSV_ERR_SHAPE
      if (failure%describe) call csv_record_failure(failure, CSV_ERR_SHAPE, line, num_records, &
        'expected ' // csv_decimal(int(width, i8)) // ' fields, found ' // csv_decimal(int(num_fields, i8)))
      return
    end if

    capacity = 0_i4
    if (allocated(records)) capacity = size(records, kind=i4)
    if (num_records == capacity) then
      if (.not. csv_can_append(capacity, failure)) return
      allocate(larger(csv_grow(capacity, 16_i4)), stat=ios)
      if (ios /= 0) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not grow the record list')
        return
      end if
      do r = 1_i4, num_records
        call move_alloc(records(r)%cells, larger(r)%cells)
      end do
      call move_alloc(larger, records)
    end if

    num_records = num_records + 1_i4
    call move_alloc(record%cells, records(num_records)%cells)
    num_fields = 0_i4
  end subroutine csv_finish_record

  !> \brief Transfer retained records to the final rectangular allocation.
  subroutine csv_store_records(records, count, width, with_header, table, failure)
    type(csv_record), allocatable, intent(inout) :: records(:) !< Temporary, owned record storage.
    integer(i4), intent(in) :: count !< Number of retained records.
    integer(i4), intent(in) :: width !< Record width, zero for an empty table.
    logical, intent(in) :: with_header !< Treat the first record as the header.
    type(csv_table), intent(inout) :: table !< Temporary table for the completed data.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    integer(i4) :: offset, height, r, c
    integer :: ios

    offset = 0_i4
    if (with_header) then
      if (count == 0_i4) then
        call csv_set_failure(failure, CSV_ERR_HEADER, 'header requested but no record was found')
        return
      end if
      offset = 1_i4
      allocate(table%header(width), stat=ios)
      if (ios /= 0) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not allocate the header')
        return
      end if
      do c = 1_i4, width
        call csv_move_cell(records(1)%cells(c), table%header(c))
      end do
    end if

    height = count - offset
    allocate(table%data(height, width), stat=ios)
    if (ios /= 0) then
      call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not allocate the rectangular table')
      return
    end if
    do c = 1_i4, width
      do r = 1_i4, height
        call csv_move_cell(records(r + offset)%cells(c), table%data(r, c))
      end do
    end do
  end subroutine csv_store_records

  !> \brief Transfer field allocation without copying its text.
  pure subroutine csv_move_cell(source, dest)
    type(string), intent(inout) :: source !< Source field, left empty.
    type(string), intent(inout) :: dest !< Destination field.
    character(:), allocatable :: buffer

    call source%move_to(buffer)
    call dest%move_from(buffer)
  end subroutine csv_move_cell

  !> \brief Check that an append can advance the count and leave room for loop termination.
  logical function csv_can_append(capacity, failure) result(fits)
    integer(i4), intent(in) :: capacity !< Filled capacity.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.

    fits = capacity < huge(0_i4) - 1_i4
    if (.not. fits) call csv_set_failure(failure, CSV_ERR_ALLOC, 'CSV field or table exceeds the supported index range')
  end function csv_can_append

  !> \brief Calculate the next capacity without overflowing the index kind.
  pure integer(i4) function csv_grow(capacity, initial) result(next)
    integer(i4), intent(in) :: capacity !< Previous capacity.
    integer(i4), intent(in) :: initial !< Minimum allocation size.

    next = int(min(int(huge(0_i4), i8) - 1_i8, max(int(initial, i8), 2_i8 * int(capacity, i8))), i4)
  end function csv_grow

  !> \brief Write decoded data and optional header using minimal quoting.
  !> \details A header must match a positive data width. A headerless table has
  !! either two positive dimensions or shape (0,0). Validation precedes file replacement.
  subroutine csv_table_write(this, filename, dialect, stat, errmsg)
    class(csv_table), intent(in) :: this
    character(*), intent(in) :: filename !< Output CSV path, replaced on open.
    type(csv_dialect), optional, intent(in) :: dialect !< Output quoting and delimiters. Defaults to comma and double quote.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    type(csv_failure) :: failure
    type(csv_dialect) :: rules
    integer :: unit, ios
    integer(i8) :: first_row, r
    character(512) :: io_detail

    failure%describe = present(errmsg) .or. .not. present(stat)
    if (present(dialect)) rules = dialect
    call csv_validate_dialect(rules, failure)
    if (failure%code == CSV_OK) call csv_validate_table(this, need_header=.false., failure=failure)

    if (failure%code == CSV_OK) then
      open(newunit=unit, file=filename, status='replace', access='stream', form='unformatted', action='write', &
        iostat=ios, iomsg=io_detail)
      if (ios == 0) then
        if (allocated(this%header)) call csv_write_record(unit, this%header, rules, .true., failure)
        first_row = lbound(this%data, dim=1, kind=i8)
        do r = 0_i8, size(this%data, dim=1, kind=i8) - 1_i8
          if (failure%code /= CSV_OK) exit
          call csv_write_record(unit, this%data(first_row + r, :), rules, r == 0_i8 .and. .not. allocated(this%header), failure)
        end do
        close(unit, iostat=ios, iomsg=io_detail)
        if (failure%code == CSV_OK .and. ios /= 0) call csv_set_failure(failure, CSV_ERR_IO, io_detail)
        if (failure%code /= CSV_OK .and. failure%describe) &
          failure%detail = trim(failure%detail) // ' (output may be incomplete)'
      else
        call csv_set_failure(failure, CSV_ERR_IO, io_detail)
      end if
    end if
    call csv_report(failure, 'csv_table%write', stat, errmsg, filename)
  end subroutine csv_table_write

  !> \brief Check array shapes before writing or resolving column indices.
  pure subroutine csv_validate_table(table, need_header, failure)
    class(csv_table), intent(in) :: table !< Table whose public arrays are checked.
    logical, intent(in) :: need_header !< Require a header and one-based columns for name lookup.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    integer(i8) :: width

    if (.not. allocated(table%data)) then
      call csv_set_failure(failure, CSV_ERR_STATE, 'table data is unallocated')
      return
    end if

    width = size(table%data, dim=2, kind=i8)
    if (allocated(table%header)) then
      if (width == 0_i8 .or. size(table%header, kind=i8) /= width) then
        call csv_set_failure(failure, CSV_ERR_SHAPE, 'header must match a positive data width')
      else if (need_header .and. lbound(table%data, dim=2, kind=i8) /= 1_i8) then
        call csv_set_failure(failure, CSV_ERR_SHAPE, 'column lookup requires a one-based data column axis')
      else if (need_header .and. width > int(huge(0_i4), i8)) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'table width exceeds the supported column index range')
      end if
    else if (need_header) then
      call csv_set_failure(failure, CSV_ERR_HEADER, 'table has no header')
    else if ((width == 0_i8) .neqv. (size(table%data, dim=1, kind=i8) == 0_i8)) then
      call csv_set_failure(failure, CSV_ERR_SHAPE, 'a headerless table must have two positive dimensions or shape (0,0)')
    end if
  end subroutine csv_validate_table

  !> \brief Write one record in column order and terminate it with LF.
  subroutine csv_write_record(unit, cells, rules, first_record, failure)
    integer, intent(in) :: unit !< Open output stream unit.
    type(string), intent(in) :: cells(:) !< Record fields in column order.
    type(csv_dialect), intent(in) :: rules !< Validated delimiter and quoting rules.
    logical, intent(in) :: first_record !< Whether the next field begins the file.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    character(:), allocatable :: text
    character(512) :: io_detail
    integer :: ios, code
    integer(i8) :: c
    logical :: needs_quotes

    ios = 0
    do c = 1_i8, size(cells, kind=i8)
      call cells(c)%get(text, stat=code)
      if (code /= STRING_OK) then
        call csv_set_failure(failure, CSV_ERR_ALLOC, 'could not copy a field for writing')
        return
      end if
      if (c > 1_i8) then
        write(unit, iostat=ios, iomsg=io_detail) rules%delimiter
        if (ios /= 0) exit
      end if
      needs_quotes = scan(text, rules%delimiter // rules%quotechar // cr // lf) /= 0
      if (size(cells, kind=i8) == 1_i8 .and. len(text) == 0) needs_quotes = .true.
      if (first_record .and. c == 1_i8 .and. len(text) >= len(bom)) then
        if (text(:len(bom)) == bom) needs_quotes = .true.
      end if
      if (needs_quotes) then
        call csv_write_quoted(unit, text, rules%quotechar, ios, io_detail)
      else if (len(text) > 0) then
        write(unit, iostat=ios, iomsg=io_detail) text
      end if
      if (ios /= 0) exit
    end do
    if (ios == 0) write(unit, iostat=ios, iomsg=io_detail) lf
    if (ios /= 0) call csv_set_failure(failure, CSV_ERR_IO, io_detail)
  end subroutine csv_write_record

  !> \brief Emit a quoted field, doubling each embedded quote.
  subroutine csv_write_quoted(unit, text, quotechar, ios, io_detail)
    integer, intent(in) :: unit !< Open output stream unit.
    character(*), intent(in) :: text !< Exact field text.
    character, intent(in) :: quotechar !< Delimiting and escaped character.
    integer, intent(out) :: ios !< Stream I/O status.
    character(*), intent(out) :: io_detail !< I/O diagnostic on failure.
    integer :: start, next

    write(unit, iostat=ios, iomsg=io_detail) quotechar
    if (ios /= 0) return
    start = 1
    do while (start <= len(text))
      next = index(text(start:), quotechar)
      if (next == 0) then
        write(unit, iostat=ios, iomsg=io_detail) text(start:)
        if (ios /= 0) return
        exit
      end if
      next = start + (next - 1)
      write(unit, iostat=ios, iomsg=io_detail) text(start:next), quotechar
      if (ios /= 0) return
      start = next + 1
    end do
    write(unit, iostat=ios, iomsg=io_detail) quotechar
  end subroutine csv_write_quoted

  !> \brief Validate the supported delimiter and quoting options.
  pure subroutine csv_validate_dialect(rules, failure)
    type(csv_dialect), intent(in) :: rules !< Caller-selected dialect.
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    integer :: delimiter, quotechar

    delimiter = iachar(rules%delimiter)
    quotechar = iachar(rules%quotechar)
    if (rules%delimiter /= tab .and. (delimiter < 32 .or. delimiter > 126)) then
      call csv_set_failure(failure, CSV_ERR_DIALECT, 'delimiter must be printable ASCII or tab')
    else if (quotechar < 32 .or. quotechar > 126) then
      call csv_set_failure(failure, CSV_ERR_DIALECT, 'quote character must be printable ASCII')
    else if (rules%delimiter == rules%quotechar) then
      call csv_set_failure(failure, CSV_ERR_DIALECT, 'delimiter and quote character must be distinct')
    end if
  end subroutine csv_validate_dialect

  !> \brief Set a status and optionally record its diagnostic.
  pure subroutine csv_set_failure(failure, code, detail)
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    integer, intent(in) :: code !< CSV status code.
    character(*), intent(in) :: detail !< Diagnostic detail.
    failure%code = code
    if (failure%describe) failure%detail = detail
  end subroutine csv_set_failure

  !> \brief Set a parsing or structure failure at a physical line and logical record.
  subroutine csv_record_failure(failure, code, line, previous, detail)
    type(csv_failure), intent(inout) :: failure !< Aggregate status and diagnostic.
    integer, intent(in) :: code !< CSV status code.
    integer(i8), intent(in) :: line !< Physical line where the record started.
    integer(i4), intent(in) :: previous !< Count of previous retained records.
    character(*), intent(in) :: detail !< Diagnostic detail.

    failure%code = code
    if (failure%describe) failure%detail = 'line ' // csv_decimal(line) // ', record ' // &
      csv_decimal(int(previous, i8) + 1_i8) // ': ' // detail
  end subroutine csv_record_failure

  !> \brief Format a source coordinate in decimal.
  function csv_decimal(value) result(text)
    integer(i8), intent(in) :: value !< Coordinate or count.
    character(:), allocatable :: text
    character(24) :: buffer

    write(buffer, '(i0)') value
    text = trim(buffer)
  end function csv_decimal

  !> \brief Quote a bounded token for display, escaping line breaks and control bytes.
  pure function csv_preview(token) result(text)
    character(*), intent(in) :: token !< Offending field or header name.
    character(:), allocatable :: text
    character(324) :: buffer
    character(*), parameter :: hex = '0123456789ABCDEF', slash = achar(92)
    integer :: i, pos, byte, upper, lower

    buffer(1:1) = '"'
    pos = 2
    do i = 1, min(len(token), 80)
      select case (token(i:i))
      case (lf)
        buffer(pos:pos+1) = slash // 'n'
        pos = pos + 2
      case (cr)
        buffer(pos:pos+1) = slash // 'r'
        pos = pos + 2
      case (tab)
        buffer(pos:pos+1) = slash // 't'
        pos = pos + 2
      case ('"', slash)
        buffer(pos:pos+1) = slash // token(i:i)
        pos = pos + 2
      case default
        byte = iachar(token(i:i))
        if (byte < 32 .or. byte == 127) then
          upper = byte / 16 + 1
          lower = mod(byte, 16) + 1
          buffer(pos:pos+3) = slash // 'x' // hex(upper:upper) // hex(lower:lower)
          pos = pos + 4
        else
          buffer(pos:pos) = token(i:i)
          pos = pos + 1
        end if
      end select
    end do
    buffer(pos:pos) = '"'
    text = buffer(:pos)
    if (len(token) > 80) text = text // '...'
  end function csv_preview

  !> \brief Deliver a public diagnostic or terminate when both outputs are absent.
  subroutine csv_report(failure, operation, stat, errmsg, filename)
    type(csv_failure), intent(in) :: failure !< Aggregate status and diagnostic.
    character(*), intent(in) :: operation !< Name of the checked binding.
    integer, optional, intent(out) :: stat !< Operation status.
    character(*), optional, intent(out) :: errmsg !< Caller diagnostic buffer, blank on success.
    character(*), optional, intent(in) :: filename !< Input or output path.
    character(:), allocatable :: detail

    if (present(stat)) stat = failure%code
    if (present(errmsg)) errmsg = ''
    if (failure%code == CSV_OK .or. .not. failure%describe) return

    detail = trim(failure%detail)
    if (present(filename)) detail = trim(filename) // ': ' // detail
    if (present(errmsg)) then
      errmsg = detail
    else if (.not. present(stat)) then
      call error_message(operation, ': ', detail)
    end if
  end subroutine csv_report
end module mo_csv
