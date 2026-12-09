module test_mo_csv
  use funit
  use mo_csv, only: csv_table, csv_dialect, CSV_OK, CSV_ERR_IO, CSV_ERR_DIALECT, CSV_ERR_SYNTAX, CSV_ERR_SHAPE, &
    CSV_ERR_HEADER, CSV_ERR_STATE
  use mo_kind, only: i4, i8, dp
  use mo_string, only: string, STRING_OK, STRING_ERR_SYNTAX

  implicit none

  character, parameter :: lf = achar(10), cr = achar(13), tab = achar(9)
  character(*), parameter :: bom = char(239) // char(187) // char(191)

contains

  @test
  subroutine test_empty_and_header_only()
    type(csv_table) :: table
    integer :: stat

    @assertFalse(allocated(table%data))
    @assertEqual(0_i4, table%nrows())
    @assertEqual(0_i4, table%ncols())
    call put_bytes('csv-empty.csv', '')
    call table%read('csv-empty.csv', header=.false.)
    @assertTrue(allocated(table%data))
    @assertEqual(0_i4, table%nrows())
    @assertEqual(0_i4, table%ncols())
    @assertFalse(allocated(table%header))
    @assertEqual([0, 0], shape(table%data))
    call table%write('csv-empty-out.csv')
    @assertEqual(0, len(get_bytes('csv-empty-out.csv')))

    call table%read('csv-empty.csv', stat=stat)
    @assertEqual(CSV_ERR_HEADER, stat)
    @assertTrue(allocated(table%data))
    @assertEqual([0, 0], shape(table%data))

    call put_bytes('csv-header-only.csv', lf // 'name,detail ' // cr)
    call table%read('csv-header-only.csv')
    @assertTrue(allocated(table%header))
    @assertEqual(0_i4, table%nrows())
    @assertEqual(2_i4, table%ncols())
    @assertEqual(2_i4, table%col_index('detail'))
    @assertTrue(table%header(1)%equals('name', exact=.true.))
    @assertTrue(table%header(2)%equals('detail ', exact=.true.))
    call table%write('csv-header-only-out.csv')
    @assertEqual('name,detail ' // lf, get_bytes('csv-header-only-out.csv'))
    call table%clear()
    @assertFalse(allocated(table%data))
    @assertFalse(allocated(table%header))
  end subroutine test_empty_and_header_only

  @test
  subroutine test_exact_text_and_roundtrip()
    type(csv_table) :: table, reread
    type(string), allocatable :: fields(:, :), names(:)
    character(:), allocatable :: text
    character(*), parameter :: input = bom // '"' // bom // 'clé ",note' // cr // lf // &
      '0042,"comma, ""quote""' // cr // lf // 'two' // cr // 'three"' // lf // cr // &
      '# text,!literal' // cr // '  ,' // lf // '"",""'

    call put_bytes('csv-exact.csv', input)
    call table%read('csv-exact.csv')
    @assertEqual(4_i4, table%nrows())
    names = table%header
    @assertTrue(names(1)%equals(bom // 'clé ', exact=.true.))
    fields = table%data
    @assertTrue(fields(1, 1)%equals('0042', exact=.true.))
    @assertTrue(fields(1, 2)%equals('comma, "quote"' // cr // lf // 'two' // cr // 'three', exact=.true.))
    @assertTrue(fields(2, 1)%equals('# text', exact=.true.))
    @assertTrue(fields(2, 2)%equals('!literal', exact=.true.))
    @assertTrue(fields(3, 1)%equals('  ', exact=.true.))
    @assertTrue(fields(3, 2)%is_empty())
    @assertTrue(all(fields(4, :)%is_empty()))
    fields(1, 1) = 'changed'
    names(1) = 'changed'
    @assertTrue(table%data(1, 1)%equals('0042', exact=.true.))
    @assertTrue(table%header(1)%equals(bom // 'clé ', exact=.true.))
    call table%write('csv-exact-out.csv')
    text = get_bytes('csv-exact-out.csv')
    @assertTrue(index(text, '"' // bom // 'clé ",note' // lf) == 1)
    call reread%read('csv-exact-out.csv')
    @assertTrue(reread%header(1)%equals(bom // 'clé ', exact=.true.))
    @assertTrue(reread%data(1, 2)%equals('comma, "quote"' // cr // lf // 'two' // cr // 'three', exact=.true.))
    call table%clear()
    @assertTrue(fields(3, 1)%equals('  ', exact=.true.))

    call put_bytes('csv-single-empty.csv', lf // '""' // cr // lf // ' ' // cr // lf)
    call table%read('csv-single-empty.csv', header=.false.)
    @assertEqual(2_i4, table%nrows())
    call table%write('csv-single-empty-out.csv')
    @assertEqual('""' // lf // ' ' // lf, get_bytes('csv-single-empty-out.csv'))
  end subroutine test_exact_text_and_roundtrip

  @test
  subroutine test_record_and_field_growth()
    type(csv_table) :: table
    character(*), parameter :: first = '1,2,3,4,5,6,7,8,9,10,11,12'
    character(*), parameter :: last = '12,11,10,9,8,7,6,5,4,3,2,1'
    character(:), allocatable :: output

    call put_bytes('csv-growth.csv', repeat(first // cr // lf, 25) // last)
    call table%read('csv-growth.csv', header=.false.)
    @assertEqual(26_i4, table%nrows())
    @assertEqual(12_i4, table%ncols())

    call table%write('csv-growth-out.csv')
    output = get_bytes('csv-growth-out.csv')
    @assertTrue(output == repeat(first // lf, 25) // last // lf)
  end subroutine test_record_and_field_growth

  @test
  subroutine test_chunk_boundaries()
    type(csv_table) :: table
    character(:), allocatable :: padding, text

    padding = repeat('x', 65534)
    call put_bytes('csv-chunks.csv', '"' // padding // '""' // padding // cr // lf // ' tail  "' // lf // '"next"')
    call table%read('csv-chunks.csv', header=.false.)
    @assertEqual(2_i4, table%nrows())
    text = table%data(1, 1)%str()
    @assertEqual(len(padding) * 2 + 10, len(text))
    @assertTrue(text == padding // '"' // padding // cr // lf // ' tail  ')
    text = table%data(2, 1)%str()
    @assertEqual('next', text)

    call put_bytes('csv-chunks.csv', padding // 'x' // cr // lf // 'y')
    call table%read('csv-chunks.csv', header=.false.)
    @assertEqual(2_i4, table%nrows())
    text = table%data(2, 1)%str()
    @assertEqual('y', text)
  end subroutine test_chunk_boundaries

  @test
  subroutine test_custom_dialect_and_io_errors()
    type(csv_table) :: table
    type(csv_dialect) :: dialect
    character(:), allocatable :: text
    character(*), parameter :: input = '1' // tab // "'field" // tab // "with ''quotes'''"
    integer :: stat

    dialect = csv_dialect(delimiter=tab, quotechar="'")
    call put_bytes('csv-dialect.csv', input)
    call table%read('csv-dialect.csv', header=.false., dialect=dialect)
    text = table%data(1, 2)%str()
    @assertEqual("field" // tab // "with 'quotes'", text)
    call table%write('csv-dialect-out.csv', dialect=dialect)
    @assertEqual(input // lf, get_bytes('csv-dialect-out.csv'))

    call table%read('csv-dialect.csv', dialect=csv_dialect(delimiter=lf), stat=stat)
    @assertEqual(CSV_ERR_DIALECT, stat)
    call table%read('csv-dialect.csv', dialect=csv_dialect(quotechar=cr), stat=stat)
    @assertEqual(CSV_ERR_DIALECT, stat)
    call table%write('csv-dialect-out.csv', dialect=csv_dialect(delimiter='"'), stat=stat)
    @assertEqual(CSV_ERR_DIALECT, stat)
    @assertEqual(input // lf, get_bytes('csv-dialect-out.csv'))
    call table%read('csv-nonexistent-directory/input.csv', stat=stat)
    @assertEqual(CSV_ERR_IO, stat)
    call table%write('csv-nonexistent-directory/output.csv', stat=stat)
    @assertEqual(CSV_ERR_IO, stat)
    @assertEqual(2_i4, table%ncols())
  end subroutine test_custom_dialect_and_io_errors

  @test
  subroutine test_read_failure_preserves_state()
    type(csv_table) :: table, cleared
    character(200) :: errmsg
    integer :: stat

    call put_bytes('csv-old.csv', 'id' // lf // '12')
    call table%read('csv-old.csv')
    call put_bytes('csv-malformed.csv', '1,2' // cr // lf // lf // '3')
    call table%read('csv-malformed.csv', stat=stat, errmsg=errmsg)
    @assertEqual(CSV_ERR_SHAPE, stat)
    @assertTrue(index(errmsg, 'csv-malformed.csv: line 3, record 2: expected 2 fields, found 1') > 0)

    call put_bytes('csv-malformed.csv', '1,"unclosed' // lf // 'continued')
    call table%read('csv-malformed.csv', stat=stat, errmsg=errmsg)
    @assertEqual(CSV_ERR_SYNTAX, stat)
    @assertTrue(index(errmsg, 'line 1, record 1: unterminated quoted field') > 0)
    call put_bytes('csv-malformed.csv', 'a"b')
    call table%read('csv-malformed.csv', stat=stat)
    @assertEqual(CSV_ERR_SYNTAX, stat)
    call put_bytes('csv-malformed.csv', '"a" ')
    call table%read('csv-malformed.csv', stat=stat)
    @assertEqual(CSV_ERR_SYNTAX, stat)
    call cleared%read('csv-malformed.csv', stat=stat)
    @assertEqual(CSV_ERR_SYNTAX, stat)
    @assertFalse(allocated(cleared%data))
    @assertFalse(allocated(cleared%header))
    @assertEqual(1_i4, table%nrows())
    @assertTrue(table%header(1)%equals('id', exact=.true.))
    @assertTrue(table%data(1, 1)%equals('12', exact=.true.))
  end subroutine test_read_failure_preserves_state

  @test
  subroutine test_column_lookup()
    type(csv_table) :: table, other
    type(string) :: no_names(0)
    integer(i4) :: column
    integer(i4), allocatable :: cols(:)
    character(80) :: errmsg
    character(6) :: short
    integer :: stat

    call put_bytes('csv-names.csv', ' id ,id,id ,ID,' // lf // '1,2,3,4,5')
    call table%read('csv-names.csv')
    column = table%col_index('id', stat=stat, errmsg=errmsg)
    @assertEqual(-1_i4, column)
    @assertEqual(CSV_ERR_HEADER, stat)
    @assertTrue(index(errmsg, 'ambiguous column name "id"') > 0)

    cols = table%col_index(name=[character(8) :: 'ID', ' id', 'ID'], stat=stat, errmsg=errmsg)
    @assertEqual(CSV_OK, stat)
    @assertEqual('', errmsg)
    @assertEqual([4_i4, 1_i4, 4_i4], cols)
    @assertTrue(all(table%data(1, cols) == ['4', '1', '4']))
    @assertEqual(5_i4, table%col_index(''))

    column = table%col_index(name=string('ID '), stat=stat)
    @assertEqual(CSV_OK, stat)
    @assertEqual(4_i4, column)
    other%header = [string('ID  '), string(' id'), string('ID')]
    cols = table%col_index(other%header)
    @assertEqual([4_i4, 1_i4, 4_i4], cols)

    cols = table%col_index([character(2) :: 'ID', 'id'], stat=stat)
    @assertEqual(CSV_ERR_HEADER, stat)
    @assertEqual([-1_i4, -1_i4], cols)
    cols = table%col_index([string('ID'), string('id')], stat=stat, errmsg=errmsg)
    @assertEqual(CSV_ERR_HEADER, stat)
    @assertEqual([-1_i4, -1_i4], cols)
    @assertTrue(index(errmsg, 'ambiguous column name "id"') > 0)
    column = table%col_index('Id', stat=stat, errmsg=short)
    @assertEqual(-1_i4, column)
    @assertEqual(CSV_ERR_HEADER, stat)
    @assertEqual('unknow', short)
    cols = table%col_index([character(2) ::], stat=stat)
    @assertEqual(CSV_OK, stat)
    @assertEqual(0, size(cols))
    cols = table%col_index(no_names, stat=stat)
    @assertEqual(CSV_OK, stat)
    @assertEqual(0, size(cols))

    call table%read('csv-names.csv', header=.false.)
    @assertFalse(allocated(table%header))
    column = table%col_index('ID', stat=stat)
    @assertEqual(-1_i4, column)
    @assertEqual(CSV_ERR_HEADER, stat)

    table%header = string(['ID'])
    cols = table%col_index(['ID'], stat=stat)
    @assertEqual([-1_i4], cols)
    @assertEqual(CSV_ERR_SHAPE, stat)
    deallocate(table%data)
    column = table%col_index('ID', stat=stat)
    @assertEqual(-1_i4, column)
    @assertEqual(CSV_ERR_STATE, stat)
    allocate(table%data(1, 0:0))
    column = table%col_index('ID', stat=stat)
    @assertEqual(-1_i4, column)
    @assertEqual(CSV_ERR_SHAPE, stat)
  end subroutine test_column_lookup

  @test
  subroutine test_native_slice_conversion()
    type(csv_table) :: table
    integer(i4) :: cols(2)
    integer(i8) :: ids(2)
    real(dp) :: values(2, 2)
    integer :: field_stat(2, 2)

    call put_bytes('csv-types.csv', 'id,clay,note' // lf // &
      '2147483648,4,"bad' // lf // 'note"' // lf // '2147483649,wrong,unrelated')
    call table%read('csv-types.csv')
    cols = table%col_index(['id  ', 'clay'])
    call table%data(:, cols(1))%get(ids)
    @assertEqual([2147483648_i8, 2147483649_i8], ids)

    call table%data([2_i4, 1_i4], cols)%get(values, stat=field_stat)
    @assertTrue(all(field_stat(:, 1) == STRING_OK))
    @assertEqual(STRING_ERR_SYNTAX, field_stat(1, 2))
    @assertEqual(STRING_OK, field_stat(2, 2))
    @assertEqual(2147483649.0_dp, values(1, 1))
    @assertEqual(4.0_dp, values(2, 2))
  end subroutine test_native_slice_conversion

  @test
  subroutine test_write_caller_built_table()
    type(csv_table) :: table
    character(*), parameter :: path = 'csv-built.csv'

    table%header = string(['label', 'value'])
    allocate(table%data(-1:0, 2))
    @assertEqual(2_i4, table%nrows())
    @assertEqual(2_i4, table%ncols())
    table%data(-1, 1) = 'first,soil'
    table%data(0, 1) = 'second'
    call table%data(:, 2)%set([12_i4, 34_i4])
    call table%write(path)
    @assertEqual('label,value' // lf // '"first,soil",12' // lf // 'second,34' // lf, get_bytes(path))

    call table%read(path)
    @assertTrue(table%data(1, 1)%equals('first,soil', exact=.true.))
    @assertTrue(table%data(2, 2)%equals('34', exact=.true.))
    deallocate(table%data)
    allocate(table%data(0, 2))
    @assertEqual(0_i4, table%nrows())
    @assertEqual(2_i4, table%ncols())
    call table%write(path)
    @assertEqual('label,value' // lf, get_bytes(path))
  end subroutine test_write_caller_built_table

  @test
  subroutine test_invalid_write_preserves_destination()
    type(csv_table) :: table
    character(*), parameter :: path = 'csv-preserve-destination.csv', original = 'keep this file'
    integer :: stat

    call put_bytes(path, original)
    call table%write(path, stat=stat)
    @assertEqual(CSV_ERR_STATE, stat)

    allocate(table%data(1, 0))
    call table%write(path, stat=stat)
    @assertEqual(CSV_ERR_SHAPE, stat)
    deallocate(table%data)
    allocate(table%data(0, 2))
    call table%write(path, stat=stat)
    @assertEqual(CSV_ERR_SHAPE, stat)
    table%header = string(['id'])
    call table%write(path, stat=stat)
    @assertEqual(CSV_ERR_SHAPE, stat)

    call table%clear()
    allocate(table%data(0, 0), table%header(0))
    call table%write(path, stat=stat)
    @assertEqual(CSV_ERR_SHAPE, stat)
    @assertEqual(original, get_bytes(path))
  end subroutine test_invalid_write_preserves_destination

  subroutine put_bytes(path, bytes)
    character(*), intent(in) :: path, bytes
    integer :: unit

    open(newunit=unit, file=path, status='replace', access='stream', form='unformatted', action='write')
    if (len(bytes) > 0) write(unit) bytes
    close(unit)
  end subroutine put_bytes

  function get_bytes(path) result(bytes)
    character(*), intent(in) :: path
    character(:), allocatable :: bytes
    integer :: unit, length

    open(newunit=unit, file=path, status='old', access='stream', form='unformatted', action='read')
    inquire(unit=unit, size=length)
    allocate(character(length) :: bytes)
    if (length > 0) read(unit) bytes
    close(unit)
  end function get_bytes
end module test_mo_csv
