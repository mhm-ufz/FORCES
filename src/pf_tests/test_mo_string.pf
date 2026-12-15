module test_mo_string
  use funit
  use, intrinsic :: ieee_arithmetic, only: ieee_get_underflow_mode, ieee_is_negative, ieee_positive_inf, &
    ieee_set_underflow_mode, ieee_support_denormal, ieee_support_underflow_control, ieee_value
  use, intrinsic :: ieee_exceptions, only: ieee_get_halting_mode, ieee_overflow, ieee_support_halting, ieee_underflow
  use mo_datetime, only: puredate, puretime, datetime
  use mo_kind, only: i1, i2, i4, i8, sp, dp, spc, dpc, lgt, mold_i1, mold_i2, mold_i4, mold_i8, mold_sp, mold_dp, &
    mold_spc, mold_dpc, mold_lgt, mold_char
  use mo_string, only: string
  use mo_string_conversion, only: parse_value, STRING_OK, STRING_ERR_SYNTAX, STRING_ERR_RANGE

  implicit none

contains

  @test
  subroutine test_formatted_output()
    type(string) :: values(3)
    character(32) :: output, errmsg
    integer :: stat

    values(1) = ' a  '
    values(2) = ''
    write(output, '(a,3(dt,a),i0)', iostat=stat) '[', values(1), '][', values(2), '][', values(3), ']', 42
    @assertEqual(0, stat)
    @assertEqual('[ a  ][][]42', trim(output))

    values(1) = 'two words'
    write(output, *, iostat=stat) values(1)
    @assertEqual(0, stat)
    @assertEqual('two words', trim(adjustl(output)))

    errmsg = ''
    write(output, '(dt(4))', iostat=stat, iomsg=errmsg) values(1)
    @assertTrue(stat > 0)
    @assertTrue(len_trim(errmsg) > 0)
  end subroutine test_formatted_output

  @test
  subroutine test_exact_storage()
    type(string) :: value, duplicate
    character(:), allocatable :: chars
    character(*), parameter :: sample = ' 0042' // achar(9) // achar(10) // 'ä '
    integer :: stat
    character(32) :: errmsg

    @assertTrue(value%is_empty())
    @assertEqual(0, value%len_trim())
    chars = value%str()
    @assertTrue(allocated(chars))
    @assertEqual(0, len(chars))
    stat = -1
    errmsg = 'stale'
    call value%get(chars, stat, errmsg)
    @assertTrue(allocated(chars))
    @assertEqual(0, len(chars))
    @assertEqual(STRING_OK, stat)
    @assertEqual('', errmsg)

    value = '  '
    @assertFalse(value%is_empty())
    @assertTrue(value == '')
    @assertFalse(value%equals(''))
    value = string(sample)
    chars = value%str()
    @assertEqual(len(sample), len(chars))
    @assertEqual(sample, chars)
    duplicate = value
    value = value
    @assertTrue(value%equals(sample))
    call value%set(repeat('x', 8192))
    @assertEqual(8192, value%len())
    @assertTrue(duplicate%equals(sample))
    call duplicate%get(chars)
    @assertEqual(len(sample), len(chars))
    @assertEqual(sample, chars)
    call duplicate%clear()
    @assertTrue(duplicate%is_empty())
  end subroutine test_exact_storage

  @test
  subroutine test_elemental_operators()
    type(string) :: words(2, 2), same(2, 2), later(2, 2), combined(2, 2)
    type(string), allocatable :: varying(:), copied(:)

    words = string(reshape(['a ', 'ab', 'a ', 'ab'], [2, 2]))
    same = words
    later = 'z'
    @assertTrue(all(words == same))
    @assertTrue(all(words == reshape(['a ', 'ab', 'a ', 'ab'], [2, 2])))
    @assertTrue(all(reshape(['a ', 'ab', 'a ', 'ab'], [2, 2]) == words))
    @assertTrue(all(words /= later .and. words /= 'z' .and. 'z' /= words))
    @assertTrue(all(words < later .and. words < 'z' .and. 'a' < later))
    @assertTrue(all(words <= same .and. words <= 'ab' .and. 'a' <= words))
    @assertTrue(all(later > words .and. later > 'a' .and. 'z' > words))
    @assertTrue(all(same >= words .and. words >= 'a' .and. 'ab' >= words))

    combined = ' ' // words // same // ' '
    @assertTrue(all(combined%len() == 6))
    @assertTrue(combined(1,1)%equals(' a a  '))
    @assertTrue(combined(2,1)%equals(' abab '))
    @assertTrue(words(1,1) == 'a')
    @assertFalse(words(1,1)%equals('a'))
    @assertTrue(words(1,1)%equals(string('a'), exact=.false.))

    varying = [string('q'), string('longer'), string('')]
    copied = varying
    varying = [string('changed')]
    @assertEqual(1, size(varying))
    @assertTrue(all(copied%len() == [1, 6, 0]))
    call copied%clear()
    @assertTrue(all(copied%is_empty()))
  end subroutine test_elemental_operators

  @test
  subroutine test_manipulation_and_search()
    type(string) :: text, transformed(2), words(2), empty
    character(*), parameter :: utf8 = 'ä'

    words = [string(' Aa' // utf8 // '  '), string('Bb ')]
    transformed = words%to_lower()
    @assertTrue(transformed(1)%equals(' aa' // utf8 // '  '))
    @assertTrue(transformed(2)%equals('bb '))
    transformed = words%to_upper()
    @assertTrue(transformed(1)%equals(' AA' // utf8 // '  '))
    transformed = words%substring(2, [3, 10])
    @assertTrue(transformed(1)%equals('Aa'))
    @assertTrue(transformed(2)%equals('b '))

    text = ' aba '
    transformed(1) = text%substring(-2, 2)
    transformed(2) = text%substring(4, 3)
    @assertTrue(transformed(1)%equals(' a'))
    @assertTrue(transformed(2)%is_empty())
    transformed(1) = empty%substring(1, 2)
    @assertTrue(transformed(1)%is_empty())
    transformed(1) = text%trim()
    @assertTrue(transformed(1)%equals(' aba'))
    transformed(1) = text%adjustl()
    @assertTrue(transformed(1)%equals('aba  '))
    transformed(1) = text%adjustr()
    @assertTrue(transformed(1)%equals('  aba'))
    @assertEqual(2, text%index('a'))
    @assertEqual(4, text%index(string('a'), back=.true.))
    @assertEqual(2, text%scan(string('ab')))
    @assertEqual(4, text%scan('ab', back=.true.))
    @assertEqual(3, text%verify(' a'))
    @assertEqual(4, text%verify(string(' b'), back=.true.))
    @assertEqual(1, empty%index(''))
    @assertEqual(0, empty%scan('a'))
    @assertEqual(0, empty%verify(''))
  end subroutine test_manipulation_and_search

  @test
  subroutine test_transfer_allocations()
    type(string) :: value
    character(:), allocatable :: buffer
    integer :: source, destination

    do destination = 0, 2
      do source = 0, 2
        call value%clear()
        if (destination == 1) value = ''
        if (destination == 2) value = 'old'
        if (allocated(buffer)) deallocate(buffer)
        if (source == 1) buffer = ''
        if (source == 2) buffer = '  new  '
        call value%move_from(buffer)
        @assertFalse(allocated(buffer))
        if (source == 2) then
          @assertTrue(value%equals('  new  '))
        else
          @assertTrue(value%is_empty())
        end if
        if (destination == 1) buffer = ''
        if (destination == 2) buffer = 'old'
        call value%move_to(buffer)
        @assertTrue(value%is_empty())
        @assertTrue(allocated(buffer) .eqv. (source /= 0))
        if (source == 1) then
          @assertEqual(0, len(buffer))
        else if (source == 2) then
          @assertEqual(7, len(buffer))
          @assertEqual('  new  ', buffer)
        end if
      end do
    end do
  end subroutine test_transfer_allocations

  @test
  subroutine test_integer_kinds()
    intrinsic :: not
    type(string) :: text
    integer(i1) :: small
    integer(i2) :: medium
    integer(i4) :: large
    integer(i8) :: wide
    integer :: stat

    text = '+00127'
    call text%get(small, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(small == huge(0_i1))
    text = '128'
    call text%get(small, stat)
    @assertEqual(STRING_ERR_RANGE, stat)
    text = '-32768'
    call text%get(medium, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(medium == not(huge(0_i2)))
    text = '-32769'
    call text%get(medium, stat)
    @assertEqual(STRING_ERR_RANGE, stat)
    text = '2147483647'
    call text%get(large, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(large == huge(0_i4))
    text = '2147483648'
    call text%get(large, stat)
    @assertEqual(STRING_ERR_RANGE, stat)
    call text%get(wide, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(wide == 2147483648_i8)
    text = '9223372036854775808'
    call text%get(wide, stat)
    @assertEqual(STRING_ERR_RANGE, stat)
    text = '-9223372036854775808'
    call text%get(wide, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(wide == not(huge(0_i8)))

    call text%set(not(huge(0_i1)), stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(text%equals('-128'))
    call text%set(huge(0_i2), stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(text%equals('32767'))
    call text%set(not(huge(0_i4)), stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(text%equals('-2147483648'))
    call text%set(wide, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(text%equals('-9223372036854775808'))
  end subroutine test_integer_kinds

  @test
  subroutine test_typed_array_diagnostics()
    type(string) :: text(2, 2), empty(0), scalar
    integer :: stat(2, 2), empty_stat(0), single_stat
    real(dp) :: results(2, 2), empty_values(0), single
    logical(lgt) :: flag
    character(16) :: errmsg(2, 2)
    character(0) :: zero_width
    character(:), allocatable :: buffer

    text(1,1) = achar(9) // '1.25 '
    text(2,1) = '1 2'
    text(1,2) = '+5.D-1'
    text(2,2) = '1,2'
    errmsg = 'stale'
    call text%get(results, stat, errmsg)
    @assertEqual([STRING_OK, STRING_ERR_SYNTAX, STRING_OK, STRING_ERR_SYNTAX], reshape(stat, [4]))
    @assertTrue(results(1,1) == 1.25_dp .and. results(1,2) == 0.5_dp)
    @assertEqual('', errmsg(1,1))
    @assertEqual('invalid syntax', errmsg(2,1))
    call empty%get(empty_values, empty_stat)
    call empty%set(empty_values, empty_stat)

    scalar = '2*1'
    buffer = '????????'
    call scalar%get(single, errmsg=buffer)
    @assertEqual(8, len(buffer))
    @assertEqual('invalid ', buffer)
    call scalar%get(single, single_stat, zero_width)
    @assertEqual(STRING_ERR_SYNTAX, single_stat)
    scalar = achar(9) // '.TrUe.' // achar(9)
    call scalar%get(flag, errmsg=buffer)
    @assertEqual('', buffer)
    @assertTrue(flag)
    call scalar%set(.false._lgt)
    @assertTrue(scalar%equals('false'))
    scalar = '1'
    call scalar%get(flag, single_stat)
    @assertEqual(STRING_ERR_SYNTAX, single_stat)
  end subroutine test_typed_array_diagnostics

  @test
  subroutine test_invalid_numeric_tokens()
    character(*), parameter :: invalid_reals(*) = [character(8) :: '', '.', '+', '1d', '1D+', '1D.2', '1-2', &
      '1_000', '1/2', '2*1', '1 !note', '1,2', '1 2', '1.2.3', '4' // achar(10)]
    character(*), parameter :: invalid_integers(*) = [character(5) :: '', '-', '4.2', '3d1', '1 2', '1,2', '2*1', '/']
    real(sp) :: reals(size(invalid_reals))
    integer(i4) :: integers(size(invalid_integers))
    integer :: real_stat(size(invalid_reals)), int_stat(size(invalid_integers))

    call parse_value(invalid_reals, reals, real_stat)
    call parse_integers_pure(invalid_integers, integers, int_stat)
    @assertTrue(all(real_stat == STRING_ERR_SYNTAX))
    @assertTrue(all(int_stat == STRING_ERR_SYNTAX))
  end subroutine test_invalid_numeric_tokens

  @test
  subroutine test_real_round_trips()
    type(string) :: text, texts(2)
    real(sp) :: single
    real(dp) :: double, largest, subnormal, values(2)
    integer :: stat, subnormal_set_stat, subnormal_get_stat, statuses(2)
    logical :: gradual, controls_underflow
    character(32) :: errmsg(2)

    call text%set(huge(0.0_sp), stat)
    @assertEqual(STRING_OK, stat)
    call text%get(single, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(single == huge(0.0_sp))
    largest = huge(0.0_dp)
    call text%set(largest, stat)
    @assertEqual(STRING_OK, stat)
    call text%get(double, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(double == largest)
    if (ieee_support_denormal(0.0_dp)) then
      controls_underflow = ieee_support_underflow_control(0.0_dp)
      if (controls_underflow) then
        call ieee_get_underflow_mode(gradual)
        call ieee_set_underflow_mode(.true.)
      end if
      subnormal = transfer(1_i8, 0.0_dp)
      call text%set(subnormal, subnormal_set_stat)
      call text%get(double, subnormal_get_stat)
      if (controls_underflow) call ieee_set_underflow_mode(gradual)
      @assertEqual(STRING_OK, subnormal_set_stat)
      @assertEqual(STRING_OK, subnormal_get_stat)
      @assertTrue(transfer(double, 0_i8) == 1_i8)
    end if
    texts = 'original'
    values = [1.5_dp, ieee_value(0.0_dp, ieee_positive_inf)]
    call texts%set(values, statuses, errmsg)
    @assertEqual(STRING_OK, statuses(1))
    @assertEqual(STRING_ERR_RANGE, statuses(2))
    @assertEqual('', errmsg(1))
    @assertEqual('value out of range', errmsg(2))
    @assertTrue(texts(2)%equals('original'))
    call texts(1)%get(double, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(double == 1.5_dp)
    text = '-NaN'
    call text%get(double, stat)
    @assertEqual(STRING_ERR_RANGE, stat)
  end subroutine test_real_round_trips

  @test
  subroutine test_signed_zero_round_trips()
    type(string) :: text
    real(sp) :: single
    real(dp) :: double
    integer :: stat

    text = '-0.0e1000'
    call text%get(single, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(single == 0.0_sp .and. ieee_is_negative(single))
    call text%set(single, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(text%equals('-0'))
    call text%get(double, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(double == 0.0_dp .and. ieee_is_negative(double))
    call text%set(double, stat)
    @assertEqual(STRING_OK, stat)
    @assertTrue(text%equals('-0'))
  end subroutine test_signed_zero_round_trips

  @test
  subroutine test_real_range_errors()
    real(dp) :: values(2)
    integer :: stat(2)
    logical :: halting

    if (ieee_support_halting(ieee_overflow)) then
      call ieee_get_halting_mode(ieee_overflow, halting)
      if (halting) return
    end if
    if (ieee_support_halting(ieee_underflow)) then
      call ieee_get_halting_mode(ieee_underflow, halting)
      if (halting) return
    end if
    call parse_value(['1e+999', '1e-999'], values, stat)
    @assertEqual([STRING_ERR_RANGE, STRING_ERR_RANGE], stat)
  end subroutine test_real_range_errors

  pure subroutine parse_integers_pure(text, value, stat)
    character(*), intent(in) :: text(:)
    integer(i4), intent(out) :: value(:)
    integer, intent(out) :: stat(:)

    call parse_value(text, value, stat)
  end subroutine parse_integers_pure

  @test
  subroutine test_datetime_conversion()
    type(string) :: text(2)
    type(datetime) :: values(2), expected
    integer :: stat(2)

    text = [string('2000-2-29T3:04'), string('2001-02-29')]
    call text%get(values, stat)
    expected = datetime(2000, 2, 29, 3, 4)
    @assertEqual(STRING_OK, stat(1))
    @assertEqual(STRING_ERR_RANGE, stat(2))
    @assertTrue(values(1) == expected)
    values(2) = expected
    values(2)%month = 13_i4
    call text%set(values, stat)
    @assertEqual(STRING_OK, stat(1))
    @assertEqual(STRING_ERR_RANGE, stat(2))
    @assertTrue(text(1)%equals('2000-02-29 03:04:00'))
    @assertTrue(text(2)%equals('2001-02-29'))
  end subroutine test_datetime_conversion

  @test
  subroutine test_date_and_time_conversion()
    type(string) :: text(2)
    type(puredate) :: dates(2)
    type(puretime) :: times(2)
    integer :: stat(2)
    character(32) :: errmsg(2)

    text = [string('2000-2-29'), string('1900-2-29')]
    call text%get(dates, stat)
    @assertEqual([STRING_OK, STRING_ERR_RANGE], stat)
    @assertTrue(dates(1) == puredate(2000_i4, 2_i4, 29_i4))
    dates(2) = dates(1)
    dates(2)%year = 1900_i4
    call text%set(dates, stat, errmsg)
    @assertEqual([STRING_OK, STRING_ERR_RANGE], stat)
    @assertEqual('value out of range', errmsg(2))
    @assertTrue(text(1)%equals('2000-02-29'))
    @assertTrue(text(2)%equals('1900-2-29'))

    text = [string('3:04'), string('03:04:00Z')]
    call text%get(times, stat, errmsg)
    @assertEqual([STRING_OK, STRING_ERR_SYNTAX], stat)
    @assertEqual('', errmsg(1))
    @assertEqual('invalid syntax', errmsg(2))
    @assertTrue(times(1) == puretime(3_i4, 4_i4, 0_i4))
    times(2) = times(1)
    times(2)%hour = 24_i4
    call text%set(times, stat)
    @assertEqual([STRING_OK, STRING_ERR_RANGE], stat)
    @assertTrue(text(1)%equals('03:04:00'))
    @assertTrue(text(2)%equals('03:04:00Z'))
  end subroutine test_date_and_time_conversion

  @test
  subroutine test_mold_kinds()
    integer, parameter :: kinds(*) = [kind(mold_i1), kind(mold_i2), kind(mold_i4), kind(mold_i8), &
      kind(mold_sp), kind(mold_dp), kind(mold_spc), kind(mold_dpc), kind(mold_lgt)]
    character(len(mold_char)), parameter :: empty = mold_char

    @assertTrue(all(kinds == [i1, i2, i4, i8, sp, dp, spc, dpc, lgt]))
    @assertEqual(0, len(empty))
  end subroutine test_mold_kinds

end module test_mo_string
