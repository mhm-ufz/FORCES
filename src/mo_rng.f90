!> \file mo_rng.f90
!> \copybrief mo_rng

!> \brief Explicit-state pseudo-random number generation.
!> \details Provides xoshiro256** uniform and Gaussian random numbers for
!! independent, restartable streams.
!> \authors CHS Developers
!> \date Aug 2026
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_statistics
module mo_rng

  use mo_kind, only : i4, i8, dp

  implicit none

  private

  ! Written in 2018 by David Blackman and Sebastiano Vigna (vigna@acm.org).
  ! To the extent possible under law, the authors have dedicated all
  ! copyright and related and neighboring rights in the xoshiro256**
  ! reference implementation to the public domain worldwide. The software
  ! is distributed without any warranty under CC0 1.0:
  ! https://creativecommons.org/publicdomain/zero/1.0/
  ! Source: https://prng.di.unimi.it/xoshiro256starstar.c
  ! Seed expansion follows Sebastiano Vigna's SplitMix64 reference, dedicated to the public domain.
  ! Source: https://prng.di.unimi.it/splitmix64.c

  !> Number of integer(i8) words used to checkpoint one random stream.
  integer(i4), parameter, public :: rng_state_size = 6_i4

  integer(i8), parameter :: mask32 = 4294967295_i8
  integer(i8), parameter :: splitmix_gamma = -7046029254386353131_i8
  integer(i8), parameter :: splitmix_multiplier_1 = -4658895280553007687_i8
  integer(i8), parameter :: splitmix_multiplier_2 = -7723592293110705685_i8
  real(dp), parameter :: two_to_minus_53 = 1.0_dp / 9007199254740992.0_dp
  ! SplitMix64 expansion of seed 1 with an empty Gaussian cache.
  integer(i8), parameter :: default_state(rng_state_size) = [ &
      -7995527694508729151_i8, -4689498862643123097_i8, &
      -534904783426661026_i8, 8196980753821780235_i8, 0_i8, 0_i8]

  !> \brief One explicit, independently restartable random-number stream.
  !> \details Each instance owns its state. A default-constructed stream starts at seed 1.
  !! Drawing a value advances that instance. To resume the same stream, save and restore
  !! all \ref mo_rng::rng_state_size "rng_state_size" words, including the cached Gaussian draw.
  type, public :: rng_t
    private
    integer(i8) :: state(rng_state_size) = default_state
  contains
    procedure, public :: initialize => rng_initialize
    procedure, public :: uniform => rng_uniform
    procedure, public :: normal => rng_normal
    procedure, public :: get_state => rng_get_state
    procedure, public :: set_state => rng_set_state
  end type rng_t

  public :: get_timeseed

  !> \brief Seed a scalar or vector of 32- or 64-bit integers from the clock.
  interface get_timeseed
    module procedure get_timeseed_i4, get_timeseed_i8, get_timeseed_i4_vector, get_timeseed_i8_vector
  end interface get_timeseed

contains

  !> \brief Generate a scalar 32-bit seed from the current time of day.
  subroutine get_timeseed_i4(seed)

    integer(i4), intent(out) :: seed !< Milliseconds since local midnight

    integer(i4) :: values(8)

    call date_and_time(values = values)
    seed = ((values(5) * 60_i4 + values(6)) * 60_i4 + values(7)) * 1000_i4 + values(8)

  end subroutine get_timeseed_i4

  !> \brief Generate a scalar 64-bit seed from the current date and time.
  subroutine get_timeseed_i8(seed)

    integer(i8), intent(out) :: seed !< Seed derived from the local calendar and clock

    integer(i4) :: values(8)

    call date_and_time(values = values)
    seed = int(values(1), i8) * 10000000000000_i8 + &
            int(values(2), i8) * 100000000000_i8 + &
            int(values(3), i8) * 1000000000_i8 + &
            int(values(5), i8) * 10000000_i8 + &
            int(values(6), i8) * 100000_i8 + &
            int(values(7), i8) * 1000_i8 + &
            int(values(8), i8)

  end subroutine get_timeseed_i8

  !> \brief Generate 32-bit seeds spaced by 1000 from a clock-derived seed.
  subroutine get_timeseed_i4_vector(seed)

    integer(i4), intent(out) :: seed(:) !< Seeds to fill, possibly empty

    integer(i8), parameter :: max_seed = int(huge(0_i4), i8)
    integer(i8) :: next_seed
    integer(i4) :: i

    if (size(seed) == 0) return
    call get_timeseed_i4(seed(1))
    do i = 2, size(seed)
      next_seed = int(seed(i - 1), i8) + 1000_i8
      if (next_seed > max_seed) next_seed = next_seed - 2_i8 * (max_seed + 1_i8)
      seed(i) = int(next_seed, i4)
    end do

  end subroutine get_timeseed_i4_vector

  !> \brief Generate 64-bit seeds spaced by 1000 from a clock-derived seed.
  subroutine get_timeseed_i8_vector(seed)

    integer(i8), intent(out) :: seed(:) !< Seeds to fill, possibly empty

    integer(i4) :: i

    if (size(seed) == 0) return
    call get_timeseed_i8(seed(1))
    do i = 2, size(seed)
      seed(i) = seed(i - 1) + 1000_i8
    end do

  end subroutine get_timeseed_i8_vector

  !> \brief Initialize one xoshiro256** stream from a 64-bit seed.
  pure subroutine rng_initialize(this, seed, stream_id)

    class(rng_t), intent(inout) :: this
    integer(i8), intent(in) :: seed !< Base seed
    integer(i8), optional, intent(in) :: stream_id !< Offset modulo 2**64, distinct for each stream sharing the seed

    integer(i8) :: splitmix_state
    integer(i4) :: i

    splitmix_state = seed
    if (present(stream_id)) splitmix_state = add_modulo_2_64(seed, stream_id)
    do i = 1_i4, 4_i4
      call splitmix64_next(splitmix_state, this%state(i))
    end do

    ! The all-zero state is forbidden by xoshiro256**. SplitMix64 should not
    ! produce it, but retain a deterministic guard for malformed platforms.
    if (all(this%state(1 : 4) == 0_i8)) this%state(1) = 1_i8
    this%state(5 : rng_state_size) = 0_i8

  end subroutine rng_initialize

  !> \brief Return one uniform random number in [0, 1).
  pure subroutine rng_uniform(this, value)

    class(rng_t), intent(inout) :: this
    real(dp), intent(out) :: value !< Uniform draw

    integer(i8) :: raw

    call xoshiro256ss_next(this%state(1 : 4), raw)
    value = real(shiftr(raw, 11), dp) * two_to_minus_53

  end subroutine rng_uniform

  !> \brief Return one standard-normal draw using the Marsaglia polar method.
  pure subroutine rng_normal(this, value)

    class(rng_t), intent(inout) :: this
    real(dp), intent(out) :: value !< Standard-normal draw

    real(dp) :: factor, radius_squared, x1, x2

    if (this%state(5) == 1_i8) then
      value = transfer(this%state(6), value)
      this%state(5 : 6) = 0_i8
      return
    end if

    do
      call this%uniform(x1)
      call this%uniform(x2)
      x1 = 2.0_dp * x1 - 1.0_dp
      x2 = 2.0_dp * x2 - 1.0_dp
      radius_squared = x1 * x1 + x2 * x2
      if (radius_squared > 0.0_dp .and. radius_squared < 1.0_dp) exit
    end do

    factor = sqrt(-2.0_dp * log(radius_squared) / radius_squared)
    value = x1 * factor
    this%state(5) = 1_i8
    this%state(6) = transfer(x2 * factor, this%state(6))

  end subroutine rng_normal

  !> \brief Export the stable six-word representation used in restart files.
  pure subroutine rng_get_state(this, state)

    class(rng_t), intent(in) :: this
    integer(i8), intent(out) :: state(rng_state_size) !< Generator state and Gaussian cache

    state = this%state

  end subroutine rng_get_state

  !> \brief Restore a stream from its stable six-word representation.
  !> \details An all-zero generator state resets the stream to seed 1.
  pure subroutine rng_set_state(this, state)

    class(rng_t), intent(inout) :: this
    integer(i8), intent(in) :: state(rng_state_size) !< Generator state and Gaussian cache

    if (all(state(1 : 4) == 0_i8)) then
      this%state = default_state
    else
      this%state = state
    end if

  end subroutine rng_set_state

  !> \brief Return the next raw xoshiro256** word and advance its four-word state.
  pure subroutine xoshiro256ss_next(state, value)

    integer(i8), intent(inout) :: state(4) !< Generator state.
    integer(i8), intent(out) :: value !< Generated word.

    integer(i8) :: scaled, temporary

    scaled = add_modulo_2_64(state(2), shiftl(state(2), 2))
    scaled = rotate_left(scaled, 7_i4)
    value = add_modulo_2_64(scaled, shiftl(scaled, 3))

    temporary = shiftl(state(2), 17)
    state(3) = ieor(state(3), state(1))
    state(4) = ieor(state(4), state(2))
    state(2) = ieor(state(2), state(3))
    state(1) = ieor(state(1), state(4))
    state(3) = ieor(state(3), temporary)
    state(4) = rotate_left(state(4), 45_i4)

  end subroutine xoshiro256ss_next

  !> \brief Expand a seed using SplitMix64 with modular arithmetic.
  pure subroutine splitmix64_next(state, value)

    integer(i8), intent(inout) :: state !< SplitMix64 state, initially the stream seed.
    integer(i8), intent(out) :: value !< Generated word.

    integer(i8) :: mixed

    state = add_modulo_2_64(state, splitmix_gamma)
    mixed = ieor(state, shiftr(state, 30))
    mixed = multiply_modulo_2_64(mixed, splitmix_multiplier_1)
    mixed = ieor(mixed, shiftr(mixed, 27))
    mixed = multiply_modulo_2_64(mixed, splitmix_multiplier_2)
    value = ieor(mixed, shiftr(mixed, 31))

  end subroutine splitmix64_next

  !> \brief Add two 64-bit bit patterns modulo 2**64 using 32-bit limbs.
  pure function add_modulo_2_64(left, right) result(sum_value)

    integer(i8), intent(in) :: left !< First addend.
    integer(i8), intent(in) :: right !< Second addend.
    integer(i8) :: sum_value

    integer(i8) :: carry, high, low

    low = iand(left, mask32) + iand(right, mask32)
    carry = shiftr(low, 32)
    high = iand(shiftr(left, 32), mask32) + iand(shiftr(right, 32), mask32) + carry
    sum_value = ior(shiftl(iand(high, mask32), 32), iand(low, mask32))

  end function add_modulo_2_64

  !> \brief Multiply two 64-bit bit patterns modulo 2**64 by shift-and-add.
  pure function multiply_modulo_2_64(left, right) result(product)

    integer(i8), intent(in) :: left !< Multiplicand.
    integer(i8), intent(in) :: right !< Multiplier.
    integer(i8) :: product

    integer(i8) :: addend
    integer(i4) :: bit

    product = 0_i8
    addend = left
    do bit = 0_i4, 63_i4
      if (btest(right, bit)) product = add_modulo_2_64(product, addend)
      addend = shiftl(addend, 1)
    end do

  end function multiply_modulo_2_64

  !> \brief Rotate a 64-bit bit pattern left.
  pure function rotate_left(value, shift) result(rotated)

    integer(i8), intent(in) :: value !< Bit pattern to rotate.
    integer(i4), intent(in) :: shift !< Number of bits to rotate.
    integer(i8) :: rotated

    rotated = ior(shiftl(value, shift), shiftr(value, 64_i4 - shift))

  end function rotate_left

end module mo_rng
