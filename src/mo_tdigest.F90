!> \file mo_tdigest.F90
!> \copybrief mo_tdigest

!> \brief Weighted streaming distributions using the merging t-digest and Crick's K_1 scale.
!> \details Prepare a digest after adding or merging samples. Prepared queries can share a digest
!!          across threads. Updates and merges require an exclusive destination and a stable source.
!!          The merging implementation adapts Ted Dunning's Apache-2.0 t-digest reference
!!          (https://github.com/tdunning/t-digest). FORCES changes include weighted streaming updates,
!!          prepared queries, and checkpointing. See the \ref third_party_notices "upstream notices and license".
!!          The \ref mo_tdigest::write_tdigests and \ref mo_tdigest::read_tdigests
!!          checkpoint routines require `FORCES_WITH_NETCDF=ON`.
!! \par Example
!! \ref 06_tdigest/01_quantile_mapping.f90 "Weighted t-digests and grid quantile mapping"
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_statistics
module mo_tdigest
  use mo_kind, only: i4, i8, dp
  use mo_forces_message, only: error_message
  use ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
#ifdef FORCES_WITH_NETCDF
  use mo_netcdf, only: NcDataset, NcDimension, NcVariable
#endif
  implicit none
  private

  public :: tdigest_t
#ifdef FORCES_WITH_NETCDF
  public :: write_tdigests, read_tdigests
  integer(i4), parameter :: checkpoint_version = 3_i4
  character(16), parameter :: checkpoint_fields(6) = [character(16) :: "compression", "total_weight", &
                                                       "min", "max", "min_weight", "max_weight"]
#endif

  integer(i4), parameter :: buffer_capacity = 32_i4
  real(dp), parameter :: pi = acos(-1.0_dp)

  !> \brief An ordered centroid or a knot in the prepared rank curve.
  type :: centroid_t
    real(dp) :: mean = 0.0_dp !< Sample value or grouped mean.
    real(dp) :: weight = 0.0_dp !< Sample weight or normalized rank at a query knot.
  end type centroid_t

  !> \private
  !> \brief Zero-length stream for absent centroid inputs.
  !! Scalar initialization supports Intel Fortran 2020.
  type(centroid_t), parameter :: empty_stream(0) = centroid_t(0.0_dp, 0.0_dp)

  !> \brief A single weighted distribution with explicitly prepared read-only queries.
  type :: tdigest_t
    private
    type(centroid_t), allocatable :: centroids(:) !< Compressed centroids sorted by mean.
    type(centroid_t), allocatable :: pending(:) !< Buffered observations awaiting compression.
    type(centroid_t), allocatable :: ranks(:) !< Prepared query knots with values and normalized ranks.
    integer(i4) :: n_centroids = 0_i4 !< Number of occupied entries in centroids.
    integer(i4) :: n_pending = 0_i4 !< Number of occupied entries in pending.
    integer(i4) :: n_ranks = 0_i4 !< Number of occupied entries in ranks.
    real(dp) :: compression = 100.0_dp !< Compression parameter of the K1 scale function.
    real(dp) :: total = 0.0_dp !< Total weight, including buffered observations.
    real(dp) :: minimum = 0.0_dp !< Smallest observed value in a nonempty digest.
    real(dp) :: maximum = 0.0_dp !< Largest observed value in a nonempty digest.
    real(dp) :: min_weight = 0.0_dp !< Weight assigned to the minimum observed value.
    real(dp) :: max_weight = 0.0_dp !< Weight assigned to the maximum observed value.
    logical :: prepared = .false. !< Whether the prepared query knots are current.
  contains
    procedure, public :: init => tdigest_init
    procedure, public :: add => tdigest_add
    procedure, private :: update_uniform => tdigest_update_uniform
    procedure, private :: update_weighted => tdigest_update_weighted
    !> \brief Add an array of observations to the digest.
    !! Set \c weight for a uniform weight (default 1), or supply \c weights with one entry per value.
    generic, public :: update => update_uniform, update_weighted
    procedure, public :: merge => tdigest_merge
    procedure, public :: prepare_queries => tdigest_prepare_queries
    procedure, public :: queries_prepared => tdigest_queries_prepared
    procedure, public :: cdf => tdigest_cdf
    procedure, public :: cdf_batch => tdigest_cdf_batch
    procedure, public :: quantile => tdigest_quantile
    procedure, public :: quantile_batch => tdigest_quantile_batch
    procedure, public :: size => tdigest_size
    procedure, public :: min => tdigest_min
    procedure, public :: max => tdigest_max
    procedure, private, non_overridable :: append_sample => tdigest_append_sample
    procedure, private, non_overridable :: compress => tdigest_compress
    procedure, private, non_overridable :: require_prepared => tdigest_require_prepared
    procedure, private, non_overridable :: endpoint_ranks => tdigest_endpoint_ranks
    procedure, private, non_overridable :: evaluate => tdigest_evaluate
  end type tdigest_t

contains

  !> \brief Reset a digest and optionally select its compression.
  !> \private
  subroutine tdigest_init(this, compression)
    class(tdigest_t), intent(out) :: this
    real(dp), optional, intent(in) :: compression !< Finite value of at least 10 (default: 100).

    if (.not.present(compression)) return
    if (.not.ieee_is_finite(compression)) call error_message("tdigest: compression must be finite")
    if (compression < 10.0_dp) call error_message("tdigest: compression must be at least 10")
    this%compression = compression
  end subroutine tdigest_init

  !> \brief Add one weighted observation.
  subroutine tdigest_add(this, x, weight)
    class(tdigest_t), intent(inout) :: this
    real(dp), intent(in) :: x !< Finite sample value.
    real(dp), optional, intent(in) :: weight !< Positive finite weight (default: 1).

    if (.not.ieee_is_finite(x)) call error_message("tdigest: sample must be finite")
    call this%append_sample(x, sample_weight(weight))
  end subroutine tdigest_add

  !> \brief Add a batch of observations in order with a uniform weight.
  subroutine tdigest_update_uniform(this, values, weight)
    class(tdigest_t), intent(inout) :: this
    real(dp), intent(in) :: values(:) !< Finite sample values.
    real(dp), optional, intent(in) :: weight !< Positive finite weight per observation (default: 1).
    real(dp) :: w
    integer(i8) :: i

    w = sample_weight(weight)
    do i = 1_i8, size(values, kind=i8)
      if (.not.ieee_is_finite(values(i))) call error_message("tdigest: sample must be finite")
      call this%append_sample(values(i), w)
    end do
  end subroutine tdigest_update_uniform

  !> \brief Add a batch of observations in order with one weight per observation.
  subroutine tdigest_update_weighted(this, values, weights)
    class(tdigest_t), intent(inout) :: this
    real(dp), intent(in) :: values(:) !< Finite sample values.
    real(dp), intent(in) :: weights(:) !< Positive finite weights with the same length as values.
    integer(i8) :: i

    if (size(values, kind=i8) /= size(weights, kind=i8)) &
      call error_message("tdigest: values and weights must have the same length")
    do i = 1_i8, size(values, kind=i8)
      if (.not.ieee_is_finite(values(i))) call error_message("tdigest: sample must be finite")
      call this%append_sample(values(i), sample_weight(weights(i)))
    end do
  end subroutine tdigest_update_weighted

  !> \brief Resolve and validate an optional sample weight.
  real(dp) function sample_weight(weight) result(w)
    real(dp), optional, intent(in) :: weight !< Sample weight supplied by the caller.

    w = 1.0_dp
    if (present(weight)) w = weight
    if (.not.ieee_is_finite(w)) call error_message("tdigest: weight must be finite")
    if (w <= 0.0_dp) call error_message("tdigest: weight must be positive")
  end function sample_weight

  !> \brief Add two nonnegative weights, checking the representable total.
  real(dp) function add_weight(left, right) result(total)
    real(dp), intent(in) :: left, right !< Finite nonnegative weights.

    if (min(left, right) > huge(0.0_dp) - max(left, right)) call error_message("tdigest: total weight overflow")
    total = left + right
  end function add_weight

  !> \brief Buffer a validated observation and update the exact extrema and their masses.
  subroutine tdigest_append_sample(this, x, weight)
    class(tdigest_t), intent(inout) :: this
    real(dp), intent(in) :: x, weight !< Validated observation and multiplicity.
    type(centroid_t), allocatable :: grown(:)

    if (this%n_pending == buffer_capacity) call this%compress(empty_stream)
    if (.not.allocated(this%pending)) allocate(this%pending(4))
    if (this%n_pending == size(this%pending)) then
      allocate(grown(min(buffer_capacity, 2_i4*size(this%pending))))
      grown(:this%n_pending) = this%pending(:this%n_pending)
      call move_alloc(grown, this%pending)
    end if

    this%total = add_weight(this%total, weight)
    call include_endpoint(this%minimum, this%min_weight, x, weight, lower=.true.)
    call include_endpoint(this%maximum, this%max_weight, x, weight, lower=.false.)
    this%n_pending = this%n_pending + 1_i4
    this%pending(this%n_pending) = centroid_t(x, weight)
    this%prepared = .false.
  end subroutine tdigest_append_sample

  !> \brief Accumulate the exact observed endpoint and its weight.
  subroutine include_endpoint(value, mass, incoming, weight, lower)
    real(dp), intent(inout) :: value, mass !< Current endpoint and weight at that endpoint.
    real(dp), intent(in) :: incoming, weight !< Incoming endpoint and its weight.
    logical, intent(in) :: lower !< True for the minimum.

    if (mass == 0.0_dp .or. (lower .and. incoming < value) .or. (.not.lower .and. incoming > value)) then
      value = incoming
      mass = weight
    else if (incoming == value) then
      mass = add_weight(mass, weight)
    end if
  end subroutine include_endpoint

  !> \brief Merge a distinct source digest into this digest without modifying the source.
  subroutine tdigest_merge(this, source)
    class(tdigest_t), intent(inout) :: this
    type(tdigest_t), intent(in) :: source !< Independent digest to merge.
    type(centroid_t), allocatable :: sorted(:), incoming(:)
    integer(i4) :: i, j, k, unused

    if (source%total == 0.0_dp) return
    this%total = add_weight(this%total, source%total)
    call include_endpoint(this%minimum, this%min_weight, source%minimum, source%min_weight, lower=.true.)
    call include_endpoint(this%maximum, this%max_weight, source%maximum, source%max_weight, lower=.false.)
    if (source%n_pending == 0_i4) then
      call this%compress(source%centroids(:source%n_centroids))
    else
      sorted = source%pending(:source%n_pending)
      call sort_pending(sorted)
      if (source%n_centroids == 0_i4) then
        call this%compress(sorted)
      else
        allocate(incoming(source%n_centroids + source%n_pending))
        i = 1_i4
        j = 1_i4
        unused = 1_i4
        do k = 1_i4, size(incoming)
          incoming(k) = take_first(source%centroids(:source%n_centroids), sorted, empty_stream, i, j, unused)
        end do
        call this%compress(incoming)
      end if
    end if
  end subroutine tdigest_merge

  !> \brief Stably sort the short pending buffer by mean.
  subroutine sort_pending(samples)
    type(centroid_t), intent(inout) :: samples(:) !< Live pending entries.
    type(centroid_t) :: sample
    integer(i4) :: i, j

    do i = 2_i4, size(samples)
      sample = samples(i)
      j = i
      do while (j > 1_i4)
        if (samples(j-1_i4)%mean <= sample%mean) exit
        samples(j) = samples(j-1_i4)
        j = j - 1_i4
      end do
      samples(j) = sample
    end do
  end subroutine sort_pending

  !> \brief Advance the sorted stream with the smallest next mean, resolving ties by stream order.
  function take_first(centroids, pending, incoming, i, j, k) result(sample)
    type(centroid_t), intent(in) :: centroids(:), pending(:), incoming(:) !< Sorted input streams.
    integer(i4), intent(inout) :: i, j, k !< Next index in each stream.
    type(centroid_t) :: sample
    integer(i4) :: stream

    stream = 0_i4
    if (i <= size(centroids)) then
      sample = centroids(i)
      stream = 1_i4
    end if
    if (j <= size(pending)) then
      if (stream == 0_i4 .or. pending(j)%mean < sample%mean) then
        sample = pending(j)
        stream = 2_i4
      end if
    end if
    if (k <= size(incoming)) then
      if (stream == 0_i4 .or. incoming(k)%mean < sample%mean) then
        sample = incoming(k)
        stream = 3_i4
      end if
    end if
    select case (stream)
    case (1)
      i = i + 1_i4
    case (2)
      j = j + 1_i4
    case (3)
      k = k + 1_i4
    end select
  end function take_first

  !> \brief Compress sorted centroids, sorted pending observations and optional source entries in one pass.
  subroutine tdigest_compress(this, incoming)
    class(tdigest_t), intent(inout) :: this
    type(centroid_t), intent(in) :: incoming(:) !< Sorted entries from a source digest.
    type(centroid_t), allocatable :: output(:)
    type(centroid_t) :: sample
    integer(i4) :: i, j, k, n
    integer(i8) :: capacity
    real(dp) :: seen, next_weight, left, right, previous, weight

    if (this%n_pending == 0_i4 .and. size(incoming) == 0_i4) return
    if (.not.allocated(this%centroids)) allocate(this%centroids(0))
    if (.not.allocated(this%pending)) allocate(this%pending(4))
    call sort_pending(this%pending(:this%n_pending))
    capacity = int(this%n_centroids,i8) + int(this%n_pending,i8) + size(incoming,kind=i8)
    if (capacity >= int(huge(0_i4),i8)) call error_message("tdigest: too many entries in a compression pass")
    allocate(output(capacity))
    i = 1_i4
    j = 1_i4
    k = 1_i4
    n = 1_i4
    associate (centroids => this%centroids(:this%n_centroids), pending => this%pending(:this%n_pending))
      output(n) = take_first(centroids, pending, incoming, i, j, k)
      seen = output(n)%weight
      left = 0.0_dp
      previous = scale_k1(seen, this%total, this%compression)
      do while (i <= size(centroids) .or. j <= size(pending) .or. k <= size(incoming))
        sample = take_first(centroids, pending, incoming, i, j, k)
        next_weight = add_weight(seen, sample%weight)
        right = scale_k1(next_weight, this%total, this%compression)
        if (right - left <= 1.0_dp) then
          weight = add_weight(output(n)%weight, sample%weight)
          output(n)%mean = interpolate(output(n)%mean, sample%mean, fraction_of(sample%weight, weight))
          output(n)%weight = weight
        else
          left = previous
          n = n + 1_i4
          output(n) = sample
        end if
        seen = next_weight
        previous = right
      end do
    end associate
    call move_alloc(output, this%centroids)
    this%n_centroids = n
    this%n_pending = 0_i4
    this%prepared = .false.
    ! Use the live stream as the canonical total at each flush.
    this%total = centroid_total(this%centroids(:n))
    if (this%minimum == this%maximum) then
      this%min_weight = this%total
      this%max_weight = this%total
    end if
  end subroutine tdigest_compress

  !> \brief Sum live centroid weights in their stored order.
  real(dp) function centroid_total(centroids) result(total)
    type(centroid_t), intent(in) :: centroids(:) !< Centroids with positive finite weights.
    integer(i4) :: i

    total = 0.0_dp
    do i = 1_i4, size(centroids)
      total = add_weight(total, centroids(i)%weight)
    end do
  end function centroid_total

  !> \brief Evaluate the Crick arcsine scale at a cumulative sample weight.
  real(dp) function scale_k1(weight, total, compression) result(scaled)
    real(dp), intent(in) :: weight, total, compression !< Cumulative weight, total weight and scale parameter.
    real(dp) :: q

    q = fraction_of(weight, total)
    scaled = compression * ((asin(2.0_dp*q-1.0_dp)+0.5_dp*pi)/pi)
  end function scale_k1

  !> \brief Return a normalized weight, saturating a rounded sum at one.
  real(dp) function fraction_of(weight, total) result(q)
    real(dp), intent(in) :: weight, total !< Nonnegative weight and positive total.

    if (weight >= total) then
      q = 1.0_dp
    else if (total > 1.0_dp) then
      ! Ratios below the normal range are below the rank resolution of a digest.
      if (weight < tiny(0.0_dp)*total) then
        q = 0.0_dp
      else
        q = weight/total
      end if
    else
      if (weight < tiny(0.0_dp)) then
        if (weight/tiny(0.0_dp) < total) then
          q = 0.0_dp
          return
        end if
      end if
      q = weight/total
    end if
  end function fraction_of

  !> \brief Interpolate between finite values without overflowing a difference across zero.
  real(dp) function interpolate(a, b, fraction) result(x)
    real(dp), intent(in) :: a, b, fraction !< Endpoints and interpolation fraction in [0,1].

    if (fraction <= 0.0_dp) then
      x = a
    else if (fraction >= 1.0_dp) then
      x = b
    else if ((a < 0.0_dp) .neqv. (b < 0.0_dp)) then
      x = a*(1.0_dp-fraction) + b*fraction
    else
      x = a + (b-a)*fraction
    end if
    x = min(max(x,min(a,b)),max(a,b))
  end function interpolate

  !> \brief Return the relative position of an interior value between two distinct ordered values.
  real(dp) function position(x, a, b) result(fraction)
    real(dp), intent(in) :: x, a, b !< Query value and lower and upper interpolation bounds.

    if (b > huge(0.0_dp)+min(a,0.0_dp)) then
      fraction = fraction_of(0.5_dp*x-0.5_dp*a, 0.5_dp*b-0.5_dp*a)
    else
      fraction = fraction_of(x-a, b-a)
    end if
  end function position

  !> \brief Flush pending samples and build a shared interpolation index for CDF and quantile.
  subroutine tdigest_prepare_queries(this)
    class(tdigest_t), intent(inout) :: this
    integer(i4) :: first, last, n
    real(dp) :: mean, cumulative, group_weight, rank, lower, upper, endpoint_fraction

    if (this%queries_prepared()) return
    call this%compress(empty_stream)
    this%n_ranks = 0_i4
    this%prepared = .true.
    if (this%minimum == this%maximum) return
    ! Streaming endpoint sums and the centroid total round in different orders.
    this%min_weight = min(this%min_weight, this%total)
    this%max_weight = min(this%max_weight, this%total)
    endpoint_fraction = fraction_of(this%min_weight,this%total) + fraction_of(this%max_weight,this%total)
    if (endpoint_fraction > 1.0_dp + 4.0_dp*epsilon(endpoint_fraction)) then
      this%min_weight = this%min_weight/endpoint_fraction
      this%max_weight = this%max_weight/endpoint_fraction
    end if
    call this%endpoint_ranks(lower, upper)
    if (lower == upper) return

    n = this%n_centroids
    if (allocated(this%ranks)) then
      if (size(this%ranks) < n) deallocate(this%ranks)
    end if
    if (.not.allocated(this%ranks)) allocate(this%ranks(n))
    first = 1_i4
    cumulative = 0.0_dp
    do while (first <= n)
      mean = this%centroids(first)%mean
      group_weight = this%centroids(first)%weight
      last = first + 1_i4
      do while (last <= n)
        if (this%centroids(last)%mean /= mean) exit
        group_weight = add_weight(group_weight, this%centroids(last)%weight)
        last = last + 1_i4
      end do
      rank = fraction_of(cumulative, this%total) + 0.5_dp*fraction_of(group_weight, this%total)
      cumulative = add_weight(cumulative, group_weight)
      first = last
      if (mean <= this%minimum .or. mean >= this%maximum .or. rank <= lower .or. rank >= upper) cycle
      this%n_ranks = this%n_ranks + 1_i4
      this%ranks(this%n_ranks) = centroid_t(mean, rank)
      lower = rank
    end do
  end subroutine tdigest_prepare_queries

  !> \brief Return whether the digest is ready to query without modifying its state.
  logical function tdigest_queries_prepared(this) result(ready)
    class(tdigest_t), intent(in) :: this
    ready = this%prepared .or. this%total == 0.0_dp
  end function tdigest_queries_prepared

  !> \brief Require an explicitly prepared state for a nonempty digest.
  subroutine tdigest_require_prepared(this)
    class(tdigest_t), intent(in) :: this
    if (.not.this%queries_prepared()) call error_message("tdigest: call prepare_queries before evaluating")
  end subroutine tdigest_require_prepared

  !> \brief Get the inner ranks of the endpoint jumps, accounting for real-weight rounding.
  subroutine tdigest_endpoint_ranks(this, lower, upper)
    class(tdigest_t), intent(in) :: this
    real(dp), intent(out) :: lower, upper !< Ranks just above the minimum and just below the maximum.

    lower = fraction_of(this%min_weight, this%total)
    upper = max(lower, 1.0_dp-fraction_of(this%max_weight, this%total))
  end subroutine tdigest_endpoint_ranks

  !> \brief Return a midpoint CDF probability.
  real(dp) function tdigest_cdf(this, x) result(probability)
    class(tdigest_t), intent(in) :: this
    real(dp), intent(in) :: x !< Finite query value.

    call this%require_prepared()
    if (.not.ieee_is_finite(x)) call error_message("tdigest: CDF query value must be finite")
    probability = this%evaluate(x, inverse=.false.)
  end function tdigest_cdf

  !> \brief Fill CDF probabilities for arbitrary query values.
  subroutine tdigest_cdf_batch(this, values, probabilities)
    class(tdigest_t), intent(in) :: this
    real(dp), intent(in) :: values(:) !< Finite query values.
    real(dp), intent(out) :: probabilities(:) !< Output array in query order.
    integer(i8) :: i

    call this%require_prepared()
    if (size(values, kind=i8) /= size(probabilities, kind=i8)) call error_message("tdigest: batch input and output lengths differ")
    do i = 1_i8, size(values, kind=i8)
      if (.not.ieee_is_finite(values(i))) call error_message("tdigest: CDF query value must be finite")
      probabilities(i) = this%evaluate(values(i), inverse=.false.)
    end do
  end subroutine tdigest_cdf_batch

  !> \brief Return a quantile, including exact extrema for probabilities within their endpoint masses.
  real(dp) function tdigest_quantile(this, q) result(value)
    class(tdigest_t), intent(in) :: this
    real(dp), intent(in) :: q !< Probability in [0,1].

    call this%require_prepared()
    call check_probability(q)
    value = this%evaluate(q, inverse=.true.)
  end function tdigest_quantile

  !> \brief Fill quantile values for arbitrary probabilities.
  subroutine tdigest_quantile_batch(this, probabilities, values)
    class(tdigest_t), intent(in) :: this
    real(dp), intent(in) :: probabilities(:) !< Probabilities in [0,1].
    real(dp), intent(out) :: values(:) !< Output array in query order.
    integer(i8) :: i

    call this%require_prepared()
    if (size(values, kind=i8) /= size(probabilities, kind=i8)) call error_message("tdigest: batch input and output lengths differ")
    do i = 1_i8, size(probabilities, kind=i8)
      call check_probability(probabilities(i))
      values(i) = this%evaluate(probabilities(i), inverse=.true.)
    end do
  end subroutine tdigest_quantile_batch

  !> \brief Validate a finite quantile probability.
  subroutine check_probability(q)
    real(dp), intent(in) :: q !< Quantile probability.

    if (.not.ieee_is_finite(q)) call error_message("tdigest: quantile probability must be finite")
    if (q < 0.0_dp .or. q > 1.0_dp) call error_message("tdigest: quantile probability must be in [0,1]")
  end subroutine check_probability

  !> \brief Evaluate the piecewise-linear rank curve in either direction.
  real(dp) function tdigest_evaluate(this, x, inverse) result(value)
    class(tdigest_t), intent(in) :: this
    real(dp), intent(in) :: x !< Value for CDF or probability for quantile.
    logical, intent(in) :: inverse !< Search ranks and return sample values for quantiles.
    real(dp) :: lower, upper
    type(centroid_t) :: left, right
    integer(i4) :: lo, hi, middle

    if (this%total == 0.0_dp) then
      value = ieee_value(0.0_dp, ieee_quiet_nan)
      return
    end if
    call this%endpoint_ranks(lower, upper)
    if (inverse) then
      if (x == 0.0_dp .or. (x < 1.0_dp .and. x <= lower)) then
        value = this%minimum
        return
      else if (x == 1.0_dp .or. x >= upper) then
        value = this%maximum
        return
      end if
    else
      if (x < this%minimum) then
        value = 0.0_dp
        return
      else if (x > this%maximum) then
        value = 1.0_dp
        return
      else if (x == this%minimum) then
        value = 0.5_dp * lower
        return
      else if (x == this%maximum) then
        value = 1.0_dp - 0.5_dp*fraction_of(this%max_weight, this%total)
        return
      end if
    end if

    left = centroid_t(this%minimum, lower)
    right = centroid_t(this%maximum, upper)
    lo = 1_i4
    hi = this%n_ranks
    do while (lo <= hi)
      middle = lo + (hi-lo)/2_i4
      associate (knot => this%ranks(middle))
        if ((inverse .and. knot%weight < x) .or. (.not.inverse .and. knot%mean < x)) then
          left = knot
          lo = middle + 1_i4
        else
          right = knot
          hi = middle - 1_i4
        end if
      end associate
    end do
    if (inverse) then
      value = interpolate(left%mean, right%mean, position(x, left%weight, right%weight))
    else
      value = interpolate(left%weight, right%weight, position(x, left%mean, right%mean))
    end if
  end function tdigest_evaluate

  !> \brief Return the total weight including pending samples.
  real(dp) function tdigest_size(this) result(weight)
    class(tdigest_t), intent(in) :: this
    weight = this%total
  end function tdigest_size

  !> \brief Return the observed minimum or quiet NaN for an empty digest.
  real(dp) function tdigest_min(this) result(value)
    class(tdigest_t), intent(in) :: this
    value = this%minimum
    if (this%total == 0.0_dp) value = ieee_value(0.0_dp, ieee_quiet_nan)
  end function tdigest_min

  !> \brief Return the observed maximum or quiet NaN for an empty digest.
  real(dp) function tdigest_max(this) result(value)
    class(tdigest_t), intent(in) :: this
    value = this%maximum
    if (this%total == 0.0_dp) value = ieee_value(0.0_dp, ieee_quiet_nan)
  end function tdigest_max

#ifdef FORCES_WITH_NETCDF

  !> \brief Flush a digest array and checkpoint its live centroids and distribution metadata.
  subroutine write_tdigests(nc, digests, prefix)
    type(NcDataset), intent(inout) :: nc !< Open writable dataset.
    type(tdigest_t), intent(inout) :: digests(:) !< Digests advanced to the checkpoint boundary.
    character(*), intent(in) :: prefix !< Prefix for checkpoint names.
    type(NcDimension) :: digest_dim, offset_dim, centroid_dim
    type(NcVariable) :: var, means, weights
    integer(i8), allocatable :: offsets(:)
    real(dp), allocatable :: metadata(:,:), buffer(:)
    integer(i4) :: i, n, nd, max_live

    nd = size(digests)
    if (nd < 1_i4 .or. nd == huge(0_i4)) call error_message("tdigest checkpoint: invalid digest count")
    allocate(offsets(nd+1_i4), metadata(nd,size(checkpoint_fields)))
    offsets(1) = 0_i8
    max_live = 0_i4
    do i = 1_i4, nd
      call digests(i)%prepare_queries()
      associate (d => digests(i))
        offsets(i+1_i4) = offsets(i) + int(d%n_centroids, i8)
        max_live = max(max_live, d%n_centroids)
        metadata(i,:) = [d%compression, d%total, d%minimum, d%maximum, d%min_weight, d%max_weight]
      end associate
    end do

    digest_dim = nc%setDimension(prefix//"tdigest", nd)
    offset_dim = nc%setDimension(prefix//"tdigest_offset", nd+1_i4)
    ! A single unused entry represents a completely empty stream in a fixed NetCDF dimension.
    centroid_dim = nc%setDimension64(prefix//"tdigest_centroid", max(1_i8,offsets(nd+1_i4)))
    var = nc%setVariable(prefix//"tdigest_centroid_offset", "i64", [offset_dim])
    call var%setAttribute("backend", "merging_k1")
    call var%setAttribute("schema_version", checkpoint_version)
    call var%setData(offsets)
    do i = 1_i4, size(checkpoint_fields)
      var = nc%setVariable(prefix//"tdigest_"//trim(checkpoint_fields(i)), "f64", [digest_dim])
      call var%setData(metadata(:,i))
    end do

    means = nc%setVariable(prefix//"tdigest_centroid_mean", "f64", [centroid_dim])
    weights = nc%setVariable(prefix//"tdigest_centroid_weight", "f64", [centroid_dim])
    allocate(buffer(max_live))
    do i = 1_i4, nd
      n = digests(i)%n_centroids
      if (n == 0_i4) cycle
      buffer(:n) = digests(i)%centroids(:n)%mean
      call means%setData64(buffer(:n), start=[offsets(i)+1_i8])
      buffer(:n) = digests(i)%centroids(:n)%weight
      call weights%setData64(buffer(:n), start=[offsets(i)+1_i8])
    end do
  end subroutine write_tdigests

  !> \brief Restore and prepare a digest array from a finalized K_1 checkpoint.
  subroutine read_tdigests(nc, digests, prefix)
    type(NcDataset), intent(in) :: nc !< Open readable dataset.
    type(tdigest_t), allocatable, intent(out) :: digests(:) !< Restored digest array.
    character(*), intent(in) :: prefix !< Prefix for checkpoint names.
    type(NcDimension) :: digest_dim, offset_dim, centroid_dim
    type(NcVariable) :: var, means, weights
    integer(i8), allocatable :: offsets(:)
    integer(i8) :: n_digest
    real(dp), allocatable :: metadata(:,:), buffer(:)
    integer(i4) :: i, nd, n, version
    character(64) :: backend

    if (.not.nc%hasVariable(prefix//"tdigest_centroid_offset")) &
      call error_message("tdigest checkpoint: expected a finalized K_1 checkpoint")
    digest_dim = nc%getDimension(prefix//"tdigest")
    offset_dim = nc%getDimension(prefix//"tdigest_offset")
    centroid_dim = nc%getDimension(prefix//"tdigest_centroid")
    n_digest = digest_dim%getLength64()
    if (n_digest < 1_i8 .or. n_digest >= int(huge(0_i4),i8)) &
      call error_message("tdigest checkpoint: invalid digest count")
    nd = int(n_digest,i4)
    if (offset_dim%getLength64() /= n_digest+1_i8) call error_message("tdigest checkpoint: invalid offset length")
    var = checkpoint_variable(nc, prefix//"tdigest_centroid_offset", offset_dim, "i64")
    call var%getAttribute("backend", backend)
    call var%getAttribute("schema_version", version)
    if (trim(backend) /= "merging_k1" .or. version /= checkpoint_version) &
      call error_message("tdigest checkpoint: unsupported backend or schema")
    call var%getData(offsets)
    if (offsets(1) /= 0_i8 .or. any(offsets(2:) < offsets(:nd))) &
      call error_message("tdigest checkpoint: offsets must start at zero and be monotone")
    if (centroid_dim%getLength64() /= max(1_i8,offsets(nd+1_i4))) &
      call error_message("tdigest checkpoint: centroid dimension disagrees with offsets")
    if (any(offsets(2:)-offsets(:nd) >= int(huge(0_i4),i8))) &
      call error_message("tdigest checkpoint: too many centroids in a digest")

    allocate(digests(nd), metadata(nd,size(checkpoint_fields)), buffer(int(maxval(offsets(2:)-offsets(:nd)),i4)))
    do i = 1_i4, size(checkpoint_fields)
      var = checkpoint_variable(nc, prefix//"tdigest_"//trim(checkpoint_fields(i)), digest_dim, "f64")
      call var%readInto(metadata(:,i))
    end do
    if (.not.all(ieee_is_finite(metadata))) call error_message("tdigest checkpoint: metadata must be finite")
    means = checkpoint_variable(nc, prefix//"tdigest_centroid_mean", centroid_dim, "f64")
    weights = checkpoint_variable(nc, prefix//"tdigest_centroid_weight", centroid_dim, "f64")
    do i = 1_i4, nd
      associate (d => digests(i))
        call d%init(metadata(i,1))
        d%total = metadata(i,2)
        d%minimum = metadata(i,3)
        d%maximum = metadata(i,4)
        d%min_weight = metadata(i,5)
        d%max_weight = metadata(i,6)
        n = int(offsets(i+1_i4)-offsets(i),i4)
        d%n_centroids = n
        if (n > 0_i4) then
          allocate(d%centroids(n))
          call means%readInto64(buffer(:n), start=[offsets(i)+1_i8], cnt=[int(n,i8)])
          d%centroids%mean = buffer(:n)
          call weights%readInto64(buffer(:n), start=[offsets(i)+1_i8], cnt=[int(n,i8)])
          d%centroids%weight = buffer(:n)
        end if
        call validate_checkpoint(d)
        call d%prepare_queries()
      end associate
    end do
  end subroutine read_tdigests

  !> \brief Read a checkpoint variable with its expected on-disk type and dimension.
  function checkpoint_variable(nc, name, dim, dtype) result(var)
    type(NcDataset), intent(in) :: nc !< Open readable dataset.
    character(*), intent(in) :: name, dtype !< Variable name and expected type.
    type(NcDimension), intent(in) :: dim !< Expected dimension.
    type(NcVariable) :: var

    var = nc%getVariable(name)
    associate (dims => var%getDimensions())
      if (size(dims) /= 1_i4) call error_message("tdigest checkpoint: invalid variable rank: ", name)
      if (dims(1)%id /= dim%id .or. var%getDtype() /= dtype) &
        call error_message("tdigest checkpoint: invalid variable type or dimension: ", name)
    end associate
  end function checkpoint_variable

  !> \brief Check restored centroid invariants, real weights and endpoint metadata.
  subroutine validate_checkpoint(d)
    type(tdigest_t), intent(in) :: d !< Digest and metadata from disk.
    integer(i4) :: n
    real(dp) :: total, tolerance

    n = d%n_centroids
    if (n == 0_i4) then
      if (any([d%total, d%min_weight, d%max_weight] /= 0.0_dp)) &
        call error_message("tdigest checkpoint: empty digest has weight")
      return
    end if
    if (.not.all(ieee_is_finite(d%centroids%mean)) .or. .not.all(ieee_is_finite(d%centroids%weight))) &
      call error_message("tdigest checkpoint: centroid values and weights must be finite")
    if (any(d%centroids%weight <= 0.0_dp)) call error_message("tdigest checkpoint: centroid weight must be positive")
    if (d%minimum > d%maximum .or. any(d%centroids%mean < d%minimum) .or. any(d%centroids%mean > d%maximum) .or. &
        any(d%centroids(2:n)%mean < d%centroids(:n-1_i4)%mean)) &
      call error_message("tdigest checkpoint: invalid centroid order or extrema")

    total = centroid_total(d%centroids)
    tolerance = 8.0_dp*epsilon(total)*real(n,dp)
    if (d%total <= 0.0_dp) call error_message("tdigest checkpoint: invalid total weight")
    if (abs(total-d%total)/max(total,d%total) > tolerance) &
      call error_message("tdigest checkpoint: inconsistent total weight")
    if (d%min_weight <= 0.0_dp .or. d%max_weight <= 0.0_dp) &
      call error_message("tdigest checkpoint: endpoint weight must be positive")
    if (d%minimum == d%maximum) then
      if (abs(d%min_weight-d%total)/max(d%min_weight,d%total) > tolerance .or. &
          abs(d%max_weight-d%total)/max(d%max_weight,d%total) > tolerance) &
        call error_message("tdigest checkpoint: inconsistent endpoint weights")
    else
      if (d%min_weight > d%total .or. d%max_weight > d%total) &
        call error_message("tdigest checkpoint: endpoint weight exceeds total")
      if (fraction_of(d%min_weight,d%total) + fraction_of(d%max_weight,d%total) > 1.0_dp+tolerance) &
        call error_message("tdigest checkpoint: combined endpoint weight exceeds total")
    end if
  end subroutine validate_checkpoint

#endif

end module mo_tdigest
