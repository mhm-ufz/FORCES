!> \file    mo_tdigest.F90
!> \copydoc mo_tdigest

!> \brief   Streaming quantile estimates for collections of t-digests.
!> \details Each digest summarizes weighted samples as sorted centroids and a small buffer of pending samples.
!!          Storage is allocated on first use and grows independently for each digest.
!!          The merge rule uses the K_2 scale, stable sorting, alternating merge directions, and single-level compression.
!!          The algorithm is adapted from the Apache-2.0 reference implementation in info/t-digest.
!!
!!          Digest IDs are one-based. Sample weights are positive integers; their sum is distinct from the number
!!          of centroids or pending entries. Quantile and CDF queries merge pending samples before evaluating
!!          the approximate distribution. Empty digests return quiet NaN for queries and extrema.
!! \par Parallel Updates
!!          Initialize the bank before entering a parallel region. Separate OpenMP workers may update or query
!!          different digest IDs using separate scratch buffers. Access to the same digest must be serialized.
!!          Do not increase the worker count beyond that available at initialization, use nested teams on one bank,
!!          or run initialization, whole-bank compression, or restart I/O concurrently with updates.
!! \par Restart Support
!!          When FORCES_WITH_NETCDF is enabled, the bank can write and read NetCDF snapshots.
!!          Snapshots preserve pending samples and merge state without forcing compression.
!!          See bank_to_restart_dataset for the file layout and metadata.
!! \par Example
!! \code{.f90}
!! use mo_kind, only: i4, i8, dp
!! use mo_tdigest, only: tdigest_bank_t
!! type(tdigest_bank_t) :: bank
!! real(dp) :: median
!! call bank%init(1_i4)
!! call bank%add(1_i4, 2.0_dp, weight=3_i8)
!! median = bank%quantile(1_i4, 0.5_dp)
!! \endcode
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
module mo_tdigest
  use mo_kind, only: i4, i8, dp
  use mo_message, only: error_message
  use ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
#ifdef _OPENMP
  use omp_lib, only: omp_get_max_threads, omp_get_thread_num
#endif
#ifdef FORCES_WITH_NETCDF
  use mo_netcdf, only: NcDataset, NcDimension, NcVariable
#endif
  implicit none
  private

  public :: tdigest_bank_t

  !> \class   centroid_t
  !> \brief   Weighted mean representing one sample or a group of samples.
  !> \details Weights are stored as real(dp) for interpolation, but represent positive integer sample counts.
  type :: centroid_t
    real(dp) :: mean = 0.0_dp   !< Weighted mean of the represented samples.
    real(dp) :: weight = 0.0_dp !< Sum of sample weights; zero only for unused storage.
  end type centroid_t

  !> \class   digest_t
  !> \brief   Private storage and continuation state for one digest.
  !> \details Only the first n_merged and n_pending entries of the corresponding arrays are live.
  !!          Unused capacity is not part of the distribution and is not written to a restart.
  type :: digest_t
    type(centroid_t), allocatable :: merged(:)  !< Centroids sorted by nondecreasing mean; capacity grows as needed.
    type(centroid_t), allocatable :: pending(:) !< Unsorted input buffer of bank-wide pending_capacity, allocated on first use.
    integer(i4) :: n_merged = 0_i4              !< Number of live merged centroids, excluding pending entries.
    integer(i4) :: n_pending = 0_i4             !< Number of live pending entries, independent of their sample weights.
    integer(i4) :: merge_count = 0_i4           !< Number of completed merge passes; parity selects the next merge direction.
    integer(i8) :: total_weight = 0_i8          !< Sum of weights in merged centroids only.
    integer(i8) :: unmerged_weight = 0_i8       !< Sum of weights in pending entries only.
    real(dp) :: minimum = huge(0.0_dp)          !< Exact smallest input value; positive huge sentinel for an empty digest.
    real(dp) :: maximum = -huge(0.0_dp)         !< Exact largest input value; negative huge sentinel for an empty digest.
  end type digest_t

  !> \class   workspace_t
  !> \brief   Reusable merge scratch space belonging to one OpenMP worker.
  !> \details Scratch arrays grow to the largest merge handled by the worker and are not serialized.
  type :: workspace_t
    type(centroid_t), allocatable :: work(:)      !< Combined live centroids and pending entries for the current merge.
    type(centroid_t), allocatable :: sort_work(:) !< Stable-sort scratch and temporary storage for reversing merged output.
  end type workspace_t

  !> \class   tdigest_bank_t
  !> \brief   Collection of independent t-digests addressed by one-based IDs.
  !> \details Call init before adding samples. A bank shares compression and pending-buffer settings, while
  !!          each digest allocates its centroid and pending arrays independently. Higher compression generally
  !!          retains more centroids and improves accuracy. Counts and extrema can be inspected without merging;
  !!          cdf and quantile flush pending samples and therefore modify the selected digest.
  !! \note Sample weights must sum to at most 2**53 per digest so real(dp) centroid weights remain exact integers.
  type :: tdigest_bank_t
    private
    type(digest_t), allocatable :: digest(:)      !< Independent states, shape (ndigest); absent before initialization.
    type(workspace_t), allocatable :: workspace(:) !< One scratch state per worker available at initialization.
    real(dp) :: compression = 100.0_dp           !< K_2 compression parameter, finite and at least 10 (default: 100).
    integer(i4) :: pending_capacity = 32_i4       !< Maximum buffered entries per digest, at least 2 (default: 32).
  contains
    procedure, public :: init => bank_init
    procedure, public :: count => bank_count
    procedure, public :: add => bank_add
    procedure, public :: merge => bank_merge
    procedure, public :: compress => bank_compress
    procedure, public :: cdf => bank_cdf
    procedure, public :: quantile => bank_quantile
    procedure, public :: size => bank_size
    procedure, public :: centroid_count => bank_centroid_count
    procedure, public :: pending_count => bank_pending_count
    procedure, public :: allocated_slots => bank_allocated_slots
    procedure, public :: min => bank_min
    procedure, public :: max => bank_max
#ifdef FORCES_WITH_NETCDF
    procedure, private :: to_restart_file => bank_to_restart_file
    procedure, private :: to_restart_dataset => bank_to_restart_dataset
    !> Write a snapshot to a file or open dataset.
    generic, public :: to_restart => to_restart_file, to_restart_dataset
    procedure, private :: from_restart_file => bank_from_restart_file
    procedure, private :: from_restart_dataset => bank_from_restart_dataset
    !> Replace state from a file or open dataset.
    generic, public :: from_restart => from_restart_file, from_restart_dataset
#endif
  end type tdigest_bank_t

contains

  !> \brief Initialize a bank of empty digests, releasing any previous samples and scratch storage.
  !> \details Digest buffers remain unallocated until needed. The number of worker workspaces is determined
  !!          from omp_get_max_threads() at initialization, or is one when OpenMP is disabled.
  subroutine bank_init(this, ndigest, compression, pending_capacity)
    class(tdigest_bank_t), intent(inout) :: this !< Bank to initialize or reset.
    integer(i4), intent(in) :: ndigest !< Positive number of independent digests.
    real(dp), intent(in), optional :: compression !< Optional finite K_2 compression parameter, at least 10 (default: 100).
    integer(i4), intent(in), optional :: pending_capacity !< Optional maximum pending entries per digest, at least 2 (default: 32).
    integer(i4) :: nworkers

    if (ndigest < 1_i4) call error_message("tdigest_bank % init: ndigest must be positive")
    this%compression = 100.0_dp
    this%pending_capacity = 32_i4
    if (present(compression)) this%compression = compression
    if (present(pending_capacity)) this%pending_capacity = pending_capacity
    if (.not.ieee_is_finite(this%compression) .or. this%compression < 10.0_dp) &
      call error_message("tdigest_bank % init: compression must be finite and at least 10")
    if (this%pending_capacity < 2_i4) &
      call error_message("tdigest_bank % init: pending capacity must be at least 2")
    if (allocated(this%digest)) deallocate(this%digest)
    if (allocated(this%workspace)) deallocate(this%workspace)
    nworkers = 1_i4
#ifdef _OPENMP
    nworkers = omp_get_max_threads()
#endif
    allocate(this%digest(ndigest), this%workspace(nworkers))
  end subroutine bank_init

  !> \brief Return the number of digests in a bank.
  !> \return Number of digests as integer(i4), or zero before initialization.
  integer(i4) function bank_count(this)
    class(tdigest_bank_t), intent(in) :: this !< Bank to inspect; initialization is not required.
    bank_count = 0_i4
    if (allocated(this%digest)) bank_count = size(this%digest)
  end function bank_count

  !> \brief Check bank initialization and a one-based digest ID.
  !> \note Invalid state or IDs are reported through mo_message::error_message.
  subroutine check_id(this, id)
    class(tdigest_bank_t), intent(in) :: this !< Bank whose digest range is checked.
    integer(i4), intent(in) :: id !< Digest ID in the range 1..count().
    if (.not.allocated(this%digest)) call error_message("tdigest_bank: bank is not initialized")
    if (id < 1_i4 .or. id > size(this%digest)) call error_message("tdigest_bank: digest id out of range")
  end subroutine check_id

  !> \brief Add one weighted sample to a selected digest.
  !> \details A full pending buffer is merged before appending the new entry. Sample count and exact extrema
  !!          are updated immediately, even if the new entry remains pending.
  !> \note The resulting total sample weight must not exceed 2**53.
  subroutine bank_add(this, id, x, weight)
    class(tdigest_bank_t), intent(inout) :: this !< Initialized bank receiving the sample.
    integer(i4), intent(in) :: id !< One-based destination digest ID.
    real(dp), intent(in) :: x !< Finite sample value.
    integer(i8), intent(in), optional :: weight !< Optional positive integer(i8) sample multiplicity (default: 1).
    integer(i8) :: w
    integer(i4) :: n

    call check_id(this, id)
    w = 1_i8
    if (present(weight)) w = weight
    if (w < 1_i8) call error_message("tdigest_bank % add: weight must be positive")
    if (.not.ieee_is_finite(x)) call error_message("tdigest_bank % add: value must be finite")
    if (w > 9007199254740992_i8 - this%size(id)) &
      call error_message("tdigest_bank % add: total weight exceeds exact real(dp) integer range")

    if (this%digest(id)%n_pending == this%pending_capacity) call merge_new(this, id, .false.)
    if (.not.allocated(this%digest(id)%pending)) allocate(this%digest(id)%pending(this%pending_capacity))
    n = this%digest(id)%n_pending + 1_i4
    this%digest(id)%pending(n)%mean = x
    this%digest(id)%pending(n)%weight = real(w, dp)
    this%digest(id)%n_pending = n
    this%digest(id)%unmerged_weight = this%digest(id)%unmerged_weight + w
    this%digest(id)%minimum = min(this%digest(id)%minimum, x)
    this%digest(id)%maximum = max(this%digest(id)%maximum, x)
  end subroutine bank_add

  !> \brief Merge the summarized samples of another bank's digest into a destination digest.
  !> \details Source centroids and pending entries are added as weighted samples. The exact source extrema
  !!          are retained, but centroid approximation makes the result dependent on merge and input order.
  subroutine bank_merge(this, id, other, other_id)
    class(tdigest_bank_t), intent(inout) :: this !< Initialized destination bank.
    integer(i4), intent(in) :: id !< One-based destination digest ID.
    integer(i4), intent(in) :: other_id !< One-based source digest ID in other.
    type(tdigest_bank_t), intent(in) :: other !< Initialized source bank; must not alias this.
    integer(i4) :: j

    call check_id(this, id)
    call check_id(other, other_id)
    if (other%size(other_id) == 0_i8) return
    do j = 1_i4, other%digest(other_id)%n_merged
      call this%add(id, other%digest(other_id)%merged(j)%mean, &
                    nint(other%digest(other_id)%merged(j)%weight, kind=i8))
    end do
    do j = 1_i4, other%digest(other_id)%n_pending
      call this%add(id, other%digest(other_id)%pending(j)%mean, &
                    nint(other%digest(other_id)%pending(j)%weight, kind=i8))
    end do
    this%digest(id)%minimum = min(this%digest(id)%minimum, other%digest(other_id)%minimum)
    this%digest(id)%maximum = max(this%digest(id)%maximum, other%digest(other_id)%maximum)
  end subroutine bank_merge

  !> \brief Force a merge pass for one digest or all digests.
  !> \details Pending samples are included. A nonempty digest is recompressed even when it has no pending
  !!          entries, so repeated calls can change its approximation. Empty digests are left empty.
  subroutine bank_compress(this, id)
    class(tdigest_bank_t), intent(inout) :: this !< Initialized bank to compress.
    integer(i4), intent(in), optional :: id !< Optional one-based digest ID; when absent, process all digests.
    integer(i4) :: j

    if (present(id)) then
      call check_id(this, id)
      call merge_new(this, id, .true.)
    else
      if (.not.allocated(this%digest)) call error_message("tdigest_bank % compress: bank is not initialized")
      do j = 1_i4, size(this%digest)
        call merge_new(this, j, .true.)
      end do
    end if
  end subroutine bank_compress

  !> \brief Ensure sufficient merged-centroid capacity while preserving the live prefix.
  !> \details Capacity grows geometrically with a minimum initial allocation of eight slots.
  subroutine grow_merged(d, needed)
    type(digest_t), intent(inout) :: d !< Digest whose merged storage may be reallocated.
    integer(i4), intent(in) :: needed !< Minimum required number of centroid slots.
    type(centroid_t), allocatable :: expanded(:)
    integer(i4) :: capacity

    capacity = 0_i4
    if (allocated(d%merged)) capacity = size(d%merged)
    if (capacity >= needed) return
    allocate(expanded(max(needed, max(8_i4, 2_i4*capacity))))
    if (d%n_merged > 0_i4) expanded(1:d%n_merged) = d%merged(1:d%n_merged)
    call move_alloc(expanded, d%merged)
  end subroutine grow_merged

  !> \brief Return the current worker's one-based scratch index.
  !> \return OpenMP thread number plus one, or one when OpenMP is disabled.
  integer(i4) function worker_id()
    worker_id = 1_i4
#ifdef _OPENMP
    worker_id = omp_get_thread_num() + 1_i4
#endif
  end function worker_id

  !> \brief Ensure sufficient scratch capacity for one worker.
  subroutine grow_work(this, worker, needed)
    class(tdigest_bank_t), intent(inout) :: this !< Bank owning the scratch arrays; previous scratch contents may be discarded.
    integer(i4), intent(in) :: worker !< One-based workspace index reserved at bank initialization.
    integer(i4), intent(in) :: needed !< Minimum required length of both merge and sort scratch arrays.
    integer(i4) :: capacity

    if (worker > size(this%workspace)) &
      call error_message("tdigest_bank: OpenMP worker count changed after initialization")
    capacity = 0_i4
    if (allocated(this%workspace(worker)%work)) capacity = size(this%workspace(worker)%work)
    if (capacity >= needed) return
    if (allocated(this%workspace(worker)%work)) &
      deallocate(this%workspace(worker)%work, this%workspace(worker)%sort_work)
    allocate(this%workspace(worker)%work(needed), this%workspace(worker)%sort_work(needed))
  end subroutine grow_work

  !> \brief Stably sort a centroid range by nondecreasing mean.
  recursive subroutine stable_sort(values, scratch, first, last)
    type(centroid_t), intent(inout) :: values(:) !< Centroids to sort; equal means retain their relative order.
    type(centroid_t), intent(inout) :: scratch(:) !< Scratch covering the selected indices; overwritten during sorting.
    integer(i4), intent(in) :: first !< Inclusive first index of the range.
    integer(i4), intent(in) :: last !< Inclusive last index of the range; a range of at most one entry is unchanged.
    integer(i4) :: middle, i, j, k

    if (last <= first) return
    middle = first + (last-first)/2_i4
    call stable_sort(values, scratch, first, middle)
    call stable_sort(values, scratch, middle+1_i4, last)
    i = first
    j = middle+1_i4
    do k = first, last
      if (i > middle) then
        scratch(k) = values(j)
        j = j+1_i4
      else if (j > last) then
        scratch(k) = values(i)
        i = i+1_i4
      else if (values(i)%mean <= values(j)%mean) then
        scratch(k) = values(i)
        i = i+1_i4
      else
        scratch(k) = values(j)
        j = j+1_i4
      end if
    end do
    values(first:last) = scratch(first:last)
  end subroutine stable_sort

  !> \brief Evaluate the K_2 upper weight fraction q*(1-q)/normalizer.
  !> \return Upper centroid weight fraction at q as real(dp).
  real(dp) function k2_max(q, normalizer)
    real(dp), intent(in) :: q !< Cumulative weight fraction in [0,1].
    real(dp), intent(in) :: normalizer !< Positive K_2 normalization factor determined by compression and total weight.
    k2_max = q*(1.0_dp-q)/normalizer
  end function k2_max

  !> \brief Merge buffered samples and existing centroids using the K_2 weight limit.
  !> \details Stable sorting precedes an ascending or descending merge, alternating according to merge_count.
  !!          Output centroids are stored in ascending order. A completed pass transfers pending weight to
  !!          total_weight, clears the pending count and weight, and advances merge_count.
  subroutine merge_new(this, id, force)
    class(tdigest_bank_t), intent(inout) :: this !< Bank whose selected digest and current worker's scratch are modified.
    integer(i4), intent(in) :: id !< Valid one-based digest ID.
    logical, intent(in) :: force !< Whether to recompress a nonempty digest even when no pending samples exist.
    integer(i4) :: n, j, ix, step, first, proposed_count, worker
    real(dp) :: total, normalizer, z, accumulated, proposed, q0, q2
    logical :: backwards, fits

    associate(d => this%digest(id))
      if (d%n_pending == 0_i4 .and. .not.force) return
      n = d%n_merged + d%n_pending
      if (n == 0_i4) return
      worker = worker_id()
      call grow_work(this, worker, n)
      if (d%n_merged > 0_i4) this%workspace(worker)%work(1:d%n_merged) = d%merged(1:d%n_merged)
      if (d%n_pending > 0_i4) this%workspace(worker)%work(d%n_merged+1_i4:n) = d%pending(1:d%n_pending)
      call stable_sort(this%workspace(worker)%work, this%workspace(worker)%sort_work, 1_i4, n)
      call grow_merged(d, n)
      total = real(d%total_weight + d%unmerged_weight, dp)
      z = max(1.0_dp, 4.0_dp*log(total/this%compression) + 24.0_dp)
      normalizer = this%compression/z
      backwards = mod(d%merge_count, 2_i4) == 1_i4
      first = 1_i4
      step = 1_i4
      if (backwards) then
        first = n
        step = -1_i4
      end if
      d%n_merged = 1_i4
      d%merged(1) = this%workspace(worker)%work(first)
      accumulated = 0.0_dp
      do j = 2_i4, n
        ix = first + (j-1_i4)*step
        proposed = d%merged(d%n_merged)%weight + this%workspace(worker)%work(ix)%weight
        q0 = accumulated/total
        q2 = (accumulated+proposed)/total
        fits = proposed <= total*min(k2_max(q0, normalizer), k2_max(q2, normalizer))
        if (j == 2_i4 .or. j == n) fits = .false.
        if (fits) then
          d%merged(d%n_merged)%mean = d%merged(d%n_merged)%mean + &
              (this%workspace(worker)%work(ix)%mean-d%merged(d%n_merged)%mean)* &
              this%workspace(worker)%work(ix)%weight/proposed
          d%merged(d%n_merged)%weight = proposed
        else
          accumulated = accumulated + d%merged(d%n_merged)%weight
          proposed_count = d%n_merged + 1_i4
          d%n_merged = proposed_count
          d%merged(proposed_count) = this%workspace(worker)%work(ix)
        end if
      end do
      if (backwards) then
        do j = 1_i4, d%n_merged/2_i4
          this%workspace(worker)%sort_work(1) = d%merged(j)
          d%merged(j) = d%merged(d%n_merged-j+1_i4)
          d%merged(d%n_merged-j+1_i4) = this%workspace(worker)%sort_work(1)
        end do
      end if
      d%total_weight = d%total_weight + d%unmerged_weight
      d%unmerged_weight = 0_i8
      d%n_pending = 0_i4
      d%merge_count = d%merge_count + 1_i4
    end associate
  end subroutine merge_new

  !> \brief Return the total sample weight represented by a digest.
  !> \return Sum of merged and pending sample weights as integer(i8), or zero for an empty digest.
  integer(i8) function bank_size(this, id)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to inspect; no merge is triggered.
    integer(i4), intent(in) :: id !< One-based digest ID.
    call check_id(this, id)
    bank_size = this%digest(id)%total_weight + this%digest(id)%unmerged_weight
  end function bank_size

  !> \brief Return the number of live merged centroids.
  !> \return Number of merged centroid entries as integer(i4), excluding pending entries and unused capacity.
  integer(i4) function bank_centroid_count(this, id)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to inspect; pending entries are not merged.
    integer(i4), intent(in) :: id !< One-based digest ID.
    call check_id(this, id)
    bank_centroid_count = this%digest(id)%n_merged
  end function bank_centroid_count

  !> \brief Return the number of pending entries waiting to be merged.
  !> \return Buffered entry count as integer(i4), which may differ from the sum of their sample weights.
  integer(i4) function bank_pending_count(this, id)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to inspect; no merge is triggered.
    integer(i4), intent(in) :: id !< One-based digest ID.
    call check_id(this, id)
    bank_pending_count = this%digest(id)%n_pending
  end function bank_pending_count

  !> \brief Return allocated centroid and pending capacity across the bank.
  !> \return Total number of allocated centroid_t slots as integer(i8), including unused buffer capacity.
  !> \note The count excludes worker scratch arrays, digest metadata, and allocation overhead; it is not a byte count.
  integer(i8) function bank_allocated_slots(this)
    class(tdigest_bank_t), intent(in) :: this !< Bank to inspect; initialization is not required.
    integer(i4) :: i

    bank_allocated_slots = 0_i8
    if (.not.allocated(this%digest)) return
    do i = 1_i4, size(this%digest)
      if (allocated(this%digest(i)%merged)) &
        bank_allocated_slots = bank_allocated_slots + size(this%digest(i)%merged, kind=i8)
      if (allocated(this%digest(i)%pending)) &
        bank_allocated_slots = bank_allocated_slots + size(this%digest(i)%pending, kind=i8)
    end do
  end function bank_allocated_slots

  !> \brief Return the exact minimum sample value, including pending samples.
  !> \return Minimum as real(dp), or quiet NaN if the selected digest is empty.
  real(dp) function bank_min(this, id)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to inspect; no merge is triggered.
    integer(i4), intent(in) :: id !< One-based digest ID.
    call check_id(this, id)
    bank_min = ieee_value(0.0_dp, ieee_quiet_nan)
    if (this%size(id) > 0_i8) bank_min = this%digest(id)%minimum
  end function bank_min

  !> \brief Return the exact maximum sample value, including pending samples.
  !> \return Maximum as real(dp), or quiet NaN if the selected digest is empty.
  real(dp) function bank_max(this, id)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to inspect; no merge is triggered.
    integer(i4), intent(in) :: id !< One-based digest ID.
    call check_id(this, id)
    bank_max = ieee_value(0.0_dp, ieee_quiet_nan)
    if (this%size(id) > 0_i8) bank_max = this%digest(id)%maximum
  end function bank_max

  !> \brief Estimate cumulative probability at a finite sample value.
  !> \details Pending entries are merged before evaluation. Values below the exact minimum return zero;
  !!          values above the maximum return one. Equal centroid means receive half their combined weight,
  !!          following the midpoint convention. A constant nonempty distribution returns 0.5 at its sole value.
  !> \return Probability in [0,1] as real(dp), or quiet NaN for an empty digest.
  real(dp) function bank_cdf(this, id, x) result(probability)
    class(tdigest_bank_t), intent(inout) :: this !< Initialized bank; the selected digest may be merged and worker scratch may grow.
    integer(i4), intent(in) :: id !< One-based digest ID.
    real(dp), intent(in) :: x !< Finite value at which to evaluate the approximate CDF.
    integer(i4) :: i, j, n
    real(dp) :: total, lower_rank, upper_rank, left, right, equal_weight

    call check_id(this, id)
    if (.not.ieee_is_finite(x)) call error_message("tdigest_bank % cdf: x must be finite")
    call merge_new(this, id, .false.)
    associate(d => this%digest(id))
      probability = ieee_value(0.0_dp, ieee_quiet_nan)
      n = d%n_merged
      if (n == 0_i4) return
      if (x < d%minimum) then
        probability = 0.0_dp
        return
      end if
      if (x > d%maximum) then
        probability = 1.0_dp
        return
      end if
      if (d%minimum == d%maximum) then
        probability = 0.5_dp
        return
      end if
      if (n == 1_i4) then
        probability = (x-d%minimum)/(d%maximum-d%minimum)
        return
      end if
      total = real(d%total_weight, dp)
      if (x < d%merged(1)%mean) then
        probability = (0.5_dp + (x-d%minimum)/(d%merged(1)%mean-d%minimum) * &
                       (0.5_dp*d%merged(1)%weight-0.5_dp))/total
        return
      end if
      if (x > d%merged(n)%mean) then
        probability = 1.0_dp - (0.5_dp + (d%maximum-x)/(d%maximum-d%merged(n)%mean) * &
                       (0.5_dp*d%merged(n)%weight-0.5_dp))/total
        return
      end if
      lower_rank = 0.0_dp
      i = 1_i4
      do while (i <= n)
        if (x == d%merged(i)%mean) then
          equal_weight = 0.0_dp
          j = i
          do while (j <= n)
            if (d%merged(j)%mean /= x) exit
            equal_weight = equal_weight + d%merged(j)%weight
            j = j+1_i4
          end do
          probability = (lower_rank+0.5_dp*equal_weight)/total
          return
        end if
        if (i < n) then
          if (x < d%merged(i+1_i4)%mean) then
            if (d%merged(i)%weight == 1.0_dp .and. d%merged(i+1_i4)%weight == 1.0_dp) then
              probability = (lower_rank+1.0_dp)/total
            else
              left = lower_rank+0.5_dp*d%merged(i)%weight
              right = lower_rank+d%merged(i)%weight+0.5_dp*d%merged(i+1_i4)%weight
              probability = (left+(right-left)*(x-d%merged(i)%mean)/ &
                             (d%merged(i+1_i4)%mean-d%merged(i)%mean))/total
            end if
            return
          end if
        end if
        lower_rank = lower_rank+d%merged(i)%weight
        i = i+1_i4
      end do
      probability = 1.0_dp
    end associate
  end function bank_cdf

  !> \brief Estimate the sample value at a requested cumulative probability.
  !> \details Pending entries are merged before evaluation. For a nonempty digest, q=0 and q=1 return the
  !!          exact minimum and maximum, respectively; interior probabilities are interpolated from centroids.
  !> \return Estimated value as real(dp), or quiet NaN for an empty digest.
  real(dp) function bank_quantile(this, id, q) result(value)
    class(tdigest_bank_t), intent(inout) :: this !< Initialized bank; the selected digest may be merged and worker scratch may grow.
    integer(i4), intent(in) :: id !< One-based digest ID.
    real(dp), intent(in) :: q !< Finite quantile probability in [0,1].
    integer(i4) :: i, n
    real(dp) :: target, rank_left, rank_right, total

    call check_id(this, id)
    if (.not.ieee_is_finite(q) .or. q < 0.0_dp .or. q > 1.0_dp) &
      call error_message("tdigest_bank % quantile: q must be in [0,1]")
    call merge_new(this, id, .false.)
    associate(d => this%digest(id))
      value = ieee_value(0.0_dp, ieee_quiet_nan)
      n = d%n_merged
      if (n == 0_i4) return
      if (q == 0.0_dp) then
        value = d%minimum
        return
      end if
      if (q == 1.0_dp) then
        value = d%maximum
        return
      end if
      if (n == 1_i4) then
        value = d%merged(1)%mean
        return
      end if
      total = real(d%total_weight, dp)
      target = q*total
      rank_left = 0.5_dp*d%merged(1)%weight
      if (target <= rank_left) then
        value = d%minimum
        if (target > 0.5_dp .and. rank_left > 0.5_dp) value = d%minimum + &
          (target-0.5_dp)/(rank_left-0.5_dp)*(d%merged(1)%mean-d%minimum)
        return
      end if
      do i = 1_i4, n-1_i4
        rank_right = rank_left + 0.5_dp*(d%merged(i)%weight+d%merged(i+1_i4)%weight)
        if (target <= rank_right) then
          value = d%merged(i)%mean + (target-rank_left)/(rank_right-rank_left)* &
                  (d%merged(i+1_i4)%mean-d%merged(i)%mean)
          return
        end if
        rank_left = rank_right
      end do
      value = d%maximum
      if (target < total-0.5_dp .and. total-rank_left > 0.5_dp) value = d%merged(n)%mean + &
        (target-rank_left)/(total-0.5_dp-rank_left)*(d%maximum-d%merged(n)%mean)
    end associate
  end function bank_quantile

#ifdef FORCES_WITH_NETCDF

  !> \brief Write a complete bank snapshot to a NetCDF file.
  !> \details The file is opened, populated through bank_to_restart_dataset, and closed.
  !!          Pending samples are saved without forcing a merge.
  !> \note Append mode does not extend an existing bank snapshot; use a distinct prefix to avoid name collisions.
  subroutine bank_to_restart_file(this, path, prefix, append)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to serialize.
    character(*), intent(in) :: path !< Output NetCDF file path; an existing file is replaced unless append is true.
    character(*), intent(in), optional :: prefix !< Optional literal prefix for all bank variable and dimension names (default: "").
    logical, intent(in), optional :: append !< Add distinct variables to an existing file (default: .false.).
    type(NcDataset) :: nc
    character(1) :: mode

    mode = "w"
    if (present(append)) then
      if (append) mode = "a"
    end if
    nc = NcDataset(path, mode)
    call this%to_restart_dataset(nc, prefix)
    call nc%close()
  end subroutine bank_to_restart_file

  !> \brief Write live digest state into an open NetCDF dataset.
  !> \details The dataset remains open. Only live entries are serialized, and the bank is not compressed or modified.
  !!          The writer uses per-digest staging buffers rather than constructing a full flat copy in memory.
  !! \par Dimensions And Offsets
  !! - tdigest: number of digests.
  !! - tdigest_offset: number of digests plus one.
  !! - tdigest_merged_entry and tdigest_pending_entry: total live entries in each flat stream, or one if empty.
  !! - tdigest_merged_offset and tdigest_pending_offset: integer(i8) prefix sums starting at zero.
  !!   Digest i occupies Fortran entries offset(i)+1 through offset(i+1); equal offsets describe an empty slice.
  !!   The unused placeholder in an entirely empty stream is ignored when reading.
  !! \par Variables And Attributes
  !!          The merged_mean, merged_weight, pending_mean, and pending_weight streams, each with a tdigest_ prefix,
  !!          store real(dp) means and weights. Per-digest tdigest_total_weight and tdigest_unmerged_weight store
  !!          merged and pending sample weights as integer(i8). tdigest_merge_count stores the merge-pass counter.
  !!          tdigest_min and tdigest_max store exact extrema, with zero placeholders for empty digests.
  !!
  !!          The tdigest_merged_offset variable carries backend="merging_k2", schema_version=1, compression,
  !!          and pending_capacity attributes. Variable and dimension names receive the caller's literal prefix;
  !!          attribute names are not prefixed.
  !!          Worker scratch and unused allocation capacity are reconstructed rather than serialized.
  subroutine bank_to_restart_dataset(this, nc, prefix)
    class(tdigest_bank_t), intent(in) :: this !< Initialized bank to serialize without changing its merge state.
    type(NcDataset), intent(inout) :: nc !< Open writable NetCDF dataset; required names must not already exist.
    character(*), intent(in), optional :: prefix !< Optional literal prefix for all bank variable and dimension names (default: "").
    character(:), allocatable :: pre
    type(NcDimension) :: digest_dim, offset_dim, merged_dim, pending_dim
    type(NcVariable) :: vm, vw, vp, vq, var
    integer(i8), allocatable :: moff(:), poff(:), total_weight(:), unmerged_weight(:)
    integer(i4), allocatable :: merge_count(:)
    real(dp), allocatable :: minimum(:), maximum(:), means(:), weights(:)
    integer(i4) :: i, j, n, nd, max_live
    integer(i8) :: mtotal, ptotal

    if (.not.allocated(this%digest)) call error_message("tdigest_bank % to_restart: bank is not initialized")
    pre = ""
    if (present(prefix)) pre = prefix
    nd = size(this%digest)
    allocate(moff(nd+1_i4), poff(nd+1_i4))
    moff(1) = 0_i8
    poff(1) = 0_i8
    max_live = 0_i4
    do i = 1_i4, nd
      moff(i+1_i4) = moff(i)+int(this%digest(i)%n_merged, i8)
      poff(i+1_i4) = poff(i)+int(this%digest(i)%n_pending, i8)
      max_live = max(max_live, this%digest(i)%n_merged, this%digest(i)%n_pending)
    end do
    mtotal = moff(nd+1_i4)
    ptotal = poff(nd+1_i4)
    digest_dim = nc%setDimension(pre//"tdigest", nd)
    offset_dim = nc%setDimension(pre//"tdigest_offset", nd+1_i4)
    merged_dim = nc%setDimension64(pre//"tdigest_merged_entry", max(1_i8, mtotal))
    pending_dim = nc%setDimension64(pre//"tdigest_pending_entry", max(1_i8, ptotal))

    var = nc%setVariable(pre//"tdigest_merged_offset", "i64", [offset_dim])
    call var%setAttribute("backend", "merging_k2")
    call var%setAttribute("schema_version", 1_i4)
    call var%setAttribute("compression", this%compression)
    call var%setAttribute("pending_capacity", this%pending_capacity)
    call var%setData(moff)
    var = nc%setVariable(pre//"tdigest_pending_offset", "i64", [offset_dim])
    call var%setData(poff)

    vm = nc%setVariable(pre//"tdigest_merged_mean", "f64", [merged_dim])
    vw = nc%setVariable(pre//"tdigest_merged_weight", "f64", [merged_dim])
    vp = nc%setVariable(pre//"tdigest_pending_mean", "f64", [pending_dim])
    vq = nc%setVariable(pre//"tdigest_pending_weight", "f64", [pending_dim])
    allocate(means(max(1_i4,max_live)), weights(max(1_i4,max_live)))
    do i = 1_i4, nd
      n = this%digest(i)%n_merged
      if (n > 0_i4) then
        do j = 1_i4, n
          means(j) = this%digest(i)%merged(j)%mean
          weights(j) = this%digest(i)%merged(j)%weight
        end do
        call vm%setData64(means(:n), start=[moff(i)+1_i8])
        call vw%setData64(weights(:n), start=[moff(i)+1_i8])
      end if
      n = this%digest(i)%n_pending
      if (n > 0_i4) then
        do j = 1_i4, n
          means(j) = this%digest(i)%pending(j)%mean
          weights(j) = this%digest(i)%pending(j)%weight
        end do
        call vp%setData64(means(:n), start=[poff(i)+1_i8])
        call vq%setData64(weights(:n), start=[poff(i)+1_i8])
      end if
    end do

    allocate(total_weight(nd), unmerged_weight(nd), merge_count(nd), minimum(nd), maximum(nd))
    do i = 1_i4, nd
      total_weight(i) = this%digest(i)%total_weight
      unmerged_weight(i) = this%digest(i)%unmerged_weight
      merge_count(i) = this%digest(i)%merge_count
      minimum(i) = 0.0_dp
      maximum(i) = 0.0_dp
      if (this%size(i) == 0_i8) cycle
      minimum(i) = this%digest(i)%minimum
      maximum(i) = this%digest(i)%maximum
    end do
    var = nc%setVariable(pre//"tdigest_total_weight", "i64", [digest_dim])
    call var%setData(total_weight)
    var = nc%setVariable(pre//"tdigest_unmerged_weight", "i64", [digest_dim])
    call var%setData(unmerged_weight)
    var = nc%setVariable(pre//"tdigest_merge_count", "i32", [digest_dim])
    call var%setData(merge_count)
    var = nc%setVariable(pre//"tdigest_min", "f64", [digest_dim])
    call var%setData(minimum)
    var = nc%setVariable(pre//"tdigest_max", "f64", [digest_dim])
    call var%setData(maximum)
  end subroutine bank_to_restart_dataset

  !> \brief Replace a bank with a snapshot read from a NetCDF file.
  !> \details The file is opened read-only, passed to bank_from_restart_dataset, and closed.
  subroutine bank_from_restart_file(this, path, prefix)
    class(tdigest_bank_t), intent(inout) :: this !< Bank whose current samples and scratch storage are replaced.
    character(*), intent(in) :: path !< Input NetCDF snapshot file path.
    character(*), intent(in), optional :: prefix !< Optional literal prefix used when writing the bank (default: "").
    type(NcDataset) :: nc

    nc = NcDataset(path, "r")
    call this%from_restart_dataset(nc, prefix)
    call nc%close()
  end subroutine bank_from_restart_file

  !> \brief Validate that a restart stream is one-dimensional and has the expected length.
  subroutine check_stream_shape(var, expected)
    type(NcVariable), intent(in) :: var !< NetCDF variable to inspect.
    integer(i8), intent(in) :: expected !< Required stream length, including a single placeholder for an entirely empty stream.
    integer(i8), allocatable :: dimensions(:)

    dimensions = var%getShape64()
    if (size(dimensions) /= 1_i4) &
      call error_message("tdigest_bank % from_restart: stream variable must be one-dimensional")
    if (dimensions(1) /= expected) &
      call error_message("tdigest_bank % from_restart: stream variable has wrong length")
  end subroutine check_stream_shape

  !> \brief Restore a bank's live centroids, pending samples, and merge continuation state.
  !> \details The open dataset is left open. Backend and schema attributes, offsets, stream sizes, metadata lengths,
  !!          centroid ordering, finite values, and weight totals are checked before accepting the stored state.
  !!          Live entry counts are recovered from consecutive offsets. Scratch storage is recreated for the current
  !!          worker configuration; pending capacity and merge counters preserve subsequent merge scheduling.
  !!          Empty-digest extrema placeholders are replaced by their internal empty-state sentinels.
  subroutine bank_from_restart_dataset(this, nc, prefix)
    class(tdigest_bank_t), intent(inout) :: this !< Bank whose current contents are replaced by the snapshot.
    type(NcDataset), intent(in) :: nc !< Open readable NetCDF dataset written by bank_to_restart_dataset.
    character(*), intent(in), optional :: prefix !< Literal prefix for bank variables and dimensions (default: "").
    character(:), allocatable :: pre
    character(64) :: backend
    type(NcDimension) :: dim
    type(NcVariable) :: vm, vw, vp, vq, var
    integer(i8), allocatable :: moff(:), poff(:), total_weight(:), unmerged_weight(:)
    integer(i4), allocatable :: merge_count(:)
    real(dp), allocatable :: minimum(:), maximum(:), means(:), weights(:)
    real(dp) :: compression
    integer(i4) :: nd, capacity, version, i, j, n, max_live
    integer(i8) :: merged_sum, pending_sum

    pre = ""
    if (present(prefix)) pre = prefix
    dim = nc%getDimension(pre//"tdigest")
    nd = dim%getLength()
    var = nc%getVariable(pre//"tdigest_merged_offset")
    call var%getAttribute("backend", backend)
    call var%getAttribute("schema_version", version)
    call var%getAttribute("compression", compression)
    call var%getAttribute("pending_capacity", capacity)
    if (trim(backend) /= "merging_k2" .or. version /= 1_i4) &
      call error_message("tdigest_bank % from_restart: unsupported backend or schema")
    call this%init(nd, compression, capacity)
    call var%getData(moff)
    var = nc%getVariable(pre//"tdigest_pending_offset")
    call var%getData(poff)
    if (size(moff) /= nd+1_i4 .or. size(poff) /= nd+1_i4) &
      call error_message("tdigest_bank % from_restart: invalid offset length")
    if (moff(1) /= 0_i8 .or. poff(1) /= 0_i8) &
      call error_message("tdigest_bank % from_restart: offsets must start at zero")
    if (any(moff(2:) < moff(:nd)) .or. any(poff(2:) < poff(:nd))) &
      call error_message("tdigest_bank % from_restart: offsets must be monotone")
    dim = nc%getDimension(pre//"tdigest_merged_entry")
    if (dim%getLength64() /= max(1_i8,moff(nd+1_i4))) &
      call error_message("tdigest_bank % from_restart: merged dimension disagrees with offsets")
    dim = nc%getDimension(pre//"tdigest_pending_entry")
    if (dim%getLength64() /= max(1_i8,poff(nd+1_i4))) &
      call error_message("tdigest_bank % from_restart: pending dimension disagrees with offsets")

    var = nc%getVariable(pre//"tdigest_total_weight")
    call var%getData(total_weight)
    var = nc%getVariable(pre//"tdigest_unmerged_weight")
    call var%getData(unmerged_weight)
    var = nc%getVariable(pre//"tdigest_merge_count")
    call var%getData(merge_count)
    var = nc%getVariable(pre//"tdigest_min")
    call var%getData(minimum)
    var = nc%getVariable(pre//"tdigest_max")
    call var%getData(maximum)
    if (size(total_weight) /= nd .or. size(unmerged_weight) /= nd .or. size(merge_count) /= nd .or. &
        size(minimum) /= nd .or. size(maximum) /= nd) &
      call error_message("tdigest_bank % from_restart: metadata has wrong length")

    vm = nc%getVariable(pre//"tdigest_merged_mean")
    vw = nc%getVariable(pre//"tdigest_merged_weight")
    vp = nc%getVariable(pre//"tdigest_pending_mean")
    vq = nc%getVariable(pre//"tdigest_pending_weight")
    call check_stream_shape(vm, max(1_i8,moff(nd+1_i4)))
    call check_stream_shape(vw, max(1_i8,moff(nd+1_i4)))
    call check_stream_shape(vp, max(1_i8,poff(nd+1_i4)))
    call check_stream_shape(vq, max(1_i8,poff(nd+1_i4)))
    max_live = 1_i4
    do i = 1_i4, nd
      if (moff(i+1_i4)-moff(i) > int(huge(0_i4),i8) .or. &
          poff(i+1_i4)-poff(i) > int(capacity,i8)) &
        call error_message("tdigest_bank % from_restart: digest entry count exceeds capacity")
      max_live = max(max_live, int(moff(i+1_i4)-moff(i),i4), int(poff(i+1_i4)-poff(i),i4))
    end do
    allocate(means(max_live), weights(max_live))
    do i = 1_i4, nd
      n = int(moff(i+1_i4)-moff(i),i4)
      this%digest(i)%n_merged = n
      if (n > 0_i4) then
        allocate(this%digest(i)%merged(n))
        call vm%readInto64(means(:n), start=[moff(i)+1_i8], cnt=[int(n,i8)])
        call vw%readInto64(weights(:n), start=[moff(i)+1_i8], cnt=[int(n,i8)])
        do j = 1_i4, n
          this%digest(i)%merged(j)%mean = means(j)
          this%digest(i)%merged(j)%weight = weights(j)
        end do
        if (any(this%digest(i)%merged(2:n)%mean < this%digest(i)%merged(1:n-1)%mean)) &
          call error_message("tdigest_bank % from_restart: merged means are not sorted")
      end if
      n = int(poff(i+1_i4)-poff(i),i4)
      this%digest(i)%n_pending = n
      if (n > 0_i4) then
        allocate(this%digest(i)%pending(capacity))
        call vp%readInto64(means(:n), start=[poff(i)+1_i8], cnt=[int(n,i8)])
        call vq%readInto64(weights(:n), start=[poff(i)+1_i8], cnt=[int(n,i8)])
        do j = 1_i4, n
          this%digest(i)%pending(j)%mean = means(j)
          this%digest(i)%pending(j)%weight = weights(j)
        end do
      end if
      this%digest(i)%total_weight = total_weight(i)
      this%digest(i)%unmerged_weight = unmerged_weight(i)
      this%digest(i)%merge_count = merge_count(i)
      merged_sum = 0_i8
      pending_sum = 0_i8
      do j = 1_i4, this%digest(i)%n_merged
        if (.not.ieee_is_finite(this%digest(i)%merged(j)%mean) .or. &
            .not.ieee_is_finite(this%digest(i)%merged(j)%weight) .or. &
            this%digest(i)%merged(j)%weight < 1.0_dp) &
          call error_message("tdigest_bank % from_restart: invalid merged centroid")
        merged_sum = merged_sum+nint(this%digest(i)%merged(j)%weight,kind=i8)
      end do
      do j = 1_i4, this%digest(i)%n_pending
        if (.not.ieee_is_finite(this%digest(i)%pending(j)%mean) .or. &
            .not.ieee_is_finite(this%digest(i)%pending(j)%weight) .or. &
            this%digest(i)%pending(j)%weight < 1.0_dp) &
          call error_message("tdigest_bank % from_restart: invalid pending sample")
        pending_sum = pending_sum+nint(this%digest(i)%pending(j)%weight,kind=i8)
      end do
      if (merged_sum /= total_weight(i) .or. pending_sum /= unmerged_weight(i) .or. merge_count(i) < 0_i4) &
        call error_message("tdigest_bank % from_restart: inconsistent weights or merge count")
      if (merged_sum+pending_sum > 0_i8) then
        if (.not.ieee_is_finite(minimum(i)) .or. .not.ieee_is_finite(maximum(i)) .or. minimum(i) > maximum(i)) &
          call error_message("tdigest_bank % from_restart: invalid extrema")
        this%digest(i)%minimum = minimum(i)
        this%digest(i)%maximum = maximum(i)
      end if
    end do
  end subroutine bank_from_restart_dataset

#endif

end module mo_tdigest
