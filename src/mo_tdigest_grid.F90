!> \file mo_tdigest_grid.F90
!> \copybrief mo_tdigest_grid

!> \brief Spatial collections of independent or shared t-digests.
!> \details The caller keeps the grid alive and its geometry, mask, and packing stable.
!!          The collection owns its digests and the packed cell-to-digest map. Map ID zero excludes a
!!          valid cell. Non-finite samples and queries are skipped. Excluded cells, empty digests, and
!!          non-finite queries yield quiet NaN. Full fields additionally use the grid fill at masked cells.
!!          Prepare the collection once after updates or merges before evaluating queries.
!!          Checkpoint methods require `FORCES_WITH_NETCDF=ON`. Store one digest collection per
!!          NetCDF checkpoint and write the grid's default NetCDF axes first.
!!          On read, optionally initialize the caller's grid from the axes and digest_id mask.
!! \par Example
!! \ref 06_tdigest/01_quantile_mapping.f90 "Weighted t-digests and grid quantile mapping"
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_spatial
module mo_tdigest_grid
  use mo_kind, only: i4, i8, dp
  use mo_grid, only: grid_t
  use mo_tdigest, only: tdigest_t
  use mo_forces_message, only: error_message
  use ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
#ifdef FORCES_WITH_NETCDF
  use mo_constants, only: nodata_i4
  use mo_grid_constants, only: cartesian, bottom_up
  use mo_grid_helper, only: check_uniform_axis, data_t, is_x_axis, is_y_axis, is_lon_coord, is_lat_coord
  use mo_netcdf, only: NcDataset, NcDimension, NcVariable
  use mo_tdigest, only: write_tdigests, read_tdigests
  use mo_utils, only: optval
#endif
  implicit none
  private

  public :: tdigest_grid_t

  !> \brief Owned digests and packed cell IDs associated with a caller-owned grid.
  type :: tdigest_grid_t
    private
    type(grid_t), pointer :: grid => null() !< Caller-owned target with geometry and mask fixed while bound.
    type(tdigest_t), allocatable :: digests(:) !< Owned digests indexed by one-based ID.
    integer(i4), allocatable :: cell_to_digest(:) !< Digest IDs in packed cell order, with zero excluding a cell.
    logical :: one_to_one = .false. !< Whether packed cells and digests correspond one-to-one in index order.
  contains
    procedure, public :: init => tdgrid_init
    procedure, public :: add_packed => tdgrid_add_packed
    procedure, public :: add_field => tdgrid_add_field
    procedure, public :: update_packed => tdgrid_update_packed
    procedure, public :: merge_ids => tdgrid_merge_ids
    procedure, public :: prepare_queries => tdgrid_prepare_queries
    procedure, private :: cdf_packed_1d => tdgrid_cdf_packed_1d
    procedure, private :: cdf_packed_2d => tdgrid_cdf_packed_2d
    !> \brief Evaluate the prepared CDF for each packed cell.
    !! Inputs and caller-provided results have shape (packed_cell) or (time, packed_cell).
    generic, public :: cdf_packed => cdf_packed_1d, cdf_packed_2d
    procedure, public :: cdf_field => tdgrid_cdf_field
    procedure, private :: quantile_packed_1d => tdgrid_quantile_packed_1d
    procedure, private :: quantile_packed_2d => tdgrid_quantile_packed_2d
    !> \brief Evaluate quantiles from the prepared digest for each packed cell.
    !! Probabilities and caller-provided results have shape (packed_cell) or (time, packed_cell).
    generic, public :: quantile_packed => quantile_packed_1d, quantile_packed_2d
    procedure, public :: quantile_field => tdgrid_quantile_field
    procedure, private :: bind_grid => tdgrid_bind_grid
    procedure, private :: check_packed => tdgrid_check_packed
    procedure, private :: check_query => tdgrid_check_query
    procedure, private :: evaluate_packed => tdgrid_evaluate_packed
    procedure, private :: evaluate_series => tdgrid_evaluate_series
#ifdef FORCES_WITH_NETCDF
    procedure, private :: to_restart_file => tdgrid_to_restart_file
    procedure, private :: to_restart_dataset => tdgrid_to_restart_dataset
    !> \brief Write the digest map and finalized digest state to NetCDF.
    !! Accepts a file path or an open writable dataset containing the default grid axes.
    generic, public :: to_restart => to_restart_file, to_restart_dataset
    procedure, private :: from_restart_file => tdgrid_from_restart_file
    procedure, private :: from_restart_dataset => tdgrid_from_restart_dataset
    !> \brief Restore a digest collection from a NetCDF file path or open dataset.
    !! Supply an initialized caller-owned grid, or set \c read_grid=.true. to initialize it from \c digest_id.
    generic, public :: from_restart => from_restart_file, from_restart_dataset
#endif
  end type tdigest_grid_t

contains

  !> \brief Bind an initialized grid and initialize independent digests.
  !> \private
  subroutine tdgrid_init(this, grid, ndigest, cell_to_digest, compression)
    class(tdigest_grid_t), intent(out) :: this
    type(grid_t), pointer, intent(in) :: grid !< Caller-owned grid target.
    integer(i4), intent(in) :: ndigest !< Positive number of digests.
    integer(i4), optional, intent(in) :: cell_to_digest(:) !< Packed mapping, defaulting to one digest per cell.
    real(dp), optional, intent(in) :: compression !< Compression of each new digest.
    type(tdigest_t) :: empty
    integer(i8) :: k

    call check_grid_packing(grid)
    if (ndigest < 1_i4) call error_message("tdigest_grid: digest count must be positive")
    if (present(cell_to_digest)) then
      if (size(cell_to_digest, kind=i8) /= grid%ncells) call error_message("tdigest_grid: wrong map length")
      this%cell_to_digest = cell_to_digest
    else
      if (int(ndigest,i8) /= grid%ncells) call error_message("tdigest_grid: supply a map for grouped digests")
      allocate(this%cell_to_digest(grid%ncells))
      do k = 1_i8, grid%ncells
        this%cell_to_digest(k) = int(k,i4)
      end do
    end if
    call empty%init(compression)
    allocate(this%digests(ndigest), source=empty)
    call this%bind_grid(grid)
  end subroutine tdgrid_init

  !> \brief Validate the packed map once and establish the grid binding.
  subroutine tdgrid_bind_grid(this, grid)
    class(tdigest_grid_t), intent(inout) :: this
    type(grid_t), pointer, intent(in) :: grid !< Grid with validated packing.
    integer(i8) :: k

    if (any(this%cell_to_digest < 0_i4) .or. any(this%cell_to_digest > size(this%digests))) &
      call error_message("tdigest_grid: digest ID out of range")
    this%grid => grid
    this%one_to_one = grid%ncells == size(this%digests, kind=i8)
    if (.not.this%one_to_one) return
    do k = 1_i8, grid%ncells
      if (this%cell_to_digest(k) == k) cycle
      this%one_to_one = .false.
      exit
    end do
  end subroutine tdgrid_bind_grid

  !> \brief Verify the canonical x-fastest packing before binding a grid.
  subroutine check_grid_packing(grid)
    type(grid_t), pointer, intent(in) :: grid !< Grid that will be bound to the collection.
    integer(i4) :: i, j
    integer(i8) :: k, start

    if (.not.associated(grid)) call error_message("tdigest_grid: grid must be associated")
    if (grid%nx <= 0_i4 .or. grid%ny <= 0_i4 .or. grid%ncells < 0_i8) &
      call error_message("tdigest_grid: invalid grid dimensions")
    if (.not.allocated(grid%mask) .or. .not.allocated(grid%cell_ij) .or. &
        .not.allocated(grid%mask_col_cnt) .or. .not.allocated(grid%mask_cum_col_cnt)) &
      call error_message("tdigest_grid: grid mask, counts and packed cell indices are required")
    if (any(shape(grid%mask) /= [grid%nx,grid%ny]) .or. &
        any(shape(grid%cell_ij,kind=i8) /= [grid%ncells,2_i8]) .or. &
        size(grid%mask_col_cnt) /= grid%ny .or. size(grid%mask_cum_col_cnt) /= grid%ny) &
      call error_message("tdigest_grid: grid packing arrays have wrong shape")

    k = 0_i8
    do j = 1_i4, grid%ny
      start = k
      if (grid%mask_cum_col_cnt(j) /= start) call error_message("tdigest_grid: invalid grid packed offsets")
      do i = 1_i4, grid%nx
        if (.not.grid%mask(i,j)) cycle
        k = k + 1_i8
        if (k > grid%ncells) call error_message("tdigest_grid: invalid grid packed cell count")
        if (grid%cell_ij(k,1) /= i .or. grid%cell_ij(k,2) /= j) &
          call error_message("tdigest_grid: invalid packed cell order")
      end do
      if (grid%mask_col_cnt(j) /= k-start) call error_message("tdigest_grid: invalid grid mask counts")
    end do
    if (k /= grid%ncells) call error_message("tdigest_grid: invalid grid packed cell count")
  end subroutine check_grid_packing

  !> \brief Validate the binding and a packed array's cell dimension.
  subroutine tdgrid_check_packed(this, ncells)
    class(tdigest_grid_t), intent(in) :: this
    integer(i8), intent(in) :: ncells !< Length of the input's packed cell dimension.

    if (.not.associated(this%grid)) call error_message("tdigest_grid: collection must be initialized")
    if (ncells /= this%grid%ncells) call error_message("tdigest_grid: wrong packed field length")
  end subroutine tdgrid_check_packed

  !> \brief Resolve an optional grid update weight before entering a bulk loop.
  real(dp) function grid_weight(weight) result(w)
    real(dp), optional, intent(in) :: weight !< Uniform sample weight.

    w = 1.0_dp
    if (present(weight)) w = weight
    if (.not.ieee_is_finite(w)) call error_message("tdigest_grid: weight must be finite")
    if (w <= 0.0_dp) call error_message("tdigest_grid: weight must be positive")
  end function grid_weight

  !> \brief Add one sample per packed cell in map order.
  subroutine tdgrid_add_packed(this, values, weight)
    class(tdigest_grid_t), intent(inout) :: this
    real(dp), intent(in) :: values(:) !< Samples in packed cell order.
    real(dp), optional, intent(in) :: weight !< Uniform positive weight.
    integer(i8) :: k
    integer(i4) :: id
    real(dp) :: w

    call this%check_packed(size(values,kind=i8))
    w = grid_weight(weight)
    do k = 1_i8, size(values,kind=i8)
      id = this%cell_to_digest(k)
      if (id == 0_i4 .or. .not.ieee_is_finite(values(k))) cycle
      call this%digests(id)%add(values(k), w)
    end do
  end subroutine tdgrid_add_packed

  !> \brief Pack a full field into caller scratch and add its samples.
  subroutine tdgrid_add_field(this, values, scratch, weight)
    class(tdigest_grid_t), intent(inout) :: this
    real(dp), intent(in) :: values(:,:) !< Samples in grid (x,y) order.
    real(dp), intent(out) :: scratch(:) !< Packed field scratch.
    real(dp), optional, intent(in) :: weight !< Uniform positive weight.

    call this%check_packed(size(scratch,kind=i8))
    call this%grid%pack_into(values, scratch)
    call this%add_packed(scratch, weight)
  end subroutine tdgrid_add_field

  !> \brief Add a time series for every allocated cell.
  subroutine tdgrid_update_packed(this, values, weight)
    class(tdigest_grid_t), intent(inout) :: this
    real(dp), intent(in) :: values(:,:) !< Samples with shape (time, packed_cell).
    real(dp), optional, intent(in) :: weight !< Uniform positive weight.
    integer(i8) :: k
    integer(i4) :: id
    real(dp) :: w

    call this%check_packed(size(values,dim=2,kind=i8))
    w = grid_weight(weight)
    if (this%one_to_one) then
      !$omp parallel do default(none) shared(this, values, w) schedule(static)
      do k = 1_i8, size(values,dim=2,kind=i8)
        call add_series(this%digests(k), values(:,k), w)
      end do
      !$omp end parallel do
    else
      do k = 1_i8, size(values,dim=2,kind=i8)
        id = this%cell_to_digest(k)
        if (id > 0_i4) call add_series(this%digests(id), values(:,k), w)
      end do
    end if
  end subroutine tdgrid_update_packed

  !> \brief Append a cell series, skipping non-finite samples.
  subroutine add_series(digest, values, weight)
    type(tdigest_t), intent(inout) :: digest !< Destination digest.
    real(dp), intent(in) :: values(:), weight !< Cell series and uniform positive sample weight.
    integer(i8) :: i

    if (all(ieee_is_finite(values))) then
      call digest%update(values, weight)
    else
      do i = 1_i8, size(values,kind=i8)
        if (ieee_is_finite(values(i))) call digest%add(values(i), weight)
      end do
    end if
  end subroutine add_series

  !> \brief Merge a stable source into an exclusive destination in this collection.
  subroutine tdgrid_merge_ids(this, dst, src)
    class(tdigest_grid_t), intent(inout) :: this
    integer(i4), intent(in) :: dst !< One-based ID of the destination digest.
    integer(i4), intent(in) :: src !< One-based ID of a distinct source digest.

    if (.not.allocated(this%digests)) call error_message("tdigest_grid: collection must be initialized")
    if (min(dst,src) < 1_i4 .or. max(dst,src) > size(this%digests)) &
      call error_message("tdigest_grid: digest ID out of range")
    if (dst == src) call error_message("tdigest_grid: source and destination must differ")
    call this%digests(dst)%merge(this%digests(src))
  end subroutine tdgrid_merge_ids

  !> \brief Prepare every digest for parallel read-only evaluation.
  subroutine tdgrid_prepare_queries(this)
    class(tdigest_grid_t), intent(inout) :: this
    integer(i4) :: i

    if (.not.allocated(this%digests)) call error_message("tdigest_grid: collection must be initialized")
    !$omp parallel do default(none) shared(this) schedule(static)
    do i = 1_i4, size(this%digests)
      call this%digests(i)%prepare_queries()
    end do
    !$omp end parallel do
  end subroutine tdgrid_prepare_queries

  !> \brief Check preparation once before starting a packed query loop.
  subroutine tdgrid_check_query(this, ncells)
    class(tdigest_grid_t), intent(in) :: this
    integer(i8), intent(in) :: ncells !< Packed cell count of the input.
    integer(i4) :: i

    call this%check_packed(ncells)
    do i = 1_i4, size(this%digests)
      if (.not.this%digests(i)%queries_prepared()) &
        call error_message("tdigest_grid: call prepare_queries before evaluating")
    end do
  end subroutine tdgrid_check_query

  !> \brief Fill packed CDF values for one sample per cell.
  subroutine tdgrid_cdf_packed_1d(this, values, probabilities)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: values(:) !< Packed CDF inputs.
    real(dp), intent(out) :: probabilities(:) !< Packed CDF results.

    call this%evaluate_packed(values, probabilities, inverse=.false.)
  end subroutine tdgrid_cdf_packed_1d

  !> \brief Fill packed quantiles for one probability per cell.
  subroutine tdgrid_quantile_packed_1d(this, probabilities, values)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: probabilities(:) !< Packed quantile inputs.
    real(dp), intent(out) :: values(:) !< Packed quantile results.

    call this%evaluate_packed(probabilities, values, inverse=.true.)
  end subroutine tdgrid_quantile_packed_1d

  !> \brief Evaluate a packed field using the selected direction of the rank curve.
  subroutine tdgrid_evaluate_packed(this, input, output, inverse)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: input(:) !< Packed samples or probabilities.
    real(dp), intent(out) :: output(:) !< Packed results.
    logical, intent(in) :: inverse !< True for quantile evaluation.
    integer(i8) :: k
    integer(i4) :: id
    real(dp) :: nan

    call this%check_query(size(input,kind=i8))
    if (size(input,kind=i8) /= size(output,kind=i8)) call error_message("tdigest_grid: wrong packed output length")
    if (inverse) then
      do k = 1_i8, size(input,kind=i8)
        if (this%cell_to_digest(k) > 0_i4) call check_grid_probability(input(k))
      end do
    end if

    nan = ieee_value(0.0_dp, ieee_quiet_nan)
    !$omp parallel do default(none) shared(this, input, output, inverse, nan) private(id) schedule(static)
    do k = 1_i8, size(input,kind=i8)
      id = this%cell_to_digest(k)
      output(k) = nan
      if (id == 0_i4 .or. .not.ieee_is_finite(input(k))) cycle
      if (inverse) then
        output(k) = this%digests(id)%quantile(input(k))
      else
        output(k) = this%digests(id)%cdf(input(k))
      end if
    end do
    !$omp end parallel do
  end subroutine tdgrid_evaluate_packed

  !> \brief Fill CDF results for packed time series.
  subroutine tdgrid_cdf_packed_2d(this, values, probabilities)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: values(:,:) !< Samples with shape (time, packed_cell).
    real(dp), intent(out) :: probabilities(:,:) !< CDF results with the same shape.

    call this%evaluate_series(values, probabilities, inverse=.false.)
  end subroutine tdgrid_cdf_packed_2d

  !> \brief Fill quantile results for packed time series.
  subroutine tdgrid_quantile_packed_2d(this, probabilities, values)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: probabilities(:,:) !< Probabilities with shape (time, packed_cell).
    real(dp), intent(out) :: values(:,:) !< Quantile results with the same shape.

    call this%evaluate_series(probabilities, values, inverse=.true.)
  end subroutine tdgrid_quantile_packed_2d

  !> \brief Evaluate batches across packed cells with one static parallel loop.
  subroutine tdgrid_evaluate_series(this, input, output, inverse)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: input(:,:) !< Samples or probabilities.
    real(dp), intent(out) :: output(:,:) !< Caller-owned result.
    logical, intent(in) :: inverse !< True for quantile evaluation.
    integer(i8) :: k, t
    integer(i4) :: id
    real(dp) :: nan

    call this%check_query(size(input,dim=2,kind=i8))
    if (any(shape(input,kind=i8) /= shape(output,kind=i8))) call error_message("tdigest_grid: wrong packed output shape")
    if (inverse) then
      do k = 1_i8, size(input,dim=2,kind=i8)
        if (this%cell_to_digest(k) == 0_i4) cycle
        do t = 1_i8, size(input,dim=1,kind=i8)
          call check_grid_probability(input(t,k))
        end do
      end do
    end if

    nan = ieee_value(0.0_dp, ieee_quiet_nan)
    !$omp parallel do default(none) shared(this, input, output, inverse, nan) private(id, t) schedule(static)
    do k = 1_i8, size(input,dim=2,kind=i8)
      id = this%cell_to_digest(k)
      if (id == 0_i4) then
        output(:,k) = nan
      else if (all(ieee_is_finite(input(:,k)))) then
        if (inverse) then
          call this%digests(id)%quantile_batch(input(:,k), output(:,k))
        else
          call this%digests(id)%cdf_batch(input(:,k), output(:,k))
        end if
      else
        do t = 1_i8, size(input,dim=1,kind=i8)
          output(t,k) = nan
          if (.not.ieee_is_finite(input(t,k))) cycle
          if (inverse) then
            output(t,k) = this%digests(id)%quantile(input(t,k))
          else
            output(t,k) = this%digests(id)%cdf(input(t,k))
          end if
        end do
      end if
    end do
    !$omp end parallel do
  end subroutine tdgrid_evaluate_series

  !> \brief Validate a finite grid quantile input before querying it in parallel.
  subroutine check_grid_probability(probability)
    real(dp), intent(in) :: probability !< Grid query input, which may be non-finite.

    if (.not.ieee_is_finite(probability)) return
    if (probability < 0.0_dp .or. probability > 1.0_dp) &
      call error_message("tdigest_grid: quantile probability must be in [0,1]")
  end subroutine check_grid_probability

  !> \brief Evaluate CDF for a full grid field using caller-owned packed scratch.
  subroutine tdgrid_cdf_field(this, values, probabilities, input_scratch, output_scratch)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: values(:,:) !< Grid values in (x,y) order.
    real(dp), intent(out) :: probabilities(:,:) !< CDF results in grid order.
    real(dp), intent(out) :: input_scratch(:) !< Scratch for packed input values, length grid%ncells.
    real(dp), intent(out) :: output_scratch(:) !< Scratch for packed probabilities, length grid%ncells.

    call this%check_packed(size(input_scratch,kind=i8))
    call this%grid%pack_into(values, input_scratch)
    call this%cdf_packed(input_scratch, output_scratch)
    call this%grid%unpack_into(output_scratch, probabilities)
  end subroutine tdgrid_cdf_field

  !> \brief Evaluate quantiles for a full grid field using caller-owned packed scratch.
  subroutine tdgrid_quantile_field(this, probabilities, values, input_scratch, output_scratch)
    class(tdigest_grid_t), intent(in) :: this
    real(dp), intent(in) :: probabilities(:,:) !< Probabilities in grid order.
    real(dp), intent(out) :: values(:,:) !< Quantile results in grid order.
    real(dp), intent(out) :: input_scratch(:) !< Scratch for packed probabilities, length grid%ncells.
    real(dp), intent(out) :: output_scratch(:) !< Scratch for packed quantile values, length grid%ncells.

    call this%check_packed(size(input_scratch,kind=i8))
    call this%grid%pack_into(probabilities, input_scratch)
    call this%quantile_packed(input_scratch, output_scratch)
    call this%grid%unpack_into(output_scratch, values)
  end subroutine tdgrid_quantile_field

#ifdef FORCES_WITH_NETCDF

  !> \brief Append the collection to a restart file that already contains the grid axes.
  subroutine tdgrid_to_restart_file(this, path)
    class(tdigest_grid_t), intent(inout) :: this
    character(*), intent(in) :: path !< Existing output file.
    type(NcDataset) :: nc

    nc = NcDataset(path, "a")
    call this%to_restart_dataset(nc)
    call nc%close()
  end subroutine tdgrid_to_restart_file

  !> \brief Write the map using existing grid dimensions and checkpoint the owned digests.
  subroutine tdgrid_to_restart_dataset(this, nc)
    class(tdigest_grid_t), intent(inout) :: this
    type(NcDataset), intent(inout) :: nc !< Open writable dataset with the grid axes.
    type(NcDimension) :: xdim, ydim
    type(NcVariable) :: var
    integer(i4), allocatable :: map(:,:)

    call check_grid_packing(this%grid)
    if (this%grid%coordsys == cartesian) then
      xdim = nc%getDimension("x")
      ydim = nc%getDimension("y")
    else
      xdim = nc%getDimension("lon")
      ydim = nc%getDimension("lat")
    end if
    call check_grid_axes(nc, this%grid, xdim, ydim)
    allocate(map(this%grid%nx,this%grid%ny))
    call this%grid%unpack_into(this%cell_to_digest, map)
    var = nc%setVariable("digest_id", "i32", [xdim,ydim])
    call var%setFillValue(nodata_i4)
    call var%setAttribute("long_name", "t-digest identifier for each valid cell")
    call var%setAttribute("units", "1")
    call var%setData(map)
    call write_tdigests(nc, this%digests, prefix="")
  end subroutine tdgrid_to_restart_dataset

  !> \brief Restore a checkpoint from a file and bind the caller's grid.
  subroutine tdgrid_from_restart_file(this, path, grid, read_grid)
    class(tdigest_grid_t), intent(out) :: this
    character(*), intent(in) :: path !< Checkpoint file.
    type(grid_t), pointer, intent(in) :: grid !< Caller-owned grid target, initialized unless read_grid is true.
    logical, optional, intent(in) :: read_grid !< Initialize grid from digest_id in place (default: false).
    type(NcDataset) :: nc

    nc = NcDataset(path, "r")
    call this%from_restart_dataset(nc, grid, read_grid)
    call nc%close()
  end subroutine tdgrid_from_restart_file

  !> \brief Restore the checkpoint from an open dataset and validate its grid binding.
  subroutine tdgrid_from_restart_dataset(this, nc, grid, read_grid)
    class(tdigest_grid_t), intent(out) :: this
    type(NcDataset), intent(in) :: nc !< Open checkpoint dataset.
    type(grid_t), pointer, intent(in) :: grid !< Caller-owned grid target, initialized unless read_grid is true.
    logical, optional, intent(in) :: read_grid !< Initialize grid from digest_id in place (default: false).
    type(NcDimension), allocatable :: dims(:)
    type(NcVariable) :: var
    type(data_t) :: data
    integer(i4), allocatable :: map(:,:)
    integer(i4) :: fill

    if (.not.associated(grid)) call error_message("tdigest_grid: grid must be associated")
    var = nc%getVariable("digest_id")
    dims = var%getDimensions()
    if (size(dims) /= 2_i4) call error_message("tdigest_grid: digest_id must have two dimensions")
    if (var%getDtype() /= "i32") call error_message("tdigest_grid: digest_id must be i32")
    call var%getFillValue(fill)
    if (fill /= nodata_i4) call error_message("tdigest_grid: invalid digest_id fill value")

    if (optval(read_grid, .false.)) then
      call grid%from_netcdf(nc, var="digest_id", data=data)
      call move_alloc(data%data_i4, map)
    end if
    call check_grid_packing(grid)
    call check_grid_axes(nc, grid, dims(1), dims(2))
    allocate(this%cell_to_digest(grid%ncells))
    if (allocated(map)) then
      call grid%pack_into(map, this%cell_to_digest)
    else
      call var%getData(map)
      call pack_checked_digest_map(grid, map, this%cell_to_digest)
    end if
    call read_tdigests(nc, this%digests, prefix="")
    call this%bind_grid(grid)
  end subroutine tdgrid_from_restart_dataset

  !> \brief Pack the restart map while checking its fill pattern against the grid mask.
  subroutine pack_checked_digest_map(grid, map, packed)
    type(grid_t), intent(in) :: grid !< Grid with validated packing offsets.
    integer(i4), intent(in) :: map(:,:) !< Restart digest IDs in grid order, with nodata_i4 marking masked cells.
    integer(i4), intent(out) :: packed(:) !< Digest IDs in packed cell order, sized to grid%ncells.
    integer(i4) :: i, j, id
    integer(i8) :: k
    logical :: mask_mismatch, skip_row

    mask_mismatch = .false.
    !$omp parallel do default(none) shared(grid, map, packed, mask_mismatch) private(i, id, k, skip_row) schedule(static)
    do j = 1_i4, grid%ny
      ! Skip the remaining rows once any worker finds a mismatch.
      !$omp atomic read
      skip_row = mask_mismatch
      if (skip_row) cycle
      k = grid%mask_cum_col_cnt(j)
      do i = 1_i4, grid%nx
        id = map(i,j)
        if ((id /= nodata_i4) .neqv. grid%mask(i,j)) then
          !$omp atomic write
          mask_mismatch = .true.
          exit
        end if
        if (id == nodata_i4) cycle
        k = k + 1_i8
        packed(k) = id
      end do
    end do
    !$omp end parallel do
    if (mask_mismatch) call error_message("tdigest_grid: digest map mask differs from grid")
  end subroutine pack_checked_digest_map

  !> \brief Match the grid geometry and orientation to the supplied coordinate axes.
  subroutine check_grid_axes(nc, grid, xdim, ydim)
    type(NcDataset), intent(in) :: nc !< Dataset containing the coordinates.
    type(grid_t), intent(in) :: grid !< Grid with validated in-memory packing.
    type(NcDimension), intent(in) :: xdim, ydim !< Ordered horizontal dimensions.
    type(NcVariable) :: xvar, yvar
    real(dp) :: xorigin, yorigin, xsize, ysize, tol
    logical :: x_increasing, y_increasing

    xvar = nc%getVariable(trim(xdim%getName()))
    yvar = nc%getVariable(trim(ydim%getName()))
    call check_dimensions(xvar, [xdim%id])
    call check_dimensions(yvar, [ydim%id])
    if (grid%coordsys == cartesian) then
      if (.not.is_x_axis(xvar) .or. .not.is_y_axis(yvar)) &
        call error_message("tdigest_grid: wrong restart dimension order or coordinate system")
    else
      if (.not.is_lon_coord(xvar) .or. .not.is_lat_coord(yvar)) &
        call error_message("tdigest_grid: wrong restart dimension order or coordinate system")
    end if
    if (xdim%getLength64() /= int(grid%nx,i8) .or. ydim%getLength64() /= int(grid%ny,i8)) &
      call error_message("tdigest_grid: restart grid dimensions differ")
    call check_uniform_axis(xvar, cellsize=xsize, origin=xorigin, increasing=x_increasing)
    call check_uniform_axis(yvar, cellsize=ysize, origin=yorigin, increasing=y_increasing)
    if (.not.x_increasing .or. (y_increasing .neqv. (grid%y_direction == bottom_up))) &
      call error_message("tdigest_grid: restart grid orientation differs")
    tol = min(1.0e-7_dp, 0.01_dp*grid%cellsize)
    if (.not.(abs(xorigin-grid%xllcorner) <= tol .and. abs(yorigin-grid%yllcorner) <= tol .and. &
              abs(xsize-grid%cellsize) <= tol .and. abs(ysize-grid%cellsize) <= tol)) &
      call error_message("tdigest_grid: restart grid coordinates differ")
  end subroutine check_grid_axes

  !> \brief Verify the ordered dimension IDs, including order on square grids.
  subroutine check_dimensions(var, expected)
    type(NcVariable), intent(in) :: var !< Restart variable.
    integer(i4), intent(in) :: expected(:) !< Dimension IDs in Fortran order.

    associate (dims => var%getDimensions())
      if (size(dims) /= size(expected)) call error_message("tdigest_grid: wrong restart variable rank: ", trim(var%getName()))
      if (any(dims%id /= expected)) call error_message("tdigest_grid: wrong restart dimension order: ", trim(var%getName()))
    end associate
  end subroutine check_dimensions

#endif

end module mo_tdigest_grid
