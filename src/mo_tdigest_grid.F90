!> \file    mo_tdigest_grid.F90
!> \copydoc mo_tdigest_grid

!> \brief   Spatial t-digest collections on uniform FORCES grids.
!> \details This module maps valid cells of a grid_t to the independent digests of a tdigest_bank_t.
!!          Full fields have Fortran shape (nx,ny) and follow the grid's x/y axis order and y direction.
!!          Packed fields have shape (grid%ncells) and follow grid_t's valid-cell ID order.
!!
!!          The packed cell_to_digest map contains one-based digest IDs. Multiple cells can share one digest;
!!          each finite assigned value contributes a separate sample, without spatial averaging.
!!          ID zero excludes a valid cell from both updates and queries. Masked grid cells have no packed entry.
!!          Updates skip non-finite values; a finite nodata sentinel on an assigned valid cell is treated as data.
!!
!!          Queries merge pending samples and therefore modify the bank. Packed query results use quiet NaN for
!!          excluded cells, non-finite inputs, and empty digests. Full-field results additionally use grid_t's
!!          nodata_dp fill value at masked cells.
!! \par Restart Support
!!          With FORCES_WITH_NETCDF enabled, snapshots contain grid geometry, a two-dimensional digest_id map,
!!          and the bank's flat centroid streams. The map's fill value preserves the mask without a separate mask
!!          variable. Cell area can optionally be stored; otherwise it is calculated from the grid on reload.
!! \par Example
!! \code{.f90}
!! use mo_kind, only: i4, dp
!! use mo_grid, only: grid_t
!! use mo_tdigest_grid, only: tdigest_grid_t
!! type(grid_t) :: grid
!! type(tdigest_grid_t) :: distribution
!! call grid%init(nx=2_i4, ny=1_i4, cellsize=1.0_dp)
!! call distribution%init(grid, 1_i4, cell_to_digest=[1_i4,1_i4])
!! call distribution%add_packed([2.0_dp,4.0_dp])
!! \endcode
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
module mo_tdigest_grid
  use mo_kind, only: i4, i8, dp
  use mo_grid, only: grid_t
  use mo_grid_constants, only: cartesian
  use mo_tdigest, only: tdigest_bank_t
  use mo_message, only: error_message
  use ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan
#ifdef FORCES_WITH_NETCDF
  use mo_netcdf, only: NcDataset, NcDimension, NcVariable
#endif
  implicit none
  private

  public :: tdigest_grid_t

  !> \class   tdigest_grid_t
  !> \brief   Grid geometry, a digest bank, and a packed cell-to-digest map.
  !> \details Initialize these components together through init or from_restart. All field operations use
  !!          the stored grid mask and packed ordering. Changing public components directly must preserve
  !!          the map length and the range of digest IDs.
  !! \note Grid-wide methods must not run concurrently on overlapping digest IDs, including grouped cells.
  type :: tdigest_grid_t
    type(grid_t) :: grid                       !< Owned copy of grid geometry, mask, packed IDs, and optional area/coordinates.
    type(tdigest_bank_t) :: bank                !< Distribution state for all digest IDs referenced by the map.
    integer(i4), allocatable :: cell_to_digest(:) !< Shape (grid%ncells); IDs 1..bank%count(), or 0 for an excluded valid cell.
  contains
    procedure :: init => tdgrid_init
    procedure :: add_packed => tdgrid_add_packed
    procedure :: add_field => tdgrid_add_field
    procedure :: cdf_packed => tdgrid_cdf_packed
    procedure :: cdf_field => tdgrid_cdf_field
    procedure :: quantile_packed => tdgrid_quantile_packed
    procedure :: quantile_field => tdgrid_quantile_field
#ifdef FORCES_WITH_NETCDF
    procedure, private :: to_restart_file => tdgrid_to_restart_file
    procedure, private :: to_restart_dataset => tdgrid_to_restart_dataset
    !> Write grid, mask-bearing map, and bank to NetCDF.
    generic :: to_restart => to_restart_file, to_restart_dataset
    procedure, private :: from_restart_file => tdgrid_from_restart_file
    procedure, private :: from_restart_dataset => tdgrid_from_restart_dataset
    !> Restore the grid, map, and pending bank state.
    generic :: from_restart => from_restart_file, from_restart_dataset
#endif
  end type tdigest_grid_t

contains

  !> \brief Copy a grid, initialize empty digests, and establish cell membership.
  !> \details The supplied grid must have an allocated mask and packed cell IDs. When cell_to_digest is omitted,
  !!          ndigest must equal grid%ncells and the map assigns one digest to each valid cell.
  !!          Reinitialization replaces the previous grid, map, and distribution state.
  subroutine tdgrid_init(this, grid, ndigest, cell_to_digest, compression, pending_capacity)
    class(tdigest_grid_t), intent(inout) :: this !< Spatial digest collection to initialize.
    type(grid_t), intent(in) :: grid !< Initialized grid to copy, including mask and packed cell ordering.
    integer(i4), intent(in) :: ndigest !< Positive number of independent digests in the bank.
    integer(i4), intent(in), optional :: cell_to_digest(:) !< Shape (grid%ncells); IDs 1..ndigest, or 0 to exclude a valid cell.
    real(dp), intent(in), optional :: compression !< Optional finite K_2 compression parameter, at least 10 (default: 100).
    integer(i4), intent(in), optional :: pending_capacity !< Optional maximum buffered entries per digest, at least 2 (default: 32).
    integer(i8) :: k

    if (grid%ncells < 0_i8) call error_message("tdigest_grid % init: grid is not initialized")
    if (.not.allocated(grid%mask) .or. .not.allocated(grid%cell_ij)) &
      call error_message("tdigest_grid % init: grid mask and cell ids are required")
    this%grid = grid
    call this%bank%init(ndigest, compression, pending_capacity)
    if (allocated(this%cell_to_digest)) deallocate(this%cell_to_digest)
    allocate(this%cell_to_digest(grid%ncells))
    if (present(cell_to_digest)) then
      if (size(cell_to_digest, kind=i8) /= grid%ncells) &
        call error_message("tdigest_grid % init: cell map has wrong length")
      this%cell_to_digest = cell_to_digest
    else
      if (int(ndigest, i8) /= grid%ncells) &
        call error_message("tdigest_grid % init: provide a map when digest count differs from valid-cell count")
      do k = 1_i8, grid%ncells
        this%cell_to_digest(k) = int(k, i4)
      end do
    end if
    if (any(this%cell_to_digest < 0_i4) .or. any(this%cell_to_digest > ndigest)) &
      call error_message("tdigest_grid % init: digest id out of range")
  end subroutine tdgrid_init

  !> \brief Check that a packed field matches an initialized spatial digest collection.
  subroutine check_values(this, values)
    class(tdigest_grid_t), intent(in) :: this !< Collection whose map and valid-cell count are used for validation.
    real(dp), intent(in) :: values(:) !< Packed values or probabilities of shape (grid%ncells).
    if (.not.allocated(this%cell_to_digest)) call error_message("tdigest_grid: not initialized")
    if (size(values, kind=i8) /= this%grid%ncells) &
      call error_message("tdigest_grid: packed field has wrong length")
  end subroutine check_values

  !> \brief Add one sample per assigned valid cell from a packed field.
  !> \details Cells sharing a digest each add a separate sample. Map ID zero and non-finite values are skipped.
  !!          Finite nodata sentinel values are not filtered automatically.
  subroutine tdgrid_add_packed(this, values, weight)
    class(tdigest_grid_t), intent(inout) :: this !< Initialized collection receiving the cell samples.
    real(dp), intent(in) :: values(:) !< Real(dp) values of shape (grid%ncells), in the stored grid's packed cell order.
    integer(i8), intent(in), optional :: weight !< Positive multiplicity for every added cell sample (default: 1).
    integer(i8) :: k
    integer(i4) :: id

    call check_values(this, values)
    do k = 1_i8, this%grid%ncells
      id = this%cell_to_digest(k)
      if (id == 0_i4) cycle
      if (.not.ieee_is_finite(values(k))) cycle
      call this%bank%add(id, values(k), weight)
    end do
  end subroutine tdgrid_add_packed

  !> \brief Add assigned samples from a full two-dimensional grid field.
  !> \details The field is packed with the stored grid mask, then passed to tdgrid_add_packed.
  !!          Masked cells, map ID zero, and non-finite assigned values do not contribute.
  subroutine tdgrid_add_field(this, values, weight)
    class(tdigest_grid_t), intent(inout) :: this !< Initialized collection receiving the samples.
    real(dp), intent(in) :: values(:,:) !< Real(dp) field of shape (grid%nx,grid%ny), in the grid's x/y order and y direction.
    integer(i8), intent(in), optional :: weight !< Positive multiplicity for every added cell sample (default: 1).
    real(dp), allocatable :: packed(:)

    if (size(values, 1) /= this%grid%nx .or. size(values, 2) /= this%grid%ny) &
      call error_message("tdigest_grid % add_field: field shape differs from grid")
    packed = this%grid%pack(values)
    call this%add_packed(packed, weight)
  end subroutine tdgrid_add_field

  !> \brief Evaluate each assigned cell's approximate CDF in packed order.
  !> \details Pending entries are merged as needed. Excluded cells, non-finite input values, and empty
  !!          distributions produce quiet NaN; cells sharing a digest use the same pooled distribution.
  !> \return Newly allocated real(dp) probabilities of shape (grid%ncells).
  function tdgrid_cdf_packed(this, values) result(probabilities)
    class(tdigest_grid_t), intent(inout) :: this !< Initialized collection; queries may change the bank's merged state.
    real(dp), intent(in) :: values(:) !< Real(dp) query values of shape (grid%ncells), in packed valid-cell order.
    real(dp), allocatable :: probabilities(:)
    integer(i8) :: k
    integer(i4) :: id

    call check_values(this, values)
    allocate(probabilities(this%grid%ncells))
    probabilities = ieee_value(0.0_dp, ieee_quiet_nan)
    do k = 1_i8, this%grid%ncells
      id = this%cell_to_digest(k)
      if (id == 0_i4) cycle
      if (.not.ieee_is_finite(values(k))) cycle
      probabilities(k) = this%bank%cdf(id, values(k))
    end do
  end function tdgrid_cdf_packed

  !> \brief Evaluate each assigned cell's approximate CDF on a full grid field.
  !> \details Query behavior follows tdgrid_cdf_packed. Masked cells receive nodata_dp when unpacking;
  !!          excluded valid cells, non-finite query values, and empty distributions receive quiet NaN.
  !> \return Newly allocated real(dp) probability field of shape (grid%nx,grid%ny).
  function tdgrid_cdf_field(this, values) result(probabilities)
    class(tdigest_grid_t), intent(inout) :: this !< Initialized collection; queries may change the bank's merged state.
    real(dp), intent(in) :: values(:,:) !< Real(dp) query field of shape (grid%nx,grid%ny), in the stored grid's axis order.
    real(dp), allocatable :: probabilities(:,:), packed(:), result_packed(:)

    if (size(values, 1) /= this%grid%nx .or. size(values, 2) /= this%grid%ny) &
      call error_message("tdigest_grid % cdf_field: field shape differs from grid")
    packed = this%grid%pack(values)
    result_packed = this%cdf_packed(packed)
    probabilities = this%grid%unpack(result_packed)
  end function tdgrid_cdf_field

  !> \brief Evaluate a cell-specific quantile probability for each assigned valid cell.
  !> \details Pending entries are merged as needed. Excluded cells, non-finite probabilities, and empty
  !!          distributions produce quiet NaN. A finite probability outside [0,1] on an assigned cell is an error.
  !> \return Newly allocated real(dp) quantile values of shape (grid%ncells).
  function tdgrid_quantile_packed(this, probabilities) result(values)
    class(tdigest_grid_t), intent(inout) :: this !< Initialized collection; queries may change the bank's merged state.
    real(dp), intent(in) :: probabilities(:) !< Real(dp) probabilities of shape (grid%ncells), in packed valid-cell order.
    real(dp), allocatable :: values(:)
    integer(i8) :: k
    integer(i4) :: id

    call check_values(this, probabilities)
    allocate(values(this%grid%ncells))
    values = ieee_value(0.0_dp, ieee_quiet_nan)
    do k = 1_i8, this%grid%ncells
      id = this%cell_to_digest(k)
      if (id == 0_i4) cycle
      if (.not.ieee_is_finite(probabilities(k))) cycle
      values(k) = this%bank%quantile(id, probabilities(k))
    end do
  end function tdgrid_quantile_packed

  !> \brief Evaluate cell-specific quantile probabilities on a full grid field.
  !> \details Query behavior follows tdgrid_quantile_packed. Masked cells receive nodata_dp when unpacking;
  !!          excluded valid cells, non-finite probabilities, and empty distributions receive quiet NaN.
  !> \return Newly allocated real(dp) quantile-value field of shape (grid%nx,grid%ny).
  function tdgrid_quantile_field(this, probabilities) result(values)
    class(tdigest_grid_t), intent(inout) :: this !< Initialized collection; queries may change the bank's merged state.
    real(dp), intent(in) :: probabilities(:,:) !< Shape (grid%nx,grid%ny), in the stored grid's axis order.
    real(dp), allocatable :: values(:,:), packed(:), result_packed(:)

    if (size(probabilities, 1) /= this%grid%nx .or. size(probabilities, 2) /= this%grid%ny) &
      call error_message("tdigest_grid % quantile_field: field shape differs from grid")
    packed = this%grid%pack(probabilities)
    result_packed = this%quantile_packed(packed)
    values = this%grid%unpack(result_packed)
  end function tdgrid_quantile_field

#ifdef FORCES_WITH_NETCDF

  !> \brief Write a spatial digest snapshot to a NetCDF file.
  !> \details The file is opened, populated through tdgrid_to_restart_dataset, and closed.
  !!          Pending samples are preserved without forcing a merge.
  !> \note Append mode requires unused names, usually obtained with a distinct prefix.
  subroutine tdgrid_to_restart_file(this, path, prefix, append, area)
    class(tdigest_grid_t), intent(in) :: this !< Initialized collection to serialize.
    character(*), intent(in) :: path !< Output NetCDF file path; an existing file is replaced unless append is true.
    character(*), intent(in), optional :: prefix !< Literal prefix for grid, map, and bank names (default: "").
    logical, intent(in), optional :: append !< Optional append mode for adding variables to an existing file (default: .false.).
    logical, intent(in), optional :: area !< Optional flag to include stored cell areas (default: .false.).
    type(NcDataset) :: nc
    character(1) :: mode

    mode = "w"
    if (present(append)) then
      if (append) mode = "a"
    end if
    nc = NcDataset(path, mode)
    call this%to_restart_dataset(nc, prefix, area)
    call nc%close()
  end subroutine tdgrid_to_restart_file

  !> \brief Write grid geometry, the mask-bearing digest map, and bank state to an open NetCDF dataset.
  !> \details The dataset remains open. Grid coordinates and packed-cell counts use grid_t's restart layout.
  !!          digest_id has Fortran shape (nx,ny), integer(i4) type, and _FillValue=-1 for masked cells.
  !!          Zero denotes an excluded but valid cell, and positive values select a digest.
  !!          Its long_name describes the map, units="1" marks IDs as dimensionless, and the coordinates
  !!          attribute names auxiliary latitude/longitude variables when available.
  !!
  !!          No separate mask variable is written. Optional area output preserves existing cell areas;
  !!          otherwise the reader recalculates them from grid geometry. Digest streams and continuation
  !!          metadata follow mo_tdigest's bank_to_restart_dataset layout. Every name receives prefix literally.
  subroutine tdgrid_to_restart_dataset(this, nc, prefix, area)
    class(tdigest_grid_t), intent(in) :: this !< Initialized spatial collection to serialize without modifying its bank.
    type(NcDataset), intent(inout) :: nc !< Open writable NetCDF dataset; required grid, map, and bank names must not already exist.
    character(*), intent(in), optional :: prefix !< Literal prefix for written variables and dimensions (default: "").
    logical, intent(in), optional :: area !< Optional flag to include stored cell areas (default: .false.).
    character(:), allocatable :: pre, x_name, y_name
    type(NcDimension) :: xdim, ydim
    type(NcVariable) :: var
    integer(i4), allocatable :: map(:,:)
    integer(i8) :: k
    logical :: write_area

    if (.not.allocated(this%cell_to_digest)) call error_message("tdigest_grid % to_restart: not initialized")
    pre = ""
    if (present(prefix)) pre = prefix
    write_area = .false.
    if (present(area)) write_area = area
    call this%grid%to_restart(nc, prefix=pre, mask=.false., area=write_area)
    x_name = pre//"x"
    y_name = pre//"y"
    if (this%grid%coordsys /= cartesian) then
      x_name = pre//"lon"
      y_name = pre//"lat"
    end if
    xdim = nc%getDimension(x_name)
    ydim = nc%getDimension(y_name)
    allocate(map(this%grid%nx,this%grid%ny), source=-1_i4)
    do k = 1_i8, this%grid%ncells
      map(this%grid%cell_ij(k,1),this%grid%cell_ij(k,2)) = this%cell_to_digest(k)
    end do
    var = nc%setVariable(pre//"digest_id", "i32", [xdim,ydim])
    call var%setFillValue(-1_i4)
    call var%setAttribute("long_name", "t-digest identifier for each valid cell")
    call var%setAttribute("units", "1")
    if (this%grid%has_aux_coords()) call var%setAttribute("coordinates", pre//"lat "//pre//"lon")
    call var%setData(map)
    call this%bank%to_restart(nc, prefix=pre)
  end subroutine tdgrid_to_restart_dataset

  !> \brief Replace a spatial collection with a snapshot read from a NetCDF file.
  !> \details The file is opened read-only, passed to tdgrid_from_restart_dataset, and closed.
  subroutine tdgrid_from_restart_file(this, path, prefix)
    class(tdigest_grid_t), intent(inout) :: this !< Collection whose grid, bank, and cell membership are replaced.
    character(*), intent(in) :: path !< Input spatial digest snapshot file path.
    character(*), intent(in), optional :: prefix !< Optional literal prefix used when writing the collection (default: "").
    type(NcDataset) :: nc

    nc = NcDataset(path, "r")
    call this%from_restart_dataset(nc, prefix)
    call nc%close()
  end subroutine tdgrid_from_restart_file

  !> \brief Restore the grid, packed map, and complete bank state from an open NetCDF dataset.
  !> \details The dataset remains open. grid_t reconstructs its mask from digest_id's fill value, verifies
  !!          packed-cell counts and any stored area mask, and restores or calculates cell areas.
  !!          The bank reader restores centroids and pending entries. The map is packed into the recovered
  !!          cell order and checked against the restored bank's digest count.
  subroutine tdgrid_from_restart_dataset(this, nc, prefix)
    class(tdigest_grid_t), intent(inout) :: this !< Collection whose current grid, map, and distribution state are replaced.
    type(NcDataset), intent(in) :: nc !< Open readable dataset written by tdgrid_to_restart_dataset.
    character(*), intent(in), optional :: prefix !< Optional literal prefix used for grid, map, and bank names (default: "").
    character(:), allocatable :: pre
    type(NcVariable) :: var
    integer(i4), allocatable :: map(:,:)

    pre = ""
    if (present(prefix)) pre = prefix
    call this%grid%from_restart(nc, prefix=pre, mask_var=pre//"digest_id")
    call this%bank%from_restart(nc, prefix=pre)
    var = nc%getVariable(pre//"digest_id")
    call var%getData(map)
    if (any(shape(map) /= [this%grid%nx,this%grid%ny])) &
      call error_message("tdigest_grid % from_restart: map shape differs from grid")
    this%cell_to_digest = this%grid%pack(map)
    if (any(this%cell_to_digest < 0_i4) .or. any(this%cell_to_digest > this%bank%count())) &
      call error_message("tdigest_grid % from_restart: invalid digest id")
  end subroutine tdgrid_from_restart_dataset

#endif

end module mo_tdigest_grid
