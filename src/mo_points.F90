!> \file    mo_points.F90
!> \copybrief mo_points

!> \brief   Unstructured point-set handling.
!> \details Provides \ref points_t for data locations that are not arranged on
!!          a structured grid. A point set stores only coordinates; mesh
!!          topology and point identifiers are intentionally not part of this
!!          representation.
!!
!! \par Public re-exports
!! Import the coordinate-system selectors \ref mo_grid_constants::cartesian "cartesian"
!! and \ref mo_grid_constants::spherical "spherical" directly from `mo_points`.
!!
!! \par Examples
!! - \ref 01_points_io.f90 : \copybrief 01_points_io.f90
!! - \ref 02_points_nearest.f90 : \copybrief 02_points_nearest.f90
!! - \ref 03_points_timeseries_io.f90 : \copybrief 03_points_timeseries_io.f90
!> \authors Sebastian Müller
!> \date Jun 2026
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_spatial
module mo_points
  use mo_forces_message, only: error_message

  use mo_grid_constants, only: cartesian, spherical
  use mo_kind, only: i4, i8, dp, sp
  use mo_spatial_index, only: spatial_index_t
  use mo_string_utils, only: num2str
  use mo_utils, only: is_close, is_finite, optval
  use mo_poly, only: inpoly
#ifdef FORCES_WITH_NETCDF
  use mo_grid_helper, only: is_x_axis, is_y_axis, is_lon_coord, is_lat_coord
  use mo_netcdf, only: NcDataset, NcDimension, NcVariable
  use mo_string_utils, only: splitString
#endif

  implicit none

  private

  public :: points_t
  public :: cartesian
  public :: spherical

  !> \brief Unstructured set of point coordinates.
  !> \details Coordinates are stored as x/y for cartesian systems and lon/lat for
  !!          spherical systems, selected by \ref coordsys.
  !! \par Examples
  !! - \ref 01_points_io.f90 : \copybrief 01_points_io.f90
  !! - \ref 02_points_nearest.f90 : \copybrief 02_points_nearest.f90
  type :: points_t
    integer(i4) :: coordsys = cartesian !< Coordinate system, cartesian or spherical.
    integer(i8) :: n_points = 0_i8      !< Number of points.
    real(dp), allocatable :: x(:)       !< Cartesian x or spherical longitude.
    real(dp), allocatable :: y(:)       !< Cartesian y or spherical latitude.
  contains
    !> \name Initialization and point I/O
    !! @{

    procedure, public :: init => points_init
    procedure, public :: destroy => points_destroy
#ifdef FORCES_WITH_NETCDF
    procedure, private :: from_nc_file => points_from_nc_file
    procedure, private :: from_nc_dataset => points_from_nc_dataset
    !> \brief Read point coordinates from a NetCDF file or open dataset.
    generic, public :: from_netcdf => from_nc_file, from_nc_dataset
    procedure, private :: to_nc_file => points_to_nc_file
    procedure, private :: to_nc_dataset => points_to_nc_dataset
    !> \brief Write point coordinates to a NetCDF file or open dataset.
    generic, public :: to_netcdf => to_nc_file, to_nc_dataset
#endif
    !> @}

    !> \name Point geometry and spatial queries
    !! @{

    procedure, public :: coords => points_coords
    procedure, public :: build_spatial_index => points_build_spatial_index
    procedure, private :: closest_point_id_scalar => points_closest_point_id_scalar
    procedure, private :: closest_point_id_batch => points_closest_point_id_batch
    !> \brief Find the nearest point for one coordinate pair or a batch of pairs.
    generic, public :: closest_point_id => closest_point_id_scalar, closest_point_id_batch
    procedure, public :: polygon_mask => points_polygon_mask
    procedure, public :: is_matching => points_is_matching
    procedure, public :: copy_to => points_copy_to
    !> @}
  end type points_t

contains

  !> \brief Release coordinates and reset the point set.
  !! \private
  subroutine points_destroy(this)
    class(points_t), intent(inout) :: this

    if (allocated(this%x)) deallocate(this%x)
    if (allocated(this%y)) deallocate(this%y)
    this%coordsys = cartesian
    this%n_points = 0_i8
  end subroutine points_destroy

  !> \brief Initialize a point set from coordinate vectors.
  subroutine points_init(this, x, y, coordsys)
    class(points_t), intent(inout) :: this
    real(dp), intent(in) :: x(:) !< x or longitude coordinates
    real(dp), intent(in) :: y(:) !< y or latitude coordinates
    integer(i4), optional, intent(in) :: coordsys !< coordinate system, defaults to cartesian

    if (size(x, kind=i8) /= size(y, kind=i8)) &
      call error_message("points % init: x and y size mismatch")
    call this%destroy()
    this%coordsys = optval(coordsys, cartesian)
    if (.not.any(this%coordsys == [cartesian, spherical])) &
      call error_message("points % init: unknown coordsys value: ", num2str(this%coordsys))
    this%n_points = size(x, kind=i8)
    allocate(this%x(this%n_points), source=x)
    allocate(this%y(this%n_points), source=y)
  end subroutine points_init

  !> \brief Return coordinates as an `(n_points,2)` matrix.
  function points_coords(this) result(coords)
    class(points_t), intent(in) :: this
    real(dp) :: coords(this%n_points, 2)
    coords(:, 1) = this%x
    coords(:, 2) = this%y
  end function points_coords

  !> \brief Mask points whose coordinates are inside or on a polygon.
  subroutine points_polygon_mask(this, polygon, mask)
    class(points_t), intent(in) :: this !< Point set.
    real(dp), intent(in) :: polygon(:, :) !< Polygon coordinates as (n_vertices, 2): x/lon, y/lat.
    logical, allocatable, intent(out) :: mask(:) !< Point mask, allocated with size n_points.

    real(dp) :: point(2)
    real(dp) :: x_min, x_max, y_min, y_max
    integer(i4) :: in_poly
    integer(i8) :: i

    if (size(polygon, 2) /= 2_i4) & ! LCOV_EXCL_LINE
      call error_message("points % polygon_mask: polygon must have shape (n, 2).") ! LCOV_EXCL_LINE
    if (size(polygon, 1) < 3_i4) & ! LCOV_EXCL_LINE
      call error_message("points % polygon_mask: polygon needs at least three vertices.") ! LCOV_EXCL_LINE

    x_min = minval(polygon(:, 1))
    x_max = maxval(polygon(:, 1))
    y_min = minval(polygon(:, 2))
    y_max = maxval(polygon(:, 2))

    allocate(mask(this%n_points))

    !$omp parallel do default(shared) private(i,point,in_poly) schedule(static)
    do i = 1_i8, this%n_points
      mask(i) = .false.
      point = [this%x(i), this%y(i)]

      if (point(1) < x_min .or. point(1) > x_max .or. point(2) < y_min .or. point(2) > y_max) cycle

      call inpoly(point, polygon, in_poly)
      mask(i) = in_poly >= 0_i4
    end do
    !$omp end parallel do
  end subroutine points_polygon_mask

  !> \brief Copy point metadata and optionally select a subset by mask and/or bounding box.
  subroutine points_copy_to(this, new_points, mask, bbox, selection)
    class(points_t), intent(in) :: this !< Source point set.
    type(points_t), intent(out) :: new_points !< Copied point set.
    logical, optional, intent(in) :: mask(:) !< Optional source-sized point selection mask.
    real(dp), optional, intent(in) :: bbox(4) !< Optional bounding box [west, south, east, north].
    logical, allocatable, optional, intent(out) :: selection(:) !< Optional generated source-sized selection mask.

    logical, allocatable :: keep(:)
    integer(i8) :: i

    if (.not. allocated(this%x) .or. .not. allocated(this%y)) &
      call error_message("points % copy_to: source point coordinates are not allocated.") ! LCOV_EXCL_LINE
    if (present(mask)) then
      if (size(mask, kind=i8) /= this%n_points) & ! LCOV_EXCL_LINE
        call error_message("points % copy_to: mask size mismatch.") ! LCOV_EXCL_LINE
    end if
    if (present(bbox)) then
      if (any(.not. is_finite(bbox)) .or. bbox(1) > bbox(3) .or. bbox(2) > bbox(4)) &
        call error_message("points % copy_to: bbox needs finite values with west <= east and south <= north.") ! LCOV_EXCL_LINE
    end if

    new_points%coordsys = this%coordsys
    allocate(keep(this%n_points))
    !$omp parallel do default(shared) private(i) schedule(static)
    do i = 1_i8, this%n_points
      keep(i) = .true.
      if (present(mask)) keep(i) = mask(i)
      if (present(bbox)) keep(i) = keep(i) .and. this%x(i) >= bbox(1) .and. this%x(i) <= bbox(3) &
                                           .and. this%y(i) >= bbox(2) .and. this%y(i) <= bbox(4)
    end do
    !$omp end parallel do

    new_points%n_points = count(keep, kind=i8)
    allocate(new_points%x(new_points%n_points), new_points%y(new_points%n_points))
    if (new_points%n_points > 0_i8) then
      new_points%x = pack(this%x, keep)
      new_points%y = pack(this%y, keep)
    end if
    if (present(selection)) call move_alloc(keep, selection)
  end subroutine points_copy_to

  !> \brief Build a spatial nearest-neighbor index for the point coordinates.
  subroutine points_build_spatial_index(this, index)
    class(points_t), intent(in) :: this
    type(spatial_index_t), intent(inout) :: index !< initialized spatial index
    integer(i8), allocatable :: point_ids(:)
    integer(i8) :: i

    if (this%n_points < 1_i8) &
      call error_message("points % build_spatial_index: points is empty")
    point_ids = [(i, i=1_i8,this%n_points)]
    if (this%coordsys == spherical) then
      call index%init_lonlat(this%coords(), point_ids)
    else
      call index%init(this%coords(), point_ids)
    end if
  end subroutine points_build_spatial_index

  !> \brief Find the nearest point id for one coordinate pair.
  integer(i8) function points_closest_point_id_scalar(this, coord) result(point_id)
    class(points_t), intent(in) :: this
    real(dp), intent(in) :: coord(2) !< x/y or lon/lat coordinate pair
    type(spatial_index_t) :: index

    call this%build_spatial_index(index)
    if (this%coordsys == spherical) then
      point_id = index%nearest_id_lonlat(coord(1), coord(2))
    else
      point_id = index%nearest_id(coord)
    end if
  end function points_closest_point_id_scalar

  !> \brief Find nearest point ids for a coordinate matrix.
  function points_closest_point_id_batch(this, coords) result(point_ids)
    class(points_t), intent(in) :: this
    real(dp), intent(in) :: coords(:, :) !< coordinate matrix with shape (:,2)
    integer(i8) :: point_ids(size(coords, 1))
    type(spatial_index_t) :: index

    if (size(coords, 2) /= 2_i4) &
      call error_message("points % closest_point_id: coordinates need shape (:,2)")
    call this%build_spatial_index(index)
    if (this%coordsys == spherical) then
      point_ids = index%nearest_ids_lonlat(coords)
    else
      point_ids = index%nearest_ids(coords)
    end if
  end function points_closest_point_id_batch

  !> \brief Check whether two point sets describe the same coordinate locations.
  logical function points_is_matching(this, other, tol)
    class(points_t), intent(in) :: this
    type(points_t), intent(in) :: other !< point set to compare against
    real(dp), optional, intent(in) :: tol !< tolerance for comparisson of real values (default: 1.e-7)
    real(dp) :: tol_
    integer(i8) :: i

    points_is_matching = .false.
    tol_ = optval(tol, 1.0e-7_dp)
    if (this%coordsys /= other%coordsys) return
    if (this%n_points /= other%n_points) return
    do i = 1_i8, this%n_points
      if (.not.is_close(this%x(i), other%x(i), tol_, tol_)) return
      if (.not.is_close(this%y(i), other%y(i), tol_, tol_)) return
    end do
    points_is_matching = .true.
  end function points_is_matching

#ifdef FORCES_WITH_NETCDF
  !> \brief Read point coordinates from a NetCDF file path.
  subroutine points_from_nc_file(this, path, var, x_name, y_name)
    class(points_t), intent(inout) :: this
    character(*), intent(in) :: path !< NetCDF file path
    character(*), optional, intent(in) :: var !< variable whose dimensions/coordinates identify the point dimension
    character(*), optional, intent(in) :: x_name !< explicit x/lon coordinate variable name
    character(*), optional, intent(in) :: y_name !< explicit y/lat coordinate variable name
    type(NcDataset) :: nc

    nc = NcDataset(path, "r")
    call points_from_nc_dataset(this, nc, var=var, x_name=x_name, y_name=y_name)
    call nc%close()
  end subroutine points_from_nc_file

  !> \brief Read point coordinates from an open NetCDF dataset.
  subroutine points_from_nc_dataset(this, nc, var, x_name, y_name)
    class(points_t), intent(inout) :: this
    type(NcDataset), intent(in) :: nc !< open NetCDF dataset
    character(*), optional, intent(in) :: var !< variable whose dimensions/coordinates identify the point dimension
    character(*), optional, intent(in) :: x_name !< explicit x/lon coordinate variable name
    character(*), optional, intent(in) :: y_name !< explicit y/lat coordinate variable name

    type(NcVariable) :: xvar, yvar, base_var, coord_var
    type(NcDimension), allocatable :: dims(:), xdims(:), ydims(:)
    character(len=256), allocatable :: coord_names(:)
    character(len=256) :: tmp, xname, yname, base_name
    real(dp), allocatable :: x(:), y(:)
    integer(i4) :: coordsys_, i
    logical :: have_var, have_coord_attr, have_xname, have_yname, found_x, found_y

    have_var = present(var)
    have_coord_attr = .false.
    have_xname = .false.
    have_yname = .false.
    if (present(x_name)) then
      xname = trim(x_name)
      have_xname = .true.
    end if
    if (present(y_name)) then
      yname = trim(y_name)
      have_yname = .true.
    end if

    if (have_var) then
      base_name = trim(var)
      base_var = nc%getVariable(base_name)
      dims = base_var%getDimensions()
      if (base_var%hasAttribute("coordinates")) then
        call base_var%getAttribute("coordinates", tmp)
        coord_names = splitString(trim(tmp), " ")
        found_x = .false.
        found_y = .false.
        do i = 1_i4, size(coord_names)
          if (.not.nc%hasVariable(trim(coord_names(i)))) cycle
          coord_var = nc%getVariable(trim(coord_names(i)))
          if (.not.found_x) then
            if (is_x_axis(coord_var) .or. is_lon_coord(coord_var) .or. &
                trim(coord_names(i)) == "x" .or. trim(coord_names(i)) == "lon") then
              xname = trim(coord_names(i))
              found_x = .true.
            end if
          end if
          if (.not.found_y) then
            if (is_y_axis(coord_var) .or. is_lat_coord(coord_var) .or. &
                trim(coord_names(i)) == "y" .or. trim(coord_names(i)) == "lat") then
              yname = trim(coord_names(i))
              found_y = .true.
            end if
          end if
        end do
        if (found_x .and. found_y) then
          have_xname = .true.
          have_yname = .true.
          have_coord_attr = .true.
        end if
      end if
    end if

    if (.not.have_xname) then
      if (nc%hasVariable("x") .and. nc%hasVariable("y")) then
        xname = "x"
        yname = "y"
        have_xname = .true.
        have_yname = .true.
      else if (nc%hasVariable("lon") .and. nc%hasVariable("lat")) then
        xname = "lon"
        yname = "lat"
        have_xname = .true.
        have_yname = .true.
      else
        call error_message("points % from_netcdf: could not infer coordinate variables")
      end if
    end if

    if (.not.have_yname) &
      call error_message("points % from_netcdf: missing y/lat coordinate variable")
    xvar = nc%getVariable(xname)
    yvar = nc%getVariable(yname)
    if (xvar%getRank() /= 1_i4 .or. yvar%getRank() /= 1_i4) &
      call error_message("points % from_netcdf: coordinate variables must be one-dimensional")
    xdims = xvar%getDimensions()
    ydims = yvar%getDimensions()
    if (xdims(1)%getLength64() /= ydims(1)%getLength64()) &
      call error_message("points % from_netcdf: x/y coordinate dimension mismatch")
    if (have_var) then
      if (.not.have_coord_attr) then
        if (.not.any([(trim(dims(i)%getName()) == trim(xdims(1)%getName()), i=1,size(dims))])) &
          call error_message("points % from_netcdf: selected variable does not use point coordinate dimension")
      end if
    end if

    coordsys_ = cartesian
    if (is_lon_coord(xvar) .or. is_lat_coord(yvar)) coordsys_ = spherical
    if (is_x_axis(yvar) .or. is_y_axis(xvar) .or. is_lat_coord(xvar) .or. is_lon_coord(yvar)) &
      call error_message("points % from_netcdf: coordinate variables seem to be in wrong order")
    call xvar%getData(x)
    call yvar%getData(y)

    call this%init(x, y, coordsys=coordsys_)
  end subroutine points_from_nc_dataset

  !> \brief Write point coordinates to a NetCDF file path.
  subroutine points_to_nc_file(this, path, point_dim_name, x_name, y_name, double_precision, append)
    class(points_t), intent(in) :: this
    character(*), intent(in) :: path !< NetCDF file path
    character(*), optional, intent(in) :: point_dim_name !< point dimension name, defaults to "point"
    character(*), optional, intent(in) :: x_name !< x/lon coordinate variable name
    character(*), optional, intent(in) :: y_name !< y/lat coordinate variable name
    logical, optional, intent(in) :: double_precision !< write coordinates as f64 instead of f32
    logical, optional, intent(in) :: append !< append coordinates to an existing file
    type(NcDataset) :: nc
    character(1) :: fmode

    fmode = "w"
    if (optval(append, .false.)) fmode = "a"
    nc = NcDataset(path, fmode)
    call this%to_netcdf(nc, point_dim_name=point_dim_name, x_name=x_name, y_name=y_name, double_precision=double_precision)
    call nc%close()
  end subroutine points_to_nc_file

  !> \brief Write point coordinates to an open NetCDF dataset.
  subroutine points_to_nc_dataset(this, nc, point_dim_name, x_name, y_name, double_precision)
    class(points_t), intent(in) :: this
    type(NcDataset), intent(inout) :: nc !< open NetCDF dataset
    character(*), optional, intent(in) :: point_dim_name !< point dimension name, defaults to "point"
    character(*), optional, intent(in) :: x_name !< x/lon coordinate variable name
    character(*), optional, intent(in) :: y_name !< y/lat coordinate variable name
    logical, optional, intent(in) :: double_precision !< write coordinates as f64 instead of f32
    type(NcDimension) :: point_dim
    type(NcVariable) :: xvar, yvar
    character(:), allocatable :: dimname, xname, yname, dtype
    logical :: double_precision_

    dimname = optval(point_dim_name, "point")
    if (this%coordsys == spherical) then
      xname = optval(x_name, "lon")
      yname = optval(y_name, "lat")
    else
      xname = optval(x_name, "x")
      yname = optval(y_name, "y")
    end if
    double_precision_ = optval(double_precision, .true.)
    dtype = "f32"
    if (double_precision_) dtype = "f64"

    point_dim = nc%setDimension(dimname, int(this%n_points, i4))
    xvar = nc%setVariable(xname, dtype, [point_dim])
    yvar = nc%setVariable(yname, dtype, [point_dim])

    if (this%coordsys == spherical) then
      call xvar%setAttribute("long_name", "longitude")
      call xvar%setAttribute("standard_name", "longitude")
      call xvar%setAttribute("units", "degrees_east")
      call yvar%setAttribute("long_name", "latitude")
      call yvar%setAttribute("standard_name", "latitude")
      call yvar%setAttribute("units", "degrees_north")
    else
      call xvar%setAttribute("long_name", "x coordinate of projection")
      call xvar%setAttribute("standard_name", "projection_x_coordinate")
      call xvar%setAttribute("units", "m")
      call yvar%setAttribute("long_name", "y coordinate of projection")
      call yvar%setAttribute("standard_name", "projection_y_coordinate")
      call yvar%setAttribute("units", "m")
    end if

    if (double_precision_) then
      call xvar%setData(this%x)
      call yvar%setData(this%y)
    else
      call xvar%setData(real(this%x, sp))
      call yvar%setData(real(this%y, sp))
    end if

  end subroutine points_to_nc_dataset
#endif

end module mo_points
