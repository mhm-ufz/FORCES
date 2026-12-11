!> \file mo_grid_io.f90
!> \copybrief mo_grid_io

!> \brief Creates NetCDF input or output files for gridded 2D data.
!> \details NetCDF is first initialized and later on variables are put to the NetCDF.
!!
!! \par Public re-exports
!! The following names can also be imported directly from `mo_grid_io`.
!! - For variable metadata, use \ref mo_netcdf_utils::var "var", \ref mo_netcdf_utils::add_var "add_var",
!!   and \ref mo_netcdf_utils::var_index "var_index".
!! - To work with NetCDF time coordinates, use \ref mo_netcdf_utils::time_stepping "time_stepping",
!!   \ref mo_datetime::time_units_delta "time_units_delta", and \ref mo_datetime::time_values "time_values".
!! - Time-step selectors are \ref mo_datetime::hourly "hourly", \ref mo_datetime::daily "daily",
!!   \ref mo_datetime::monthly "monthly", \ref mo_datetime::yearly "yearly",
!!   \ref mo_datetime::varying "varying", and \ref mo_datetime::no_time "no_time".
!! - Choose the timestamp location with \ref mo_datetime::start_timestamp "start_timestamp",
!!   \ref mo_datetime::center_timestamp "center_timestamp", \ref mo_datetime::end_timestamp "end_timestamp",
!!   and \ref mo_datetime::instant_timestamp "instant_timestamp".
!!
!! \par Examples
!! - \ref 02_nc_output.f90 : \copybrief 02_nc_output.f90
!!   \include 02_nc_output.f90
!> \changelog
!! - David Schaefer       Aug 2015
!!   - major rewrite
!! - Stephan Thober       Oct 2015
!!   - adapted to mRM
!! - O. Rakovec, R. Kumar Nov 2017
!!   - added project description for the netcdf outputs
!! - S. Mueller,          Dec 2022
!!   - unified module for mHM and mRM
!! - S. Mueller,          May 2025
!!   - rewrote for FORCES and use general grid and datetime types
!!
!> \authors Matthias Zink
!> \authors Sebastian Müller
!> \date Apr 2013
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_io
module mo_grid_io
  use mo_forces_message, only: error_message, warn_message

  use mo_constants, only: nodata_dp, nodata_i1, nodata_i2, nodata_i4, nodata_i8
  use mo_kind, only : i1, i2, i4, i8, dp, sp
  use mo_grid, only: grid_t, cartesian, bottom_up
  use mo_grid_helper, only: is_t_axis, check_uniform_axis, is_z_axis
  use mo_netcdf, only : NcDataset, NcDimension, NcVariable, NF90_NOFILL
  use mo_datetime, only : datetime, timedelta, delta_from_string, time_units_delta, time_values, &
                          hourly, no_time, daily, monthly, yearly, varying, &
                          start_timestamp, center_timestamp, end_timestamp, instant_timestamp
  use mo_netcdf_utils, only: var, add_var, var_index, time_stepping, read_units, netcdf_dtype_defaults, &
                             netcdf_packing, configure_output_packing, write_packing_attributes, &
                             discover_input_packing, read_cf_packed, write_cf_packed, validate_cf_integer, &
                             convert_cf_integer, cf_packing_omp_min
  use mo_timeseries, only: time_t
  use mo_string_utils, only : num2str
  use mo_utils, only: is_close, flip, optval
  implicit none

  public :: var, output_dataset, input_dataset, time_units_delta, time_index, var_index, time_values, time_stepping, add_var
  public :: hourly, no_time, daily, monthly, yearly, varying
  public :: start_timestamp, center_timestamp, end_timestamp, instant_timestamp

  private

  !> \brief Reusable full-grid output scratch buffers.
  type scratch_t
    real(sp), allocatable :: data_sp(:,:) !< reusable full-grid scratch for sp writes
    real(dp), allocatable :: data_dp(:,:) !< reusable full-grid scratch for dp writes
    integer(i1), allocatable :: data_i1(:,:) !< reusable full-grid scratch for i1 writes
    integer(i2), allocatable :: data_i2(:,:) !< reusable full-grid scratch for i2 writes
    integer(i4), allocatable :: data_i4(:,:) !< reusable full-grid scratch for i4 writes
    integer(i8), allocatable :: data_i8(:,:) !< reusable full-grid scratch for i8 writes
  end type scratch_t

  !> \brief netcdf output variable container for a 2D variable
  type, extends(var) :: output_variable
    type(NcVariable) :: nc                           !< nc variable which contains the variable
    type(netcdf_packing) :: packing                  !< effective CF packing metadata
    type(grid_t), pointer :: grid => null()          !< horizontal grid the data is defined on
    real(sp), allocatable :: data_sp(:)              !< store the data between writes (real)
    real(sp), allocatable :: data_layered_sp(:,:)    !< store layered data between writes (real)
    real(dp), allocatable :: data_dp(:)              !< store the data between writes (real)
    real(dp), allocatable :: data_layered_dp(:,:)    !< store layered data between writes (real)
    integer(i1), allocatable :: data_i1(:)           !< store the data between writes (integer)
    integer(i1), allocatable :: data_layered_i1(:,:) !< store layered data between writes (integer)
    integer(i2), allocatable :: data_i2(:)           !< store the data between writes (integer)
    integer(i2), allocatable :: data_layered_i2(:,:) !< store layered data between writes (integer)
    integer(i4), allocatable :: data_i4(:)           !< store the data between writes (integer)
    integer(i4), allocatable :: data_layered_i4(:,:) !< store layered data between writes (integer)
    integer(i8), allocatable :: data_i8(:)           !< store the data between writes (integer)
    integer(i8), allocatable :: data_layered_i8(:,:) !< store layered data between writes (integer)
    integer(i4) :: nlayers = 0_i4                    !< number of layers for buffered data
    integer(i4) :: rank = 0_i4                       !< rank of the variable
    integer(i4) :: counter = 0_i4                    !< count the number of updateVariable calls
    logical :: static_written = .false.              !< static variable was written
  contains
    procedure, public :: init => out_var_init
    procedure, private :: out_var_update_sp, out_var_update_dp, out_var_update_i1, out_var_update_i2, out_var_update_i4,&
        & out_var_update_i8
    !> \brief Copy packed cell values into this variable's output buffer.
    generic, public :: update => out_var_update_sp, out_var_update_dp, out_var_update_i1, out_var_update_i2, out_var_update_i4,&
        & out_var_update_i8
    procedure, private :: out_var_update_layered_sp, out_var_update_layered_dp, out_var_update_layered_i1,&
        & out_var_update_layered_i2, out_var_update_layered_i4, out_var_update_layered_i8
    !> \brief Copy packed cell-by-layer values into this variable's output buffer.
    generic, public :: update_layered => out_var_update_layered_sp, out_var_update_layered_dp, out_var_update_layered_i1,&
        & out_var_update_layered_i2, out_var_update_layered_i4, out_var_update_layered_i8
    procedure, public :: write => out_var_write
  end type output_variable

  !> \brief netcdf input variable container for a 2D variable
  type, extends(var) :: input_variable
    type(NcVariable) :: nc                     !< nc variable which contains the variable
    type(netcdf_packing) :: packing            !< discovered CF packing metadata
    type(grid_t), pointer :: grid => null()    !< horizontal grid the data is defined on
    integer(i4) :: nlayers = 0_i4              !< number of layers (0 for none)
    integer(i4) :: rank = 0_i4                 !< rank of the variable
  contains
    procedure, public :: init => in_var_init
    procedure, private :: in_var_read_sp, in_var_read_dp, in_var_read_i1, in_var_read_i2, in_var_read_i4, in_var_read_i8
    procedure, private :: in_var_read_layered_sp, in_var_read_layered_dp, in_var_read_layered_i1, in_var_read_layered_i2,&
        & in_var_read_layered_i4, in_var_read_layered_i8
    !> \brief Read an unpacked grid field into an existing array.
    generic, public :: read => in_var_read_sp, in_var_read_dp, in_var_read_i1, in_var_read_i2, in_var_read_i4, in_var_read_i8
    !> \brief Read an unpacked layered grid field into an existing array.
    generic, public :: read_layered => in_var_read_layered_sp, in_var_read_layered_dp, in_var_read_layered_i1,&
        & in_var_read_layered_i2, in_var_read_layered_i4, in_var_read_layered_i8
    procedure, private :: in_var_read_chunk_sp, in_var_read_chunk_dp, in_var_read_chunk_i1, in_var_read_chunk_i2,&
        & in_var_read_chunk_i4, in_var_read_chunk_i8
    procedure, private :: in_var_read_chunk_layered_sp, in_var_read_chunk_layered_dp, in_var_read_chunk_layered_i1,&
        & in_var_read_chunk_layered_i2, in_var_read_chunk_layered_i4, in_var_read_chunk_layered_i8
    !> \brief Read consecutive records of an unpacked grid field.
    generic, public :: read_chunk => in_var_read_chunk_sp, in_var_read_chunk_dp, in_var_read_chunk_i1, in_var_read_chunk_i2,&
        & in_var_read_chunk_i4, in_var_read_chunk_i8
    !> \brief Read consecutive records of an unpacked layered grid field.
    generic, public :: read_chunk_layered => in_var_read_chunk_layered_sp, in_var_read_chunk_layered_dp,&
        & in_var_read_chunk_layered_i1, in_var_read_chunk_layered_i2, in_var_read_chunk_layered_i4, in_var_read_chunk_layered_i8
  end type input_variable

  !> \brief netcdf output dataset handler for gridded data
  !> \details Output dataset handler for static and temporal data.
  !! \par Examples
  !! - \ref 02_nc_output.f90 : \copybrief 02_nc_output.f90
  type output_dataset
    !> \name Grid and dataset
    !! @{

    type(grid_t), pointer :: grid => null()       !< horizontal grid the data is defined on
    character(:), allocatable :: path             !< path to the NetCDF file
    type(NcDataset) :: nc                         !< NcDataset to write
    type(output_variable), allocatable :: vars(:) !< store all created (dynamic) variables
    integer(i4) :: nvars                          !< number of variables
    logical :: static                             !< only static variables (without time dimension)
    !> @}

    !> \name Output time axis
    !! @{

    integer(i4) :: counter = 0_i4                 !< count written time steps
    type(datetime) :: previous_time               !< previous time steps for bounds
    type(datetime) :: start_time                  !< start time for writeout time frame
    type(datetime) :: ref_time                    !< reference time for time units
    type(timedelta) :: delta                      !< time step in time units definition
    integer(i4) :: timestamp = end_timestamp      !< time stamp reference (0: begin, 1: center, 2: end of time interval)
    !> @}

    !> \name Storage settings and buffers
    !! @{

    integer(i4) :: deflate_level = 6_i4           !< deflate level for compression
    integer(i4) :: cache_size = 0_i4              !< optional netcdf variable cache size in MB (0: netcdf default)
    logical :: static_contiguous = .false.        !< write static variables as contiguous (only when cache_size is set)
    type(scratch_t) :: scratch                    !< shared reusable full-grid output scratch buffers
    !> @}

    !> \name Vertical axis
    !! @{

    logical :: has_layer = .false.                !< dataset includes vertical layers
    integer(i4) :: nlayers = 0_i4                 !< number of layers in dataset
    logical :: positive_up = .false.              !< indicates upwards as positive direction for layers
    real(dp), allocatable :: layer(:)             !< reference depth/height per layer
    real(dp), allocatable :: layer_vertices(:)    !< layer bounds
    !> @}
  contains
    procedure, public :: init => output_init
    procedure, private :: define_z_axis => output_define_z_axis
    procedure, private :: output_update_sp, output_update_dp, output_update_i1, output_update_i2, output_update_i4,&
        & output_update_i8, output_update_id_sp, output_update_id_dp, output_update_id_i1, output_update_id_i2,&
        & output_update_id_i4, output_update_id_i8
    !> \name Updating and writing values
    !! @{

    !> \brief Update a buffered grid variable selected by name or variable index.
    generic, public :: update => output_update_sp, output_update_dp, output_update_i1, output_update_i2, output_update_i4,&
        & output_update_i8, output_update_id_sp, output_update_id_dp, output_update_id_i1, output_update_id_i2,&
        & output_update_id_i4, output_update_id_i8
    procedure, private :: output_update_layered_sp, output_update_layered_dp, output_update_layered_i1, output_update_layered_i2,&
        & output_update_layered_i4, output_update_layered_i8, output_update_layered_id_sp, output_update_layered_id_dp,&
        & output_update_layered_id_i1, output_update_layered_id_i2, output_update_layered_id_i4, output_update_layered_id_i8
    !> \brief Update a buffered layered grid variable selected by name or variable index.
    generic, public :: update_layered => output_update_layered_sp, output_update_layered_dp, output_update_layered_i1,&
        & output_update_layered_i2, output_update_layered_i4, output_update_layered_i8, output_update_layered_id_sp,&
        & output_update_layered_id_dp, output_update_layered_id_i1, output_update_layered_id_i2, output_update_layered_id_i4,&
        & output_update_layered_id_i8
    procedure, public :: write => output_write
    procedure, public :: write_static => output_write_static
    !> @}

    procedure, public :: meta => output_meta
    procedure, public :: var_index => output_var_index
    procedure, public :: close => output_close
  end type output_dataset

  !> \brief netcdf input dataset handler for gridded data
  !> \details Input dataset handler for static and temporal data.
  type input_dataset
    !> \name Grid and dataset
    !! @{

    type(grid_t), pointer :: grid => null()       !< horizontal grid the data is defined on
    character(:), allocatable :: path             !< path to the NetCDF file
    type(NcDataset) :: nc                         !< NcDataset to write
    type(input_variable), allocatable :: vars(:)  !< store all created (dynamic) variables
    integer(i4) :: nvars                          !< number of variables
    logical :: static                             !< only static variables (without time dimension)
    logical :: flip_y                             !< whether to flip arrays along y-direction
    !> @}

    !> \name Input time axis
    !! @{

    type(datetime) :: start_time                  !< start time of time frame in the file
    type(datetime) :: ref_time                    !< reference time for time units
    type(timedelta) :: delta                      !< time step in time units definition
    integer(i8) :: delta_sec                      !< time step in time units definition in seconds
    integer(i8) :: ref_ord_sec                    !< ordinal seconds of reference time
    integer(i4) :: timestep                       !< timestep in the file
    integer(i4), allocatable :: t_values(:)       !< time axis values for ends of time spans
    integer(i4), allocatable :: t_bounds(:)       !< time axis bound values
    character(:), allocatable :: time_units       !< CF time units string
    type(datetime), allocatable :: times(:)       !< times for ends of time spans
    !> @}

    !> \name Vertical axis
    !! @{

    logical :: has_layer = .false.                !< dataset includes vertical layers
    integer(i4) :: nlayers = 0_i4                 !< number of layers in dataset
    logical :: positive_up = .false.              !< indicates upwards as positive direction for layers
    real(dp), allocatable :: layer(:)             !< reference depth/height per layer
    real(dp), allocatable :: layer_vertices(:)    !< layer bounds
    !> @}
  contains
    procedure, public :: init => input_init
    procedure, private :: define_layers => input_define_layers
    ! read
    procedure, private :: input_read_pack_sp, input_read_pack_dp, input_read_pack_i1, input_read_pack_i2, input_read_pack_i4,&
        & input_read_pack_i8, input_read_matrix_sp, input_read_matrix_dp, input_read_matrix_i1, input_read_matrix_i2,&
        & input_read_matrix_i4, input_read_matrix_i8, input_read_pack_id_sp, input_read_pack_id_dp, input_read_pack_id_i1,&
        & input_read_pack_id_i2, input_read_pack_id_i4, input_read_pack_id_i8, input_read_matrix_id_sp, input_read_matrix_id_dp,&
        & input_read_matrix_id_i1, input_read_matrix_id_i2, input_read_matrix_id_i4, input_read_matrix_id_i8
    !> \name Reading a single record
    !! @{

    !> \brief Read a grid field by name or index, as a packed vector or full grid.
    generic, public :: read => input_read_pack_sp, input_read_pack_dp, input_read_pack_i1, input_read_pack_i2, input_read_pack_i4,&
        & input_read_pack_i8, input_read_matrix_sp, input_read_matrix_dp, input_read_matrix_i1, input_read_matrix_i2,&
        & input_read_matrix_i4, input_read_matrix_i8, input_read_pack_id_sp, input_read_pack_id_dp, input_read_pack_id_i1,&
        & input_read_pack_id_i2, input_read_pack_id_i4, input_read_pack_id_i8, input_read_matrix_id_sp, input_read_matrix_id_dp,&
        & input_read_matrix_id_i1, input_read_matrix_id_i2, input_read_matrix_id_i4, input_read_matrix_id_i8
    procedure, private :: input_read_pack_layered_sp, input_read_pack_layered_dp, input_read_pack_layered_i1,&
        & input_read_pack_layered_i2, input_read_pack_layered_i4, input_read_pack_layered_i8, input_read_matrix_layered_sp,&
        & input_read_matrix_layered_dp, input_read_matrix_layered_i1, input_read_matrix_layered_i2, input_read_matrix_layered_i4,&
        & input_read_matrix_layered_i8, input_read_pack_layered_id_sp, input_read_pack_layered_id_dp,&
        & input_read_pack_layered_id_i1, input_read_pack_layered_id_i2, input_read_pack_layered_id_i4,&
        & input_read_pack_layered_id_i8, input_read_matrix_layered_id_sp, input_read_matrix_layered_id_dp,&
        & input_read_matrix_layered_id_i1, input_read_matrix_layered_id_i2, input_read_matrix_layered_id_i4,&
        & input_read_matrix_layered_id_i8
    !> \brief Read a layered grid field by name or index, as packed columns or a full grid.
    generic, public :: read_layered => input_read_pack_layered_sp, input_read_pack_layered_dp, input_read_pack_layered_i1,&
        & input_read_pack_layered_i2, input_read_pack_layered_i4, input_read_pack_layered_i8, input_read_matrix_layered_sp,&
        & input_read_matrix_layered_dp, input_read_matrix_layered_i1, input_read_matrix_layered_i2, input_read_matrix_layered_i4,&
        & input_read_matrix_layered_i8, input_read_pack_layered_id_sp, input_read_pack_layered_id_dp,&
        & input_read_pack_layered_id_i1, input_read_pack_layered_id_i2, input_read_pack_layered_id_i4,&
        & input_read_pack_layered_id_i8, input_read_matrix_layered_id_sp, input_read_matrix_layered_id_dp,&
        & input_read_matrix_layered_id_i1, input_read_matrix_layered_id_i2, input_read_matrix_layered_id_i4,&
        & input_read_matrix_layered_id_i8
    !> @}

    ! read_chunk
    procedure, private :: input_read_chunk_pack_sp, input_read_chunk_pack_dp, input_read_chunk_pack_i1, input_read_chunk_pack_i2,&
        & input_read_chunk_pack_i4, input_read_chunk_pack_i8, input_read_chunk_matrix_sp, input_read_chunk_matrix_dp,&
        & input_read_chunk_matrix_i1, input_read_chunk_matrix_i2, input_read_chunk_matrix_i4, input_read_chunk_matrix_i8,&
        & input_read_chunk_pack_id_sp, input_read_chunk_pack_id_dp, input_read_chunk_pack_id_i1, input_read_chunk_pack_id_i2,&
        & input_read_chunk_pack_id_i4, input_read_chunk_pack_id_i8, input_read_chunk_matrix_id_sp, input_read_chunk_matrix_id_dp,&
        & input_read_chunk_matrix_id_i1, input_read_chunk_matrix_id_i2, input_read_chunk_matrix_id_i4, input_read_chunk_matrix_id_i8
    !> \name Reading consecutive records
    !! @{

    !> \brief Read a grid field over a time interval and optionally return the selected timestamps.
    generic, public :: read_chunk => input_read_chunk_pack_sp, input_read_chunk_pack_dp, input_read_chunk_pack_i1,&
        & input_read_chunk_pack_i2, input_read_chunk_pack_i4, input_read_chunk_pack_i8, input_read_chunk_matrix_sp,&
        & input_read_chunk_matrix_dp, input_read_chunk_matrix_i1, input_read_chunk_matrix_i2, input_read_chunk_matrix_i4,&
        & input_read_chunk_matrix_i8, input_read_chunk_pack_id_sp, input_read_chunk_pack_id_dp, input_read_chunk_pack_id_i1,&
        & input_read_chunk_pack_id_i2, input_read_chunk_pack_id_i4, input_read_chunk_pack_id_i8, input_read_chunk_matrix_id_sp,&
        & input_read_chunk_matrix_id_dp, input_read_chunk_matrix_id_i1, input_read_chunk_matrix_id_i2,&
        & input_read_chunk_matrix_id_i4, input_read_chunk_matrix_id_i8
    procedure, private :: input_read_chunk_pack_layered_sp, input_read_chunk_pack_layered_dp, input_read_chunk_pack_layered_i1,&
        & input_read_chunk_pack_layered_i2, input_read_chunk_pack_layered_i4, input_read_chunk_pack_layered_i8,&
        & input_read_chunk_matrix_layered_sp, input_read_chunk_matrix_layered_dp, input_read_chunk_matrix_layered_i1,&
        & input_read_chunk_matrix_layered_i2, input_read_chunk_matrix_layered_i4, input_read_chunk_matrix_layered_i8,&
        & input_read_chunk_pack_layered_id_sp, input_read_chunk_pack_layered_id_dp, input_read_chunk_pack_layered_id_i1,&
        & input_read_chunk_pack_layered_id_i2, input_read_chunk_pack_layered_id_i4, input_read_chunk_pack_layered_id_i8,&
        & input_read_chunk_matrix_layered_id_sp, input_read_chunk_matrix_layered_id_dp, input_read_chunk_matrix_layered_id_i1,&
        & input_read_chunk_matrix_layered_id_i2, input_read_chunk_matrix_layered_id_i4, input_read_chunk_matrix_layered_id_i8
    !> \brief Read a layered grid field over a time interval and optionally return the selected timestamps.
    generic, public :: read_chunk_layered => input_read_chunk_pack_layered_sp, input_read_chunk_pack_layered_dp,&
        & input_read_chunk_pack_layered_i1, input_read_chunk_pack_layered_i2, input_read_chunk_pack_layered_i4,&
        & input_read_chunk_pack_layered_i8, input_read_chunk_matrix_layered_sp, input_read_chunk_matrix_layered_dp,&
        & input_read_chunk_matrix_layered_i1, input_read_chunk_matrix_layered_i2, input_read_chunk_matrix_layered_i4,&
        & input_read_chunk_matrix_layered_i8, input_read_chunk_pack_layered_id_sp, input_read_chunk_pack_layered_id_dp,&
        & input_read_chunk_pack_layered_id_i1, input_read_chunk_pack_layered_id_i2, input_read_chunk_pack_layered_id_i4,&
        & input_read_chunk_pack_layered_id_i8, input_read_chunk_matrix_layered_id_sp, input_read_chunk_matrix_layered_id_dp,&
        & input_read_chunk_matrix_layered_id_i1, input_read_chunk_matrix_layered_id_i2, input_read_chunk_matrix_layered_id_i4,&
        & input_read_chunk_matrix_layered_id_i8
    ! read_chunk_by_ids
    procedure, private :: input_read_chunk_by_ids_pack_sp, input_read_chunk_by_ids_pack_dp, input_read_chunk_by_ids_pack_i1,&
        & input_read_chunk_by_ids_pack_i2, input_read_chunk_by_ids_pack_i4, input_read_chunk_by_ids_pack_i8,&
        & input_read_chunk_by_ids_matrix_sp, input_read_chunk_by_ids_matrix_dp, input_read_chunk_by_ids_matrix_i1,&
        & input_read_chunk_by_ids_matrix_i2, input_read_chunk_by_ids_matrix_i4, input_read_chunk_by_ids_matrix_i8,&
        & input_read_chunk_by_ids_pack_id_sp, input_read_chunk_by_ids_pack_id_dp, input_read_chunk_by_ids_pack_id_i1,&
        & input_read_chunk_by_ids_pack_id_i2, input_read_chunk_by_ids_pack_id_i4, input_read_chunk_by_ids_pack_id_i8,&
        & input_read_chunk_by_ids_matrix_id_sp, input_read_chunk_by_ids_matrix_id_dp, input_read_chunk_by_ids_matrix_id_i1,&
        & input_read_chunk_by_ids_matrix_id_i2, input_read_chunk_by_ids_matrix_id_i4, input_read_chunk_by_ids_matrix_id_i8
    !> \brief Read consecutive records by starting record index and record count.
    generic, public :: read_chunk_by_ids => input_read_chunk_by_ids_pack_sp, input_read_chunk_by_ids_pack_dp,&
        & input_read_chunk_by_ids_pack_i1, input_read_chunk_by_ids_pack_i2, input_read_chunk_by_ids_pack_i4,&
        & input_read_chunk_by_ids_pack_i8, input_read_chunk_by_ids_matrix_sp, input_read_chunk_by_ids_matrix_dp,&
        & input_read_chunk_by_ids_matrix_i1, input_read_chunk_by_ids_matrix_i2, input_read_chunk_by_ids_matrix_i4,&
        & input_read_chunk_by_ids_matrix_i8, input_read_chunk_by_ids_pack_id_sp, input_read_chunk_by_ids_pack_id_dp,&
        & input_read_chunk_by_ids_pack_id_i1, input_read_chunk_by_ids_pack_id_i2, input_read_chunk_by_ids_pack_id_i4,&
        & input_read_chunk_by_ids_pack_id_i8, input_read_chunk_by_ids_matrix_id_sp, input_read_chunk_by_ids_matrix_id_dp,&
        & input_read_chunk_by_ids_matrix_id_i1, input_read_chunk_by_ids_matrix_id_i2, input_read_chunk_by_ids_matrix_id_i4,&
        & input_read_chunk_by_ids_matrix_id_i8
    procedure, private :: input_read_chunk_by_ids_pack_layered_sp, input_read_chunk_by_ids_pack_layered_dp,&
        & input_read_chunk_by_ids_pack_layered_i1, input_read_chunk_by_ids_pack_layered_i2,&
        & input_read_chunk_by_ids_pack_layered_i4, input_read_chunk_by_ids_pack_layered_i8,&
        & input_read_chunk_by_ids_matrix_layered_sp, input_read_chunk_by_ids_matrix_layered_dp,&
        & input_read_chunk_by_ids_matrix_layered_i1, input_read_chunk_by_ids_matrix_layered_i2,&
        & input_read_chunk_by_ids_matrix_layered_i4, input_read_chunk_by_ids_matrix_layered_i8,&
        & input_read_chunk_by_ids_pack_layered_id_sp, input_read_chunk_by_ids_pack_layered_id_dp,&
        & input_read_chunk_by_ids_pack_layered_id_i1, input_read_chunk_by_ids_pack_layered_id_i2,&
        & input_read_chunk_by_ids_pack_layered_id_i4, input_read_chunk_by_ids_pack_layered_id_i8,&
        & input_read_chunk_by_ids_matrix_layered_id_sp, input_read_chunk_by_ids_matrix_layered_id_dp,&
        & input_read_chunk_by_ids_matrix_layered_id_i1, input_read_chunk_by_ids_matrix_layered_id_i2,&
        & input_read_chunk_by_ids_matrix_layered_id_i4, input_read_chunk_by_ids_matrix_layered_id_i8
    !> \brief Read consecutive layered records by starting record index and record count.
    generic, public :: read_chunk_by_ids_layered => input_read_chunk_by_ids_pack_layered_sp,&
        & input_read_chunk_by_ids_pack_layered_dp, input_read_chunk_by_ids_pack_layered_i1,&
        & input_read_chunk_by_ids_pack_layered_i2, input_read_chunk_by_ids_pack_layered_i4,&
        & input_read_chunk_by_ids_pack_layered_i8, input_read_chunk_by_ids_matrix_layered_sp,&
        & input_read_chunk_by_ids_matrix_layered_dp, input_read_chunk_by_ids_matrix_layered_i1,&
        & input_read_chunk_by_ids_matrix_layered_i2, input_read_chunk_by_ids_matrix_layered_i4,&
        & input_read_chunk_by_ids_matrix_layered_i8, input_read_chunk_by_ids_pack_layered_id_sp,&
        & input_read_chunk_by_ids_pack_layered_id_dp, input_read_chunk_by_ids_pack_layered_id_i1,&
        & input_read_chunk_by_ids_pack_layered_id_i2, input_read_chunk_by_ids_pack_layered_id_i4,&
        & input_read_chunk_by_ids_pack_layered_id_i8, input_read_chunk_by_ids_matrix_layered_id_sp,&
        & input_read_chunk_by_ids_matrix_layered_id_dp, input_read_chunk_by_ids_matrix_layered_id_i1,&
        & input_read_chunk_by_ids_matrix_layered_id_i2, input_read_chunk_by_ids_matrix_layered_id_i4,&
        & input_read_chunk_by_ids_matrix_layered_id_i8
    !> @}

    ! others
    procedure, public :: var_index => input_var_index
    procedure, public :: time_index => input_time_index
    procedure, public :: time_axis => input_time_axis
    procedure, public :: chunk_times => input_chunk_times
    procedure, public :: meta => input_meta
    procedure, public :: close => input_close
  end type input_dataset

contains

  !> \brief get time index for current time
  integer(i4) function time_index(times, current_time, raise, found)
    type(datetime), dimension(:), intent(in) :: times !< available times
    type(datetime), intent(in) :: current_time !< current read time
    logical, intent(in), optional :: raise !< switch to raise error if time not found
    logical, intent(out), optional :: found !< time was found
    integer(i4) :: i
    logical :: found_
    logical :: raise_
    raise_ = optval(raise, .true.)
    found_ = .false.
    do i = 1_i4, size(times)
      if (current_time == times(i)) then
        found_ = .true.
        exit
      end if
    end do
    if (.not.found_.and.raise_) &
      call error_message("time_index: current time not available: ", current_time%str())
    if (.not.found_) i = 0_i4
    if (present(found)) found = found_
    time_index = i
  end function time_index

  !> \brief initialize output_variable
  subroutine out_var_init(self, meta, nc, grid, dims, deflate_level, cache_size, static_contiguous)
    implicit none
    class(output_variable), intent(inout) :: self
    type(var), intent(in) :: meta !< variable definition
    type(NcDataset), intent(in) :: nc !< NcDataset to write
    type(grid_t), pointer, intent(in) :: grid !< grid definition
    type(NcDimension), dimension(:), intent(in) :: dims !< dimensions in the file
    integer(i4), intent(in) :: deflate_level !< deflate level for compression
    integer(i4), intent(in), optional :: cache_size !< optional netcdf variable cache size in MB
    logical, intent(in), optional :: static_contiguous !< write static variables as contiguous
    type(NcDimension), allocatable :: var_dims(:)
    logical :: has_layer_var, has_time
    integer(i4), allocatable :: chunksizes(:)
    integer(i4) :: idx, nbytes, y_chunk, z_chunk, t_chunk
    integer(i8), parameter :: max_chunk_bytes = 4294967296_i8
    integer(i8) :: cache_bytes, target_chunk_bytes, denom, chunk_bytes
    logical :: use_cache, use_static_contiguous

    self%var = meta
    self%allow_static = .false.
    self%nlayers = 0_i4
    call configure_output_packing(self, self%packing, context="output_variable")
    if (.not.allocated(self%dtype)) self%dtype = "f64" ! default to double
    if (.not.associated(grid)) &
      call error_message("output_variable: grid pointer not associated: ", self%name)
    self%grid => grid
    if (.not.associated(self%grid)) &
      call error_message("output_variable: failed to associate grid pointer: ", self%name)

    has_layer_var = self%layered
    has_time = .not.self%static
    self%rank = 2_i4
    if (has_layer_var) self%rank = self%rank + 1_i4
    if (has_time) self%rank = self%rank + 1_i4
    if (size(dims) < self%rank) &
      call error_message("output_variable: given dimensions not enough to setup variable: ", self%name)
    allocate(var_dims(self%rank))
    var_dims(1) = dims(1)
    var_dims(2) = dims(2)
    idx = 3
    if (has_layer_var) then
      var_dims(idx) = dims(3)
      self%nlayers = dims(3)%getLength()
      idx = idx + 1
      if (self%nlayers <= 1_i4) then
        self%layered = .false.
        self%nlayers = 0_i4
      end if
    end if
    if (.not.has_layer_var) self%layered = .false.
    if (has_time) then
      var_dims(idx) = dims(size(dims))
    end if
    use_cache = present(cache_size)
    use_static_contiguous = optval(static_contiguous, .false.)
    if (use_cache) then
      if (cache_size <= 0_i4) &
        call error_message("output_variable: cache_size must be >0 MB: ", self%name)
      cache_bytes = int(cache_size, i8) * 1024_i8 * 1024_i8
      target_chunk_bytes = max(1_i8, cache_bytes / 2_i8) ! aim to fit at least 2 chunks
      if (self%static .and. use_static_contiguous) then
        self%nc = nc%setVariable(self%name, self%dtype, var_dims, contiguous=.true.)
      else
        select case(self%dtype)
          case("i8")
            nbytes = 1_i4
          case("i16")
            nbytes = 2_i4
          case("i32", "f32")
            nbytes = 4_i4
          case("i64", "f64")
            nbytes = 8_i4
          case default
            call error_message("output_variable: unsupported dtype for chunking: ", self%name, ": ", self%dtype)
        end select
        z_chunk = 1_i4
        t_chunk = 1_i4
        denom = int(grid%nx, i8) * int(z_chunk, i8) * int(nbytes, i8)
        if (denom <= 0_i8) &
          call error_message("output_variable: invalid chunk denominator: ", self%name)
        y_chunk = int(target_chunk_bytes / denom, i4)
        y_chunk = max(1_i4, min(grid%ny, y_chunk))
        select case(self%rank)
          case(2_i4)
            allocate(chunksizes(2))
            chunksizes = [grid%nx, y_chunk]
            chunk_bytes = int(grid%nx, i8) * int(y_chunk, i8) * int(nbytes, i8)
          case(3_i4)
            allocate(chunksizes(3))
            if (self%layered) then
              chunksizes = [grid%nx, y_chunk, z_chunk]
              chunk_bytes = int(grid%nx, i8) * int(y_chunk, i8) * int(z_chunk, i8) * int(nbytes, i8)
            else
              chunksizes = [grid%nx, y_chunk, t_chunk]
              chunk_bytes = int(grid%nx, i8) * int(y_chunk, i8) * int(t_chunk, i8) * int(nbytes, i8)
            end if
          case(4_i4)
            allocate(chunksizes(4))
            chunksizes = [grid%nx, y_chunk, z_chunk, t_chunk]
            chunk_bytes = int(grid%nx, i8) * int(y_chunk, i8) * int(z_chunk, i8) * int(t_chunk, i8) * int(nbytes, i8)
          case default
            call error_message("output_variable: unsupported variable rank for chunking: ", self%name)
        end select
        if (chunk_bytes >= max_chunk_bytes) &
          call error_message("output_variable: chunk size exceeds 4GiB limit (reduce cache_size or spatial extent) for variable: ", self%name)
        if (2_i8 * chunk_bytes > cache_bytes) &
          call error_message("output_variable: cache_size too small for two chunks (increase cache_size or use smaller data type/resolution) for variable: ", self%name)
        self%nc = nc%setVariable(self%name, self%dtype, var_dims, chunksizes=chunksizes, cache_size=cache_size, &
                                 cache_preemption=100_i4, deflate_level=deflate_level, shuffle=.true.)
        if (allocated(chunksizes)) deallocate(chunksizes)
      end if
    else
      self%nc = nc%setVariable(self%name, self%dtype, var_dims, deflate_level=deflate_level, shuffle=.true.)
    end if

    if (allocated(self%long_name)) call self%nc%setAttribute("long_name", self%long_name)
    if (allocated(self%standard_name)) call self%nc%setAttribute("standard_name", self%standard_name)
    if (allocated(self%units)) call self%nc%setAttribute("units", self%units)

    if (self%grid%has_aux_coords()) call self%nc%setAttribute("coordinates", "lat lon")

    call netcdf_dtype_defaults(self%name, self%dtype, self%kind, self%nc, context="output_variable")
    if (self%packing%enabled) then
      self%kind = self%packing%kind
      call write_packing_attributes(self, self%nc, self%packing)
    else if (allocated(meta%kind)) then
      self%kind = meta%kind
      if ((self%dtype(1:1) == "f" .and. meta%kind(2:2) /= "p") .or. (self%dtype(1:1) == "i" .and. meta%kind(1:1) /= "i")) &
        call warn_message("output_variable: variable dtype and array kind will result in conversion: ",  self%name, &
          ", dtype: ", self%dtype, ", kind:", self%kind)
    end if
    select case(self%kind)
      case("sp")
        if (self%layered) then
          allocate(self%data_layered_sp(self%grid%ncells, self%nlayers), source=0.0_sp)
        else
          allocate(self%data_sp(self%grid%ncells), source=0.0_sp)
        end if
      case("dp")
        if (self%layered) then
          allocate(self%data_layered_dp(self%grid%ncells, self%nlayers), source=0.0_dp)
        else
          allocate(self%data_dp(self%grid%ncells), source=0.0_dp)
        end if
      case("i1")
        if (self%layered) then
          allocate(self%data_layered_i1(self%grid%ncells, self%nlayers), source=0_i1)
        else
          allocate(self%data_i1(self%grid%ncells), source=0_i1)
        end if
      case("i2")
        if (self%layered) then
          allocate(self%data_layered_i2(self%grid%ncells, self%nlayers), source=0_i2)
        else
          allocate(self%data_i2(self%grid%ncells), source=0_i2)
        end if
      case("i4")
        if (self%layered) then
          allocate(self%data_layered_i4(self%grid%ncells, self%nlayers), source=0_i4)
        else
          allocate(self%data_i4(self%grid%ncells), source=0_i4)
        end if
      case("i8")
        if (self%layered) then
          allocate(self%data_layered_i8(self%grid%ncells, self%nlayers), source=0_i8)
        else
          allocate(self%data_i8(self%grid%ncells), source=0_i8)
        end if
      case default
        call error_message("output_variable: unsupported kind: ", self%name, ": ", self%kind)
    end select
  end subroutine out_var_init

  !> \brief Update output_variable (non-layered)
  subroutine out_var_update_sp(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    real(sp), intent(in), dimension(:) :: data !< data for current time step
    if (self%layered) &
      call error_message("output_variable: layered data requires update_layered: ", self%name)
    if (.not.allocated(self%data_sp)) &
      call error_message("output_variable: wrong kind: ", self%name, ", ", self%kind, "=/=sp")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: data size mismatch: ", self%name)
    self%data_sp = self%data_sp + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_sp

  !> \brief Update output_variable (layered)
  subroutine out_var_update_layered_sp(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    real(sp), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (.not.self%layered) &
      call error_message("output_variable: non-layered data requires update: ", self%name)
    if (size(data,2) /= self%nlayers) &
      call error_message("output_variable: layered data dimension mismatch: ", self%name)
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: layered data cell count mismatch: ", self%name)
    if (.not.allocated(self%data_layered_sp)) &
      call error_message("output_variable: wrong kind for layered data: ", self%name)
    self%data_layered_sp = self%data_layered_sp + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_layered_sp

  !> \brief Update output_variable (non-layered)
  subroutine out_var_update_dp(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    real(dp), intent(in), dimension(:) :: data !< data for current time step
    if (self%layered) &
      call error_message("output_variable: layered data requires update_layered: ", self%name)
    if (.not.allocated(self%data_dp)) &
      call error_message("output_variable: wrong kind: ", self%name, ", ", self%kind, "=/=dp")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: data size mismatch: ", self%name)
    self%data_dp = self%data_dp + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_dp

  !> \brief Update output_variable (layered)
  subroutine out_var_update_layered_dp(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    real(dp), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (.not.self%layered) &
      call error_message("output_variable: non-layered data requires update: ", self%name)
    if (size(data,2) /= self%nlayers) &
      call error_message("output_variable: layered data dimension mismatch: ", self%name)
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: layered data cell count mismatch: ", self%name)
    if (.not.allocated(self%data_layered_dp)) &
      call error_message("output_variable: wrong kind for layered data: ", self%name)
    self%data_layered_dp = self%data_layered_dp + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_layered_dp

  !> \brief Update output_variable (non-layered)
  subroutine out_var_update_i1(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i1), intent(in), dimension(:) :: data !< data for current time step
    if (self%layered) &
      call error_message("output_variable: layered data requires update_layered: ", self%name)
    if (.not.allocated(self%data_i1)) &
      call error_message("output_variable: wrong kind: ", self%name, ", ", self%kind, "=/=i1")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: data size mismatch: ", self%name)
    self%data_i1 = self%data_i1 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_i1

  !> \brief Update output_variable (layered)
  subroutine out_var_update_layered_i1(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i1), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (.not.self%layered) &
      call error_message("output_variable: non-layered data requires update: ", self%name)
    if (size(data,2) /= self%nlayers) &
      call error_message("output_variable: layered data dimension mismatch: ", self%name)
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: layered data cell count mismatch: ", self%name)
    if (.not.allocated(self%data_layered_i1)) &
      call error_message("output_variable: wrong kind for layered data: ", self%name)
    self%data_layered_i1 = self%data_layered_i1 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_layered_i1

  !> \brief Update output_variable (non-layered)
  subroutine out_var_update_i2(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i2), intent(in), dimension(:) :: data !< data for current time step
    if (self%layered) &
      call error_message("output_variable: layered data requires update_layered: ", self%name)
    if (.not.allocated(self%data_i2)) &
      call error_message("output_variable: wrong kind: ", self%name, ", ", self%kind, "=/=i2")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: data size mismatch: ", self%name)
    self%data_i2 = self%data_i2 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_i2

  !> \brief Update output_variable (layered)
  subroutine out_var_update_layered_i2(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i2), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (.not.self%layered) &
      call error_message("output_variable: non-layered data requires update: ", self%name)
    if (size(data,2) /= self%nlayers) &
      call error_message("output_variable: layered data dimension mismatch: ", self%name)
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: layered data cell count mismatch: ", self%name)
    if (.not.allocated(self%data_layered_i2)) &
      call error_message("output_variable: wrong kind for layered data: ", self%name)
    self%data_layered_i2 = self%data_layered_i2 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_layered_i2

  !> \brief Update output_variable (non-layered)
  subroutine out_var_update_i4(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i4), intent(in), dimension(:) :: data !< data for current time step
    if (self%layered) &
      call error_message("output_variable: layered data requires update_layered: ", self%name)
    if (.not.allocated(self%data_i4)) &
      call error_message("output_variable: wrong kind: ", self%name, ", ", self%kind, "=/=i4")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: data size mismatch: ", self%name)
    self%data_i4 = self%data_i4 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_i4

  !> \brief Update output_variable (layered)
  subroutine out_var_update_layered_i4(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i4), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (.not.self%layered) &
      call error_message("output_variable: non-layered data requires update: ", self%name)
    if (size(data,2) /= self%nlayers) &
      call error_message("output_variable: layered data dimension mismatch: ", self%name)
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: layered data cell count mismatch: ", self%name)
    if (.not.allocated(self%data_layered_i4)) &
      call error_message("output_variable: wrong kind for layered data: ", self%name)
    self%data_layered_i4 = self%data_layered_i4 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_layered_i4

  !> \brief Update output_variable (non-layered)
  subroutine out_var_update_i8(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i8), intent(in), dimension(:) :: data !< data for current time step
    if (self%layered) &
      call error_message("output_variable: layered data requires update_layered: ", self%name)
    if (.not.allocated(self%data_i8)) &
      call error_message("output_variable: wrong kind: ", self%name, ", ", self%kind, "=/=i8")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: data size mismatch: ", self%name)
    self%data_i8 = self%data_i8 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_i8

  !> \brief Update output_variable (layered)
  subroutine out_var_update_layered_i8(self, data)
    implicit none
    class(output_variable), intent(inout) :: self
    integer(i8), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (.not.self%layered) &
      call error_message("output_variable: non-layered data requires update: ", self%name)
    if (size(data,2) /= self%nlayers) &
      call error_message("output_variable: layered data dimension mismatch: ", self%name)
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message("output_variable: layered data cell count mismatch: ", self%name)
    if (.not.allocated(self%data_layered_i8)) &
      call error_message("output_variable: wrong kind for layered data: ", self%name)
    self%data_layered_i8 = self%data_layered_i8 + data
    self%counter = self%counter + 1_i4
  end subroutine out_var_update_layered_i8

  !> \brief Ensure reusable output scratch for sp has the requested grid shape.
  subroutine ensure_scratch_sp(scratch, nx, ny)
    implicit none
    type(scratch_t), intent(inout) :: scratch
    integer(i4), intent(in) :: nx, ny
    if (allocated(scratch%data_sp)) then
      if (size(scratch%data_sp, 1, kind=i4) /= nx .or. size(scratch%data_sp, 2, kind=i4) /= ny) &
        deallocate(scratch%data_sp)
    end if
    if (.not.allocated(scratch%data_sp)) allocate(scratch%data_sp(nx, ny))
  end subroutine ensure_scratch_sp

  !> \brief Ensure reusable output scratch for dp has the requested grid shape.
  subroutine ensure_scratch_dp(scratch, nx, ny)
    implicit none
    type(scratch_t), intent(inout) :: scratch
    integer(i4), intent(in) :: nx, ny
    if (allocated(scratch%data_dp)) then
      if (size(scratch%data_dp, 1, kind=i4) /= nx .or. size(scratch%data_dp, 2, kind=i4) /= ny) &
        deallocate(scratch%data_dp)
    end if
    if (.not.allocated(scratch%data_dp)) allocate(scratch%data_dp(nx, ny))
  end subroutine ensure_scratch_dp

  !> \brief Ensure reusable output scratch for i1 has the requested grid shape.
  subroutine ensure_scratch_i1(scratch, nx, ny)
    implicit none
    type(scratch_t), intent(inout) :: scratch
    integer(i4), intent(in) :: nx, ny
    if (allocated(scratch%data_i1)) then
      if (size(scratch%data_i1, 1, kind=i4) /= nx .or. size(scratch%data_i1, 2, kind=i4) /= ny) &
        deallocate(scratch%data_i1)
    end if
    if (.not.allocated(scratch%data_i1)) allocate(scratch%data_i1(nx, ny))
  end subroutine ensure_scratch_i1

  !> \brief Ensure reusable output scratch for i2 has the requested grid shape.
  subroutine ensure_scratch_i2(scratch, nx, ny)
    implicit none
    type(scratch_t), intent(inout) :: scratch
    integer(i4), intent(in) :: nx, ny
    if (allocated(scratch%data_i2)) then
      if (size(scratch%data_i2, 1, kind=i4) /= nx .or. size(scratch%data_i2, 2, kind=i4) /= ny) &
        deallocate(scratch%data_i2)
    end if
    if (.not.allocated(scratch%data_i2)) allocate(scratch%data_i2(nx, ny))
  end subroutine ensure_scratch_i2

  !> \brief Ensure reusable output scratch for i4 has the requested grid shape.
  subroutine ensure_scratch_i4(scratch, nx, ny)
    implicit none
    type(scratch_t), intent(inout) :: scratch
    integer(i4), intent(in) :: nx, ny
    if (allocated(scratch%data_i4)) then
      if (size(scratch%data_i4, 1, kind=i4) /= nx .or. size(scratch%data_i4, 2, kind=i4) /= ny) &
        deallocate(scratch%data_i4)
    end if
    if (.not.allocated(scratch%data_i4)) allocate(scratch%data_i4(nx, ny))
  end subroutine ensure_scratch_i4

  !> \brief Ensure reusable output scratch for i8 has the requested grid shape.
  subroutine ensure_scratch_i8(scratch, nx, ny)
    implicit none
    type(scratch_t), intent(inout) :: scratch
    integer(i4), intent(in) :: nx, ny
    if (allocated(scratch%data_i8)) then
      if (size(scratch%data_i8, 1, kind=i4) /= nx .or. size(scratch%data_i8, 2, kind=i4) /= ny) &
        deallocate(scratch%data_i8)
    end if
    if (.not.allocated(scratch%data_i8)) allocate(scratch%data_i8(nx, ny))
  end subroutine ensure_scratch_i8

  !> \brief Write timestep to file
  !> \details Write the content of the derived types's component 'data' to file, average if necessary
  !> \changelog
  !! - Robert Schweppe Jun 2018
  !!   - refactoring and reformatting
  !! - Sebastian Müller Oct 2025
  !!   - support all int/float kinds and layered variables
  !> \authors Sebastian, Müller, David Schafer, Robert Schweppe
  !> \date June 2015
  subroutine out_var_write(self, scratch, t_index)
    implicit none
    class(output_variable), intent(inout) :: self
    type(scratch_t), intent(inout) :: scratch
    !> index along the time dimension of the netcdf variable
    integer(i4), intent(in), optional :: t_index
    integer(i4) :: i
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%static .and. self%static_written) return
    if (self%counter == 0_i4) &
      call error_message("output_variable: no data was added before writing: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("output_variable: no time index was given for temporal variable: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(self%rank) = t_index
    select case(self%kind)
      case("sp")
        call ensure_scratch_sp(scratch, self%grid%nx, self%grid%ny)
        if (self%layered) then
          if (self%avg.and.self%counter>1_i4) self%data_layered_sp = self%data_layered_sp / real(self%counter, sp)
          do i = 1_i4, self%nlayers
            start(3) = i
            call self%grid%unpack_into(self%data_layered_sp(:,i), scratch%data_sp)
            if (self%packing%enabled) then
              call write_cf_packed(self%packing, self%nc, scratch%data_sp, start=start, cnt=cnt)
            else
              call self%nc%setData(scratch%data_sp, start=start, cnt=cnt)
            end if
          end do
          self%data_layered_sp = 0.0_sp
        else
          if (self%avg.and.self%counter>1_i4) self%data_sp = self%data_sp / real(self%counter, sp)
          call self%grid%unpack_into(self%data_sp, scratch%data_sp)
          if (self%packing%enabled) then
            call write_cf_packed(self%packing, self%nc, scratch%data_sp, start=start, cnt=cnt)
          else
            call self%nc%setData(scratch%data_sp, start=start, cnt=cnt)
          end if
          self%data_sp = 0.0_sp
        end if
      case("dp")
        call ensure_scratch_dp(scratch, self%grid%nx, self%grid%ny)
        if (self%layered) then
          if (self%avg.and.self%counter>1_i4) self%data_layered_dp = self%data_layered_dp / real(self%counter, dp)
          do i = 1_i4, self%nlayers
            start(3) = i
            call self%grid%unpack_into(self%data_layered_dp(:,i), scratch%data_dp)
            if (self%packing%enabled) then
              call write_cf_packed(self%packing, self%nc, scratch%data_dp, start=start, cnt=cnt)
            else
              call self%nc%setData(scratch%data_dp, start=start, cnt=cnt)
            end if
          end do
          self%data_layered_dp = 0.0_dp
        else
          if (self%avg.and.self%counter>1_i4) self%data_dp = self%data_dp / real(self%counter, dp)
          call self%grid%unpack_into(self%data_dp, scratch%data_dp)
          if (self%packing%enabled) then
            call write_cf_packed(self%packing, self%nc, scratch%data_dp, start=start, cnt=cnt)
          else
            call self%nc%setData(scratch%data_dp, start=start, cnt=cnt)
          end if
          self%data_dp = 0.0_dp
        end if
      case("i1")
        call ensure_scratch_i1(scratch, self%grid%nx, self%grid%ny)
        if (self%layered) then
          if (self%avg.and.self%counter>1_i4) self%data_layered_i1 = int(int(self%data_layered_i1, kind=i4) / self%counter, kind=i1)
          do i = 1_i4, self%nlayers
            start(3) = i
            call self%grid%unpack_into(self%data_layered_i1(:,i), scratch%data_i1)
            call self%nc%setData(scratch%data_i1, start=start, cnt=cnt)
          end do
          self%data_layered_i1 = 0_i1
        else
          if (self%avg.and.self%counter>1_i4) self%data_i1 = int(int(self%data_i1, kind=i4) / self%counter, kind=i1)
          call self%grid%unpack_into(self%data_i1, scratch%data_i1)
          call self%nc%setData(scratch%data_i1, start=start, cnt=cnt)
          self%data_i1 = 0_i1
        end if
      case("i2")
        call ensure_scratch_i2(scratch, self%grid%nx, self%grid%ny)
        if (self%layered) then
          if (self%avg.and.self%counter>1_i4) self%data_layered_i2 = int(int(self%data_layered_i2, kind=i4) / self%counter, kind=i2)
          do i = 1_i4, self%nlayers
            start(3) = i
            call self%grid%unpack_into(self%data_layered_i2(:,i), scratch%data_i2)
            call self%nc%setData(scratch%data_i2, start=start, cnt=cnt)
          end do
          self%data_layered_i2 = 0_i2
        else
          if (self%avg.and.self%counter>1_i4) self%data_i2 = int(int(self%data_i2, kind=i4) / self%counter, kind=i2)
          call self%grid%unpack_into(self%data_i2, scratch%data_i2)
          call self%nc%setData(scratch%data_i2, start=start, cnt=cnt)
          self%data_i2 = 0_i2
        end if
      case("i4")
        call ensure_scratch_i4(scratch, self%grid%nx, self%grid%ny)
        if (self%layered) then
          if (self%avg.and.self%counter>1_i4) self%data_layered_i4 = self%data_layered_i4 / self%counter
          do i = 1_i4, self%nlayers
            start(3) = i
            call self%grid%unpack_into(self%data_layered_i4(:,i), scratch%data_i4)
            call self%nc%setData(scratch%data_i4, start=start, cnt=cnt)
          end do
          self%data_layered_i4 = 0_i4
        else
          if (self%avg.and.self%counter>1_i4) self%data_i4 = self%data_i4 / self%counter
          call self%grid%unpack_into(self%data_i4, scratch%data_i4)
          call self%nc%setData(scratch%data_i4, start=start, cnt=cnt)
          self%data_i4 = 0_i4
        end if
      case("i8")
        call ensure_scratch_i8(scratch, self%grid%nx, self%grid%ny)
        if (self%layered) then
          if (self%avg.and.self%counter>1_i4) self%data_layered_i8 = self%data_layered_i8 / int(self%counter, i8)
          do i = 1_i4, self%nlayers
            start(3) = i
            call self%grid%unpack_into(self%data_layered_i8(:,i), scratch%data_i8)
            call self%nc%setData(scratch%data_i8, start=start, cnt=cnt)
          end do
          self%data_layered_i8 = 0_i8
        else
          if (self%avg.and.self%counter>1_i4) self%data_i8 = self%data_i8 / int(self%counter, i8)
          call self%grid%unpack_into(self%data_i8, scratch%data_i8)
          call self%nc%setData(scratch%data_i8, start=start, cnt=cnt)
          self%data_i8 = 0_i8
        end if
    end select
    if (allocated(start)) deallocate(start)
    if (self%static) self%static_written = .true.
    self%counter = 0_i4
  end subroutine out_var_write

  !> \brief initialize input_variable
  subroutine in_var_init(self, meta, nc, grid)
    implicit none
    class(input_variable), intent(inout) :: self
    type(var), intent(in) :: meta !< variable definition
    type(NcDataset), intent(in) :: nc !< NcDataset to write
    type(grid_t), pointer, intent(in) :: grid !< grid definition
    type(NcDimension), dimension(:), allocatable :: dims
    type(NcVariable) :: coord_var
    integer(i4) :: nx, ny, rnk, expected_rank
    logical :: detected_static
    character(len=256) :: tmp_str
    self%var = meta
    self%nc = nc%getVariable(self%name)
    self%grid => grid
    dims = self%nc%getDimensions()
    rnk = size(dims)
    self%rank = rnk
    if (rnk < 2_i4) &
      call error_message("input_variable: given variable has too few dimensions: ", trim(nc%fname), ":", self%name)
    if (rnk > 4_i4) &
      call error_message("input_variable: given variable has too many dimensions: ", trim(nc%fname), ":", self%name)
    nx = dims(1)%getLength()
    ny = dims(2)%getLength()
    if (nx /= grid%nx .or. ny /= grid%ny) &
      call error_message("input_variable: variable not matching grid: ", self%name)

    self%allow_static = .false.
    self%nlayers = 0_i4
    expected_rank = 2_i4

    if (self%layered) then
      expected_rank = expected_rank + 1_i4
      if (rnk < expected_rank) &
        call error_message("input_variable: z dimension missing for layered variable: ", self%name)
      if (.not.nc%hasVariable(trim(dims(3)%getName()))) &
        call error_message("input_variable: coordinate variable missing for z dimension: ", self%name)
      coord_var = nc%getVariable(trim(dims(3)%getName()))
      if (.not.is_z_axis(coord_var)) &
        call error_message("input_variable: z axis not identified: ", self%name)
      self%nlayers = dims(3)%getLength()
      if (self%nlayers <= 0_i4) &
        call error_message("input_variable: z dimension without layers: ", self%name)
    end if

    if (rnk == expected_rank) then
      detected_static = .true.
    else if (rnk == expected_rank + 1_i4) then
      detected_static = .false.
    else
      call error_message("input_variable: rank mismatch: ", self%name)
    end if
    self%static = detected_static
    if (meta%static) then
      if (.not.detected_static) &
        call error_message("input_variable: static variable expected: ", self%name)
    else if (.not.meta%allow_static) then
      if (detected_static) &
        call error_message("input_variable: temporal variable expected: ", self%name)
    end if

    if (.not.self%static) then
      expected_rank = expected_rank + 1_i4
      if (rnk < expected_rank) &
        call error_message("input_variable: time dimension missing for temporal variable: ", self%name)
      if (.not.nc%hasVariable(trim(dims(rnk)%getName()))) &
        call error_message("input_variable: coordinate variable missing for time dimension: ", self%name)
      coord_var = nc%getVariable(trim(dims(rnk)%getName()))
      if (.not.is_t_axis(coord_var)) &
        call error_message("input_variable: time axis not identified: ", self%name)
    end if

    if (rnk /= expected_rank) &
      call error_message("input_variable: rank mismatch: ", self%name)

    self%dtype = trim(self%nc%getDtype())
    call discover_input_packing(self, self%nc, self%packing, context="input_variable")
    call netcdf_dtype_defaults(self%name, self%dtype, self%kind, context="input_variable")
    if (self%packing%enabled) self%kind = "dp"
    if (allocated(meta%dtype)) then
      if (meta%dtype/=self%dtype) &
        call warn_message("input_variable: variable dtype not as expected: ",  self%name, ", ", meta%dtype, "=/=", self%dtype)
    end if

    if (allocated(meta%kind)) then
      self%kind = meta%kind
      if (.not.self%packing%enabled .and.  ((self%dtype(1:1) == "f" .and. meta%kind(2:2) /= "p") .or. &
        (self%dtype(1:1) == "i" .and. meta%kind(1:1) /= "i"))) &
        call warn_message("input_variable: variable dtype and array kind will result in conversion: ",  self%name, &
          ", dtype: ", self%dtype, ", kind:", self%kind)
    end if
    if (self%nc%hasAttribute("standard_name")) then
      call self%nc%getAttribute("standard_name", tmp_str)
      self%standard_name = trim(tmp_str)
    end if
    if (allocated(meta%standard_name)) then
      if (meta%standard_name/=self%standard_name) &
        call warn_message("input_variable: variable standard name not as expected: ",  self%name, ", ", &
          meta%standard_name, "=/=", self%standard_name)
    end if

    if (self%nc%hasAttribute("units")) then
      call self%nc%getAttribute("units", tmp_str)
      self%units = trim(tmp_str)
    end if
    if (allocated(meta%units)) then
      if (meta%units/=self%units) &
        call warn_message("input_variable: variable units not as expected: ",  self%name, ", ", meta%units, "=/=", self%units)
    end if

    ! don't check long-name
    if (self%nc%hasAttribute("long_name")) then
      call self%nc%getAttribute("long_name", tmp_str)
      self%long_name = trim(tmp_str)
    end if
  end subroutine in_var_init

  !> \brief read from input variable
  subroutine in_var_read_sp(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    real(sp), dimension(:, :), intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%layered) &
      call error_message("input_variable: layered data requires layered read: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(3) = t_index
    if (self%packing%enabled) then
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_sp
  !> \brief read from layered input variable
  subroutine in_var_read_layered_sp(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    real(sp), dimension(:,:,:), intent(out) :: data !< read data (nx, ny, layer)
    integer(i4), allocatable :: start(:), cnt(:)
    if (.not.self%layered) &
      call error_message("input_variable: variable not layered: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    if (.not.self%static) start(4) = t_index
    if (self%packing%enabled) then
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_layered_sp

  !> \brief read from input variable
  subroutine in_var_read_dp(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    real(dp), dimension(:, :), intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%layered) &
      call error_message("input_variable: layered data requires layered read: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(3) = t_index
    if (self%packing%enabled) then
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_dp
  !> \brief read from layered input variable
  subroutine in_var_read_layered_dp(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    real(dp), dimension(:,:,:), intent(out) :: data !< read data (nx, ny, layer)
    integer(i4), allocatable :: start(:), cnt(:)
    if (.not.self%layered) &
      call error_message("input_variable: variable not layered: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    if (.not.self%static) start(4) = t_index
    if (self%packing%enabled) then
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_layered_dp

  !> \brief read from input variable
  subroutine in_var_read_i1(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i1), dimension(:, :), intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :)
    if (self%layered) &
      call error_message("input_variable: layered data requires layered read: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(3) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i1", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i1)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_i1
  !> \brief read from layered input variable
  subroutine in_var_read_layered_i1(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i1), dimension(:,:,:), intent(out) :: data !< read data (nx, ny, layer)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (.not.self%layered) &
      call error_message("input_variable: variable not layered: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    if (.not.self%static) start(4) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2), size(data, 3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i1", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i1)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_layered_i1

  !> \brief read from input variable
  subroutine in_var_read_i2(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i2), dimension(:, :), intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :)
    if (self%layered) &
      call error_message("input_variable: layered data requires layered read: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(3) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i2", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i2)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_i2
  !> \brief read from layered input variable
  subroutine in_var_read_layered_i2(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i2), dimension(:,:,:), intent(out) :: data !< read data (nx, ny, layer)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (.not.self%layered) &
      call error_message("input_variable: variable not layered: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    if (.not.self%static) start(4) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2), size(data, 3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i2", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i2)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_layered_i2

  !> \brief read from input variable
  subroutine in_var_read_i4(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i4), dimension(:, :), intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :)
    if (self%layered) &
      call error_message("input_variable: layered data requires layered read: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(3) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i4", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i4)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_i4
  !> \brief read from layered input variable
  subroutine in_var_read_layered_i4(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i4), dimension(:,:,:), intent(out) :: data !< read data (nx, ny, layer)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (.not.self%layered) &
      call error_message("input_variable: variable not layered: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    if (.not.self%static) start(4) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2), size(data, 3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i4", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i4)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_layered_i4

  !> \brief read from input variable
  subroutine in_var_read_i8(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i8), dimension(:, :), intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :)
    if (self%layered) &
      call error_message("input_variable: layered data requires layered read: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    if (.not.self%static) start(3) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i8", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i8)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_i8
  !> \brief read from layered input variable
  subroutine in_var_read_layered_i8(self, flip_y, t_index, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in), optional :: t_index !< current time step
    integer(i8), dimension(:,:,:), intent(out) :: data !< read data (nx, ny, layer)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (.not.self%layered) &
      call error_message("input_variable: variable not layered: ", self%name)
    if (.not.self%static) then
      if (.not.present(t_index)) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
      if (t_index==0_i4) &
        call error_message("input%read_layered: temporal variable need a time: ", self%name)
    end if
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    if (.not.self%static) start(4) = t_index
    if (self%packing%enabled) then
      allocate(unpacked_dp(size(data, 1), size(data, 2), size(data, 3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i8", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i8)
      !$omp end parallel workshare
    else
      call self%nc%readInto(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_layered_i8

  !> \brief read from input variable
  subroutine in_var_read_chunk_sp(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%static) &
      call error_message("input%read_chunk: need temporal variable for chunk reading: ", self%name)
    if (self%layered) &
      call error_message("input%read_chunk: layered variable requires layered chunk read: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    start(3) = t_index
    cnt(3) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3)))
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_sp
  !> \brief read chunk from layered input variable
  subroutine in_var_read_chunk_layered_sp(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    real(sp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%static) &
      call error_message("input%read_chunk_layered: need temporal variable for chunk reading: ", self%name)
    if (.not.self%layered) &
      call error_message("input%read_chunk_layered: variable not layered: ", self%name)
    if (self%nlayers <= 0_i4) &
      call error_message("input%read_chunk_layered: layered variable without layers: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    start(4) = t_index
    cnt(4) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3), cnt(4)))
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_layered_sp

  !> \brief read from input variable
  subroutine in_var_read_chunk_dp(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%static) &
      call error_message("input%read_chunk: need temporal variable for chunk reading: ", self%name)
    if (self%layered) &
      call error_message("input%read_chunk: layered variable requires layered chunk read: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    start(3) = t_index
    cnt(3) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3)))
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_dp
  !> \brief read chunk from layered input variable
  subroutine in_var_read_chunk_layered_dp(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    real(dp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), allocatable :: start(:), cnt(:)
    if (self%static) &
      call error_message("input%read_chunk_layered: need temporal variable for chunk reading: ", self%name)
    if (.not.self%layered) &
      call error_message("input%read_chunk_layered: variable not layered: ", self%name)
    if (self%nlayers <= 0_i4) &
      call error_message("input%read_chunk_layered: layered variable without layers: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    start(4) = t_index
    cnt(4) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3), cnt(4)))
      call read_cf_packed(self%packing, self%nc, data, start=start, cnt=cnt)
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_layered_dp

  !> \brief read from input variable
  subroutine in_var_read_chunk_i1(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (self%static) &
      call error_message("input%read_chunk: need temporal variable for chunk reading: ", self%name)
    if (self%layered) &
      call error_message("input%read_chunk: layered variable requires layered chunk read: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    start(3) = t_index
    cnt(3) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i1", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i1)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_i1
  !> \brief read chunk from layered input variable
  subroutine in_var_read_chunk_layered_i1(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i1), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :, :)
    if (self%static) &
      call error_message("input%read_chunk_layered: need temporal variable for chunk reading: ", self%name)
    if (.not.self%layered) &
      call error_message("input%read_chunk_layered: variable not layered: ", self%name)
    if (self%nlayers <= 0_i4) &
      call error_message("input%read_chunk_layered: layered variable without layers: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    start(4) = t_index
    cnt(4) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3), cnt(4)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3), cnt(4)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i1", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i1)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_layered_i1

  !> \brief read from input variable
  subroutine in_var_read_chunk_i2(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (self%static) &
      call error_message("input%read_chunk: need temporal variable for chunk reading: ", self%name)
    if (self%layered) &
      call error_message("input%read_chunk: layered variable requires layered chunk read: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    start(3) = t_index
    cnt(3) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i2", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i2)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_i2
  !> \brief read chunk from layered input variable
  subroutine in_var_read_chunk_layered_i2(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i2), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :, :)
    if (self%static) &
      call error_message("input%read_chunk_layered: need temporal variable for chunk reading: ", self%name)
    if (.not.self%layered) &
      call error_message("input%read_chunk_layered: variable not layered: ", self%name)
    if (self%nlayers <= 0_i4) &
      call error_message("input%read_chunk_layered: layered variable without layers: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    start(4) = t_index
    cnt(4) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3), cnt(4)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3), cnt(4)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i2", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i2)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_layered_i2

  !> \brief read from input variable
  subroutine in_var_read_chunk_i4(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (self%static) &
      call error_message("input%read_chunk: need temporal variable for chunk reading: ", self%name)
    if (self%layered) &
      call error_message("input%read_chunk: layered variable requires layered chunk read: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    start(3) = t_index
    cnt(3) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i4", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i4)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_i4
  !> \brief read chunk from layered input variable
  subroutine in_var_read_chunk_layered_i4(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i4), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :, :)
    if (self%static) &
      call error_message("input%read_chunk_layered: need temporal variable for chunk reading: ", self%name)
    if (.not.self%layered) &
      call error_message("input%read_chunk_layered: variable not layered: ", self%name)
    if (self%nlayers <= 0_i4) &
      call error_message("input%read_chunk_layered: layered variable without layers: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    start(4) = t_index
    cnt(4) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3), cnt(4)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3), cnt(4)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i4", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i4)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_layered_i4

  !> \brief read from input variable
  subroutine in_var_read_chunk_i8(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :)
    if (self%static) &
      call error_message("input%read_chunk: need temporal variable for chunk reading: ", self%name)
    if (self%layered) &
      call error_message("input%read_chunk: layered variable requires layered chunk read: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    start(3) = t_index
    cnt(3) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i8", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i8)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_i8
  !> \brief read chunk from layered input variable
  subroutine in_var_read_chunk_layered_i8(self, flip_y, t_index, t_size, data)
    implicit none
    class(input_variable), intent(inout) :: self
    logical, intent(in) :: flip_y !< flip data along y-axis
    integer(i4), intent(in) :: t_index !< current time step
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i8), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), allocatable :: start(:), cnt(:)
    real(dp), allocatable :: unpacked_dp(:, :, :, :)
    if (self%static) &
      call error_message("input%read_chunk_layered: need temporal variable for chunk reading: ", self%name)
    if (.not.self%layered) &
      call error_message("input%read_chunk_layered: variable not layered: ", self%name)
    if (self%nlayers <= 0_i4) &
      call error_message("input%read_chunk_layered: layered variable without layers: ", self%name)
    allocate(start(self%rank), source=1_i4)
    allocate(cnt(self%rank), source=1_i4)
    cnt(1) = self%grid%nx
    cnt(2) = self%grid%ny
    cnt(3) = self%nlayers
    start(4) = t_index
    cnt(4) = t_size
    if (self%packing%enabled) then
      allocate(data(cnt(1), cnt(2), cnt(3), cnt(4)))
      allocate(unpacked_dp(cnt(1), cnt(2), cnt(3), cnt(4)))
      call read_cf_packed(self%packing, self%nc, unpacked_dp, start=start, cnt=cnt)
      call validate_cf_integer(reshape(unpacked_dp, [size(unpacked_dp)]), "i8", self%name)
      !$omp parallel workshare default(shared) if(size(data, kind=i8) >= cf_packing_omp_min)
      data = convert_cf_integer(unpacked_dp, 0_i8)
      !$omp end parallel workshare
    else
      call self%nc%getData(data, start=start, cnt=cnt)
    end if
    deallocate(start, cnt)
    if (flip_y) call flip(data, idim=2)
  end subroutine in_var_read_chunk_layered_i8

  !> \brief Initialize output_dataset
  !> \details Create and initialize the output file handler.
  !> \authors Matthias Zink
  !> \authors Robert Schweppe
  !> \authors Sebastian Müller
  !> \date Apr 2013
  subroutine output_init(self, path, grid, vars, start_time, ref_time, delta, timestamp, deflate_level, grid_double_precision, &
                         layer, layer_vertices, positive_up, cache_size, static_contiguous)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: path !< path to the file
    type(grid_t), pointer, intent(in) :: grid !< grid definition for this output file
    type(var), dimension(:), intent(in) :: vars !< variables of the output file
    type(datetime), intent(in), optional :: start_time !< start time of written data (only needed for temporal data)
    type(datetime), intent(in), optional :: ref_time !< reference time (by default the start_time)
    character(*), intent(in), optional :: delta !< time units delta ("minutes", "hours" (default), "days")
    integer(i4), intent(in), optional :: timestamp !< time stamp location in time span (0: begin, 1: center, 2: end (default))
    integer(i4), intent(in), optional :: deflate_level !< deflate level for compression
    logical, optional, intent(in) :: grid_double_precision !< whether to use double precision to store grid (default .true.)
    real(dp), intent(in), optional, dimension(:) :: layer !< layer depths/heights
    real(dp), intent(in), optional, dimension(:) :: layer_vertices !< bounds for layers
    logical, intent(in), optional :: positive_up !< sign convention for vertical axis (default .false., i.e. depth)
    integer(i4), intent(in), optional :: cache_size !< optional netcdf variable cache size in MB
    logical, intent(in), optional :: static_contiguous !< write static variables as contiguous (only with cache_size)

    character(:), allocatable :: units, units_dt
    type(NcDimension) :: t_dim, b_dim, x_dim, y_dim, z_dim
    type(NcDimension), allocatable :: dims(:)
    type(NcVariable) :: t_var
    logical :: double_precision_
    integer(i4) :: i, nd, idx

    self%path = trim(path)
    self%nc = NcDataset(self%path, "w")
    call self%nc%setFill(NF90_NOFILL)
    self%grid => grid
    self%counter = 0_i4
    self%nlayers = 0_i4

    self%deflate_level = optval(deflate_level, 6_i4)
    self%timestamp = optval(timestamp, end_timestamp)
    self%positive_up = optval(positive_up, .false.)
    self%cache_size = 0_i4
    if (present(cache_size)) then
      if (cache_size <= 0_i4) &
        call error_message("output_init: cache_size must be > 0 (MB)")
      self%cache_size = cache_size
    end if
    self%static_contiguous = optval(static_contiguous, .false.)

    if (allocated(self%layer)) deallocate(self%layer)
    if (allocated(self%layer_vertices)) deallocate(self%layer_vertices)
    self%has_layer = .false.
    if (present(layer)) then
      if (.not.present(layer_vertices)) &
        call error_message("output: layer_vertices missing while layer information provided")
      if (size(layer) == 0) &
        call error_message("output: layer array must not be empty")
      if (size(layer) + 1 /= size(layer_vertices)) &
        call error_message("output: number of layer vertices must be nlayers+1")
      allocate(self%layer(size(layer)), source=layer)
      allocate(self%layer_vertices(size(layer_vertices)), source=layer_vertices)
      self%has_layer = .true.
      self%nlayers = size(self%layer)
    else if (present(layer_vertices)) then
      call error_message("output: layer information incomplete without layer array")
    end if

    double_precision_ = optval(grid_double_precision, .true.)

    ! write grid specification to file
    call self%grid%to_netcdf(self%nc, double_precision=double_precision_)

    if (self%has_layer) call self%define_z_axis(double_precision_)

    self%nvars = size(vars)
    if (.not.self%has_layer) then
      do i = 1_i4, self%nvars
        if (vars(i)%layered) &
          call error_message("output: layered variable requires layer metadata: ", vars(i)%name)
      end do
    end if
    self%static = .true.
    do i = 1_i4, self%nvars
      self%static = self%static .and. vars(i)%static
    end do

    if (.not.self%static) then
      if (.not.present(start_time)) &
        call error_message("output: if dataset is not static, a start_time is needed")
      units_dt = trim(optval(delta, "hours"))
      self%previous_time = start_time
      self%start_time = start_time
      self%ref_time = start_time
      if (present(ref_time)) self%ref_time = ref_time
      self%delta = delta_from_string(units_dt)
      units = units_dt // " since " // self%ref_time%str()
      t_dim = self%nc%setDimension("time", 0)
      b_dim = self%nc%getDimension("bnds") ! added with grid
      t_var = self%nc%setVariable("time", "i32", [t_dim])
      call t_var%setAttribute("long_name", "time")
      call t_var%setAttribute("standard_name", "time")
      call t_var%setAttribute("axis", "T")
      call t_var%setAttribute("units", units)
      call t_var%setAttribute("bounds", "time_bnds")
      t_var = self%nc%setVariable("time_bnds", "i32", [b_dim, t_dim])
    end if

    if (self%grid%coordsys==cartesian) then
      x_dim = self%nc%getDimension("x")
      y_dim = self%nc%getDimension("y")
    else
      x_dim = self%nc%getDimension("lon")
      y_dim = self%nc%getDimension("lat")
    end if

    nd = 2
    if (self%has_layer) nd = nd + 1
    if (.not.self%static) nd = nd + 1
    allocate(dims(nd))
    dims(1) = x_dim
    dims(2) = y_dim
    idx = 3
    if (self%has_layer) then
      z_dim = self%nc%getDimension("z")
      dims(idx) = z_dim
      idx = idx + 1
    end if
    if (.not.self%static) then
      dims(idx) = t_dim
    end if

    allocate(self%vars(self%nvars))
    do i = 1_i4, self%nvars
      if (vars(i)%layered .and. .not.self%has_layer) &
        call error_message("output_init: variable requires layer dimension but none defined: ", vars(i)%name)
      call self%vars(i)%init(vars(i), self%nc, self%grid, dims, self%deflate_level, &
                             cache_size=cache_size, static_contiguous=static_contiguous)
    end do
    deallocate(dims)
  end subroutine output_init

  subroutine output_define_z_axis(self, double_precision)
    implicit none
    class(output_dataset), intent(inout) :: self
    logical, intent(in) :: double_precision
    type(NcDimension) :: z_dim, b_dim
    type(NcVariable) :: z_var, zb_var
    real(dp), allocatable :: z_bounds(:,:)
    character(3) :: dtype

    dtype = "f32"
    if (double_precision) dtype = "f64"

    z_dim = self%nc%setDimension("z", size(self%layer))
    b_dim = self%nc%getDimension("bnds")
    z_var = self%nc%setVariable("z", dtype, [z_dim])
    zb_var = self%nc%setVariable("z_bnds", dtype, [b_dim, z_dim])
    call z_var%setAttribute("axis", "Z")
    call z_var%setAttribute("bounds", "z_bnds")
    if (self%positive_up) then
      call z_var%setAttribute("standard_name", "height")
      call z_var%setAttribute("positive", "up")
    else
      call z_var%setAttribute("standard_name", "depth")
      call z_var%setAttribute("positive", "down")
    end if

    allocate(z_bounds(2, size(self%layer)))
    z_bounds(1,:) = self%layer_vertices(:size(self%layer))
    z_bounds(2,:) = self%layer_vertices(2:)
    if (double_precision) then
      call z_var%setData(self%layer)
      call zb_var%setData(z_bounds)
    else
      call z_var%setData(real(self%layer, sp))
      call zb_var%setData(real(z_bounds, sp))
    end if
    deallocate(z_bounds)
    self%has_layer = .true.
    self%nlayers = size(self%layer)
  end subroutine output_define_z_axis

  !> \brief Update a variable
  !> \details Add the array given as actual argument to the derived type's component 'data'
  subroutine output_update_sp(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), intent(in), dimension(:) :: data !< data for current time step
    call self%output_update_id_sp(self%var_index(name), data)
  end subroutine output_update_sp

  !> \brief Update a variable by id
  subroutine output_update_id_sp(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), intent(in), dimension(:) :: data !< data for current time step
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_id: invalid variable id")
    call self%vars(var_id)%update(data)
  end subroutine output_update_id_sp

  !> \brief Update a layered variable
  subroutine output_update_layered_sp(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    call self%output_update_layered_id_sp(self%var_index(name), data)
  end subroutine output_update_layered_sp

  !> \brief Update a layered variable by id
  subroutine output_update_layered_id_sp(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_layered_id: invalid variable id")
    call self%vars(var_id)%update_layered(data)
  end subroutine output_update_layered_id_sp

  !> \brief Update a variable
  !> \details Add the array given as actual argument to the derived type's component 'data'
  subroutine output_update_dp(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), intent(in), dimension(:) :: data !< data for current time step
    call self%output_update_id_dp(self%var_index(name), data)
  end subroutine output_update_dp

  !> \brief Update a variable by id
  subroutine output_update_id_dp(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), intent(in), dimension(:) :: data !< data for current time step
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_id: invalid variable id")
    call self%vars(var_id)%update(data)
  end subroutine output_update_id_dp

  !> \brief Update a layered variable
  subroutine output_update_layered_dp(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    call self%output_update_layered_id_dp(self%var_index(name), data)
  end subroutine output_update_layered_dp

  !> \brief Update a layered variable by id
  subroutine output_update_layered_id_dp(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_layered_id: invalid variable id")
    call self%vars(var_id)%update_layered(data)
  end subroutine output_update_layered_id_dp

  !> \brief Update a variable
  !> \details Add the array given as actual argument to the derived type's component 'data'
  subroutine output_update_i1(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), intent(in), dimension(:) :: data !< data for current time step
    call self%output_update_id_i1(self%var_index(name), data)
  end subroutine output_update_i1

  !> \brief Update a variable by id
  subroutine output_update_id_i1(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), intent(in), dimension(:) :: data !< data for current time step
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_id: invalid variable id")
    call self%vars(var_id)%update(data)
  end subroutine output_update_id_i1

  !> \brief Update a layered variable
  subroutine output_update_layered_i1(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    call self%output_update_layered_id_i1(self%var_index(name), data)
  end subroutine output_update_layered_i1

  !> \brief Update a layered variable by id
  subroutine output_update_layered_id_i1(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_layered_id: invalid variable id")
    call self%vars(var_id)%update_layered(data)
  end subroutine output_update_layered_id_i1

  !> \brief Update a variable
  !> \details Add the array given as actual argument to the derived type's component 'data'
  subroutine output_update_i2(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), intent(in), dimension(:) :: data !< data for current time step
    call self%output_update_id_i2(self%var_index(name), data)
  end subroutine output_update_i2

  !> \brief Update a variable by id
  subroutine output_update_id_i2(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), intent(in), dimension(:) :: data !< data for current time step
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_id: invalid variable id")
    call self%vars(var_id)%update(data)
  end subroutine output_update_id_i2

  !> \brief Update a layered variable
  subroutine output_update_layered_i2(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    call self%output_update_layered_id_i2(self%var_index(name), data)
  end subroutine output_update_layered_i2

  !> \brief Update a layered variable by id
  subroutine output_update_layered_id_i2(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_layered_id: invalid variable id")
    call self%vars(var_id)%update_layered(data)
  end subroutine output_update_layered_id_i2

  !> \brief Update a variable
  !> \details Add the array given as actual argument to the derived type's component 'data'
  subroutine output_update_i4(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), intent(in), dimension(:) :: data !< data for current time step
    call self%output_update_id_i4(self%var_index(name), data)
  end subroutine output_update_i4

  !> \brief Update a variable by id
  subroutine output_update_id_i4(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), intent(in), dimension(:) :: data !< data for current time step
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_id: invalid variable id")
    call self%vars(var_id)%update(data)
  end subroutine output_update_id_i4

  !> \brief Update a layered variable
  subroutine output_update_layered_i4(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    call self%output_update_layered_id_i4(self%var_index(name), data)
  end subroutine output_update_layered_i4

  !> \brief Update a layered variable by id
  subroutine output_update_layered_id_i4(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_layered_id: invalid variable id")
    call self%vars(var_id)%update_layered(data)
  end subroutine output_update_layered_id_i4

  !> \brief Update a variable
  !> \details Add the array given as actual argument to the derived type's component 'data'
  subroutine output_update_i8(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), intent(in), dimension(:) :: data !< data for current time step
    call self%output_update_id_i8(self%var_index(name), data)
  end subroutine output_update_i8

  !> \brief Update a variable by id
  subroutine output_update_id_i8(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), intent(in), dimension(:) :: data !< data for current time step
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_id: invalid variable id")
    call self%vars(var_id)%update(data)
  end subroutine output_update_id_i8

  !> \brief Update a layered variable
  subroutine output_update_layered_i8(self, name, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    call self%output_update_layered_id_i8(self%var_index(name), data)
  end subroutine output_update_layered_i8

  !> \brief Update a layered variable by id
  subroutine output_update_layered_id_i8(self, var_id, data)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), intent(in), dimension(:,:) :: data !< data for current time step (cell, layer)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("output%update_layered_id: invalid variable id")
    call self%vars(var_id)%update_layered(data)
  end subroutine output_update_layered_id_i8

  !> \brief Write all accumulated data.
  !> \details Write all accumulated and potentially averaged data to disk.
  !> \changelog
  !! - Robert Schweppe Jun 2018
  !!   - refactoring and reformatting
  !!
  !> \authors David Schaefer
  !> \date June 2015
  subroutine output_write(self, current_time)
    implicit none
    class(output_dataset), intent(inout) :: self
    type(datetime), intent(in), optional :: current_time !< end time of the current time span
    integer(i4) :: i, t_start, t_end, t_stamp
    type(NcVariable) :: t_var
    self%counter = self%counter + 1_i4
    ! add to time variable
    if (.not.self%static) then
      if (.not.present(current_time)) &
        call error_message("output: no time was given: ", self%path)
      call time_values(self%ref_time, self%previous_time, current_time, self%delta, self%timestamp, &
                       t_start, t_end, t_stamp) ! intent(out)
      t_var = self%nc%getVariable("time")
      call t_var%setData(t_stamp, [self%counter])
      t_var = self%nc%getVariable("time_bnds")
      call t_var%setData(t_start, [1, self%counter])
      call t_var%setData(t_end, [2, self%counter])
      self%previous_time = current_time
    end if
    ! write all variables
    do i = 1_i4, self%nvars
      call self%vars(i)%write(self%scratch, self%counter)
    end do
  end subroutine output_write

  !> \brief Write all accumulated static data.
  subroutine output_write_static(self)
    implicit none
    class(output_dataset), intent(inout) :: self
    integer(i4) :: i
    do i = 1_i4, self%nvars
      if (self%vars(i)%static) call self%vars(i)%write(self%scratch)
    end do
  end subroutine output_write_static

  !> \brief Get variable index in dataset by name.
  integer(i4) function output_var_index(self, name)
    implicit none
    class(output_dataset), intent(in) :: self
    character(*), intent(in) :: name !< name of the variable
    output_var_index = var_index(self%vars, name, "output%var_index")
  end function output_var_index

  !> \brief Get variable meta data.
  !> \return \ref var meta data definition
  type(var) function output_meta(self, name)
    implicit none
    class(output_dataset) :: self
    character(*), intent(in) :: name !< name of the variable
    output_meta = self%vars(self%var_index(name))%meta()
  end function output_meta

  !> \brief Close the file
  subroutine output_close(self)
    implicit none
    class(output_dataset) :: self
    integer(i4) :: i
    do i = 1_i4, self%nvars
      ! check if variables have buffered data that was not written
      if (self%vars(i)%counter > 0_i4) &
        call warn_message("output%close: unwritten buffered data for variable: ", self%vars(i)%name)
    end do
    call self%nc%close()
    deallocate(self%vars)
    if (allocated(self%scratch%data_sp)) deallocate(self%scratch%data_sp)
    if (allocated(self%scratch%data_dp)) deallocate(self%scratch%data_dp)
    if (allocated(self%scratch%data_i1)) deallocate(self%scratch%data_i1)
    if (allocated(self%scratch%data_i2)) deallocate(self%scratch%data_i2)
    if (allocated(self%scratch%data_i4)) deallocate(self%scratch%data_i4)
    if (allocated(self%scratch%data_i8)) deallocate(self%scratch%data_i8)
    if (allocated(self%layer)) deallocate(self%layer)
    if (allocated(self%layer_vertices)) deallocate(self%layer_vertices)
  end subroutine output_close

  !> \brief Initialize input_dataset
  !> \details Create and initialize the input file handler.
  subroutine input_init(self, path, vars, grid, timestamp, grid_init_var, tol)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: path !< path to the file
    type(grid_t), intent(in), pointer :: grid !< grid definition to check against
    type(var), dimension(:), intent(in) :: vars !< variables of the output file
    !> timestamp location selector in case time axis has no bounds - 0: start, 1: center, 2: end (default)
    integer(i4), intent(in), optional :: timestamp
    !> nc variable name to determine the grid from (by default, grid is assumed to be already initialized)
    character(*), intent(in), optional :: grid_init_var
    real(dp), optional, intent(in) :: tol !< tolerance for checking uniform axis
    type(NcDimension), allocatable :: dims(:)
    type(NcVariable) :: t_var
    integer(i4) :: i
    logical :: y_inc

    self%path = trim(path)
    self%nc = NcDataset(self%path, "r")
    self%grid => grid
    self%nlayers = 0_i4
    if (present(grid_init_var)) call self%grid%from_netcdf(self%nc, grid_init_var, tol=tol)
    self%nvars = size(vars)
    if (self%nvars == 0_i4) &
      call error_message("input_dataset: no variables selected")

    self%positive_up = .false.
    self%has_layer = .false.
    if (allocated(self%layer)) deallocate(self%layer)
    if (allocated(self%layer_vertices)) deallocate(self%layer_vertices)

    allocate(self%vars(self%nvars))
    self%static = .true.
    self%timestep = no_time
    do i = 1_i4, self%nvars
      call self%vars(i)%init(vars(i), self%nc, self%grid)
      if (self%vars(i)%layered .and. .not.self%has_layer) call self%define_layers(self%vars(i))
      if (.not.self%vars(i)%static .and. self%static) then
        self%static = .false.
        dims = self%vars(i)%nc%getDimensions()
        t_var = self%nc%getVariable(trim(dims(size(dims))%getName()))
        call time_stepping(t_var, self%ref_time, self%delta, self%timestep, self%t_values, self%t_bounds, timestamp)
        call read_units(t_var, self%time_units)
        self%start_time = self%ref_time + self%t_bounds(1) * self%delta
        self%times = [(self%ref_time + self%t_values(i) * self%delta, i=1_i4,size(self%t_values))]
        self%delta_sec = self%delta%total_seconds()
        self%ref_ord_sec = int(self%ref_time%date_to_ordinal(), i8) * 86400_i8 + int(self%ref_time%day_second(), i8)
      end if
    end do
    if (allocated(dims)) deallocate(dims)
    dims = self%vars(1)%nc%getDimensions()
    if (self%nc%hasVariable(trim(dims(2)%getName()))) then
      call check_uniform_axis(self%nc%getVariable(trim(dims(2)%getName())), increasing=y_inc, tol=tol)
      self%flip_y = y_inc.neqv.(self%grid%y_direction==bottom_up)
    else
      self%flip_y = .false.
    end if

  end subroutine input_init

  subroutine input_define_layers(self, layer_var)
    implicit none
    class(input_dataset), intent(inout) :: self
    class(input_variable), intent(in) :: layer_var
    character(len=256) :: z_name, bounds_name, pos_attr
    type(NcVariable) :: z_var, zb_var
    character(:), allocatable :: dtype
    real(dp), allocatable :: bounds(:,:)
    type(NcDimension), allocatable :: vdims(:)
    integer(i4) :: nl, i

    if (self%has_layer) return
    if (.not.layer_var%layered) &
      call error_message("input: layered metadata missing for variable: ", layer_var%name)
    nl = layer_var%nlayers
    if (nl <= 0_i4) &
      call error_message("input: layered variable without layers: ", layer_var%name)
    self%nlayers = nl

    vdims = layer_var%nc%getDimensions()
    if (size(vdims) < 3_i4) &
      call error_message("input: layered variable missing z dimension: ", layer_var%name)
    z_name = trim(vdims(3)%getName())
    if (.not.self%nc%hasVariable(z_name)) &
      call error_message("input: layer axis variable not found: ", z_name)

    z_var = self%nc%getVariable(z_name)
    if (.not.is_z_axis(z_var)) &
      call warn_message('input: axis variable missing axis="Z" attribute: ' // trim(z_name))

    call z_var%getData(self%layer)
    if (size(self%layer) /= nl) &
      call error_message("input: layer axis size mismatch: ", z_name)

    if (z_var%hasAttribute("positive")) then
      call z_var%getAttribute("positive", pos_attr)
      self%positive_up = trim(pos_attr) == "up"
    end if

    allocate(self%layer_vertices(nl+1))
    if (z_var%hasAttribute("bounds")) then
      call z_var%getAttribute("bounds", bounds_name)
      zb_var = self%nc%getVariable(trim(bounds_name))
      call zb_var%getData(bounds)
      self%layer_vertices(:nl) = bounds(1_i4,:)
      self%layer_vertices(nl+1_i4) = bounds(2_i4,nl)
      deallocate(bounds)
    else
      ! by default, bounds start at 0 and have endpoints as reference values
      ! TODO: should we warn here?
      self%layer_vertices(1) = 0.0_dp
      self%layer_vertices(2_i4:nl+1_i4) = self%layer
    end if

    self%has_layer = .true.
    if (allocated(vdims)) deallocate(vdims)
  end subroutine input_define_layers

  !> \brief Get variable index in dataset by name.
  integer(i4) function input_var_index(self, name)
    implicit none
    class(input_dataset), intent(in) :: self
    character(*), intent(in) :: name !< name of the variable
    input_var_index = var_index(self%vars, name, "input%var_index")
  end function input_var_index

  ! sp -----

  !> \brief Read an input variable for a single time step
  subroutine input_read_matrix_sp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_id_sp(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_sp

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_matrix_id_sp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny) &
      call error_message(  "input%read_id: matrix data shape mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), "), got: (",  num2str(size(data, &
        dim=1)), ", ", num2str(size(data, dim=2)), ")")
    t_index = 0_i4 ! indicate missing current_time
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_id_sp

  !> \brief Read a layered input variable for a single time step
  subroutine input_read_matrix_layered_sp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_layered_id_sp(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_layered_sp

  !> \brief Read a layered input variable for a single time step by id
  subroutine input_read_matrix_layered_id_sp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny .or.  size(data, dim=3) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layered matrix data shape mismatch for variable ", &
        self%vars(var_id)%name,  ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), ", ", &
        num2str(self%nlayers),  "), got: (", num2str(size(data, dim=1)), ", ", num2str(size(data, dim=2)), ", ", &
        num2str(size(data, dim=3)), ")")
    t_index = 0_i4
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read_layered(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_layered_id_sp

  !> \brief Read an input variable for a single time step
  subroutine input_read_pack_sp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_id_sp(self%var_index(name), data, current_time)
  end subroutine input_read_pack_sp

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_pack_id_sp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    real(sp), allocatable :: data_matrix(:, :)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, kind=i8)))
    allocate(data_matrix(self%grid%nx, self%grid%ny))
    call self%input_read_matrix_id_sp(var_id, data_matrix, current_time)
    call self%grid%pack_into(data_matrix, data)
  end subroutine input_read_pack_id_sp

  !> \brief Read a layered input variable for a single time step as packed array
  subroutine input_read_pack_layered_sp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_layered_id_sp(self%var_index(name), data, current_time)
  end subroutine input_read_pack_layered_sp

  !> \brief Read a layered input variable for a single time step as packed array by id
  subroutine input_read_pack_layered_id_sp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    real(sp), allocatable :: data_matrix(:, :, :)
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_layered_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, 1, kind=i8)))
    if (size(data, 2) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layer count mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%nlayers), ", got: ", num2str(size(data, 2)))
    allocate(data_matrix(self%grid%nx, self%grid%ny, self%nlayers))
    call self%input_read_matrix_layered_id_sp(var_id, data_matrix, current_time)
    do i = 1_i4, self%nlayers
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_pack_layered_id_sp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_matrix_sp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_id_sp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_sp

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_matrix_id_sp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_id_sp(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_id_sp

  !> \brief Read a layered input variable for a given time frame
  subroutine input_read_chunk_matrix_layered_sp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_layered_id_sp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_layered_sp

  !> \brief Read a layered input variable for a given time frame by id
  subroutine input_read_chunk_matrix_layered_id_sp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_layered_id_sp(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_layered_id_sp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_pack_sp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_id_sp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_sp

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_pack_id_sp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    real(sp), dimension(:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_matrix_id_sp(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix, 3, kind=i4)
    allocate(data(self%grid%ncells, nt))
    do i = 1_i4, nt
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_pack_id_sp

  !> \brief Read a layered input variable for a given time frame packed to 2-D
  subroutine input_read_chunk_pack_layered_sp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_layered_id_sp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_layered_sp

  !> \brief Read a layered input variable for a given time frame packed to 2-D by id
  subroutine input_read_chunk_pack_layered_id_sp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    real(sp), dimension(:,:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, j, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_matrix_layered_id_sp(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix,4, kind=i4)
    allocate(data(self%grid%ncells, self%nlayers, nt))
    do i = 1_i4, nt
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_pack_layered_id_sp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_matrix_sp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_id_sp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_sp

  !> \brief Read an input variable chunk by ids by id
  subroutine input_read_chunk_by_ids_matrix_id_sp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_id_sp

  !> \brief Read layered input variable chunk by ids
  subroutine input_read_chunk_by_ids_matrix_layered_sp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_layered_id_sp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_layered_sp

  !> \brief Read layered input variable chunk by ids using id
  subroutine input_read_chunk_by_ids_matrix_layered_id_sp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk_layered(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_layered_id_sp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_pack_sp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_id_sp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_sp

  !> \brief Read an input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_id_sp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    real(sp), dimension(:,:,:), allocatable :: data_matrix
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_id_sp(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, t_size))
    do i = 1_i4, t_size
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_by_ids_pack_id_sp

  !> \brief Read layered input variable chunk by ids packed
  subroutine input_read_chunk_by_ids_pack_layered_sp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_layered_id_sp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_layered_sp

  !> \brief Read layered input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_layered_id_sp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(sp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    real(sp), dimension(:,:,:,:), allocatable :: data_matrix
    integer(i4) :: i, j
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_layered_id_sp(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, self%nlayers, t_size))
    do i = 1_i4, t_size
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_by_ids_pack_layered_id_sp

  ! dp -----

  !> \brief Read an input variable for a single time step
  subroutine input_read_matrix_dp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_id_dp(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_dp

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_matrix_id_dp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny) &
      call error_message(  "input%read_id: matrix data shape mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), "), got: (",  num2str(size(data, &
        dim=1)), ", ", num2str(size(data, dim=2)), ")")
    t_index = 0_i4 ! indicate missing current_time
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_id_dp

  !> \brief Read a layered input variable for a single time step
  subroutine input_read_matrix_layered_dp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_layered_id_dp(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_layered_dp

  !> \brief Read a layered input variable for a single time step by id
  subroutine input_read_matrix_layered_id_dp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny .or.  size(data, dim=3) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layered matrix data shape mismatch for variable ", &
        self%vars(var_id)%name,  ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), ", ", &
        num2str(self%nlayers),  "), got: (", num2str(size(data, dim=1)), ", ", num2str(size(data, dim=2)), ", ", &
        num2str(size(data, dim=3)), ")")
    t_index = 0_i4
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read_layered(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_layered_id_dp

  !> \brief Read an input variable for a single time step
  subroutine input_read_pack_dp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_id_dp(self%var_index(name), data, current_time)
  end subroutine input_read_pack_dp

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_pack_id_dp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    real(dp), allocatable :: data_matrix(:, :)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, kind=i8)))
    allocate(data_matrix(self%grid%nx, self%grid%ny))
    call self%input_read_matrix_id_dp(var_id, data_matrix, current_time)
    call self%grid%pack_into(data_matrix, data)
  end subroutine input_read_pack_id_dp

  !> \brief Read a layered input variable for a single time step as packed array
  subroutine input_read_pack_layered_dp(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_layered_id_dp(self%var_index(name), data, current_time)
  end subroutine input_read_pack_layered_dp

  !> \brief Read a layered input variable for a single time step as packed array by id
  subroutine input_read_pack_layered_id_dp(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    real(dp), allocatable :: data_matrix(:, :, :)
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_layered_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, 1, kind=i8)))
    if (size(data, 2) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layer count mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%nlayers), ", got: ", num2str(size(data, 2)))
    allocate(data_matrix(self%grid%nx, self%grid%ny, self%nlayers))
    call self%input_read_matrix_layered_id_dp(var_id, data_matrix, current_time)
    do i = 1_i4, self%nlayers
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_pack_layered_id_dp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_matrix_dp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_id_dp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_dp

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_matrix_id_dp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_id_dp(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_id_dp

  !> \brief Read a layered input variable for a given time frame
  subroutine input_read_chunk_matrix_layered_dp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_layered_id_dp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_layered_dp

  !> \brief Read a layered input variable for a given time frame by id
  subroutine input_read_chunk_matrix_layered_id_dp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_layered_id_dp(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_layered_id_dp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_pack_dp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_id_dp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_dp

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_pack_id_dp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    real(dp), dimension(:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_matrix_id_dp(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix, 3, kind=i4)
    allocate(data(self%grid%ncells, nt))
    do i = 1_i4, nt
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_pack_id_dp

  !> \brief Read a layered input variable for a given time frame packed to 2-D
  subroutine input_read_chunk_pack_layered_dp(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_layered_id_dp(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_layered_dp

  !> \brief Read a layered input variable for a given time frame packed to 2-D by id
  subroutine input_read_chunk_pack_layered_id_dp(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    real(dp), dimension(:,:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, j, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_matrix_layered_id_dp(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix,4, kind=i4)
    allocate(data(self%grid%ncells, self%nlayers, nt))
    do i = 1_i4, nt
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_pack_layered_id_dp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_matrix_dp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_id_dp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_dp

  !> \brief Read an input variable chunk by ids by id
  subroutine input_read_chunk_by_ids_matrix_id_dp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_id_dp

  !> \brief Read layered input variable chunk by ids
  subroutine input_read_chunk_by_ids_matrix_layered_dp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_layered_id_dp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_layered_dp

  !> \brief Read layered input variable chunk by ids using id
  subroutine input_read_chunk_by_ids_matrix_layered_id_dp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk_layered(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_layered_id_dp

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_pack_dp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_id_dp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_dp

  !> \brief Read an input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_id_dp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    real(dp), dimension(:,:,:), allocatable :: data_matrix
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_id_dp(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, t_size))
    do i = 1_i4, t_size
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_by_ids_pack_id_dp

  !> \brief Read layered input variable chunk by ids packed
  subroutine input_read_chunk_by_ids_pack_layered_dp(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_layered_id_dp(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_layered_dp

  !> \brief Read layered input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_layered_id_dp(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    real(dp), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    real(dp), dimension(:,:,:,:), allocatable :: data_matrix
    integer(i4) :: i, j
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_layered_id_dp(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, self%nlayers, t_size))
    do i = 1_i4, t_size
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_by_ids_pack_layered_id_dp

  ! i1 -----

  !> \brief Read an input variable for a single time step
  subroutine input_read_matrix_i1(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_id_i1(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_i1

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_matrix_id_i1(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny) &
      call error_message(  "input%read_id: matrix data shape mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), "), got: (",  num2str(size(data, &
        dim=1)), ", ", num2str(size(data, dim=2)), ")")
    t_index = 0_i4 ! indicate missing current_time
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_id_i1

  !> \brief Read a layered input variable for a single time step
  subroutine input_read_matrix_layered_i1(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_layered_id_i1(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_layered_i1

  !> \brief Read a layered input variable for a single time step by id
  subroutine input_read_matrix_layered_id_i1(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny .or.  size(data, dim=3) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layered matrix data shape mismatch for variable ", &
        self%vars(var_id)%name,  ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), ", ", &
        num2str(self%nlayers),  "), got: (", num2str(size(data, dim=1)), ", ", num2str(size(data, dim=2)), ", ", &
        num2str(size(data, dim=3)), ")")
    t_index = 0_i4
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read_layered(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_layered_id_i1

  !> \brief Read an input variable for a single time step
  subroutine input_read_pack_i1(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_id_i1(self%var_index(name), data, current_time)
  end subroutine input_read_pack_i1

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_pack_id_i1(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i1), allocatable :: data_matrix(:, :)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, kind=i8)))
    allocate(data_matrix(self%grid%nx, self%grid%ny))
    call self%input_read_matrix_id_i1(var_id, data_matrix, current_time)
    call self%grid%pack_into(data_matrix, data)
  end subroutine input_read_pack_id_i1

  !> \brief Read a layered input variable for a single time step as packed array
  subroutine input_read_pack_layered_i1(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_layered_id_i1(self%var_index(name), data, current_time)
  end subroutine input_read_pack_layered_i1

  !> \brief Read a layered input variable for a single time step as packed array by id
  subroutine input_read_pack_layered_id_i1(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i1), allocatable :: data_matrix(:, :, :)
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_layered_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, 1, kind=i8)))
    if (size(data, 2) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layer count mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%nlayers), ", got: ", num2str(size(data, 2)))
    allocate(data_matrix(self%grid%nx, self%grid%ny, self%nlayers))
    call self%input_read_matrix_layered_id_i1(var_id, data_matrix, current_time)
    do i = 1_i4, self%nlayers
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_pack_layered_id_i1

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_matrix_i1(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_id_i1(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_i1

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_matrix_id_i1(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_id_i1(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_id_i1

  !> \brief Read a layered input variable for a given time frame
  subroutine input_read_chunk_matrix_layered_i1(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_layered_id_i1(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_layered_i1

  !> \brief Read a layered input variable for a given time frame by id
  subroutine input_read_chunk_matrix_layered_id_i1(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_layered_id_i1(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_layered_id_i1

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_pack_i1(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_id_i1(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_i1

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_pack_id_i1(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i1), dimension(:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_matrix_id_i1(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix, 3, kind=i4)
    allocate(data(self%grid%ncells, nt))
    do i = 1_i4, nt
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_pack_id_i1

  !> \brief Read a layered input variable for a given time frame packed to 2-D
  subroutine input_read_chunk_pack_layered_i1(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_layered_id_i1(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_layered_i1

  !> \brief Read a layered input variable for a given time frame packed to 2-D by id
  subroutine input_read_chunk_pack_layered_id_i1(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i1), dimension(:,:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, j, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_matrix_layered_id_i1(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix,4, kind=i4)
    allocate(data(self%grid%ncells, self%nlayers, nt))
    do i = 1_i4, nt
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_pack_layered_id_i1

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_matrix_i1(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_id_i1(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_i1

  !> \brief Read an input variable chunk by ids by id
  subroutine input_read_chunk_by_ids_matrix_id_i1(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_id_i1

  !> \brief Read layered input variable chunk by ids
  subroutine input_read_chunk_by_ids_matrix_layered_i1(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_layered_id_i1(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_layered_i1

  !> \brief Read layered input variable chunk by ids using id
  subroutine input_read_chunk_by_ids_matrix_layered_id_i1(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk_layered(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_layered_id_i1

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_pack_i1(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_id_i1(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_i1

  !> \brief Read an input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_id_i1(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i1), dimension(:,:,:), allocatable :: data_matrix
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_id_i1(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, t_size))
    do i = 1_i4, t_size
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_by_ids_pack_id_i1

  !> \brief Read layered input variable chunk by ids packed
  subroutine input_read_chunk_by_ids_pack_layered_i1(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_layered_id_i1(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_layered_i1

  !> \brief Read layered input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_layered_id_i1(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i1), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i1), dimension(:,:,:,:), allocatable :: data_matrix
    integer(i4) :: i, j
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_layered_id_i1(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, self%nlayers, t_size))
    do i = 1_i4, t_size
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_by_ids_pack_layered_id_i1

  ! i2 -----

  !> \brief Read an input variable for a single time step
  subroutine input_read_matrix_i2(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_id_i2(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_i2

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_matrix_id_i2(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny) &
      call error_message(  "input%read_id: matrix data shape mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), "), got: (",  num2str(size(data, &
        dim=1)), ", ", num2str(size(data, dim=2)), ")")
    t_index = 0_i4 ! indicate missing current_time
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_id_i2

  !> \brief Read a layered input variable for a single time step
  subroutine input_read_matrix_layered_i2(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_layered_id_i2(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_layered_i2

  !> \brief Read a layered input variable for a single time step by id
  subroutine input_read_matrix_layered_id_i2(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny .or.  size(data, dim=3) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layered matrix data shape mismatch for variable ", &
        self%vars(var_id)%name,  ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), ", ", &
        num2str(self%nlayers),  "), got: (", num2str(size(data, dim=1)), ", ", num2str(size(data, dim=2)), ", ", &
        num2str(size(data, dim=3)), ")")
    t_index = 0_i4
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read_layered(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_layered_id_i2

  !> \brief Read an input variable for a single time step
  subroutine input_read_pack_i2(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_id_i2(self%var_index(name), data, current_time)
  end subroutine input_read_pack_i2

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_pack_id_i2(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i2), allocatable :: data_matrix(:, :)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, kind=i8)))
    allocate(data_matrix(self%grid%nx, self%grid%ny))
    call self%input_read_matrix_id_i2(var_id, data_matrix, current_time)
    call self%grid%pack_into(data_matrix, data)
  end subroutine input_read_pack_id_i2

  !> \brief Read a layered input variable for a single time step as packed array
  subroutine input_read_pack_layered_i2(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_layered_id_i2(self%var_index(name), data, current_time)
  end subroutine input_read_pack_layered_i2

  !> \brief Read a layered input variable for a single time step as packed array by id
  subroutine input_read_pack_layered_id_i2(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i2), allocatable :: data_matrix(:, :, :)
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_layered_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, 1, kind=i8)))
    if (size(data, 2) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layer count mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%nlayers), ", got: ", num2str(size(data, 2)))
    allocate(data_matrix(self%grid%nx, self%grid%ny, self%nlayers))
    call self%input_read_matrix_layered_id_i2(var_id, data_matrix, current_time)
    do i = 1_i4, self%nlayers
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_pack_layered_id_i2

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_matrix_i2(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_id_i2(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_i2

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_matrix_id_i2(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_id_i2(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_id_i2

  !> \brief Read a layered input variable for a given time frame
  subroutine input_read_chunk_matrix_layered_i2(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_layered_id_i2(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_layered_i2

  !> \brief Read a layered input variable for a given time frame by id
  subroutine input_read_chunk_matrix_layered_id_i2(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_layered_id_i2(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_layered_id_i2

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_pack_i2(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_id_i2(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_i2

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_pack_id_i2(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i2), dimension(:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_matrix_id_i2(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix, 3, kind=i4)
    allocate(data(self%grid%ncells, nt))
    do i = 1_i4, nt
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_pack_id_i2

  !> \brief Read a layered input variable for a given time frame packed to 2-D
  subroutine input_read_chunk_pack_layered_i2(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_layered_id_i2(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_layered_i2

  !> \brief Read a layered input variable for a given time frame packed to 2-D by id
  subroutine input_read_chunk_pack_layered_id_i2(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i2), dimension(:,:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, j, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_matrix_layered_id_i2(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix,4, kind=i4)
    allocate(data(self%grid%ncells, self%nlayers, nt))
    do i = 1_i4, nt
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_pack_layered_id_i2

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_matrix_i2(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_id_i2(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_i2

  !> \brief Read an input variable chunk by ids by id
  subroutine input_read_chunk_by_ids_matrix_id_i2(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_id_i2

  !> \brief Read layered input variable chunk by ids
  subroutine input_read_chunk_by_ids_matrix_layered_i2(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_layered_id_i2(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_layered_i2

  !> \brief Read layered input variable chunk by ids using id
  subroutine input_read_chunk_by_ids_matrix_layered_id_i2(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk_layered(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_layered_id_i2

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_pack_i2(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_id_i2(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_i2

  !> \brief Read an input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_id_i2(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i2), dimension(:,:,:), allocatable :: data_matrix
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_id_i2(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, t_size))
    do i = 1_i4, t_size
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_by_ids_pack_id_i2

  !> \brief Read layered input variable chunk by ids packed
  subroutine input_read_chunk_by_ids_pack_layered_i2(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_layered_id_i2(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_layered_i2

  !> \brief Read layered input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_layered_id_i2(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i2), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i2), dimension(:,:,:,:), allocatable :: data_matrix
    integer(i4) :: i, j
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_layered_id_i2(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, self%nlayers, t_size))
    do i = 1_i4, t_size
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_by_ids_pack_layered_id_i2

  ! i4 -----

  !> \brief Read an input variable for a single time step
  subroutine input_read_matrix_i4(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_id_i4(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_i4

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_matrix_id_i4(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny) &
      call error_message(  "input%read_id: matrix data shape mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), "), got: (",  num2str(size(data, &
        dim=1)), ", ", num2str(size(data, dim=2)), ")")
    t_index = 0_i4 ! indicate missing current_time
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_id_i4

  !> \brief Read a layered input variable for a single time step
  subroutine input_read_matrix_layered_i4(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_layered_id_i4(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_layered_i4

  !> \brief Read a layered input variable for a single time step by id
  subroutine input_read_matrix_layered_id_i4(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny .or.  size(data, dim=3) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layered matrix data shape mismatch for variable ", &
        self%vars(var_id)%name,  ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), ", ", &
        num2str(self%nlayers),  "), got: (", num2str(size(data, dim=1)), ", ", num2str(size(data, dim=2)), ", ", &
        num2str(size(data, dim=3)), ")")
    t_index = 0_i4
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read_layered(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_layered_id_i4

  !> \brief Read an input variable for a single time step
  subroutine input_read_pack_i4(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_id_i4(self%var_index(name), data, current_time)
  end subroutine input_read_pack_i4

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_pack_id_i4(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4), allocatable :: data_matrix(:, :)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, kind=i8)))
    allocate(data_matrix(self%grid%nx, self%grid%ny))
    call self%input_read_matrix_id_i4(var_id, data_matrix, current_time)
    call self%grid%pack_into(data_matrix, data)
  end subroutine input_read_pack_id_i4

  !> \brief Read a layered input variable for a single time step as packed array
  subroutine input_read_pack_layered_i4(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_layered_id_i4(self%var_index(name), data, current_time)
  end subroutine input_read_pack_layered_i4

  !> \brief Read a layered input variable for a single time step as packed array by id
  subroutine input_read_pack_layered_id_i4(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4), allocatable :: data_matrix(:, :, :)
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_layered_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, 1, kind=i8)))
    if (size(data, 2) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layer count mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%nlayers), ", got: ", num2str(size(data, 2)))
    allocate(data_matrix(self%grid%nx, self%grid%ny, self%nlayers))
    call self%input_read_matrix_layered_id_i4(var_id, data_matrix, current_time)
    do i = 1_i4, self%nlayers
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_pack_layered_id_i4

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_matrix_i4(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_id_i4(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_i4

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_matrix_id_i4(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_id_i4(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_id_i4

  !> \brief Read a layered input variable for a given time frame
  subroutine input_read_chunk_matrix_layered_i4(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_layered_id_i4(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_layered_i4

  !> \brief Read a layered input variable for a given time frame by id
  subroutine input_read_chunk_matrix_layered_id_i4(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_layered_id_i4(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_layered_id_i4

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_pack_i4(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_id_i4(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_i4

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_pack_id_i4(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4), dimension(:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_matrix_id_i4(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix, 3, kind=i4)
    allocate(data(self%grid%ncells, nt))
    do i = 1_i4, nt
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_pack_id_i4

  !> \brief Read a layered input variable for a given time frame packed to 2-D
  subroutine input_read_chunk_pack_layered_i4(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_layered_id_i4(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_layered_i4

  !> \brief Read a layered input variable for a given time frame packed to 2-D by id
  subroutine input_read_chunk_pack_layered_id_i4(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4), dimension(:,:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, j, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_matrix_layered_id_i4(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix,4, kind=i4)
    allocate(data(self%grid%ncells, self%nlayers, nt))
    do i = 1_i4, nt
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_pack_layered_id_i4

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_matrix_i4(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_id_i4(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_i4

  !> \brief Read an input variable chunk by ids by id
  subroutine input_read_chunk_by_ids_matrix_id_i4(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_id_i4

  !> \brief Read layered input variable chunk by ids
  subroutine input_read_chunk_by_ids_matrix_layered_i4(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_layered_id_i4(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_layered_i4

  !> \brief Read layered input variable chunk by ids using id
  subroutine input_read_chunk_by_ids_matrix_layered_id_i4(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk_layered(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_layered_id_i4

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_pack_i4(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_id_i4(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_i4

  !> \brief Read an input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_id_i4(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i4), dimension(:,:,:), allocatable :: data_matrix
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_id_i4(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, t_size))
    do i = 1_i4, t_size
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_by_ids_pack_id_i4

  !> \brief Read layered input variable chunk by ids packed
  subroutine input_read_chunk_by_ids_pack_layered_i4(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_layered_id_i4(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_layered_i4

  !> \brief Read layered input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_layered_id_i4(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i4), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i4), dimension(:,:,:,:), allocatable :: data_matrix
    integer(i4) :: i, j
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_layered_id_i4(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, self%nlayers, t_size))
    do i = 1_i4, t_size
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_by_ids_pack_layered_id_i4

  ! i8 -----

  !> \brief Read an input variable for a single time step
  subroutine input_read_matrix_i8(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_id_i8(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_i8

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_matrix_id_i8(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny) &
      call error_message(  "input%read_id: matrix data shape mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), "), got: (",  num2str(size(data, &
        dim=1)), ", ", num2str(size(data, dim=2)), ")")
    t_index = 0_i4 ! indicate missing current_time
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_id_i8

  !> \brief Read a layered input variable for a single time step
  subroutine input_read_matrix_layered_i8(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_matrix_layered_id_i8(self%var_index(name), data, current_time)
  end subroutine input_read_matrix_layered_i8

  !> \brief Read a layered input variable for a single time step by id
  subroutine input_read_matrix_layered_id_i8(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:, :, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i4) :: t_index
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, dim=1) /= self%grid%nx .or.  size(data, dim=2) /= self%grid%ny .or.  size(data, dim=3) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layered matrix data shape mismatch for variable ", &
        self%vars(var_id)%name,  ". Expected: (", num2str(self%grid%nx), ", ", num2str(self%grid%ny), ", ", &
        num2str(self%nlayers),  "), got: (", num2str(size(data, dim=1)), ", ", num2str(size(data, dim=2)), ", ", &
        num2str(size(data, dim=3)), ")")
    t_index = 0_i4
    if (present(current_time) .and. allocated(self%times)) t_index = self%time_index(current_time)
    call self%vars(var_id)%read_layered(flip_y=self%flip_y, t_index=t_index, data=data)
  end subroutine input_read_matrix_layered_id_i8

  !> \brief Read an input variable for a single time step
  subroutine input_read_pack_i8(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_id_i8(self%var_index(name), data, current_time)
  end subroutine input_read_pack_i8

  !> \brief Read an input variable for a single time step by id
  subroutine input_read_pack_id_i8(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i8), allocatable :: data_matrix(:, :)
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_id: invalid variable id")
    if (size(data, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, kind=i8)))
    allocate(data_matrix(self%grid%nx, self%grid%ny))
    call self%input_read_matrix_id_i8(var_id, data_matrix, current_time)
    call self%grid%pack_into(data_matrix, data)
  end subroutine input_read_pack_id_i8

  !> \brief Read a layered input variable for a single time step as packed array
  subroutine input_read_pack_layered_i8(self, name, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    call self%input_read_pack_layered_id_i8(self%var_index(name), data, current_time)
  end subroutine input_read_pack_layered_i8

  !> \brief Read a layered input variable for a single time step as packed array by id
  subroutine input_read_pack_layered_id_i8(self, var_id, data, current_time)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:, :), intent(out) :: data !< read data
    type(datetime), intent(in), optional :: current_time !< current time step
    integer(i8), allocatable :: data_matrix(:, :, :)
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_layered_id: invalid variable id")
    if (size(data, 1, kind=i8) /= self%grid%ncells) &
      call error_message(  "input%read_layered_id: packed data size mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%grid%ncells), ", got: ", num2str(size(data, 1, kind=i8)))
    if (size(data, 2) /= self%nlayers) &
      call error_message(  "input%read_layered_id: layer count mismatch for variable ", self%vars(var_id)%name, &
        ". Expected: ", num2str(self%nlayers), ", got: ", num2str(size(data, 2)))
    allocate(data_matrix(self%grid%nx, self%grid%ny, self%nlayers))
    call self%input_read_matrix_layered_id_i8(var_id, data_matrix, current_time)
    do i = 1_i4, self%nlayers
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_pack_layered_id_i8

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_matrix_i8(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_id_i8(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_i8

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_matrix_id_i8(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_id_i8(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_id_i8

  !> \brief Read a layered input variable for a given time frame
  subroutine input_read_chunk_matrix_layered_i8(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_matrix_layered_id_i8(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_matrix_layered_i8

  !> \brief Read a layered input variable for a given time frame by id
  subroutine input_read_chunk_matrix_layered_id_i8(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4) :: t_index, t_size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%chunk_times(timeframe_start, timeframe_end, times, t_index, t_size)
    call self%input_read_chunk_by_ids_matrix_layered_id_i8(var_id, data, t_index, t_size)
  end subroutine input_read_chunk_matrix_layered_id_i8

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_pack_i8(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_id_i8(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_i8

  !> \brief Read an input variable for a given time frame by id
  subroutine input_read_chunk_pack_id_i8(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:), allocatable, intent(out) :: data !< read data
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i8), dimension(:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_matrix_id_i8(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix, 3, kind=i4)
    allocate(data(self%grid%ncells, nt))
    do i = 1_i4, nt
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_pack_id_i8

  !> \brief Read a layered input variable for a given time frame packed to 2-D
  subroutine input_read_chunk_pack_layered_i8(self, name, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    call self%input_read_chunk_pack_layered_id_i8(self%var_index(name), data, timeframe_start, timeframe_end, times)
  end subroutine input_read_chunk_pack_layered_i8

  !> \brief Read a layered input variable for a given time frame packed to 2-D by id
  subroutine input_read_chunk_pack_layered_id_i8(self, var_id, data, timeframe_start, timeframe_end, times)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i8), dimension(:,:,:,:), allocatable :: data_matrix !< read data
    integer(i4) :: i, j, nt
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_matrix_layered_id_i8(var_id, data_matrix, timeframe_start, timeframe_end, times)
    nt = size(data_matrix,4, kind=i4)
    allocate(data(self%grid%ncells, self%nlayers, nt))
    do i = 1_i4, nt
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_pack_layered_id_i8

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_matrix_i8(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_id_i8(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_i8

  !> \brief Read an input variable chunk by ids by id
  subroutine input_read_chunk_by_ids_matrix_id_i8(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_id_i8

  !> \brief Read layered input variable chunk by ids
  subroutine input_read_chunk_by_ids_matrix_layered_i8(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_matrix_layered_id_i8(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_matrix_layered_i8

  !> \brief Read layered input variable chunk by ids using id
  subroutine input_read_chunk_by_ids_matrix_layered_id_i8(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:,:,:), allocatable, intent(out) :: data !< read data (nx,ny,layer,time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    if (self%static) &
      call error_message("input%read_chunk_layered: file has no time: ", self%path)
    call self%vars(var_id)%read_chunk_layered(self%flip_y, t_index, t_size, data)
  end subroutine input_read_chunk_by_ids_matrix_layered_id_i8

  !> \brief Read an input variable for a given time frame
  subroutine input_read_chunk_by_ids_pack_i8(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_id_i8(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_i8

  !> \brief Read an input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_id_i8(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:), allocatable, intent(out) :: data !< read data
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i8), dimension(:,:,:), allocatable :: data_matrix
    integer(i4) :: i
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_id_i8(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, t_size))
    do i = 1_i4, t_size
      call self%grid%pack_into(data_matrix(:,:,i), data(:, i))
    end do
  end subroutine input_read_chunk_by_ids_pack_id_i8

  !> \brief Read layered input variable chunk by ids packed
  subroutine input_read_chunk_by_ids_pack_layered_i8(self, name, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    character(*), intent(in) :: name !< name of the variable
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    call self%input_read_chunk_by_ids_pack_layered_id_i8(self%var_index(name), data, t_index, t_size)
  end subroutine input_read_chunk_by_ids_pack_layered_i8

  !> \brief Read layered input variable chunk by ids packed by id
  subroutine input_read_chunk_by_ids_pack_layered_id_i8(self, var_id, data, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    integer(i4), intent(in) :: var_id !< variable index
    integer(i8), dimension(:,:,:), allocatable, intent(out) :: data !< read data (ncells, layer, time)
    integer(i4), intent(in) :: t_index !< start index of time frame
    integer(i4), intent(in) :: t_size !< chunk size
    integer(i8), dimension(:,:,:,:), allocatable :: data_matrix
    integer(i4) :: i, j
    if (var_id < 1_i4 .or. var_id > self%nvars) &
      call error_message("input%read_chunk_layered_id: invalid variable id")
    call self%input_read_chunk_by_ids_matrix_layered_id_i8(var_id, data_matrix, t_index, t_size)
    allocate(data(self%grid%ncells, self%nlayers, t_size))
    do i = 1_i4, t_size
      do j = 1_i4, self%nlayers
        call self%grid%pack_into(data_matrix(:,:,j,i), data(:, j, i))
      end do
    end do
  end subroutine input_read_chunk_by_ids_pack_layered_id_i8

  ! others ---

  !> \brief Get times array for selected chunk time frame
  subroutine input_chunk_times(self, timeframe_start, timeframe_end, times, t_index, t_size)
    implicit none
    class(input_dataset), intent(inout) :: self
    type(datetime), intent(in) :: timeframe_start !< start of time frame (excluding)
    type(datetime), intent(in) :: timeframe_end !< end of time frame (including)
    type(datetime), dimension(:), allocatable, intent(out), optional :: times !< timestamps for the data stack
    integer(i4), intent(out), optional :: t_index !< starting index of time frame
    integer(i4), intent(out), optional :: t_size !< chunk size of time frame
    integer(i4) :: t_start, t_end, t_cnt, t_id
    if (self%static) &
      call error_message("input%chunk_times: file has no time: ", self%path)
    if (timeframe_start < self%times(1)) then
      t_start = 0_i4
    else
      t_start = self%time_index(timeframe_start)
    end if
    if (timeframe_end > self%times(size(self%times))) then
      t_end = size(self%times)
    else
      t_end = self%time_index(timeframe_end)
    end if
    t_cnt = t_end - t_start
    t_id = t_start + 1_i4 ! times array has endpoints as references for time-spans, so we start with the next one
    if (present(t_index)) t_index = t_id
    if (present(t_size)) t_size = t_cnt
    if (present(times)) allocate(times(t_cnt), source=self%times(t_id:t_end))
  end subroutine input_chunk_times

  !> \brief Get time index for interval containing selected time
  integer(i4) function input_time_index(self, current_time)
    implicit none
    class(input_dataset), intent(in) :: self
    type(datetime), intent(in) :: current_time !< current read time
    integer(i8) :: current_delta_sec
    integer(i4) :: t_val, left, right
    if (.not.allocated(self%times)) &
      call error_message("input%time_index: file is static and has no time dimension")
    ! seconds since start date
    current_delta_sec = int(current_time%date_to_ordinal(), i8) * 86400_i8 + int(current_time%day_second(), i8) - self%ref_ord_sec
    ! calculate time value for current time for time units in file
    t_val = int(current_delta_sec / self%delta_sec, i4) ! division with remainder
    if (mod(current_delta_sec, self%delta_sec) > 0_i8) t_val = t_val + 1_i4 ! next step if remaining sub-step time
    ! locate the value in the time values of the file
    left = 1_i4
    right = size(self%t_values)
    if (t_val == self%t_bounds(left)) then
      input_time_index = 0_i4 ! treat start time as special case
      return
    else if ((t_val < self%t_bounds(left)) .or. (t_val > self%t_bounds(right+1_i4))) then
      call error_message("input%time_index: read time (", current_time%str(), ") not covered by file: ", self%path)
    end if
    ! binary search for the correct time index
    do while (left <= right)
      input_time_index = (left + right) / 2_i4
      if (t_val <= self%t_bounds(input_time_index)) then
        right = input_time_index - 1_i4
      else if (t_val > self%t_bounds(input_time_index + 1_i4)) then
        left = input_time_index + 1_i4
      else
        return ! found
      end if
    end do
  end function input_time_index

  !> \brief Return the parsed input time axis.
  type(time_t) function input_time_axis(self) result(axis)
    implicit none
    class(input_dataset), intent(in) :: self
    integer(i4), allocatable :: bounds(:, :)
    integer(i4) :: n_times

    if (self%static .or. .not.allocated(self%t_values)) &
      call error_message("input_dataset%time_axis: input has no time axis")
    if (.not.allocated(self%time_units)) &
      call error_message("input_dataset%time_axis: missing time units")
    n_times = size(self%t_values)
    allocate(bounds(2_i4, n_times))
    bounds(1_i4, :) = self%t_bounds(:n_times)
    bounds(2_i4, :) = self%t_bounds(2_i4:n_times + 1_i4)
    call axis%init_cf(self%t_values, self%time_units, bounds=bounds, timestamp=end_timestamp)
    axis%timestamp = end_timestamp
    axis%timestep = self%timestep
  end function input_time_axis

  !> \brief Get variable meta data.
  !> \return \ref var meta data definition
  type(var) function input_meta(self, name)
    implicit none
    class(input_dataset) :: self
    character(*), intent(in) :: name !< name of the variable
    input_meta = self%vars(self%var_index(name))%meta()
  end function input_meta

  !> \brief Close the file
  subroutine input_close(self)
    implicit none
    class(input_dataset) :: self
    call self%nc%close()
    deallocate(self%vars)
    if (allocated(self%times)) deallocate(self%times)
    if (allocated(self%t_values)) deallocate(self%t_values)
    if (allocated(self%t_bounds)) deallocate(self%t_bounds)
    if (allocated(self%time_units)) deallocate(self%time_units)
    if (allocated(self%layer)) deallocate(self%layer)
    if (allocated(self%layer_vertices)) deallocate(self%layer_vertices)
  end subroutine input_close

end module mo_grid_io
