!> \file mo_netcdf.f90
!> \copybrief mo_netcdf



!> \brief NetCDF Fortran 90 interface wrapper
!> \details A wrapper around the NetCDF Fortran 90 interface.
!> \changelog
!! - David Schaefer, Jun 2015
!!   - written
!! - Matthias Cuntz, Jan 2016
!!   - compiled with PGI Fortran rev 15.9
!!   - no automatic allocation of left-hand-side
!! - Ricardo Torres, Feb 2017
!!   - add derived type NcGroup and NcAttributable. NcAttributable is the base derived type,
!!     NcGroup and NcVariable are extended from it. NcDataset is extended from NcGroup. No more
!!     duplicated routines to set attributes.
!> \authors David Schaefer
!> \date Jun 2015
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_io
module mo_netcdf
  use mo_forces_message, only: error_message

  use mo_kind, only: sp, dp, i1, i2, i4, i8
  use mo_utils, only: ne
  use ieee_arithmetic, only : ieee_is_nan

  use mo_netcdf_wrapper, only : &
    nf90_open              => ncw_open,              &
    nf90_create            => ncw_create,            &
    nf90_close             => ncw_close,             &
    nf90_strerror          => ncw_strerror,          &
    nf90_def_dim           => ncw_def_dim,           &
    nf90_def_dim64         => ncw_def_dim64,         &
    nf90_def_var           => ncw_def_var,           &
    nf90_put_var           => ncw_put_var,           &
    nf90_put_var64         => ncw_put_var64,         &
    nf90_get_var           => ncw_get_var,           &
    nf90_get_var64         => ncw_get_var64,         &
    nf90_put_att           => ncw_put_att,           &
    nf90_get_att           => ncw_get_att,           &
    nf90_inq_attname       => ncw_inq_attname,       &
    nf90_inquire           => ncw_inquire,           &
    nf90_inq_dimid         => ncw_inq_dimid,         &
    nf90_inquire_dimension => ncw_inquire_dimension, &
    nf90_inquire_dimension64 => ncw_inquire_dimension64, &
    nf90_inq_varid         => ncw_inq_varid,         &
    nf90_inq_varids        => ncw_inq_varids,        &
    nf90_inquire_variable  => ncw_inquire_variable,  &
    nf90_inquire_attribute => ncw_inquire_attribute, &
    nf90_inq_ncid          => ncw_inq_ncid,          &
    nf90_inq_grp_parent    => ncw_inq_grp_parent,    &
    nf90_inq_grpname       => ncw_inq_grpname,       &
    nf90_def_grp           => ncw_def_grp,           &
    nf90_rename_dim        => ncw_rename_dim,        &
    nf90_rename_var        => ncw_rename_var,        &
    nf90_rename_att        => ncw_rename_att,        &
    nf90_sync              => ncw_sync,              &
    nf90_set_fill          => ncw_set_fill,          &
    NF90_NETCDF4           => NCW_NETCDF4,           &
    NF90_WRITE             => NCW_WRITE,             &
    NF90_NOWRITE           => NCW_NOWRITE,           &
    NF90_BYTE              => NCW_BYTE,              &
    NF90_SHORT             => NCW_SHORT,             &
    NF90_INT               => NCW_INT,               &
    NF90_INT64             => NCW_INT64,             &
    NF90_FLOAT             => NCW_FLOAT,             &
    NF90_DOUBLE            => NCW_DOUBLE,            &
    NF90_CHAR              => NCW_CHAR,              &
    NF90_FILL_BYTE         => NCW_FILL_BYTE,         &
    NF90_FILL_SHORT        => NCW_FILL_SHORT,        &
    NF90_FILL_INT          => NCW_FILL_INT,          &
    NF90_FILL_FLOAT        => NCW_FILL_FLOAT,        &
    NF90_FILL_DOUBLE       => NCW_FILL_DOUBLE,       &
    NF90_NOERR             => NCW_NOERR,             &
    NF90_FILL              => NCW_FILL,              &
    NF90_NOFILL            => NCW_NOFILL,            &
    NF90_UNLIMITED         => NCW_UNLIMITED,         &
    NF90_GLOBAL            => NCW_GLOBAL,            &
    NF90_SHARE             => NCW_SHARE,             &
    NF90_HDF5              => NCW_HDF5,              &
    NF90_64BIT_OFFSET      => NCW_64BIT_OFFSET,      &
    NF90_CLASSIC_MODEL     => NCW_CLASSIC_MODEL

  implicit none
  private :: error_message ! Diagnostic imports are implementation details

  ! --------------------------------------------------------------------------------------
  character(10), parameter :: CF_FILL_VALUE = '_FillValue' !< CF fill value
  character(11), parameter :: CF_VALID_RANGE = 'valid_range' !< CF valid range
  character(9), parameter :: CF_VALID_MIN = 'valid_min' !< CF valid min
  character(9), parameter :: CF_VALID_MAX = 'valid_max' !< CF valid max
  integer(i4), parameter :: CF_USE_FILL_VALUE = 1_i4 !< CF use fill value
  integer(i4), parameter :: CF_USE_VALID_MIN = 2_i4 !< CF use valid min
  integer(i4), parameter :: CF_USE_VALID_MAX = 3_i4 !< CF use valid max
  integer(i4), parameter :: CF_USE_VALID_RANGE = 4_i4 !< CF use valid range
  integer(i4), parameter :: CF_USE_NAN = 5_i4 !< CF use nan

  !> \brief NetCDF base class
  type, abstract :: NcBase

    integer(i4) :: id !< object id

  contains

    procedure(getNameInterface), deferred :: getName !< object name
    procedure(getParentInterface), deferred :: getParent !< object parent

  end type NcBase

  !> \brief NetCDF attributable class
  type, abstract, extends(NcBase) :: NcAttributable

  contains

    procedure, public :: hasAttribute !< object has attribute
    procedure, public :: renameAttribute !< rename attribute
    procedure, private :: getAttributableIds
    !> \brief List up to 100 attributes of this group or variable in NetCDF order.
    procedure, public :: getAttributeNames
    procedure, public :: getAttributeDtype !< get attribute data type
    procedure, public :: getAttributeLength !< get attribute length

    procedure, private :: setAttribute_0d_sp
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_sp
    procedure, private :: getAttribute_0d_sp
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_sp
    procedure, private :: setAttribute_1d_sp
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_1d_sp
    procedure, private :: getAttribute_1d_sp
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_1d_sp
    procedure, private :: setAttribute_0d_dp
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_dp
    procedure, private :: getAttribute_0d_dp
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_dp
    procedure, private :: setAttribute_1d_dp
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_1d_dp
    procedure, private :: getAttribute_1d_dp
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_1d_dp
    procedure, private :: setAttribute_0d_i1
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_i1
    procedure, private :: getAttribute_0d_i1
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_i1
    procedure, private :: setAttribute_1d_i1
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_1d_i1
    procedure, private :: getAttribute_1d_i1
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_1d_i1
    procedure, private :: setAttribute_0d_i2
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_i2
    procedure, private :: getAttribute_0d_i2
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_i2
    procedure, private :: setAttribute_1d_i2
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_1d_i2
    procedure, private :: getAttribute_1d_i2
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_1d_i2
    procedure, private :: setAttribute_0d_i4
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_i4
    procedure, private :: getAttribute_0d_i4
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_i4
    procedure, private :: setAttribute_1d_i4
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_1d_i4
    procedure, private :: getAttribute_1d_i4
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_1d_i4
    procedure, private :: setAttribute_0d_i8
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_i8
    procedure, private :: getAttribute_0d_i8
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_i8
    procedure, private :: setAttribute_1d_i8
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_1d_i8
    procedure, private :: getAttribute_1d_i8
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_1d_i8
    procedure, private :: setAttribute_0d_char
    !> \brief Write a named scalar or array attribute.
    generic, public :: setAttribute => setAttribute_0d_char
    procedure, private :: getAttribute_0d_char
    !> \brief Read a named attribute into the requested kind and rank.
    generic, public :: getAttribute => getAttribute_0d_char

  end type NcAttributable

  ! --------------------------------------------------------------------------------------

  !> \brief NetCDF Group class
  type, extends(NcAttributable) :: NcGroup

  contains

    ! getter
    procedure, private :: getVariableIds
    procedure, public :: getVariables !< get variables
    procedure, public :: getUnlimitedDimension !< get unlimited dimension
    procedure, public :: getNoVariables !< get number of variables

    procedure, private :: getDimensionByName
    procedure, private :: getDimensionById

    procedure, public :: getParent => getGroupParent !< get parent
    procedure, public :: getName => getGroupName !< get name
    procedure, public :: getGroup => getGroupByName !< get group by name
    procedure, public :: getVariable => getVariableByName !< get variable by name
    !> \brief Return a dimension by name or numeric ID.
    generic, public :: getDimension => &
            getDimensionById, &
            getDimensionByName

    ! checker
    procedure, public :: hasVariable !< has variable
    procedure, public :: hasDimension !< has dimension
    procedure, public :: hasGroup !< has group
    procedure, public :: isUnlimited => isDatasetUnlimited !< is unlimited

    ! setter
    procedure, public  :: setGroup !< set group
    procedure, public  :: setDimension !< set dimension
    procedure, public  :: setDimension64 !< set dimension with 64-bit size
    procedure, public  :: setCoordinate !< set coordinate
    procedure, private :: set_scrip_dimension
    procedure, private :: set_1d_coordinate_variable
    procedure, private :: setVariableWithTypes
    procedure, private :: setVariableWithNames
    procedure, private :: setVariableWithIds

    !> \brief Define a variable using dimension names, dimension objects, or numeric IDs.
    generic, public :: setVariable => &
            setVariableWithNames, &
            setVariableWithTypes, &
            setVariableWithIds

  end type NcGroup

  !> \brief Create a group handle for an existing NetCDF group ID.
  interface NcGroup
    procedure newNcGroup
  end interface NcGroup

  ! --------------------------------------------------------------------------------------

  !> \brief NetCDF Dataset class
  type, extends(NcGroup) :: NcDataset

    character(256) :: fname !< Filename of the opened dataset
    character(1) :: mode  !< File open mode

  contains

    procedure, public :: sync !< sync dataset
    procedure, public :: setFill !< set dataset fill mode
    procedure, public :: close !< close dataset

  end type NcDataset

  !> \brief Open or create a NetCDF dataset using the requested file mode.
  interface NcDataset
    procedure newNcDataset
  end interface NcDataset

  ! --------------------------------------------------------------------------------------

  !> \brief NetCDF Dimension class
  type, extends(NcBase) :: NcDimension

    type(NcGroup) :: parent  !< The dimension's parent
  contains
    procedure, public :: renameDimension !< rename dimension
    procedure, public :: getParent => getDimensionParent !< get parent
    procedure, public :: getName => getDimensionName !< get name
    procedure, public :: getLength => getDimensionLength !< get length
    procedure, public :: getLength64 => getDimensionLength64 !< get 64-bit length
    procedure, public :: isUnlimited => isUnlimitedDimension !< is unlimited
  end type NcDimension

  !> \brief Create a dimension handle given its ID and parent group.
  interface NcDimension
    procedure newNcDimension
  end interface NcDimension
  ! --------------------------------------------------------------------------------------

  !> \brief NetCDF Variable class
  type, extends(NcAttributable) :: NcVariable
    type(NcGroup) :: parent   !< The variables's parent

  contains

    procedure, public :: renameVariable !< rename
    procedure, public :: getParent => getVariableParent !< get parent
    procedure, public :: getName => getVariableName !< get name
    procedure, private :: getSlicingShape
    procedure, private :: getSlicingShape64

    !> \name Data, slicing, and fill values
    !! @{

    procedure, private :: setData_0d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_0d_sp
    procedure, private :: getData_0d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_0d_sp
    procedure, private :: readInto_0d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_0d_sp
    procedure, private :: setData64_0d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_0d_sp
    procedure, private :: getData64_0d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_0d_sp
    procedure, private :: readInto64_0d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_0d_sp
    procedure, private :: setData_1d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_1d_sp
    procedure, private :: getData_1d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_1d_sp
    procedure, private :: readInto_1d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_1d_sp
    procedure, private :: setData64_1d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_1d_sp
    procedure, private :: getData64_1d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_1d_sp
    procedure, private :: readInto64_1d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_1d_sp
    procedure, private :: setData_2d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_2d_sp
    procedure, private :: getData_2d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_2d_sp
    procedure, private :: readInto_2d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_2d_sp
    procedure, private :: setData64_2d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_2d_sp
    procedure, private :: getData64_2d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_2d_sp
    procedure, private :: readInto64_2d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_2d_sp
    procedure, private :: setData_3d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_3d_sp
    procedure, private :: getData_3d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_3d_sp
    procedure, private :: readInto_3d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_3d_sp
    procedure, private :: setData64_3d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_3d_sp
    procedure, private :: getData64_3d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_3d_sp
    procedure, private :: readInto64_3d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_3d_sp
    procedure, private :: setData_4d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_4d_sp
    procedure, private :: getData_4d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_4d_sp
    procedure, private :: readInto_4d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_4d_sp
    procedure, private :: setData64_4d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_4d_sp
    procedure, private :: getData64_4d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_4d_sp
    procedure, private :: readInto64_4d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_4d_sp
    procedure, private :: setData_5d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_5d_sp
    procedure, private :: getData_5d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_5d_sp
    procedure, private :: readInto_5d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_5d_sp
    procedure, private :: setData64_5d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_5d_sp
    procedure, private :: getData64_5d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_5d_sp
    procedure, private :: readInto64_5d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_5d_sp
    procedure, private :: setData_6d_sp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_6d_sp
    procedure, private :: getData_6d_sp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_6d_sp
    procedure, private :: readInto_6d_sp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_6d_sp
    procedure, private :: setData64_6d_sp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_6d_sp
    procedure, private :: getData64_6d_sp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_6d_sp
    procedure, private :: readInto64_6d_sp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_6d_sp
    procedure, private :: getCFAttributes_sp
    !> \brief Read CF validity limits and fill or missing values for the requested kind.
    generic, public :: getCFAttributes => getCFAttributes_sp
    procedure, private :: setVariableFillValue_sp
    !> \brief Set the fill value when the variable has no explicit fill value.
    generic, public :: setFillValue => setVariableFillValue_sp
    procedure, private :: getVariableFillValue_sp
    !> \brief Read the fill value for the requested kind.
    generic, public :: getFillValue => getVariableFillValue_sp
    procedure, private :: setData_0d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_0d_dp
    procedure, private :: getData_0d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_0d_dp
    procedure, private :: readInto_0d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_0d_dp
    procedure, private :: setData64_0d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_0d_dp
    procedure, private :: getData64_0d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_0d_dp
    procedure, private :: readInto64_0d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_0d_dp
    procedure, private :: setData_1d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_1d_dp
    procedure, private :: getData_1d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_1d_dp
    procedure, private :: readInto_1d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_1d_dp
    procedure, private :: setData64_1d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_1d_dp
    procedure, private :: getData64_1d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_1d_dp
    procedure, private :: readInto64_1d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_1d_dp
    procedure, private :: setData_2d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_2d_dp
    procedure, private :: getData_2d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_2d_dp
    procedure, private :: readInto_2d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_2d_dp
    procedure, private :: setData64_2d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_2d_dp
    procedure, private :: getData64_2d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_2d_dp
    procedure, private :: readInto64_2d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_2d_dp
    procedure, private :: setData_3d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_3d_dp
    procedure, private :: getData_3d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_3d_dp
    procedure, private :: readInto_3d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_3d_dp
    procedure, private :: setData64_3d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_3d_dp
    procedure, private :: getData64_3d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_3d_dp
    procedure, private :: readInto64_3d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_3d_dp
    procedure, private :: setData_4d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_4d_dp
    procedure, private :: getData_4d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_4d_dp
    procedure, private :: readInto_4d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_4d_dp
    procedure, private :: setData64_4d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_4d_dp
    procedure, private :: getData64_4d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_4d_dp
    procedure, private :: readInto64_4d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_4d_dp
    procedure, private :: setData_5d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_5d_dp
    procedure, private :: getData_5d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_5d_dp
    procedure, private :: readInto_5d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_5d_dp
    procedure, private :: setData64_5d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_5d_dp
    procedure, private :: getData64_5d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_5d_dp
    procedure, private :: readInto64_5d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_5d_dp
    procedure, private :: setData_6d_dp
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_6d_dp
    procedure, private :: getData_6d_dp
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_6d_dp
    procedure, private :: readInto_6d_dp
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_6d_dp
    procedure, private :: setData64_6d_dp
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_6d_dp
    procedure, private :: getData64_6d_dp
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_6d_dp
    procedure, private :: readInto64_6d_dp
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_6d_dp
    procedure, private :: getCFAttributes_dp
    !> \brief Read CF validity limits and fill or missing values for the requested kind.
    generic, public :: getCFAttributes => getCFAttributes_dp
    procedure, private :: setVariableFillValue_dp
    !> \brief Set the fill value when the variable has no explicit fill value.
    generic, public :: setFillValue => setVariableFillValue_dp
    procedure, private :: getVariableFillValue_dp
    !> \brief Read the fill value for the requested kind.
    generic, public :: getFillValue => getVariableFillValue_dp
    procedure, private :: setData_0d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_0d_i1
    procedure, private :: getData_0d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_0d_i1
    procedure, private :: readInto_0d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_0d_i1
    procedure, private :: setData64_0d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_0d_i1
    procedure, private :: getData64_0d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_0d_i1
    procedure, private :: readInto64_0d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_0d_i1
    procedure, private :: setData_1d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_1d_i1
    procedure, private :: getData_1d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_1d_i1
    procedure, private :: readInto_1d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_1d_i1
    procedure, private :: setData64_1d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_1d_i1
    procedure, private :: getData64_1d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_1d_i1
    procedure, private :: readInto64_1d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_1d_i1
    procedure, private :: setData_2d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_2d_i1
    procedure, private :: getData_2d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_2d_i1
    procedure, private :: readInto_2d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_2d_i1
    procedure, private :: setData64_2d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_2d_i1
    procedure, private :: getData64_2d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_2d_i1
    procedure, private :: readInto64_2d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_2d_i1
    procedure, private :: setData_3d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_3d_i1
    procedure, private :: getData_3d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_3d_i1
    procedure, private :: readInto_3d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_3d_i1
    procedure, private :: setData64_3d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_3d_i1
    procedure, private :: getData64_3d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_3d_i1
    procedure, private :: readInto64_3d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_3d_i1
    procedure, private :: setData_4d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_4d_i1
    procedure, private :: getData_4d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_4d_i1
    procedure, private :: readInto_4d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_4d_i1
    procedure, private :: setData64_4d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_4d_i1
    procedure, private :: getData64_4d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_4d_i1
    procedure, private :: readInto64_4d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_4d_i1
    procedure, private :: setData_5d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_5d_i1
    procedure, private :: getData_5d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_5d_i1
    procedure, private :: readInto_5d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_5d_i1
    procedure, private :: setData64_5d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_5d_i1
    procedure, private :: getData64_5d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_5d_i1
    procedure, private :: readInto64_5d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_5d_i1
    procedure, private :: setData_6d_i1
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_6d_i1
    procedure, private :: getData_6d_i1
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_6d_i1
    procedure, private :: readInto_6d_i1
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_6d_i1
    procedure, private :: setData64_6d_i1
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_6d_i1
    procedure, private :: getData64_6d_i1
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_6d_i1
    procedure, private :: readInto64_6d_i1
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_6d_i1
    procedure, private :: getCFAttributes_i1
    !> \brief Read CF validity limits and fill or missing values for the requested kind.
    generic, public :: getCFAttributes => getCFAttributes_i1
    procedure, private :: setVariableFillValue_i1
    !> \brief Set the fill value when the variable has no explicit fill value.
    generic, public :: setFillValue => setVariableFillValue_i1
    procedure, private :: getVariableFillValue_i1
    !> \brief Read the fill value for the requested kind.
    generic, public :: getFillValue => getVariableFillValue_i1
    procedure, private :: setData_0d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_0d_i2
    procedure, private :: getData_0d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_0d_i2
    procedure, private :: readInto_0d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_0d_i2
    procedure, private :: setData64_0d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_0d_i2
    procedure, private :: getData64_0d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_0d_i2
    procedure, private :: readInto64_0d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_0d_i2
    procedure, private :: setData_1d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_1d_i2
    procedure, private :: getData_1d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_1d_i2
    procedure, private :: readInto_1d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_1d_i2
    procedure, private :: setData64_1d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_1d_i2
    procedure, private :: getData64_1d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_1d_i2
    procedure, private :: readInto64_1d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_1d_i2
    procedure, private :: setData_2d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_2d_i2
    procedure, private :: getData_2d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_2d_i2
    procedure, private :: readInto_2d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_2d_i2
    procedure, private :: setData64_2d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_2d_i2
    procedure, private :: getData64_2d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_2d_i2
    procedure, private :: readInto64_2d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_2d_i2
    procedure, private :: setData_3d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_3d_i2
    procedure, private :: getData_3d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_3d_i2
    procedure, private :: readInto_3d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_3d_i2
    procedure, private :: setData64_3d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_3d_i2
    procedure, private :: getData64_3d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_3d_i2
    procedure, private :: readInto64_3d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_3d_i2
    procedure, private :: setData_4d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_4d_i2
    procedure, private :: getData_4d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_4d_i2
    procedure, private :: readInto_4d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_4d_i2
    procedure, private :: setData64_4d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_4d_i2
    procedure, private :: getData64_4d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_4d_i2
    procedure, private :: readInto64_4d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_4d_i2
    procedure, private :: setData_5d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_5d_i2
    procedure, private :: getData_5d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_5d_i2
    procedure, private :: readInto_5d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_5d_i2
    procedure, private :: setData64_5d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_5d_i2
    procedure, private :: getData64_5d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_5d_i2
    procedure, private :: readInto64_5d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_5d_i2
    procedure, private :: setData_6d_i2
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_6d_i2
    procedure, private :: getData_6d_i2
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_6d_i2
    procedure, private :: readInto_6d_i2
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_6d_i2
    procedure, private :: setData64_6d_i2
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_6d_i2
    procedure, private :: getData64_6d_i2
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_6d_i2
    procedure, private :: readInto64_6d_i2
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_6d_i2
    procedure, private :: getCFAttributes_i2
    !> \brief Read CF validity limits and fill or missing values for the requested kind.
    generic, public :: getCFAttributes => getCFAttributes_i2
    procedure, private :: setVariableFillValue_i2
    !> \brief Set the fill value when the variable has no explicit fill value.
    generic, public :: setFillValue => setVariableFillValue_i2
    procedure, private :: getVariableFillValue_i2
    !> \brief Read the fill value for the requested kind.
    generic, public :: getFillValue => getVariableFillValue_i2
    procedure, private :: setData_0d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_0d_i4
    procedure, private :: getData_0d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_0d_i4
    procedure, private :: readInto_0d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_0d_i4
    procedure, private :: setData64_0d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_0d_i4
    procedure, private :: getData64_0d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_0d_i4
    procedure, private :: readInto64_0d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_0d_i4
    procedure, private :: setData_1d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_1d_i4
    procedure, private :: getData_1d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_1d_i4
    procedure, private :: readInto_1d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_1d_i4
    procedure, private :: setData64_1d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_1d_i4
    procedure, private :: getData64_1d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_1d_i4
    procedure, private :: readInto64_1d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_1d_i4
    procedure, private :: setData_2d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_2d_i4
    procedure, private :: getData_2d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_2d_i4
    procedure, private :: readInto_2d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_2d_i4
    procedure, private :: setData64_2d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_2d_i4
    procedure, private :: getData64_2d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_2d_i4
    procedure, private :: readInto64_2d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_2d_i4
    procedure, private :: setData_3d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_3d_i4
    procedure, private :: getData_3d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_3d_i4
    procedure, private :: readInto_3d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_3d_i4
    procedure, private :: setData64_3d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_3d_i4
    procedure, private :: getData64_3d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_3d_i4
    procedure, private :: readInto64_3d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_3d_i4
    procedure, private :: setData_4d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_4d_i4
    procedure, private :: getData_4d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_4d_i4
    procedure, private :: readInto_4d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_4d_i4
    procedure, private :: setData64_4d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_4d_i4
    procedure, private :: getData64_4d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_4d_i4
    procedure, private :: readInto64_4d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_4d_i4
    procedure, private :: setData_5d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_5d_i4
    procedure, private :: getData_5d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_5d_i4
    procedure, private :: readInto_5d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_5d_i4
    procedure, private :: setData64_5d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_5d_i4
    procedure, private :: getData64_5d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_5d_i4
    procedure, private :: readInto64_5d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_5d_i4
    procedure, private :: setData_6d_i4
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_6d_i4
    procedure, private :: getData_6d_i4
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_6d_i4
    procedure, private :: readInto_6d_i4
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_6d_i4
    procedure, private :: setData64_6d_i4
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_6d_i4
    procedure, private :: getData64_6d_i4
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_6d_i4
    procedure, private :: readInto64_6d_i4
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_6d_i4
    procedure, private :: getCFAttributes_i4
    !> \brief Read CF validity limits and fill or missing values for the requested kind.
    generic, public :: getCFAttributes => getCFAttributes_i4
    procedure, private :: setVariableFillValue_i4
    !> \brief Set the fill value when the variable has no explicit fill value.
    generic, public :: setFillValue => setVariableFillValue_i4
    procedure, private :: getVariableFillValue_i4
    !> \brief Read the fill value for the requested kind.
    generic, public :: getFillValue => getVariableFillValue_i4
    procedure, private :: setData_0d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_0d_i8
    procedure, private :: getData_0d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_0d_i8
    procedure, private :: readInto_0d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_0d_i8
    procedure, private :: setData64_0d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_0d_i8
    procedure, private :: getData64_0d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_0d_i8
    procedure, private :: readInto64_0d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_0d_i8
    procedure, private :: setData_1d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_1d_i8
    procedure, private :: getData_1d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_1d_i8
    procedure, private :: readInto_1d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_1d_i8
    procedure, private :: setData64_1d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_1d_i8
    procedure, private :: getData64_1d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_1d_i8
    procedure, private :: readInto64_1d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_1d_i8
    procedure, private :: setData_2d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_2d_i8
    procedure, private :: getData_2d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_2d_i8
    procedure, private :: readInto_2d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_2d_i8
    procedure, private :: setData64_2d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_2d_i8
    procedure, private :: getData64_2d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_2d_i8
    procedure, private :: readInto64_2d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_2d_i8
    procedure, private :: setData_3d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_3d_i8
    procedure, private :: getData_3d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_3d_i8
    procedure, private :: readInto_3d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_3d_i8
    procedure, private :: setData64_3d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_3d_i8
    procedure, private :: getData64_3d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_3d_i8
    procedure, private :: readInto64_3d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_3d_i8
    procedure, private :: setData_4d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_4d_i8
    procedure, private :: getData_4d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_4d_i8
    procedure, private :: readInto_4d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_4d_i8
    procedure, private :: setData64_4d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_4d_i8
    procedure, private :: getData64_4d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_4d_i8
    procedure, private :: readInto64_4d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_4d_i8
    procedure, private :: setData_5d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_5d_i8
    procedure, private :: getData_5d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_5d_i8
    procedure, private :: readInto_5d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_5d_i8
    procedure, private :: setData64_5d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_5d_i8
    procedure, private :: getData64_5d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_5d_i8
    procedure, private :: readInto64_5d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_5d_i8
    procedure, private :: setData_6d_i8
    !> \brief Write a scalar or array to the variable, with an optional slice.
    generic, public :: setData => setData_6d_i8
    procedure, private :: getData_6d_i8
    !> \brief Read a scalar or allocate an array for the selected variable data.
    generic, public :: getData => getData_6d_i8
    procedure, private :: readInto_6d_i8
    !> \brief Read variable data into caller-provided storage.
    generic, public :: readInto => readInto_6d_i8
    procedure, private :: setData64_6d_i8
    !> \brief Write variable data with 64-bit slicing arguments.
    generic, public :: setData64 => setData64_6d_i8
    procedure, private :: getData64_6d_i8
    !> \brief Read variable data with 64-bit slicing arguments.
    generic, public :: getData64 => getData64_6d_i8
    procedure, private :: readInto64_6d_i8
    !> \brief Read into caller-provided storage with 64-bit slicing arguments.
    generic, public :: readInto64 => readInto64_6d_i8
    procedure, private :: getCFAttributes_i8
    !> \brief Read CF validity limits and fill or missing values for the requested kind.
    generic, public :: getCFAttributes => getCFAttributes_i8
    procedure, private :: setVariableFillValue_i8
    !> \brief Set the fill value when the variable has no explicit fill value.
    generic, public :: setFillValue => setVariableFillValue_i8
    procedure, private :: getVariableFillValue_i8
    !> \brief Read the fill value for the requested kind.
    generic, public :: getFillValue => getVariableFillValue_i8
    !> @}

    !> \name Dimensions, shape, and data type
    !! @{

    procedure, public :: getNoDimensions !< get number of dimensions

    procedure, public :: getDimensions => getVariableDimensions !< get dimensions

    procedure, public :: getRank => getVariableRank !< get rank

    procedure, public :: getShape => getVariableShape !< get shape
    procedure, public :: getShape64 => getVariableShape64 !< get 64-bit shape

    procedure, public :: getDtype => getVariableDtype !< get data type

    procedure, public :: isUnlimited => isUnlimitedVariable !< is unlimited
    !> @}

  end type NcVariable

  !> \brief Create a variable handle given its ID and parent group.
  interface NcVariable
    procedure newNcVariable
  end interface NcVariable
  ! --------------------------------------------------------------------------------------

  ! abstract interfaces
  interface
    !> \brief Return the name of a NetCDF object.
    function getNameInterface(self)
      import NcBase
      class(NcBase), intent(in) :: self
      character(len = 256) :: getNameInterface
    end function getNameInterface

    !> \brief Return the group associated with the object's parent handle.
    function getParentInterface(self)
      import NcBase, NcGroup
      class(NcBase), intent(in) :: self
      type(NcGroup) :: getParentInterface
    end function getParentInterface
  end interface

  !> \brief NetCDF comparison operator
  interface operator (==)
    procedure equalNcBases
  end interface operator (==)

contains

  !> \brief Create a NetCDF file or open an existing file.
  !! An opened dataset must be closed after use. NetCDF errors are reported through the FORCES error handler.
  function newNcDataset(fname, fmode, cmode) result(out)
    character(*), intent(in) :: fname !< Path of the NetCDF file.
    character(1), intent(in) :: fmode !< File access mode. Use 'w' to create, 'r' to read, or 'a' to open for writing.
    character(*), intent(inout), optional :: cmode !< File creation format for mode 'w'. Defaults to NETCDF4.
    integer(i4) :: status
    type(NcDataset) :: out

    select case(fmode)
    case("w")
      status = nf90_create(trim(fname), getCreationMode(cmode), out%id)
    case("r")
      status = nf90_open(trim(fname), NF90_NOWRITE, out%id)
    case("a")
      status = nf90_open(trim(fname), NF90_WRITE, out%id)
    case default
      call error_message("Mode argument must be in 'w','r','a' ! ")
    end select
    call check(status, "Failed to open file: " // fname)

    out%fname = fname
    out%mode = fmode
  end function newNcDataset

  !> \brief Construct a variable handle from an existing ID and group.
  function newNcVariable(id, parent) result(out)
    integer(i4), intent(in) :: id !< NetCDF ID of the existing object.
    type(NcGroup), intent(in) :: parent !< Group whose variable ID is supplied.
    type(NcVariable) :: out

    out%id = id
    out%parent = parent
  end function newNcVariable

  !> \brief Construct a dimension handle from an existing ID and group.
  function newNcDimension(id, parent) result(out)
    integer(i4), intent(in) :: id !< NetCDF ID of the existing object.
    type(NcGroup), intent(in) :: parent !< Group from which the dimension can be accessed.
    type(NcDimension) :: out

    out%id = id
    out%parent = parent
  end function newNcDimension

  !> \brief Construct a group handle from an existing NetCDF group ID.
  function newNcGroup(id) result(out)
    integer(i4), intent(in) :: id !< NetCDF ID of the existing object.
    type(NcGroup) :: out

    out%id = id
  end function newNcGroup

  !> \brief Synchronize the dataset with the file on disk.
  subroutine sync(self)
    class(NcDataset) :: self

    call check(nf90_sync(self%id), "Failed to sync file: " // self%fname)
  end subroutine sync

  !> \brief Set the dataset's NetCDF fill mode.
  subroutine setFill(self, fillmode, old_mode)
    class(NcDataset) :: self
    integer(i4), intent(in) :: fillmode !< Requested NetCDF fill-mode constant.
    integer(i4), intent(out), optional :: old_mode !< Previous fill mode, if requested.
    if (present(old_mode)) then
      call check(nf90_set_fill(self%id, fillmode, old_mode), "Failed to set fill mode for file: " // self%fname)
    else
      call check(nf90_set_fill(self%id, fillmode), "Failed to set fill mode for file: " // self%fname)
    end if
  end subroutine setFill

  !> \brief Close the dataset and release its NetCDF handle.
  subroutine close(self)
    class(NcDataset) :: self

    call check(nf90_close(self%id), "Failed to close file: " // self%fname)
  end subroutine close

  !> \brief Create a named child group and return its handle.
  function setGroup(self, name)
    class(NcGroup), intent(inout) :: self
    character(*), intent(in) :: name !< Name of the child group to create.
    integer(i4) :: id
    type(NcGroup) :: setGroup

    call check(nf90_def_grp(self%id, name, id), "Failed to create new group: " // name)
    setGroup = NcGroup(id)
  end function setGroup

  !> \brief Return the parent of a non-root group.
  function getGroupParent(self)
    class(NcGroup), intent(in) :: self
    integer(i4) :: id
    type(NcGroup) :: getGroupParent

    call check(nf90_inq_grp_parent(self%id, id), "Failed to get parent group of: " // self%getName())
    getGroupParent = NcGroup(id)
  end function getGroupParent

  !> \brief Return the name of the group.
  function getGroupName(self)
    class(NcGroup), intent(in) :: self
    character(256) :: getGroupName

    call check(nf90_inq_grpname(self%id, getGroupName), "Failed to inquire group name")
  end function getGroupName

  !> \brief Return the number of variables in the group.
  function getNoVariables(self)
    class(NcGroup), intent(in) :: self
    integer(i4) :: getNoVariables

    call check(nf90_inquire(self%id, nvariables = getNoVariables), "Failed inquire number of variables")
  end function getNoVariables

  !> \brief Return the group stored in the dimension handle.
  function getDimensionParent(self)
    class(NcDimension), intent(in) :: self
    type(NcGroup) :: getDimensionParent

    getDimensionParent = self%parent
  end function getDimensionParent

  !> \brief Return the group stored in the variable handle.
  function getVariableParent(self)
    class(NcVariable), intent(in) :: self
    type(NcGroup) :: getVariableParent

    getVariableParent = self%parent
  end function getVariableParent

  !> \brief Return the NetCDF IDs of the group's variables.
  function getVariableIds(self) result(variableIds)
    class(NcGroup), intent(in) :: self
    integer(i4), dimension(:), allocatable :: variableIds
    integer(i4) :: tmp

    allocate(variableIds(self%getNoVariables()))
    call check(nf90_inq_varids(self%id, tmp, variableIds), "Failed to inquire variable ids")
  end function getVariableIds

  !> \brief Return handles for the group's variables.
  function getVariables(self) result(variables)
    class(NcGroup), intent(in) :: self
    type(NcVariable), dimension(:), allocatable :: variables
    integer(i4), dimension(:), allocatable :: varids
    integer(i4) :: i, nvars

    nvars = self%getNoVariables()
    allocate(variables(nvars), varids(nvars))

    varids = self%getVariableIds()
    do i = 1, size(varids)
      variables(i) = NcVariable(varids(i), self)
    end do

  end function getVariables

  !> \brief Return the name of the dimension.
  function getDimensionName(self)
    class(NcDimension), intent(in) :: self
    character(len = 256) :: getDimensionName

    call check(nf90_inquire_dimension(self%parent%id, self%id, name = getDimensionName), &
            "Failed to inquire dimension name")
  end function getDimensionName

  !> \brief Return the current dimension length as a 32-bit integer.
  function getDimensionLength(self)
    class(NcDimension), intent(in) :: self
    integer(i4) :: getDimensionLength

    call check(nf90_inquire_dimension(self%parent%id, self%id, len = getDimensionLength), &
            "Failed to inquire dimension: " // self%getName())
  end function getDimensionLength

  !> \brief Return the current dimension length as a 64-bit integer.
  function getDimensionLength64(self)
    class(NcDimension), intent(in) :: self
    integer(i8) :: getDimensionLength64

    call check(nf90_inquire_dimension64(self%parent%id, self%id, len = getDimensionLength64), &
            "Failed to inquire dimension: " // self%getName())
  end function getDimensionLength64

  !> \brief Check whether the NetCDF group reports an unlimited dimension.
  function isDatasetUnlimited(self)
    class(NcGroup), intent(in) :: self
    logical :: isDatasetUnlimited
    integer(i4) :: dimid

    call check(nf90_inquire(self%id, unlimitedDimId = dimid), &
            "Failed to inquire group " // self%getName())
    isDatasetUnlimited = (dimid /= -1)
  end function isDatasetUnlimited

  !> \brief Return the unlimited dimension reported by the group.
  !! Reports an error if the group has no unlimited dimension.
  function getUnlimitedDimension(self)
    class(NcGroup), intent(in) :: self
    type(NcDimension) :: getUnlimitedDimension
    integer(i4) :: dimid

    call check(nf90_inquire(self%id, unlimitedDimId = dimid), &
            "Failed to inquire group " // self%getName())

    if (dimid == -1) &
      call error_message("Dataset has no unlimited dimension")

    getUnlimitedDimension = self%getDimension(dimid)
  end function getUnlimitedDimension

  !> \brief Compare the numeric NetCDF IDs stored in two handles.
  !! IDs are compared directly. This does not establish that the handles refer to the same file.
  function equalNcBases(left, right) result(out)
    class(NcBase), intent(in) :: left !< First NetCDF handle.
    class(NcBase), intent(in) :: right !< Second NetCDF handle.
    logical :: out

    out = (left%id == right%id)
  end function equalNcBases

  !> \brief Check whether this dimension is the unlimited dimension reported by its group.
  function isUnlimitedDimension(self)
    class(NcDimension), intent(in) :: self
    logical :: isUnlimitedDimension

    isUnlimitedDimension = .false.
    if (self%parent%isUnlimited()) then
      isUnlimitedDimension = (self == self%parent%getUnlimitedDimension())
    end if
  end function isUnlimitedDimension

  !> \brief Write SCRIP grid dimensions, centres, corners, and an all-active mask.
  !! Returns the grid_size dimension handle.
  function set_scrip_dimension(self, centersDim1, centersDim2, cornersDim1, cornersDim2, subDimSizes, units) &
          result(ncDim)
    class(NcGroup), intent(in) :: self
    real(dp)      , intent(in), dimension(:) :: centersDim1 !< Longitude of each grid cell centre.
    real(dp)      , intent(in), dimension(:) :: centersDim2 !< Latitude of each grid cell centre.
    real(dp)      , intent(in), dimension(:,:) :: cornersDim1 !< Grid cell corner longitudes, shaped (corners, cells).
    real(dp)      , intent(in), dimension(:,:) :: cornersDim2 !< Grid cell corner latitudes, shaped (corners, cells).
    integer(i4)   , intent(in), dimension(:) :: subDimSizes !< Sizes of the grid's logical dimensions.
    character(256), intent(in) :: units !< Units written on the longitude and latitude variables.
    type(NcDimension) :: ncDim

    type(NcDimension)          :: cornerDim, rankDim
    type(NcVariable)           :: ncVar
    integer(i4), allocatable, dimension(:) :: imask_data

    ! set the new ncDimension (integer values and name)
    ncDim = self%setDimension('grid_size', size(centersDim1))
    cornerDim = self%setDimension('grid_corners', size(cornersDim1, 1))
    rankDim = self%setDimension('grid_rank', size(subDimSizes))
    ! here we set the reference to ncDimension for labelled ncDimension which in fact is a variable
    ncVar = self%setVariable('grid_center_lon', "f64", [ncDim])
    call ncVar%setData(centersDim1)
    call ncVar%setAttribute('units', trim(units))
    ncVar = self%setVariable('grid_center_lat', "f64", [ncDim])
    call ncVar%setData(centersDim2)
    call ncVar%setAttribute('units', trim(units))
    ncVar = self%setVariable('grid_corner_lon', "f64", [cornerDim, ncDim])
    call ncVar%setData(cornersDim1)
    call ncVar%setAttribute('units', trim(units))
    ncVar = self%setVariable('grid_corner_lat', "f64", [cornerDim, ncDim])
    call ncVar%setData(cornersDim2)
    call ncVar%setAttribute('units', trim(units))
    ncVar = self%setVariable('grid_dims', "i32", [rankDim])
    call ncVar%setData(subDimSizes)
    ! set all values to 1 (True) for mask
    ncVar = self%setVariable('grid_imask', "i32", [ncDim])
    allocate(imask_data(size(centersDim1)))
    imask_data = 1_i4
    call ncVar%setData(imask_data)
    deallocate(imask_data)
    call ncVar%setAttribute('units', 'unitless')

  end function set_scrip_dimension

  !> \brief Write a coordinate variable and its two bounds per cell.
  subroutine set_1D_coordinate_variable(self, name, ncDim, bounds, referenceArg, ncVar)
    class(NcGroup), intent(in) :: self
    character(*)  , intent(in) :: name !< Name of the coordinate variable.
    type(NcDimension), intent(in) :: ncDim !< Existing dimension indexed by the coordinate.
    real(dp)      , intent(in), dimension(:) :: bounds !< Cell edges, one more than the dimension length.
    integer(i4)   , intent(in), optional :: referenceArg !< Coordinate location (0 start, 1 centre by default, 2 end).
    type(NcVariable), intent(out) :: ncVar !< Handle of the newly created coordinate variable.
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer

    type(NcVariable) :: ncVarBounds
    type(NcDimension) :: bndsDim
    integer(i8) :: dimLength, iBound
    integer(i4) :: reference
    character(256) :: dimBoundName
    real(dp), allocatable, dimension(:, :) :: boundData

    ! init
    dimLength = size(bounds, kind=i8)
    reference = 1_i4
    if (present(referenceArg)) then
      reference = referenceArg
    end if
    ! here we set the reference to ncDimension for labelled ncDimension which in fact is a variable
    ncVar = self%setVariable(name, "f64", [ncDim])
    ! write the data based on the type of reference
    select case(reference)
    case(0_i4)
      ! set the start values
      call ncVar%setData(bounds(1_i8:dimLength - 1_i8))
    case(1_i4)
      ! set the center values
      call ncVar%setData((bounds(2_i8:dimLength) + bounds(1_i8:dimLength-1_i8)) / 2.0_dp)
    case(2_4)
      ! set the end values
      call ncVar%setData(bounds(2_i8:dimLength))
    case default
      write(diagnostic_text, *) "reference id for set_Dimension is ", reference, ", must be 0, 1 or 2."
      call error_message(trim(diagnostic_text))
    end select

    ! --- bounds ---
    ! create dimension name for bounds
    dimBoundName = trim(name) // "_bnds"
    ! set the attribute
    call ncVar%setAttribute('bounds', trim(dimBoundName))
    ! set the dimensions used for the bounds array
    if (self%hasDimension("bnds")) then
      ! add it to our bounds of ncDimensions for the current array
      bndsDim = self%getDimension("bnds")
    else
      bndsDim = self%setDimension("bnds", 2_i4)
    end if
    ncVarBounds = self%setVariable(dimBoundName, "f64", [bndsDim, ncDim])

    ! allocate array for data
    allocate(boundData(2_i8, dimLength-1_i8))
    do iBound = 1_i8, dimLength-1_i8
      boundData(1_i8, iBound) = bounds(iBound)
      boundData(2_i8, iBound) = bounds(iBound + 1_i8)
    end do
    call ncVarBounds%setData(boundData)
    deallocate(boundData)

  end subroutine set_1D_coordinate_variable

  !> \brief Define a NetCDF dimension using a 32-bit length.
  function setDimension(self, name, length) result(ncDim)
    class(NcGroup), intent(in) :: self
    character(*)  , intent(in) :: name !< Name of the dimension to define.
    integer(i4), intent(in), optional :: length !< Dimension length. Omit it or pass zero or less for unlimited.
    type(NcDimension) :: ncDim
    integer(i4) :: dimLength
    integer(i4) :: id

    dimLength = NF90_UNLIMITED
    if (present(length)) then
      if (length > 0_i4) then
        dimLength = length
      end if
    end if

    call check(nf90_def_dim(self%id, name, dimLength, id), &
         "Failed to create dimension: " // name)

    ncDim = NcDimension(id, self)

  end function setDimension

  !> \brief Define a NetCDF dimension using a 64-bit length.
  function setDimension64(self, name, length) result(ncDim)
    class(NcGroup), intent(in) :: self
    character(*)  , intent(in) :: name !< Name of the dimension to define.
    integer(i8), intent(in), optional :: length !< Dimension length. Omit it or pass zero or less for unlimited.
    type(NcDimension) :: ncDim
    integer(i8) :: dimLength
    integer(i4) :: id

    dimLength = int(NF90_UNLIMITED, i8)
    if (present(length)) then
      if (length > 0_i8) then
        dimLength = length
      end if
    end if

    call check(nf90_def_dim64(self%id, name, dimLength, id), &
         "Failed to create dimension: " // name)

    ncDim = NcDimension(id, self)

  end function setDimension64

  !> \brief Define a dimension and optionally write its coordinates or SCRIP grid metadata.
  !! Provide all six SCRIP arguments (centres, corners, axis sizes, and units) to write a SCRIP grid.
  !! Otherwise a named dimension is created, with a coordinate variable if bounds are supplied.
  function setCoordinate(self, name, length, bounds, reference, attribute_names, attribute_values, &
                        centersDim1, centersDim2, cornersDim1, cornersDim2, subDimSizes, units) result(ncDim)
    class(NcGroup), intent(in) :: self
    character(*)  , intent(in) :: name !< Dimension and coordinate name for the one-dimensional case.
    integer(i4), intent(in), optional :: length !< Dimension length. Omit it or pass zero or less for unlimited.
    real(dp)      , intent(in), optional, dimension(:) :: bounds !< Optional cell edges, one more than the dimension length.
    integer(i4)   , intent(in), optional :: reference !< Coordinate location (0 start, 1 centre by default, 2 end).
    character(*) , intent(in), optional, dimension(:) :: attribute_names !< Attribute names for the coordinate variable.
    character(*) , intent(in), optional, dimension(:) :: attribute_values !< String values corresponding to attribute_names.
    real(dp)      , intent(in), optional, dimension(:) :: centersDim1 !< Longitude of each grid cell centre.
    real(dp)      , intent(in), optional, dimension(:) :: centersDim2 !< Latitude of each grid cell centre.
    real(dp)      , intent(in), optional, dimension(:,:) :: cornersDim1 !< Grid cell corner longitudes, shaped (corners, cells).
    real(dp)      , intent(in), optional, dimension(:,:) :: cornersDim2 !< Grid cell corner latitudes, shaped (corners, cells).
    integer(i4)   , intent(in), optional, dimension(:) :: subDimSizes !< Sizes of the grid's logical dimensions.
    character(*), intent(in), optional :: units !< Units written on the longitude and latitude variables.
    type(NcDimension) :: ncDim
    type(NcVariable) :: ncVar
    integer(i4) :: iAtt

    if (present(centersDim1) .and. present(centersDim2) .and. present(cornersDim1) .and. present(cornersDim2) &
             .and. present(subDimSizes) .and. present(units)) then
      ncDim = self%set_scrip_dimension(centersDim1, centersDim2, cornersDim1, cornersDim2, subDimSizes, units)
    else
      ! set the new ncDimension (integer values and name)
      ncDim = self%setDimension(name, length)

      if (present(bounds)) then
        call self%set_1D_coordinate_variable(name, ncDim, bounds, reference, ncVar)
        ! set attributes
        ! already set attributes
        if (present(attribute_names) .and. present(attribute_values)) then
          do iAtt = 1, size(attribute_names)
            call ncVar%setAttribute(trim(attribute_names(iAtt)), &
                    trim(attribute_values(iAtt)))
          end do
        end if
      end if
    end if

  end function setCoordinate

  !> \brief Check whether a variable name resolves in the group.
  function hasVariable(self, name)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name to look up in the group.
    logical :: hasVariable
    integer(i4) :: tmpid

    hasVariable = (nf90_inq_varid(self%id, name, tmpid) == NF90_NOERR)
  end function hasVariable

  !> \brief Check whether a dimension name resolves in the group.
  function hasDimension(self, name)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name to look up in the group.
    logical :: hasDimension
    integer(i4) :: tmpid

    hasDimension = (nf90_inq_dimid(self%id, name, tmpid) == NF90_NOERR)
  end function hasDimension

  !> \brief Check whether a child group name resolves.
  function hasGroup(self, name)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name to look up in the group.
    logical :: hasGroup
    integer(i4) :: tmpid

    hasGroup = (nf90_inq_ncid(self%id, name, tmpid) == NF90_NOERR)
  end function hasGroup

  !> \brief Define a variable using dimension IDs in Fortran array order.
  function setVariableWithIds(self, name, dtype, dimensions, contiguous, &
          chunksizes, deflate_level, shuffle, fletcher32, endianness, &
          cache_size, cache_nelems, cache_preemption)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name of the variable to define.
    character(*), intent(in) :: dtype !< FORCES data type code such as f64, i32, or char.
    integer(i4), intent(in) :: dimensions(:) !< Dimension IDs for the variable.
    logical, intent(in), optional :: contiguous !< Whether to request contiguous storage.
    logical, intent(in), optional :: shuffle !< Whether to enable the shuffle filter.
    logical, intent(in), optional :: fletcher32 !< Whether to enable Fletcher32 checksums.
    integer(i4), intent(in), optional :: endianness !< NetCDF byte-order constant.
    integer(i4), intent(in), optional :: deflate_level !< NetCDF compression level.
    integer(i4), intent(in), optional :: cache_size !< Chunk cache size in bytes.
    integer(i4), intent(in), optional :: cache_nelems !< Number of slots in the chunk cache.
    integer(i4), intent(in), optional :: cache_preemption !< Chunk cache preemption factor from 0 to 100.
    integer(i4), intent(in), optional :: chunksizes(:) !< Chunk lengths in Fortran dimension order.
    type(NcVariable) :: setVariableWithIds
    integer(i4) :: varid, status

    status = nf90_def_var(self%id, name, getDtypeFromString(dtype), dimensions, varid, contiguous, &
            chunksizes, deflate_level, shuffle, fletcher32, endianness, &
            cache_size, cache_nelems, cache_preemption)
    call check(status, "Failed to create variable: " // name)
    setVariableWithIds = NcVariable(varid, self)
  end function setVariableWithIds

  !> \brief Define a variable using dimension names in Fortran array order.
  function setVariableWithNames(self, name, dtype, dimensions, contiguous, &
          chunksizes, deflate_level, shuffle, fletcher32, endianness, &
          cache_size, cache_nelems, cache_preemption)

    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name of the variable to define.
    character(*), intent(in) :: dtype !< FORCES data type code such as f64, i32, or char.
    character(*), intent(in) :: dimensions(:) !< Names of the dimensions visible in the group.
    logical, intent(in), optional :: contiguous !< Whether to request contiguous storage.
    logical, intent(in), optional :: shuffle !< Whether to enable the shuffle filter.
    logical, intent(in), optional :: fletcher32 !< Whether to enable Fletcher32 checksums.
    integer(i4), intent(in), optional :: endianness !< NetCDF byte-order constant.
    integer(i4), intent(in), optional :: deflate_level !< NetCDF compression level.
    integer(i4), intent(in), optional :: cache_size !< Chunk cache size in bytes.
    integer(i4), intent(in), optional :: cache_nelems !< Number of slots in the chunk cache.
    integer(i4), intent(in), optional :: cache_preemption !< Chunk cache preemption factor from 0 to 100.
    integer(i4), intent(in), optional :: chunksizes(:) !< Chunk lengths in Fortran dimension order.
    type(NcVariable) :: setVariableWithNames
    type(NcDimension) :: dim
    integer(i4) :: i, dimids(size(dimensions))

    do i = 1, size(dimensions)
      dim = self%getDimension(dimensions(i))
      dimids(i) = dim%id
    end do

    setVariableWithNames = setVariableWithIds(self, name, dtype, dimids, contiguous, &
            chunksizes, deflate_level, shuffle, fletcher32, endianness, &
            cache_size, cache_nelems, cache_preemption)
  end function setVariableWithNames

  !> \brief Define a variable using dimension handles in Fortran array order.
  function setVariableWithTypes(self, name, dtype, dimensions, contiguous, &
          chunksizes, deflate_level, shuffle, fletcher32, endianness, &
          cache_size, cache_nelems, cache_preemption)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name of the variable to define.
    character(*), intent(in) :: dtype !< FORCES data type code such as f64, i32, or char.
    type(NcDimension), intent(in) :: dimensions(:) !< Dimension handles usable in the group.
    logical, intent(in), optional :: contiguous !< Whether to request contiguous storage.
    logical, intent(in), optional :: shuffle !< Whether to enable the shuffle filter.
    logical, intent(in), optional :: fletcher32 !< Whether to enable Fletcher32 checksums.
    integer(i4), intent(in), optional :: endianness !< NetCDF byte-order constant.
    integer(i4), intent(in), optional :: deflate_level !< NetCDF compression level.
    integer(i4), intent(in), optional :: cache_size !< Chunk cache size in bytes.
    integer(i4), intent(in), optional :: cache_nelems !< Number of slots in the chunk cache.
    integer(i4), intent(in), optional :: cache_preemption !< Chunk cache preemption factor from 0 to 100.
    integer(i4), intent(in), optional :: chunksizes(:) !< Chunk lengths in Fortran dimension order.
    type(NcVariable) :: setVariableWithTypes
    type(NcDimension) :: dim
    integer(i4) :: i, dimids(size(dimensions))

    do i = 1, size(dimensions)
      dim = dimensions(i)
      dimids(i) = dim%id
    end do

    setVariableWithTypes = setVariableWithIds(self, name, dtype, dimids, contiguous, &
            chunksizes, deflate_level, shuffle, fletcher32, endianness, &
            cache_size, cache_nelems, cache_preemption)
  end function setVariableWithTypes

  !> \brief Return a handle for a dimension identified by its NetCDF ID.
  function getDimensionById(self, id)
    class(NcGroup), intent(in) :: self
    integer(i4) :: id !< NetCDF dimension ID visible in the group.
    type(NcDimension) :: getDimensionById
    character(32) :: msg, name

    write(msg, *) id
    call check(nf90_inquire_dimension(self%id, id, name), &
            "Could not inquire dimension: " // msg)
    getDimensionById = NcDimension(id, self)
  end function getDimensionById

  !> \brief Look up a dimension by name.
  function getDimensionByName(self, name)
    class(NcGroup), intent(in) :: self
    character(*) :: name !< Name to look up in the group.
    type(NcDimension) :: getDimensionByName
    integer(i4) :: id

    call check(nf90_inq_dimid(self%id, name, id), &
            "Could not inquire dimension: " // name)
    getDimensionByName = self%getDimensionById(id)
  end function getDimensionByName

  !> \brief Look up a child group by name.
  function getGroupByName(self, name)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name of the child group.
    type(NcGroup) :: getGroupByName
    integer(i4) :: id

    call check(nf90_inq_ncid(self%id, name, id), &
            "Could not inquire variable: " // name)
    getGroupByName = NcGroup(id)
  end function getGroupByName

  !> \brief Look up a variable by name.
  function getVariableByName(self, name)
    class(NcGroup), intent(in) :: self
    character(*), intent(in) :: name !< Name to look up in the group.
    type(NcVariable) :: getVariableByName
    integer(i4) :: id

    call check(nf90_inq_varid(self%id, name, id), &
            "Could not inquire variable: " // name)
    getVariableByName = NcVariable(id, self)

  end function getVariableByName

  !> \brief Return the name of the variable.
  function getVariableName(self)
    class(NcVariable), intent(in) :: self
    character(len = 256) :: getVariableName

    call check(nf90_inquire_variable(self%parent%id, self%id, name = getVariableName), &
            "Could not inquire variable name")
  end function getVariableName

  !> \brief Return the number of dimensions of the variable.
  function getNoDimensions(self)
    class(NcVariable), intent(in) :: self
    integer(i4) :: getNoDimensions

    call check(nf90_inquire_variable(self%parent%id, self%id, ndims = getNoDimensions), &
            "Could not inquire variable: " // self%getName())
  end function getNoDimensions

  !> \brief Return the variable's dimension handles in Fortran array order.
  function getVariableDimensions(self) result(variableDimensions)
    class(NcVariable), intent(in) :: self
    type(NcDimension), allocatable :: variableDimensions(:)
    integer(i4), allocatable :: dimids(:)
    integer(i4) :: ii, ndims

    ndims = self%getNoDimensions()
    allocate(dimids(ndims), variableDimensions(ndims))
    call check(nf90_inquire_variable(self%parent%id, self%id, dimids = dimids), &
            "Could not inquire variable: " // self%getName())

    do ii = 1, ndims
      variableDimensions (ii) = self%parent%getDimension(dimids(ii))
    end do
  end function getVariableDimensions

  !> \brief Return the variable's current shape in Fortran order using 32-bit lengths.
  function getVariableShape(self) result(variableShape)
    class(NcVariable), intent(in) :: self
    integer(i4), allocatable :: variableShape(:)
    type(NcDimension), allocatable :: dims(:)
    integer(i4) :: ii, ndims

    ndims = self%getNoDimensions()
    allocate(variableShape(ndims), dims(ndims))

    dims = self%getDimensions()
    do ii = 1, size(dims)
      variableShape(ii) = dims(ii)%getLength()
    end do
  end function getVariableShape

  !> \brief Return the variable's current shape in Fortran order using 64-bit lengths.
  function getVariableShape64(self) result(variableShape64)
    class(NcVariable), intent(in) :: self
    integer(i8), allocatable :: variableShape64(:)
    type(NcDimension), allocatable :: dims(:)
    integer(i4) :: ii, ndims

    ndims = self%getNoDimensions()
    allocate(variableShape64(ndims), dims(ndims))

    dims = self%getDimensions()
    do ii = 1, size(dims)
      variableShape64(ii) = dims(ii)%getLength64()
    end do
  end function getVariableShape64

  !> \brief Return the rank of the NetCDF variable.
  function getVariableRank(self)
    class(NcVariable), intent(in) :: self
    integer(i4) :: getVariableRank

    getVariableRank = size(self%getDimensions())
  end function getVariableRank

  !> \brief Return the variable's FORCES type code, such as f64 or i32.
  function getVariableDtype(self)
    class(NcVariable), intent(in) :: self
    integer(i4) :: dtype
    character(4) :: getVariableDtype

    call check(nf90_inquire_variable(self%parent%id, self%id, xtype = dtype), &
            "Could not inquire variable: " // self%getName())
    getVariableDtype = getDtypeFromInteger(dtype)
  end function getVariableDtype

  !> \brief Check whether any dimension of the variable reports itself as unlimited.
  function isUnlimitedVariable(self)
    class(NcVariable), intent(in) :: self
    logical :: isUnlimitedVariable
    type(NcDimension), allocatable :: dims(:)
    type(NcDimension) :: dim
    integer(i4) :: ii

    allocate(dims(self%getNoDimensions()))

    isUnlimitedVariable = .false.
    dims = self%getDimensions()

    do ii = 1, size(dims)
      dim = dims(ii)
      if (dim%isUnlimited()) then
        isUnlimitedVariable = .true.
      end if
    end do
  end function isUnlimitedVariable

  !> \brief Check for an attribute and optionally return its metadata.
  logical function hasAttribute(self, name, xtype, len, attnum)
    class(NcAttributable), intent(in) :: self
    character(*), intent(in) :: name !< Attribute name.
    integer(i4), intent(out), optional :: xtype !< NetCDF type constant, if requested.
    integer(i4), intent(out), optional :: len !< Number of attribute elements, if requested.
    integer(i4), intent(out), optional :: attnum !< NetCDF attribute number, if requested.
    integer(i4) :: status

    select type (self)
    class is (NcGroup)
      status = nf90_inquire_attribute(self%id, NF90_GLOBAL, name, xtype=xtype, len=len, attnum=attnum)
    class is (NcVariable)
      status = nf90_inquire_attribute(self%parent%id, self%id, name, xtype=xtype, len=len, attnum=attnum)
    end select

    hasAttribute = (status == NF90_NOERR)
  end function hasAttribute

  !> \brief Return up to 100 attribute names in NetCDF attribute order.
  function getAttributeNames(self) result(attributeNames)
    class(NcAttributable), intent(in) :: self
    character(256), dimension(:), allocatable :: attributeNames

    integer(i4), parameter :: maxNames = 100_i4
    integer(i4) :: nAtts
    integer(i4) :: status

    ! assume a maximum number of 100 attributes that are checked
    allocate(attributeNames(maxNames))
    nAtts = 0_i4
    do while (nAtts < maxNames)
      select type (self)
      class is (NcGroup)
        status = nf90_inq_attname(self%id, NF90_GLOBAL, nAtts + 1_i4, attributeNames(nAtts + 1_i4))
      class is (NcVariable)
        status = nf90_inq_attname(self%parent%id, self%id, nAtts + 1_i4, attributeNames(nAtts + 1_i4))
      end select
      ! if the status is negative, exit loop, else increase counter
      if (status /= NF90_NOERR) then
        exit
      else
        nAtts = nAtts + 1_i4
      end if
    end do
    ! select only valid names
    attributeNames = attributeNames(1:nAtts)

  end function getAttributeNames

  !> \brief Get the NetCDF data type of an attribute.
  function getAttributeDtype(self, name) result(dtype)
    class(NcAttributable), intent(in) :: self
    character(*), intent(in) :: name
    character(4) :: dtype
    integer(i4) :: ids(2), xtype

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, xtype=xtype), &
               "Could not inquire attribute " // name)
    dtype = getDtypeFromInteger(xtype)
  end function getAttributeDtype

  !> \brief Get the number of values stored in an attribute.
  function getAttributeLength(self, name) result(length)
    class(NcAttributable), intent(in) :: self
    character(*), intent(in) :: name
    integer(i4) :: length
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len=length), &
               "Could not inquire attribute " // name)
  end function getAttributeLength



  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_sp(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(sp), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_sp

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_sp(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(sp), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_sp

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_1d_sp(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(sp), intent(in) :: data(:)
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_1d_sp

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_1d_sp(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(sp), intent(out) :: avalue(:)
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_1d_sp

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_dp(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(dp), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_dp

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_dp(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(dp), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_dp

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_1d_dp(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(dp), intent(in) :: data(:)
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_1d_dp

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_1d_dp(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    real(dp), intent(out) :: avalue(:)
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_1d_dp

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_i1(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i1), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_i1

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_i1(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i1), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_i1

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_1d_i1(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i1), intent(in) :: data(:)
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_1d_i1

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_1d_i1(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i1), intent(out) :: avalue(:)
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_1d_i1

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_i2(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i2), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_i2

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_i2(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i2), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_i2

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_1d_i2(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i2), intent(in) :: data(:)
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_1d_i2

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_1d_i2(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i2), intent(out) :: avalue(:)
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_1d_i2

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_i4(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i4), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_i4

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_i4(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i4), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_i4

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_1d_i4(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i4), intent(in) :: data(:)
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_1d_i4

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_1d_i4(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i4), intent(out) :: avalue(:)
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_1d_i4

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_i8(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i8), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_i8

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_i8(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i8), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_i8

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_1d_i8(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i8), intent(in) :: data(:)
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_1d_i8

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_1d_i8(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(i8), intent(out) :: avalue(:)
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_1d_i8

  !> \brief Write a named NetCDF attribute.
  subroutine setAttribute_0d_char(self, name, data)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=*), intent(in) :: data
    integer(i4) :: ids(2)

    ids = self%getAttributableIds()
    call check(nf90_put_att(ids(1), ids(2), name, data), &
            "Failed to write attribute: " // name)

  end subroutine setAttribute_0d_char

  !> \brief Read a named NetCDF attribute.
  subroutine getAttribute_0d_char(self, name, avalue)
    class(NcAttributable), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=*), intent(out) :: avalue
    integer(i4) :: length, ids(2)

    ids = self%getAttributableIds()
    call check(nf90_inquire_attribute(ids(1), ids(2), name, len = length), &
            "Could not inquire attribute " // name)
    call check(nf90_get_att(ids(1), ids(2), name, avalue), &
            "Could not read attribute " // name)

  end subroutine getAttribute_0d_char


  !> \brief Return the group ID and variable or global-attribute ID used for attribute access.
  function getAttributableIds(self) result(attributableIds)
    class(NcAttributable), intent(in) :: self
    integer(i4) :: attributableIds(2)
    select type(self)
    class is (NcGroup)
      attributableIds(1) = self%id
      attributableIds(2) = NF90_GLOBAL
    class is (NcVariable)
      attributableIds(1) = self%parent%id
      attributableIds(2) = self%id
    end select
  end function getAttributableIds

  !> \brief Rename an existing attribute without changing its value.
  subroutine renameAttribute(self, oldname, newname)
    class(NcAttributable), intent(inout) :: self
    character(len = *), intent(in) :: oldname !< Name of the existing attribute.
    character(len = *), intent(in) :: newname !< New name of the attribute.
    integer(i4) :: ids(2)
    ids = self%getAttributableIds()
    call check(nf90_rename_att(ids(1), ids(2), oldname, newname), "Failed to rename attribute: " // oldname)
  end subroutine renameAttribute

  !> \brief Rename the NetCDF variable associated with this handle.
  subroutine renameVariable(self, name)
    class(NcVariable), intent(inout) :: self
    character(len = *), intent(in) :: name !< New name of the variable.
    call check(nf90_rename_var(self%parent%id, self%id, name), "Failed to rename variable: " // self%getName())
  end subroutine renameVariable

  !> \brief Rename the NetCDF dimension associated with this handle.
  subroutine renameDimension(self, name)
    class(NcDimension), intent(inout) :: self
    character(len = *), intent(in) :: name !< New name of the dimension.
    call check(nf90_rename_dim(self%parent%id, self%id, name), "Failed to rename dimension: " // self%getName())
  end subroutine renameDimension










  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_0d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    real(sp) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_0d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_0d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    real(sp) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_0d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_0d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_0d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_0d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    real(sp) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_0d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_0d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    real(sp) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_0d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_0d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_0d_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_1d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_1d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_1d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(1)
    integer(i4) :: maskshape(1)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_1d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_1d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_1d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_1d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 1)
      allocate(data(datashape(1)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_1d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_1d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(1)
    integer(i8) :: maskshape(1)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_1d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_1d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_1d_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_2d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_2d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_2d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(2)
    integer(i4) :: maskshape(2)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_2d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_2d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_2d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_2d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 2)
      allocate(data(datashape(1), datashape(2)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_2d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_2d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(2)
    integer(i8) :: maskshape(2)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_2d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_2d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_2d_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_3d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_3d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_3d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(3)
    integer(i4) :: maskshape(3)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_3d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_3d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_3d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_3d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 3)
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_3d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_3d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(3)
    integer(i8) :: maskshape(3)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_3d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_3d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_3d_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_4d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_4d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_4d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(4)
    integer(i4) :: maskshape(4)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_4d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_4d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_4d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_4d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 4)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_4d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_4d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(4)
    integer(i8) :: maskshape(4)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_4d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_4d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_4d_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_5d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_5d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_5d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(5)
    integer(i4) :: maskshape(5)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_5d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_5d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_5d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_5d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 5)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_5d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_5d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(5)
    integer(i8) :: maskshape(5)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_5d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_5d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_5d_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_6d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_6d_sp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_6d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(6)
    integer(i4) :: maskshape(6)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_6d_sp

  !> \brief Write data to the selected variable slice.
  subroutine setData_6d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_6d_sp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_6d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 6)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_6d_sp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_6d_sp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(sp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(6)
    integer(i8) :: maskshape(6)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_6d_sp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_6d_sp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(sp), intent(in) :: values(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_6d_sp

  !> \brief Read the explicit fill value or use the default for the requested kind.
  subroutine getVariableFillValue_sp(self, fvalue)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: fvalue

    if (self%hasAttribute(CF_FILL_VALUE)) then
      call self%getAttribute(CF_FILL_VALUE, fvalue)
    else
      fvalue = NF90_FILL_FLOAT
    end if

  end subroutine getVariableFillValue_sp

  !> \brief Read validity limits and the fill value, and select the validity test.
  subroutine getCFAttributes_sp(self, minValue, maxValue, fillValue, flagMissing)
    class(NcVariable), intent(in) :: self
    real(sp), intent(out) :: minValue, maxValue, fillValue
    integer(i4), intent(out) :: flagMissing

    real(sp) :: valid_range(2)

    flagMissing = CF_USE_FILL_VALUE
    call self%getFillValue(fillValue)
    if (ieee_is_nan(fillValue)) then
      flagMissing = CF_USE_NAN
    end if
    if (self%hasAttribute(CF_VALID_RANGE)) then
      flagMissing = CF_USE_VALID_RANGE
      call self%getAttribute(CF_VALID_RANGE, valid_range)
      minValue = valid_range(1)
      maxValue = valid_range(2)
    else if (self%hasAttribute(CF_VALID_MIN)) then
      flagMissing = CF_USE_VALID_MIN
      call self%getAttribute(CF_VALID_MIN, minValue)
    else if (self%hasAttribute(CF_VALID_MAX)) then
      flagMissing = CF_USE_VALID_MAX
      call self%getAttribute(CF_VALID_MAX, maxValue)
    end if

  end subroutine getCFAttributes_sp

  !> \brief Set the variable fill value if no explicit fill value exists.
  subroutine setVariableFillValue_sp(self, fvalue)
    class(NcVariable), intent(inout) :: self
    real(sp), intent(in) :: fvalue

    if (.not. self%hasAttribute(CF_FILL_VALUE)) then
      call self%setAttribute(CF_FILL_VALUE, fvalue)
    end if

  end subroutine setVariableFillValue_sp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_0d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    real(dp) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_0d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_0d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    real(dp) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_0d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_0d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_0d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_0d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    real(dp) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_0d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_0d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    real(dp) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_0d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_0d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_0d_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_1d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_1d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_1d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(1)
    integer(i4) :: maskshape(1)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_1d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_1d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_1d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_1d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 1)
      allocate(data(datashape(1)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_1d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_1d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(1)
    integer(i8) :: maskshape(1)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_1d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_1d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_1d_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_2d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_2d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_2d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(2)
    integer(i4) :: maskshape(2)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_2d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_2d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_2d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_2d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 2)
      allocate(data(datashape(1), datashape(2)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_2d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_2d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(2)
    integer(i8) :: maskshape(2)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_2d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_2d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_2d_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_3d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_3d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_3d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(3)
    integer(i4) :: maskshape(3)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_3d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_3d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_3d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_3d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 3)
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_3d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_3d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(3)
    integer(i8) :: maskshape(3)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_3d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_3d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_3d_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_4d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_4d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_4d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(4)
    integer(i4) :: maskshape(4)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_4d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_4d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_4d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_4d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 4)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_4d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_4d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(4)
    integer(i8) :: maskshape(4)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_4d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_4d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_4d_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_5d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_5d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_5d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(5)
    integer(i4) :: maskshape(5)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_5d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_5d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_5d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_5d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 5)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_5d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_5d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(5)
    integer(i8) :: maskshape(5)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_5d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_5d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_5d_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_6d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData_6d_dp

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_6d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(6)
    integer(i4) :: maskshape(6)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto_6d_dp

  !> \brief Write data to the selected variable slice.
  subroutine setData_6d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_6d_dp

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_6d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 6)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine getData64_6d_dp

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_6d_dp(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    real(dp) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(6)
    integer(i8) :: maskshape(6)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = ne(data, fillValue)
      case(CF_USE_NAN)
        mask = .not. ieee_is_nan(data)
      case(CF_USE_VALID_MIN)
        mask = data > minValue
      case(CF_USE_VALID_MAX)
        mask = data < maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data < maxValue) .and. (data > minValue)
      end select
    end if

  end subroutine readInto64_6d_dp

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_6d_dp(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    real(dp), intent(in) :: values(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_6d_dp

  !> \brief Read the explicit fill value or use the default for the requested kind.
  subroutine getVariableFillValue_dp(self, fvalue)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: fvalue

    if (self%hasAttribute(CF_FILL_VALUE)) then
      call self%getAttribute(CF_FILL_VALUE, fvalue)
    else
      fvalue = NF90_FILL_DOUBLE
    end if

  end subroutine getVariableFillValue_dp

  !> \brief Read validity limits and the fill value, and select the validity test.
  subroutine getCFAttributes_dp(self, minValue, maxValue, fillValue, flagMissing)
    class(NcVariable), intent(in) :: self
    real(dp), intent(out) :: minValue, maxValue, fillValue
    integer(i4), intent(out) :: flagMissing

    real(dp) :: valid_range(2)

    flagMissing = CF_USE_FILL_VALUE
    call self%getFillValue(fillValue)
    if (ieee_is_nan(fillValue)) then
      flagMissing = CF_USE_NAN
    end if
    if (self%hasAttribute(CF_VALID_RANGE)) then
      flagMissing = CF_USE_VALID_RANGE
      call self%getAttribute(CF_VALID_RANGE, valid_range)
      minValue = valid_range(1)
      maxValue = valid_range(2)
    else if (self%hasAttribute(CF_VALID_MIN)) then
      flagMissing = CF_USE_VALID_MIN
      call self%getAttribute(CF_VALID_MIN, minValue)
    else if (self%hasAttribute(CF_VALID_MAX)) then
      flagMissing = CF_USE_VALID_MAX
      call self%getAttribute(CF_VALID_MAX, maxValue)
    end if

  end subroutine getCFAttributes_dp

  !> \brief Set the variable fill value if no explicit fill value exists.
  subroutine setVariableFillValue_dp(self, fvalue)
    class(NcVariable), intent(inout) :: self
    real(dp), intent(in) :: fvalue

    if (.not. self%hasAttribute(CF_FILL_VALUE)) then
      call self%setAttribute(CF_FILL_VALUE, fvalue)
    end if

  end subroutine setVariableFillValue_dp

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_0d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i1) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_0d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_0d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i1) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_0d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_0d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_0d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_0d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i1) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_0d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_0d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i1) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_0d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_0d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_0d_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_1d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_1d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_1d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(1)
    integer(i4) :: maskshape(1)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_1d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_1d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_1d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_1d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 1)
      allocate(data(datashape(1)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_1d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_1d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(1)
    integer(i8) :: maskshape(1)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_1d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_1d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_1d_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_2d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_2d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_2d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(2)
    integer(i4) :: maskshape(2)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_2d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_2d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_2d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_2d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 2)
      allocate(data(datashape(1), datashape(2)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_2d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_2d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(2)
    integer(i8) :: maskshape(2)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_2d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_2d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_2d_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_3d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_3d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_3d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(3)
    integer(i4) :: maskshape(3)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_3d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_3d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_3d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_3d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 3)
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_3d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_3d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(3)
    integer(i8) :: maskshape(3)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_3d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_3d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_3d_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_4d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_4d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_4d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(4)
    integer(i4) :: maskshape(4)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_4d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_4d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_4d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_4d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 4)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_4d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_4d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(4)
    integer(i8) :: maskshape(4)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_4d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_4d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_4d_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_5d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_5d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_5d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(5)
    integer(i4) :: maskshape(5)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_5d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_5d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_5d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_5d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 5)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_5d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_5d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(5)
    integer(i8) :: maskshape(5)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_5d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_5d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_5d_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_6d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_6d_i1

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_6d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(6)
    integer(i4) :: maskshape(6)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_6d_i1

  !> \brief Write data to the selected variable slice.
  subroutine setData_6d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_6d_i1

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_6d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 6)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_6d_i1

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_6d_i1(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i1) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(6)
    integer(i8) :: maskshape(6)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_6d_i1

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_6d_i1(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(in) :: values(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_6d_i1

  !> \brief Read the explicit fill value or use the default for the requested kind.
  subroutine getVariableFillValue_i1(self, fvalue)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: fvalue

    if (self%hasAttribute(CF_FILL_VALUE)) then
      call self%getAttribute(CF_FILL_VALUE, fvalue)
    else
      fvalue = NF90_FILL_BYTE
    end if

  end subroutine getVariableFillValue_i1

  !> \brief Read validity limits and the fill value, and select the validity test.
  subroutine getCFAttributes_i1(self, minValue, maxValue, fillValue, flagMissing)
    class(NcVariable), intent(in) :: self
    integer(i1), intent(out) :: minValue, maxValue, fillValue
    integer(i4), intent(out) :: flagMissing

    integer(i1) :: valid_range(2)

    flagMissing = CF_USE_FILL_VALUE
    call self%getFillValue(fillValue)
    if (self%hasAttribute(CF_VALID_RANGE)) then
      flagMissing = CF_USE_VALID_RANGE
      call self%getAttribute(CF_VALID_RANGE, valid_range)
      minValue = valid_range(1)
      maxValue = valid_range(2)
    else if (self%hasAttribute(CF_VALID_MIN)) then
      flagMissing = CF_USE_VALID_MIN
      call self%getAttribute(CF_VALID_MIN, minValue)
    else if (self%hasAttribute(CF_VALID_MAX)) then
      flagMissing = CF_USE_VALID_MAX
      call self%getAttribute(CF_VALID_MAX, maxValue)
    end if

  end subroutine getCFAttributes_i1

  !> \brief Set the variable fill value if no explicit fill value exists.
  subroutine setVariableFillValue_i1(self, fvalue)
    class(NcVariable), intent(inout) :: self
    integer(i1), intent(in) :: fvalue

    if (.not. self%hasAttribute(CF_FILL_VALUE)) then
      call self%setAttribute(CF_FILL_VALUE, fvalue)
    end if

  end subroutine setVariableFillValue_i1

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_0d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i2) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_0d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_0d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i2) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_0d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_0d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_0d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_0d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i2) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_0d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_0d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i2) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_0d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_0d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_0d_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_1d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_1d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_1d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(1)
    integer(i4) :: maskshape(1)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_1d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_1d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_1d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_1d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 1)
      allocate(data(datashape(1)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_1d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_1d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(1)
    integer(i8) :: maskshape(1)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_1d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_1d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_1d_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_2d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_2d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_2d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(2)
    integer(i4) :: maskshape(2)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_2d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_2d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_2d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_2d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 2)
      allocate(data(datashape(1), datashape(2)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_2d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_2d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(2)
    integer(i8) :: maskshape(2)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_2d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_2d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_2d_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_3d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_3d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_3d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(3)
    integer(i4) :: maskshape(3)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_3d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_3d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_3d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_3d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 3)
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_3d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_3d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(3)
    integer(i8) :: maskshape(3)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_3d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_3d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_3d_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_4d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_4d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_4d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(4)
    integer(i4) :: maskshape(4)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_4d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_4d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_4d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_4d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 4)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_4d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_4d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(4)
    integer(i8) :: maskshape(4)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_4d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_4d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_4d_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_5d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_5d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_5d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(5)
    integer(i4) :: maskshape(5)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_5d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_5d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_5d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_5d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 5)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_5d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_5d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(5)
    integer(i8) :: maskshape(5)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_5d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_5d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_5d_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_6d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_6d_i2

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_6d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(6)
    integer(i4) :: maskshape(6)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_6d_i2

  !> \brief Write data to the selected variable slice.
  subroutine setData_6d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_6d_i2

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_6d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 6)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_6d_i2

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_6d_i2(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i2) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(6)
    integer(i8) :: maskshape(6)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_6d_i2

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_6d_i2(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(in) :: values(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_6d_i2

  !> \brief Read the explicit fill value or use the default for the requested kind.
  subroutine getVariableFillValue_i2(self, fvalue)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: fvalue

    if (self%hasAttribute(CF_FILL_VALUE)) then
      call self%getAttribute(CF_FILL_VALUE, fvalue)
    else
      fvalue = NF90_FILL_SHORT
    end if

  end subroutine getVariableFillValue_i2

  !> \brief Read validity limits and the fill value, and select the validity test.
  subroutine getCFAttributes_i2(self, minValue, maxValue, fillValue, flagMissing)
    class(NcVariable), intent(in) :: self
    integer(i2), intent(out) :: minValue, maxValue, fillValue
    integer(i4), intent(out) :: flagMissing

    integer(i2) :: valid_range(2)

    flagMissing = CF_USE_FILL_VALUE
    call self%getFillValue(fillValue)
    if (self%hasAttribute(CF_VALID_RANGE)) then
      flagMissing = CF_USE_VALID_RANGE
      call self%getAttribute(CF_VALID_RANGE, valid_range)
      minValue = valid_range(1)
      maxValue = valid_range(2)
    else if (self%hasAttribute(CF_VALID_MIN)) then
      flagMissing = CF_USE_VALID_MIN
      call self%getAttribute(CF_VALID_MIN, minValue)
    else if (self%hasAttribute(CF_VALID_MAX)) then
      flagMissing = CF_USE_VALID_MAX
      call self%getAttribute(CF_VALID_MAX, maxValue)
    end if

  end subroutine getCFAttributes_i2

  !> \brief Set the variable fill value if no explicit fill value exists.
  subroutine setVariableFillValue_i2(self, fvalue)
    class(NcVariable), intent(inout) :: self
    integer(i2), intent(in) :: fvalue

    if (.not. self%hasAttribute(CF_FILL_VALUE)) then
      call self%setAttribute(CF_FILL_VALUE, fvalue)
    end if

  end subroutine setVariableFillValue_i2

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_0d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_0d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_0d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_0d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_0d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_0d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_0d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_0d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_0d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_0d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_0d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_0d_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_1d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_1d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_1d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(1)
    integer(i4) :: maskshape(1)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_1d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_1d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_1d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_1d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 1)
      allocate(data(datashape(1)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_1d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_1d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(1)
    integer(i8) :: maskshape(1)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_1d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_1d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_1d_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_2d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_2d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_2d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(2)
    integer(i4) :: maskshape(2)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_2d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_2d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_2d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_2d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 2)
      allocate(data(datashape(1), datashape(2)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_2d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_2d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(2)
    integer(i8) :: maskshape(2)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_2d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_2d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_2d_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_3d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_3d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_3d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(3)
    integer(i4) :: maskshape(3)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_3d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_3d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_3d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_3d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 3)
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_3d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_3d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(3)
    integer(i8) :: maskshape(3)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_3d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_3d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_3d_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_4d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_4d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_4d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(4)
    integer(i4) :: maskshape(4)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_4d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_4d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_4d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_4d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 4)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_4d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_4d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(4)
    integer(i8) :: maskshape(4)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_4d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_4d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_4d_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_5d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_5d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_5d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(5)
    integer(i4) :: maskshape(5)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_5d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_5d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_5d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_5d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 5)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_5d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_5d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(5)
    integer(i8) :: maskshape(5)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_5d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_5d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_5d_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_6d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_6d_i4

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_6d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(6)
    integer(i4) :: maskshape(6)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_6d_i4

  !> \brief Write data to the selected variable slice.
  subroutine setData_6d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_6d_i4

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_6d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 6)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_6d_i4

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_6d_i4(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i4) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(6)
    integer(i8) :: maskshape(6)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_6d_i4

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_6d_i4(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in) :: values(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_6d_i4

  !> \brief Read the explicit fill value or use the default for the requested kind.
  subroutine getVariableFillValue_i4(self, fvalue)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: fvalue

    if (self%hasAttribute(CF_FILL_VALUE)) then
      call self%getAttribute(CF_FILL_VALUE, fvalue)
    else
      fvalue = NF90_FILL_INT
    end if

  end subroutine getVariableFillValue_i4

  !> \brief Read validity limits and the fill value, and select the validity test.
  subroutine getCFAttributes_i4(self, minValue, maxValue, fillValue, flagMissing)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(out) :: minValue, maxValue, fillValue
    integer(i4), intent(out) :: flagMissing

    integer(i4) :: valid_range(2)

    flagMissing = CF_USE_FILL_VALUE
    call self%getFillValue(fillValue)
    if (self%hasAttribute(CF_VALID_RANGE)) then
      flagMissing = CF_USE_VALID_RANGE
      call self%getAttribute(CF_VALID_RANGE, valid_range)
      minValue = valid_range(1)
      maxValue = valid_range(2)
    else if (self%hasAttribute(CF_VALID_MIN)) then
      flagMissing = CF_USE_VALID_MIN
      call self%getAttribute(CF_VALID_MIN, minValue)
    else if (self%hasAttribute(CF_VALID_MAX)) then
      flagMissing = CF_USE_VALID_MAX
      call self%getAttribute(CF_VALID_MAX, maxValue)
    end if

  end subroutine getCFAttributes_i4

  !> \brief Set the variable fill value if no explicit fill value exists.
  subroutine setVariableFillValue_i4(self, fvalue)
    class(NcVariable), intent(inout) :: self
    integer(i4), intent(in) :: fvalue

    if (.not. self%hasAttribute(CF_FILL_VALUE)) then
      call self%setAttribute(CF_FILL_VALUE, fvalue)
    end if

  end subroutine setVariableFillValue_i4

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_0d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_0d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_0d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8) :: tmp(1)

    call check (nf90_get_var(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_0d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_0d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_0d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_0d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_0d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_0d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8) :: tmp(1)

    call check (nf90_get_var64(self%parent%id, self%id, tmp, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    data = tmp(1)
    if (present(mask)) then
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_0d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_0d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_0d_i8

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_1d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_1d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_1d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(1)
    integer(i4) :: maskshape(1)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_1d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_1d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_1d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_1d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 1)
      allocate(data(datashape(1)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_1d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_1d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(1)
    integer(i8) :: maskshape(1)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_1d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_1d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_1d_i8

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_2d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_2d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_2d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(2)
    integer(i4) :: maskshape(2)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_2d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_2d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_2d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_2d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 2)
      allocate(data(datashape(1), datashape(2)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_2d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_2d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(2)
    integer(i8) :: maskshape(2)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_2d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_2d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_2d_i8

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_3d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_3d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_3d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(3)
    integer(i4) :: maskshape(3)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_3d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_3d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_3d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_3d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 3)
      allocate(data(datashape(1), datashape(2), datashape(3)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_3d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_3d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(3)
    integer(i8) :: maskshape(3)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_3d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_3d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_3d_i8

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_4d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_4d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_4d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(4)
    integer(i4) :: maskshape(4)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_4d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_4d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_4d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_4d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 4)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_4d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_4d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(4)
    integer(i8) :: maskshape(4)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_4d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_4d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_4d_i8

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_5d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_5d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_5d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(5)
    integer(i4) :: maskshape(5)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_5d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_5d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_5d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_5d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 5)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_5d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_5d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(5)
    integer(i8) :: maskshape(5)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_5d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_5d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_5d_i8

  !> \brief Read the selected variable data, allocating array results.
  subroutine getData_6d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape(start, cnt, stride)
    datashape = getReadShape(slcshape, size(shape(data)))
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check (nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask =.true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData_6d_i8

  !> \brief Read the selected variable data into an existing scalar or array.
  subroutine readInto_6d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i4), allocatable :: slcshape(:), expected_shape(:)
    integer(i4) :: datashape(6)
    integer(i4) :: maskshape(6)

    datashape = shape(data)
    slcshape = self%getSlicingShape(start, cnt, stride)
    expected_shape = getReadShape(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto_6d_i8

  !> \brief Write data to the selected variable slice.
  subroutine setData_6d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:,:,:,:)
    integer(i4), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData_6d_i8

  !> \brief Read the selected variable data using 64-bit slice indices, allocating array results.
  subroutine getData64_6d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out), allocatable :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), allocatable, optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), datashape(:)

    slcshape = self%getSlicingShape64(start, cnt, stride)
    datashape = getReadShape64(slcshape, 6)
      allocate(data(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      allocate(mask(datashape(1), datashape(2), datashape(3), datashape(4), datashape(5), datashape(6)))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine getData64_6d_i8

  !> \brief Read into existing storage using 64-bit slice indices.
  subroutine readInto64_6d_i8(self, data, start, cnt, stride, map, mask)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: data(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    logical, intent(out), optional :: mask(:,:,:,:,:,:)

    integer(i4) :: flagMissing
    integer(i8) :: fillValue, minValue, maxValue
    integer(i8), allocatable :: slcshape(:), expected_shape(:)
    integer(i8) :: datashape(6)
    integer(i8) :: maskshape(6)

    datashape = shape(data, kind=i8)
    slcshape = self%getSlicingShape64(start, cnt, stride)
    expected_shape = getReadShape64(slcshape, size(datashape))
    if (size(expected_shape) /= size(datashape)) &
      call error_message("NcVariable%readInto64: data rank mismatch for variable: ", trim(self%getName()))
    if (any(expected_shape /= datashape)) &
      call error_message("NcVariable%readInto64: data shape mismatch for variable: ", trim(self%getName()))

    call check(nf90_get_var64(self%parent%id, self%id, data, start, cnt, stride, map), &
            "Could not read data from variable: " // trim(self%getName()))
    if (present(mask)) then
      maskshape = shape(mask, kind=i8)
      if (any(maskshape /= datashape)) &
        call error_message("NcVariable%readInto64: mask shape mismatch for variable: ", trim(self%getName()))
      mask = .true.
      call self%getCFAttributes(minValue, maxValue, fillValue, flagMissing)
      select case(flagMissing)
      case(CF_USE_FILL_VALUE)
        mask = .not. (data == fillValue)
      case(CF_USE_VALID_MIN)
        mask = data >= minValue
      case(CF_USE_VALID_MAX)
        mask = data <= maxValue
      case(CF_USE_VALID_RANGE)
        mask = (data <= maxValue) .and. (data >= minValue)
      end select
    end if

  end subroutine readInto64_6d_i8

  !> \brief Write data to the selected variable slice using 64-bit indices.
  subroutine setData64_6d_i8(self, values, start, cnt, stride, map)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in) :: values(:,:,:,:,:,:)
    integer(i8), intent(in), optional :: start(:), cnt(:), stride(:), map(:)
    call check(nf90_put_var64(self%parent%id, self%id, values, start, cnt, stride, map), &
            "Failed to write data into variable: " // trim(self%getName()))

  end subroutine setData64_6d_i8

  !> \brief Read the explicit fill value or use the default for the requested kind.
  subroutine getVariableFillValue_i8(self, fvalue)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: fvalue

    if (self%hasAttribute(CF_FILL_VALUE)) then
      call self%getAttribute(CF_FILL_VALUE, fvalue)
    else
      fvalue = NF90_FILL_INT
    end if

  end subroutine getVariableFillValue_i8

  !> \brief Read validity limits and the fill value, and select the validity test.
  subroutine getCFAttributes_i8(self, minValue, maxValue, fillValue, flagMissing)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(out) :: minValue, maxValue, fillValue
    integer(i4), intent(out) :: flagMissing

    integer(i8) :: valid_range(2)

    flagMissing = CF_USE_FILL_VALUE
    call self%getFillValue(fillValue)
    if (self%hasAttribute(CF_VALID_RANGE)) then
      flagMissing = CF_USE_VALID_RANGE
      call self%getAttribute(CF_VALID_RANGE, valid_range)
      minValue = valid_range(1)
      maxValue = valid_range(2)
    else if (self%hasAttribute(CF_VALID_MIN)) then
      flagMissing = CF_USE_VALID_MIN
      call self%getAttribute(CF_VALID_MIN, minValue)
    else if (self%hasAttribute(CF_VALID_MAX)) then
      flagMissing = CF_USE_VALID_MAX
      call self%getAttribute(CF_VALID_MAX, maxValue)
    end if

  end subroutine getCFAttributes_i8

  !> \brief Set the variable fill value if no explicit fill value exists.
  subroutine setVariableFillValue_i8(self, fvalue)
    class(NcVariable), intent(inout) :: self
    integer(i8), intent(in) :: fvalue

    if (.not. self%hasAttribute(CF_FILL_VALUE)) then
      call self%setAttribute(CF_FILL_VALUE, fvalue)
    end if

  end subroutine setVariableFillValue_i8


  !> \brief Compute the requested slice shape using 32-bit indices.
  function getSlicingShape(self, instart, incnt, instride) result(out)
    class(NcVariable), intent(in) :: self
    integer(i4), intent(in), optional :: instart(:) !< One-based starting index for each supplied axis, used when count is absent.
    integer(i4), intent(in), optional :: incnt(:) !< Explicit element counts for the supplied axes.
    integer(i4), intent(in), optional :: instride(:) !< Stride for each supplied axis, used when count is absent.
    integer(i4), allocatable :: out(:)

    out = self%getShape()

    if (present(incnt)) then
      out(:size(incnt)) = incnt
      ! out = incnt
    else
      if (present(instart)) then
        out(:size(instart)) = out(:size(instart)) - (instart - 1)
      end if
      if (present(instride)) then
        out(:size(instride)) = out(:size(instride)) / instride
      end if
    end if

  end function getSlicingShape

  !> \brief Compute the requested slice shape using 64-bit indices.
  function getSlicingShape64(self, instart, incnt, instride) result(out)
    class(NcVariable), intent(in) :: self
    integer(i8), intent(in), optional :: instart(:) !< One-based starting index for each supplied axis, used when count is absent.
    integer(i8), intent(in), optional :: incnt(:) !< Explicit element counts for the supplied axes.
    integer(i8), intent(in), optional :: instride(:) !< Stride for each supplied axis, used when count is absent.
    integer(i8), allocatable :: out(:)

    out = self%getShape64()

    if (present(incnt)) then
      out(:size(incnt)) = incnt
    else
      if (present(instart)) then
        out(:size(instart)) = out(:size(instart)) - (instart - 1_i8)
      end if
      if (present(instride)) then
        out(:size(instride)) = out(:size(instride)) / instride
      end if
    end if

  end function getSlicingShape64

  !> \brief Match 32-bit slice lengths to the requested output rank.
  !! Keep matching ranks as supplied. If needed, drop singleton axes to match the output rank.
  function getReadShape(slcshape, outrank) result(out)
    integer(i4), intent(in) :: slcshape(:) !< Lengths of the sliced axes.
    integer(i4), intent(in) :: outrank !< Requested number of output axes.
    integer(i4) :: naxis
    integer(i4), allocatable :: out(:)

    naxis = count(slcshape > 1)

    if (all(slcshape == 1)) then
      ! return 1-element array
      allocate(out(size(slcshape)))
      out(:) = 1
    else if (size(slcshape) == outrank) then
      ! sizes fit
      out = slcshape
    else if (naxis == outrank) then
      out = pack(slcshape, slcshape > 1)
      ! else if (naxis .lt. outrank) then
      ! would be nice...
    else
      call error_message("Given indices do not match output variable rank!")
    end if
  end function getReadShape

  !> \brief Match 64-bit slice lengths to the requested output rank.
  !! Keep matching ranks as supplied. If needed, drop singleton axes to match the output rank.
  function getReadShape64(slcshape, outrank) result(out)
    integer(i8), intent(in) :: slcshape(:) !< Lengths of the sliced axes.
    integer(i4), intent(in) :: outrank !< Requested number of output axes.
    integer(i4) :: naxis
    integer(i8), allocatable :: out(:)

    naxis = count(slcshape > 1_i8)

    if (all(slcshape == 1_i8)) then
      ! return 1-element array
      allocate(out(size(slcshape)))
      out(:) = 1_i8
    else if (size(slcshape) == outrank) then
      ! sizes fit
      out = slcshape
    else if (naxis == outrank) then
      out = pack(slcshape, slcshape > 1_i8)
    else
      call error_message("Given indices do not match output variable rank!")
    end if
  end function getReadShape64

  !> \brief Translate a supported FORCES type code to a NetCDF type constant.
  function getDtypeFromString(dtype)
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer
    integer(i4) :: getDtypeFromString
    character(*)         :: dtype !< FORCES type code.
    select case(dtype)
    case("f32")
       getDtypeFromString = NF90_FLOAT
    case("f64")
       getDtypeFromString = NF90_DOUBLE
    case("i8")
       getDtypeFromString = NF90_BYTE
    case("i16")
       getDtypeFromString = NF90_SHORT
    case("i32")
       getDtypeFromString = NF90_INT
    case("i64")
       getDtypeFromString = NF90_INT64
    case("char")
       getDtypeFromString = NF90_CHAR
    case default
       write(diagnostic_text, *) "Datatype not understood: ", dtype
       call error_message(trim(diagnostic_text))
    end select
  end function getDtypeFromString

  !> \brief Translate a supported NetCDF type constant to a FORCES type code.
  function getDtypeFromInteger(dtype)
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer
    character(4) :: getDtypeFromInteger
    integer(i4) :: dtype !< NetCDF type constant.
    select case(dtype)
    case(NF90_FLOAT)
       getDtypeFromInteger = "f32"
    case(NF90_DOUBLE)
       getDtypeFromInteger = "f64"
    case(NF90_BYTE)
       getDtypeFromInteger = "i8"
    case(NF90_SHORT)
       getDtypeFromInteger = "i16"
    case(NF90_INT)
       getDtypeFromInteger = "i32"
    case(NF90_INT64)
       getDtypeFromInteger = "i64"
    case(NF90_CHAR)
       getDtypeFromInteger = "char"
    case default
       write(diagnostic_text, *) "Datatype not understood: ", dtype
       call error_message(trim(diagnostic_text))
    end select
  end function getDtypeFromInteger

  !> \brief Translate a file creation mode name to its NetCDF flag.
  !! Mode names are case-sensitive.
  function getCreationMode(cmode)
    character(*), intent(in), optional :: cmode !< Format name (NETCDF4 by default, SHARE, CLASSIC, HDF5, 64BIT_OFFSET).
    integer(i4) :: getCreationMode
    character(256) :: mode

    if (.not. (present(cmode))) then
      mode = "NETCDF4"
    else
      mode = cmode
    end if

    select case(trim(mode))
    case ("NETCDF4")
      getCreationMode = NF90_NETCDF4
    case ("SHARE")
      getCreationMode = NF90_SHARE
    case ("CLASSIC")
      getCreationMode = NF90_CLASSIC_MODEL
    case ("HDF5")
      getCreationMode = NF90_HDF5
    case ("64BIT_OFFSET")
      getCreationMode = NF90_64BIT_OFFSET
    case default
      call error_message("Creation mode not understood: " // trim(mode))
    end select

  end function getCreationMode

  !> \brief Report a NetCDF error with its caller-supplied context.
  subroutine check(status, msg)
    integer(i4), intent(in) :: status !< Status returned by the NetCDF operation.
    character(*), intent(in) :: msg !< Context describing the attempted operation.
    if (status /= NF90_NOERR) &
      call error_message(trim(msg), ': ', trim(nf90_strerror(status)))
  end subroutine check

end module mo_netcdf
