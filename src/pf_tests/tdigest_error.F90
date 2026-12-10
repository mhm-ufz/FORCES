program tdigest_error
  use mo_kind, only: i4, i8, dp
  use mo_grid, only: grid_t
  use mo_tdigest, only: tdigest_t
  use mo_tdigest_grid, only: tdigest_grid_t
  use ieee_arithmetic, only: ieee_value, ieee_quiet_nan
#ifdef FORCES_WITH_NETCDF
  use mo_constants, only: nodata_i4
  use mo_grid_constants, only: top_down, bottom_up
  use mo_tdigest, only: read_tdigests, write_tdigests
  use mo_netcdf, only: NcDataset, NcVariable, NcDimension
#endif
  implicit none

  type(tdigest_t) :: digest, source
  type(grid_t), target :: grid
  type(tdigest_grid_t) :: collection
  real(dp) :: probability, probabilities(2)
  character(64) :: scenario

  call get_command_argument(1, scenario)
  select case (trim(scenario))
    case ("self_merge")
      call grid%init(nx=1_i4, ny=1_i4, cellsize=1.0_dp)
      call collection%init(grid, 1_i4)
      call collection%merge_ids(1_i4, 1_i4)
    case ("merge_overflow")
      call digest%add(0.0_dp, huge(0.0_dp))
      call source%add(1.0_dp)
      call digest%merge(source)
    case ("zero_weight")
      call digest%add(0.0_dp, 0.0_dp)
    case ("nonfinite_weight")
      call digest%update([0.0_dp], ieee_value(0.0_dp, ieee_quiet_nan))
    case ("weight_count")
      call digest%update(values=[0.0_dp, 1.0_dp], weights=[1.0_dp])
    case ("invalid_sample_weight")
      call digest%update(values=[0.0_dp, 1.0_dp], weights=[1.0_dp, -1.0_dp])
    case ("query_unprepared")
      call digest%add(0.0_dp)
      probability = digest%cdf(0.0_dp)
      print *, probability
    case ("batch_length")
      call digest%cdf_batch([0.0_dp], probabilities)
#ifdef FORCES_WITH_NETCDF
    case ("centroid_weight", "centroid_nan", "inconsistent_weight", "centroid_offsets", "legacy")
      call restore_invalid_checkpoint(trim(scenario))
    case ("endpoint_weights")
      call restore_invalid_checkpoint(trim(scenario))
    case ("orientation", "mask", "mask_extra_id", "packed_order", "dimension_order", "packed_offsets", "write_axes")
      call check_invalid_grid(trim(scenario))
#endif
    case default
      print *, "Unknown t-digest test case: ", trim(scenario)
  end select
  error stop 2

#ifdef FORCES_WITH_NETCDF
contains

  subroutine restore_invalid_checkpoint(test_case)
    character(*), intent(in) :: test_case
    type(tdigest_t) :: initial(1)
    type(tdigest_t), allocatable :: restored(:)
    type(NcDataset) :: nc
    type(NcVariable) :: var
    character(:), allocatable :: path

    path = "tdigest_error_"//test_case//".nc"
    call initial(1)%update([0.0_dp, 1.0_dp], 2.25_dp)
    nc = NcDataset(path, "w")
    call write_tdigests(nc, initial, "")
    select case (test_case)
      case ("centroid_weight")
        var = nc%getVariable("tdigest_centroid_weight")
        call var%setData([-2.25_dp, 2.25_dp])
      case ("centroid_nan")
        var = nc%getVariable("tdigest_centroid_weight")
        call var%setData([2.25_dp, ieee_value(0.0_dp, ieee_quiet_nan)])
      case ("inconsistent_weight")
        var = nc%getVariable("tdigest_total_weight")
        call var%setData([5.5_dp])
      case ("endpoint_weights")
        var = nc%getVariable("tdigest_min_weight")
        call var%setData([3.0_dp])
        var = nc%getVariable("tdigest_max_weight")
        call var%setData([3.0_dp])
      case ("centroid_offsets")
        var = nc%getVariable("tdigest_centroid_offset")
        call var%setData([0_i8, -1_i8])
      case ("legacy")
        var = nc%getVariable("tdigest_centroid_offset")
        call var%setAttribute("backend", "merging_k2")
        call var%setAttribute("schema_version", 2_i4)
    end select
    call nc%close()
    nc = NcDataset(path, "r")
    call read_tdigests(nc, restored, "")
    call nc%close()
  end subroutine restore_invalid_checkpoint

  subroutine check_invalid_grid(test_case)
    character(*), intent(in) :: test_case
    logical, parameter :: original_mask(2,2) = reshape([.true., .false., .true., .true.], [2,2])
    logical, parameter :: other_mask(2,2) = reshape([.false., .true., .true., .true.], [2,2])
    logical, parameter :: mask_without_zero_id(2,2) = reshape([.true., .false., .false., .true.], [2,2])
    type(grid_t), target :: original_grid, other
    type(tdigest_grid_t) :: initial, restored
    type(NcDataset) :: nc
    type(NcVariable) :: var
    type(NcDimension) :: xdim, ydim
    integer(i4) :: cell(2)
    character(:), allocatable :: path

    path = "tdigest_error_"//test_case//".nc"
    call original_grid%init(nx=2_i4, ny=2_i4, cellsize=1.0_dp, y_direction=bottom_up, mask=original_mask)
    call initial%init(original_grid, 1_i4, [1_i4, 0_i4, 1_i4])
    nc = NcDataset(path, "w")
    call original_grid%to_netcdf(nc)
    if (test_case == "write_axes") then
      original_grid%xllcorner = 1.0_dp
      call initial%to_restart(nc)
      call nc%close()
      return
    end if
    if (test_case == "dimension_order") then
      xdim = nc%getDimension("x")
      ydim = nc%getDimension("y")
      var = nc%setVariable("digest_id", "i32", [ydim,xdim])
      call var%setFillValue(nodata_i4)
      call nc%close()
      call restored%from_restart(path, original_grid)
      return
    end if
    call initial%to_restart(nc)
    other = original_grid
    select case (test_case)
      case ("orientation")
        call other%init(nx=2_i4, ny=2_i4, cellsize=1.0_dp, y_direction=top_down, mask=original_mask)
      case ("mask")
        call other%init(nx=2_i4, ny=2_i4, cellsize=1.0_dp, y_direction=bottom_up, mask=other_mask)
      case ("mask_extra_id")
        call other%init(nx=2_i4, ny=2_i4, cellsize=1.0_dp, y_direction=bottom_up, mask=mask_without_zero_id)
      case ("packed_order")
        cell = other%cell_ij(1,:)
        other%cell_ij(1,:) = other%cell_ij(2,:)
        other%cell_ij(2,:) = cell
      case ("packed_offsets")
        other%mask_cum_col_cnt(2) = 0_i8
    end select
    call nc%close()
    call restored%from_restart(path, other)
  end subroutine check_invalid_grid
#endif

end program tdigest_error
