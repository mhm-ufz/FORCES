module test_mo_tdigest_restart
  use funit
  use mo_kind, only: i4, i8, dp
  use mo_constants, only: nodata_i4
  use mo_tdigest, only: tdigest_t, read_tdigests, write_tdigests
  use mo_grid, only: grid_t
  use mo_grid_constants, only: spherical, bottom_up
  use mo_tdigest_grid, only: tdigest_grid_t
  use mo_netcdf, only: NcDataset, NcVariable
  use ieee_arithmetic, only: ieee_is_nan
  implicit none

contains

  @test
  subroutine test_checkpoint_round_trip()
    type(tdigest_t) :: initial(3)
    type(tdigest_t), allocatable :: restored(:)
    type(NcDataset) :: nc
    integer(i4) :: i
    real(dp) :: value, before(5), after(5)
    real(dp), parameter :: probes(5) = [-2.0_dp, 0.0_dp, 0.5_dp, 1.0_dp, 2.0_dp]
    character(*), parameter :: path = "test_mo_tdigest_checkpoint.nc"

    call initial(1)%init(50.0_dp)
    do i = 1_i4, 1003_i4
      value = merge(0.0_dp, 1.0_dp, mod(i-1_i4,5_i4) < 2_i4)
      call initial(1)%add(value, 0.1_dp)
    end do
    call initial(2)%add(-2.0_dp, 1.25_dp)
    @assertFalse(initial(1)%queries_prepared())
    @assertFalse(initial(2)%queries_prepared())
    nc = NcDataset(path, "w")
    call write_tdigests(nc, initial, "state_")
    @assertFalse(nc%hasVariable("state_tdigest_pending_offset"))
    @assertTrue(initial(1)%queries_prepared())
    call nc%close()

    nc = NcDataset(path, "r")
    call read_tdigests(nc, restored, "state_")
    call nc%close()
    @assertEqual(size(restored), 3)
    @assertEqual(restored(1)%size(), initial(1)%size())
    @assertEqual(restored(2)%size(), 1.25_dp)
    @assertEqual(restored(3)%size(), 0.0_dp)
    @assertTrue(ieee_is_nan(restored(3)%cdf(1.0_dp)))
    call initial(1)%cdf_batch(probes, before)
    call restored(1)%cdf_batch(probes, after)
    @assertEqual(after, before)
    @assertEqual(restored(1)%cdf(0.0_dp), 201.0_dp/1003.0_dp, tolerance=1.0e-13_dp)
    @assertEqual(restored(2)%quantile(0.1_dp), -2.0_dp)

    do i = 1_i4, 311_i4
      value = real(mod(i,31_i4),dp)/15.0_dp
      call initial(1)%add(value, 1.25_dp)
      call restored(1)%add(value, 1.25_dp)
    end do
    call initial(1)%prepare_queries()
    call restored(1)%prepare_queries()
    call initial(1)%cdf_batch(probes, before)
    call restored(1)%cdf_batch(probes, after)
    @assertEqual(after, before)
    @assertEqual(restored(1)%quantile(0.8_dp), initial(1)%quantile(0.8_dp))
  end subroutine test_checkpoint_round_trip

  @test
  subroutine test_empty_checkpoint()
    type(tdigest_t) :: initial(2)
    type(tdigest_t), allocatable :: restored(:)
    type(NcDataset) :: nc
    type(NcVariable) :: var
    integer(i8), allocatable :: offsets(:)
    character(*), parameter :: path = "test_mo_tdigest_empty.nc"

    nc = NcDataset(path, "w")
    call write_tdigests(nc, initial, "")
    call nc%close()
    nc = NcDataset(path, "r")
    var = nc%getVariable("tdigest_centroid_offset")
    call var%getData(offsets)
    @assertEqual(offsets, [0_i8,0_i8,0_i8])
    call read_tdigests(nc, restored, "")
    call nc%close()
    @assertEqual(size(restored), 2)
    @assertTrue(ieee_is_nan(restored(2)%quantile(0.5_dp)))
    call restored(2)%add(10.0_dp)
    call restored(2)%prepare_queries()
    @assertEqual(restored(2)%cdf(10.0_dp), 0.5_dp)
  end subroutine test_empty_checkpoint
  @test
  subroutine test_grid_checkpoint()
    type(grid_t), target :: grid, restored_grid
    type(tdigest_grid_t) :: initial, restored
    type(NcDataset) :: nc
    type(NcVariable) :: map
    integer(i4), allocatable :: stored_ids(:,:)
    integer(i4) :: fill
    logical, parameter :: mask(2,2) = reshape([.true., .false., .true., .true.], [2,2])
    integer(i4), parameter :: ids(3) = [1_i4, 0_i4, 1_i4]
    real(dp), parameter :: input(3) = [0.0_dp, 100.0_dp, 1.0_dp]
    real(dp) :: before(3), after(3)
    character(*), parameter :: file = "test_mo_tdigest_grid_checkpoint.nc"
    character(*), parameter :: second_file = "test_mo_tdigest_grid_checkpoint_file.nc"

    call grid%init(nx=2_i4, ny=2_i4, xllcorner=10.0_dp, yllcorner=50.0_dp, &
                   cellsize=0.5_dp, y_direction=bottom_up, coordsys=spherical, mask=mask)
    call initial%init(grid, 2_i4, ids)
    call initial%add_packed(input, 0.75_dp)
    nc = NcDataset(file, "w")
    call grid%to_netcdf(nc)
    call initial%to_restart(nc)
    call nc%close()
    call grid%to_netcdf(path=second_file)
    call initial%to_restart(path=second_file)

    nc = NcDataset(file, "r")
    @assertFalse(nc%hasVariable("mask_col_cnt"))
    @assertTrue(nc%hasVariable("tdigest_centroid_offset"))
    map = nc%getVariable("digest_id")
    associate(dims => map%getDimensions())
      @assertEqual(trim(dims(1)%getName()), "lon")
      @assertEqual(trim(dims(2)%getName()), "lat")
    end associate
    call map%getFillValue(fill)
    @assertEqual(fill, nodata_i4)
    call map%getData(stored_ids)
    @assertEqual(stored_ids, reshape([1_i4, nodata_i4, 0_i4, 1_i4], [2_i4, 2_i4]))
    call restored%from_restart(nc, restored_grid, read_grid=.true.)
    call nc%close()
    @assertTrue(all(restored_grid%mask .eqv. mask))
    @assertEqual(restored_grid%cell_ij, grid%cell_ij)
    @assertEqual(restored_grid%y_direction, bottom_up)
    call restored%cdf_packed(input, after)
    @assertEqual(after(1), 0.25_dp)
    @assertTrue(ieee_is_nan(after(2)))
    @assertEqual(after(3), 0.75_dp)

    restored_grid%cell_area = 123.0_dp
    call restored%from_restart(path=second_file, grid=restored_grid)
    @assertTrue(all(restored_grid%cell_area == 123.0_dp))
    call initial%add_packed([2.0_dp, 99.0_dp, 0.0_dp], 0.5_dp)
    call restored%add_packed([2.0_dp, 99.0_dp, 0.0_dp], 0.5_dp)
    call initial%prepare_queries()
    call restored%prepare_queries()
    call initial%cdf_packed(input, before)
    call restored%cdf_packed(input, after)
    @assertEqual(after(1), before(1))
    @assertTrue(ieee_is_nan(after(2)))
    @assertEqual(after(3), before(3))
  end subroutine test_grid_checkpoint
end module test_mo_tdigest_restart
