!> \file    06_tdigest/01_quantile_mapping.f90
!> \copydoc tdigest_quantile_mapping
!> \sa \ref 06_tdigest/01_quantile_mapping.f90 "Full example with source code"

!> \example 06_tdigest/01_quantile_mapping.f90
!> \details \copydoc tdigest_quantile_mapping

!> \brief   Evaluate a weighted t-digest and apply quantile mapping on a 2-by-3 grid.
!> \details Uses in-memory samples to print a midpoint CDF at a tied value,
!!          then maps model values through a reference quantile function for
!!          each packed cell. The program prints to standard output and needs
!!          no input files or optional dependencies.
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
program tdigest_quantile_mapping
  use mo_kind, only: i4, dp
  use mo_grid, only: grid_t
  use mo_tdigest, only: tdigest_t
  use mo_tdigest_grid, only: tdigest_grid_t
  implicit none

  integer(i4), parameter :: nx = 2_i4, ny = 3_i4, ncells = nx*ny
  integer(i4), parameter :: ntraining = 4_i4, nforecast = 2_i4
  real(dp), parameter :: training_values(ntraining) = [1.0_dp, 2.0_dp, 4.0_dp, 8.0_dp]
  real(dp), parameter :: forecast_values(nforecast) = [3.0_dp, 6.0_dp]
  type(tdigest_t) :: slopes
  type(grid_t), target :: grid
  type(tdigest_grid_t) :: model, reference
  real(dp) :: model_training(ntraining,ncells), reference_training(ntraining,ncells)
  real(dp) :: forecast(nforecast,ncells), probabilities(nforecast,ncells), corrected(nforecast,ncells)
  real(dp) :: offset
  integer(i4) :: cell

  ! The two zero slopes carry one quarter of the total weight.
  call slopes%update(values=[0.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp], &
                     weights=[0.25_dp, 0.75_dp, 1.0_dp, 1.25_dp, 0.75_dp])
  call slopes%prepare_queries()
  print '(a,f6.3)', 'Midpoint CDF at zero slope = ', slopes%cdf(x=0.0_dp)

  ! Each training array has shape (time, packed_cell).
  call grid%init(nx=nx, ny=ny, cellsize=1.0_dp)
  do cell = 1_i4, ncells
    offset = 10.0_dp * real(cell - 1_i4, dp)
    model_training(:,cell) = training_values + offset
    reference_training(:,cell) = 2.0_dp * training_values + offset
    forecast(:,cell) = forecast_values + offset
  end do
  call model%init(grid=grid, ndigest=ncells)
  call reference%init(grid=grid, ndigest=ncells)
  call model%update_packed(values=model_training)
  call reference%update_packed(values=reference_training)
  call model%prepare_queries()
  call reference%prepare_queries()

  call model%cdf_packed(values=forecast, probabilities=probabilities)
  call reference%quantile_packed(probabilities=probabilities, values=corrected)
  print '(a)', ' x  y    Model t1   Model t2  Mapped t1  Mapped t2'
  do cell = 1_i4, ncells
    print '(i2,1x,i2,4(1x,f10.3))', grid%cell_ij(cell,:), forecast(:,cell), corrected(:,cell)
  end do
end program tdigest_quantile_mapping
