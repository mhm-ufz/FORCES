module test_mo_sce

  use funit
  use mo_kind, only: i4, i8, dp
  use mo_sce, only: sce
  use mo_opt_functions, only: ackley, griewank
  use mo_optimizee, only: function_optimizee
#ifdef MPI
  use mpi_f08, only: MPI_Comm, MPI_COMM_SELF, MPI_Finalize, MPI_Init, MPI_Initialized
#endif

  implicit none

contains

  @test
  subroutine test_sce_ackley()

    type(function_optimizee) :: objective

    objective%func_pointer => ackley
    call check_sce(objective, 30_i4, 2_i4, 0.02_dp, 'sce_ackley.restart', run_parallel=.false.)

  end subroutine test_sce_ackley

  @test
  subroutine test_sce_griewank()

    type(function_optimizee) :: objective
#ifdef MPI
    logical :: initialized
#endif

    objective%func_pointer => griewank
#ifdef MPI
    call MPI_Initialized(initialized)
    if (.not. initialized) call MPI_Init()
#endif

    call check_sce(objective, 3_i4, 2_i4, 0.04_dp, 'sce_griewank.restart', run_parallel=.false.)

#ifdef MPI
    call check_sce(objective, 3_i4, 2_i4, 0.04_dp, 'sce_griewank_mpi.restart', run_parallel=.false., comm=MPI_COMM_SELF)
    if (.not. initialized) call MPI_Finalize()
#endif

  end subroutine test_sce_griewank

  @test
  subroutine test_sce_griewank_parallel()

    type(function_optimizee) :: objective

    objective%func_pointer => griewank
    call check_sce(objective, 3_i4, 4_i4, 0.08_dp, 'sce_griewank_parallel.restart', run_parallel=.true.)

  end subroutine test_sce_griewank_parallel

  subroutine check_sce(objective, n, complexes, target_cost, checkpoint, run_parallel &
#ifdef MPI
      , comm &
#endif
      )

    type(function_optimizee), intent(inout) :: objective
    integer(i4), intent(in) :: n, complexes
    real(dp), intent(in) :: target_cost
    character(*), intent(in) :: checkpoint
    logical, intent(in) :: run_parallel
#ifdef MPI
    type(MPI_Comm), optional, intent(in) :: comm !< MPI worker communicator for this test
#endif

    integer(i8), parameter :: max_evals = 30000_i8
    real(dp), parameter :: tolerance = 1.e-12_dp
    real(dp) :: pini(n), prange(n, 2), opt(n), resumed_opt(n)
    logical :: mask(n)
    real(dp) :: bestf, resumed_bestf
    integer(i8) :: neval, resumed_neval
    real(dp), allocatable :: history(:), resumed_history(:)

    pini = 0.5_dp
    prange(:, 1) = -10.0_dp
    prange(:, 2) = 10.0_dp
    mask = .true.

    opt = sce(objective, pini, prange, mymaxn=max_evals, mymaxit=.false., &
        mykstop=10_i4, mypcento=0.0001_dp, mypeps=0.001_dp, myseed=10987_i8, &
        myngs=complexes, mynpg=2*n+1, mynps=n+1, mynspl=2*n+1, mymings=complexes, &
        myiniflg=1_i4, myprint=0_i4, mymask=mask, myalpha=0.8_dp, mybeta=0.45_dp, &
        tmp_file=checkpoint//'.best', popul_file=checkpoint//'.population', restart_file=checkpoint, &
#ifdef MPI
        comm=comm, &
#endif
        parallel=run_parallel, bestf=bestf, neval=neval, history=history)

    ! Both test functions have a global minimum of zero.
    @assertTrue(bestf < target_cost, message='SCE should approach the global minimum')
    @assertTrue(all(opt >= prange(:,1) .and. opt <= prange(:,2)))
    @assertEqual(objective%evaluate(opt), bestf, tolerance=tolerance)
    @assertTrue(neval > complexes * (2*n+1) .and. neval <= max_evals)
    @assertEqual(neval, size(history, kind=i8))

    ! Parallel evaluation order can vary between otherwise identical runs.
    if (run_parallel) return

    resumed_opt = sce(objective, pini, prange, restart=.true., restart_file=checkpoint, &
#ifdef MPI
        comm=comm, &
#endif
        bestf=resumed_bestf, neval=resumed_neval, history=resumed_history)

    @assertEqual(neval, resumed_neval)
    @assertEqual(bestf, resumed_bestf, tolerance=tolerance)
    @assertEqual(opt, resumed_opt, tolerance=tolerance)
    @assertEqual(history, resumed_history, tolerance=tolerance)

  end subroutine check_sce

end module test_mo_sce
