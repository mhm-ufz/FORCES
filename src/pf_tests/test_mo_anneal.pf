module test_mo_anneal

  use funit
  use mo_kind,    only: dp, i4, i8
  use mo_anneal,  only: anneal            !, anneal_valid
  use mo_anneal,  only: GetTemperature    !, GetTemperature_valid
  use mo_cost,    only: range_dp, cost_dp
  use mo_rng, only: get_timeseed
  use mo_optimizee, only: function_optimizee, optimizee
  use mo_message, only: error_message

  implicit none

  real(dp), parameter :: start(1) = [0.5_dp]
  real(dp), parameter :: bounds(1, 2) = reshape([0.0_dp, 1.0_dp], [1, 2])
  real(dp), parameter :: invalid_cost = -999.0_dp
  integer(i8), parameter :: fixed_seeds(3) = [259_i8, 1259_i8, 2259_i8]

  type, extends(optimizee) :: counting_objective
    integer(i4) :: evaluations = 0_i4
    real(dp) :: cost_change = 0.0_dp
    logical :: invalid_proposals = .false.
  contains
    procedure :: evaluate => counting_objective_evaluate
  end type counting_objective

  contains

    function counting_objective_evaluate(self, parameters, sigma, stddev_new, likeli_new) result(value)
      class(counting_objective), intent(inout) :: self
      real(dp), intent(in) :: parameters(:) !< parameter set to evaluate
      real(dp), optional, intent(in) :: sigma !< unused likelihood input
      real(dp), optional, intent(out) :: stddev_new !< unused likelihood output
      real(dp), optional, intent(out) :: likeli_new !< unused likelihood output
      real(dp) :: value

      self%evaluations = self%evaluations + 1_i4
      if (self%evaluations > 3000_i4) call error_message('anneal regression exceeded the evaluation budget')
      if (self%invalid_proposals .and. any(parameters /= start)) then
        value = invalid_cost
      else
        value = 10.0_dp + self%cost_change * real(self%evaluations - 1_i4, dp)
      end if
    end function counting_objective_evaluate

    subroutine unit_range(paraset, iPar, rangePar)
      real(dp), intent(in) :: paraset(:) !< current parameter set
      integer(i4), intent(in) :: iPar !< parameter index
      real(dp), intent(out) :: rangePar(2) !< lower and upper bounds

      rangePar = bounds(iPar, :)
    end subroutine unit_range

    @test
    subroutine test_small_budget_with_improvement()
      type(counting_objective) :: objective
      real(dp) :: best(1)
      real(dp), allocatable :: history(:, :)

      objective%cost_change = -0.001_dp
      best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=7_i4, seeds=fixed_seeds, history=history)
      @assertEqual(8_i4, objective%evaluations)
      @assertEqual(1, size(history, 1))
      @assertEqual(7.0_dp, history(1, 1))

      objective%evaluations = 0_i4
      best = anneal(objective, start, prange_func=unit_range, nITERmax=7_i4, seeds=fixed_seeds, history=history)
      @assertEqual(8_i4, objective%evaluations)
      @assertEqual(1, size(history, 1))
      @assertEqual(7.0_dp, history(1, 1))
    end subroutine test_small_budget_with_improvement

    @test
    subroutine test_one_ten_percent_extension()
      type(counting_objective) :: objective
      real(dp) :: best(1)
      real(dp), allocatable :: history(:, :)

      objective%cost_change = -0.001_dp
      best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=2000_i4, seeds=fixed_seeds, history=history)
      @assertEqual(2200_i4, objective%evaluations)
      @assertEqual(9, size(history, 1))
      @assertEqual(2199.0_dp, history(9, 1))
    end subroutine test_one_ten_percent_extension

    @test
    subroutine test_budget_without_improvement()
      type(counting_objective) :: objective
      real(dp) :: best(1)

      ! At this temperature, uphill moves with these costs are accepted.
      objective%cost_change = 0.01_dp
      best = anneal(objective, start, bounds, temp=1.0e20_dp, nITERmax=7_i4, seeds=fixed_seeds)
      @assertEqual(7_i4, objective%evaluations)
      @assertEqual(start, best)
    end subroutine test_budget_without_improvement

    @test
    subroutine test_budget_with_invalid_proposals()
      type(counting_objective) :: objective
      real(dp) :: best(1), costbest

      objective%invalid_proposals = .true.
      best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=7_i4, seeds=fixed_seeds, &
        undef_funcval=invalid_cost, funcbest=costbest)
      @assertEqual(7_i4, objective%evaluations)
      @assertEqual(start, best)
      @assertEqual(10.0_dp, costbest)

      objective%evaluations = 0_i4
      best = anneal(objective, start, bounds, nITERmax=7_i4, seeds=fixed_seeds, undef_funcval=invalid_cost, funcbest=costbest)
      @assertEqual(7_i4, objective%evaluations)
      @assertEqual(start, best)
      @assertEqual(10.0_dp, costbest)
    end subroutine test_budget_with_invalid_proposals

    @test
    subroutine test_one_evaluation_budget()
      type(counting_objective) :: objective
      real(dp) :: best(1), costbest
      real(dp), allocatable :: history(:, :)

      best = anneal(objective, start, bounds, nITERmax=1_i4, seeds=fixed_seeds, funcbest=costbest, history=history)
      @assertEqual(1_i4, objective%evaluations)
      @assertEqual(start, best)
      @assertEqual(10.0_dp, costbest)
      @assertEqual([0, 2], shape(history))
    end subroutine test_one_evaluation_budget

    @test
    subroutine test_convergence_before_budget()
      type(counting_objective) :: objective
      real(dp) :: best(1)
      real(dp), allocatable :: history(:, :)

      best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=2000_i4, nST=1_i4, seeds=fixed_seeds, history=history)
      @assertEqual(502_i4, objective%evaluations)
      @assertEqual(2, size(history, 1))
      @assertEqual(501.0_dp, history(2, 1))
      @assertEqual(start, best)
    end subroutine test_convergence_before_budget

    @test
    subroutine test_anneal_dp()
      real(dp), dimension(4)                  :: para
      real(dp)                                :: temperature
      real(dp)                                :: costbest
      real(dp), dimension(size(para,1))       :: parabest

      real(dp)                                :: costbestAll
      real(dp), dimension(size(para,1))       :: parabestAll
      real(dp)                                :: initialCost
      real(dp)                                :: finalCost
      real(dp)                                :: referenceCost
      real(dp)                                :: allowedGap
      ! Coefficients used to generate the observations in cost_dp.
      real(dp), parameter                     :: exact_fit(4) = [1.0_dp, 20.0_dp, 0.2_dp, 0.5_dp]
      real(dp), parameter                     :: max_relative_gap = 0.005_dp
      real(dp)                                :: rangePar(2)
      real(dp)                                :: t = 1.0E-5_dp
      real(dp)                                :: cost_tol

      integer(i4)                             :: i, runs
      ! Before budget accounting, each seeded run used 321,752 evaluations with nITERmax = 150,000.
      integer(i4), parameter                  :: quality_budget = 325000_i4
      integer(i8), dimension(3)               :: seeds
      real(dp)                                :: Tstart, Tend
      real(dp), dimension(:,:), allocatable   :: history
      logical                                 :: within_range

      type(function_optimizee) :: objective

      ! time dependent seeds
      call get_timeseed(seeds(1))
      seeds(2 : 3) = [seeds(1) + 1000_i8, seeds(1) + 2000_i8]
      print*, 'time dependent seeds would be: ', seeds

      runs = 4_i4

      para(1) = 2.0_dp
      para(2) = 10.0_dp
      para(3) = 0.5_dp
      para(4) = 0.4_dp

      objective%func_pointer => cost_dp

      ! Initialization
      print*, '-----------------------------------'
      print*, '   INITIALIZATION                  '
      print*, '-----------------------------------'
      print*, 'Initial parameter set:       ',para
      print*, 'Initial cost function value: ',objective%evaluate(para(:))
      initialCost = objective%evaluate(para(:))
      costbestAll = initialCost
      parabestAll = para(:)
      print*, '-----------------------------------'
      print*, '   INITIAL TEMPERATURE             '
      print*, '-----------------------------------'
      print*, 'Estimation of Initial Temperature: '
      seeds(1) = 854_i8
      seeds(2) = seeds(1) + 1000_i8
      print*, 'seeds used:                        ', seeds(1:2)
      temperature = GetTemperature(objective, para, 0.95_dp, &
          ! optionals
          prange_func=range_dp, &
          samplesize=500_i4, &
          seeds=seeds(1:2), &
          printflag=.true.)

      print*, '-----------------------------------'
      print*, '   SIMULATED ANNEALING             '
      print*, '-----------------------------------'

      ! Run Simulated Annealing <runs> times
      do i=1,runs
        ! Setting the seeds: Only used to generate comparable results for test case
        seeds(1) = int(i,i8)*259_i8
        seeds(2) = seeds(1) + 1000_i8
        seeds(3) = seeds(2) + 1000_i8
        print*, 'seeds used: ', seeds(1:3)
        !
        call cpu_time(Tstart)
        parabest = anneal(objective, para, &
              ! optionals
              prange_func=range_dp, &
              maxit=.false., &
              temp=temperature, &
              seeds=seeds,&
              LEN=250_i4, &
              nST=5_i4, &
              nITERmax=quality_budget, &
              eps=0.00001_dp,&
              acc=0.1_dp,&
              DT=0.90_dp, &
              printflag=.false., &
              funcbest=costbest, history=history, &
              weight=(/ 1.0_dp, 1.0_dp, 1.0_dp, 1.0_dp  /), &
              maskpara=(/ .true., .true., .true., .true. /), &
              undef_funcval=9999.0_dp, &
              ! settings for standard simulated annealing
              reflectionFlag=.False., &
              pertubFlexFlag=.True., &
              changeParaMode=1_i4)
              ! settings for dds generation of new parameter sets
              ! reflectionFlag=.True., &
              ! pertubFlexFlag=.False., &
              ! changeParaMode=3_i4)
        call cpu_time(Tend)
        if (costbestAll .gt. costbest) then
            costbestAll = costbest
            parabestAll = parabest
        end if
        print*,'Run ',i,':   cost = ',costbest,'  (CPU time = ',Tend-Tstart,' sec)'
      end do

      ! Print best overall solutions
      print*, '-----------------------------------'
      print*, 'Best solution found in ',runs,' Runs'
      print*, '   costbest = ', costbestAll
      print*, '   parabest = ', parabestAll

      finalCost = objective%evaluate(parabestAll(:))
      referenceCost = cost_dp(exact_fit)
      allowedGap = max_relative_gap * (initialCost - referenceCost)
      cost_tol = 32.0_dp * epsilon(1.0_dp)
      within_range = .true.
      do i = 1, size(parabestAll, 1)
        call range_dp(parabestAll, i, rangePar)
        within_range = within_range .and. &
            (parabestAll(i) >= rangePar(1) - t) .and. &
            (parabestAll(i) <= rangePar(2) + t)
      end do

      @assertEqual(costbestAll, finalCost, tolerance=cost_tol, message='anneal reported cost should match returned parameters')
      @assertEqual(0.0_dp, referenceCost, tolerance=1.0e-12_dp, message='the reference polynomial should fit the data')
      @assertTrue(costbestAll - referenceCost <= allowedGap, message='anneal should close at least 99.5% of the gap')
      @assertTrue(within_range, message='anneal should keep the best parameters inside the feasible range')

    end subroutine test_anneal_dp

end module test_mo_anneal
