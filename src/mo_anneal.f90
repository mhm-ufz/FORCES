!> \file mo_anneal.f90
!> \copydoc mo_anneal

!> \brief Anneal optimization of cost function.
!> \details Minimization of cost function and temperature finding of minima.
!> \changelog
!! - Juliane Mai, Mar 2012
!!   - module implementation
!! - Juliane Mai, May 2012
!!   - anneal: sp version
!! - Juliane Mai, May 2012
!!   - anneal: documentation
!! - Juliane Mai, May 2012
!!   - GetTemperature: sp and dp version
!! - Juliane Mai, Jun 2012
!!   - weighted parameter selection
!! - Juliane Mai, Aug 2012
!!   - function anneal instead of subroutine
!!   - using new module get_timeseed as default for seeding
!!   - new optional for minimization or maximization
!!   - fixed parameter ranges possible instead of interface range
!! - Juliane Mai, Nov 2012
!!   - history of achieved objective function values as optional out only in anneal but not anneal_valid
!! - Juliane Mai, Jan 2013
!!   - including DDS features in anneal, i.e. reflection at parameter boundaries,
!!     different parameter selection modes (one, all, neighborhood), and
!!     different parameter pertubation modes (flexible r=dR (anneal version) or
!!     constant r=0.2 (dds version))
!!   - remove sp versions
!!   - fixed and flexible parameter ranges are now in one function
!!     using optional arguments
!!   - undef_funcval instead of anneal_valid function
!! - Juliane Mai, Feb 2013
!!   - xor4096 optionals combined in save_state
!! - Arya Prasetya, Dec 2021
!!   - doxygen documentation anneal and get_temperature
!> \author Juliane Mai
!> \date Mar 2012
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_optimization
MODULE mo_anneal
  use mo_forces_message, only: error_message, message, warn_message

  USE mo_kind, ONLY : i4, i8, dp
  USE mo_utils, ONLY : le, ge
  USE mo_xor4096, ONLY : get_timeseed, xor4096, xor4096g, n_save_state
  USE mo_optimizee, ONLY : optimizee

  IMPLICIT NONE

  PUBLIC :: anneal                  ! Minimization of a cost function via Simulated Annealing
  PUBLIC :: GetTemperature          ! Function which returns the optimal initial temperature for
  !                                 ! a given acceptance ratio and initial parameter set

  ! ------------------------------------------------------------------

  !>        \brief Optimize cost function with simulated annealing.

  !>        \details
  !!        Optimizes a user provided cost function using the Simulated Annealing strategy.
  !!
  !!        \b Example
  !!
  !!        User defined extended type of optimizee `objective` which calculates the cost function value for a
  !!        parameter set (the interface given below has to be used for this function!).
  !!
  !!        \code{.f90}
  !!        use mo_optimizee, only: optimizee
  !!        type, extends(optimizee) :: your_optimizee
  !!        contains
  !!          ! to be implemented with signature: your_evaluate(self, parameters, sigma, stddev_new, likeli_new)
  !!          procedure :: evaluate => your_evaluate
  !!        end type function_optimizee
  !!        type(your_optimizee) :: objective
  !!        para = (/ 1.0_dp , 2.0_dp /)
  !!        prange(1,:) = (/ 0.0_dp, 10.0_dp /)
  !!        prange(2,:) = (/ 0.0_dp, 50.0_dp /)
  !!
  !!        parabest = anneal(objective, para, prange)
  !!        \endcode
  !!
  !!        See also test folder for a detailed example, "test/test_mo_anneal".
  !!
  !!        \b Literature
  !!        1. S. Kirkpatrick, C. D. Gelatt, and M. P. Vecchi.
  !!           _Optimization by simulated annealing_.
  !!           Science, 220:671-680, 1983.
  !!        2. N. Metropolis, A. W. Rosenbluth, M. N. Rosenbluth, A. H. Teller, and E. Teller.
  !!           _Equation of state calculations by fast computing machines_.
  !!           J. Chem. Phys., 21:1087-1092, June 1953.
  !!        3. B. A. Tolson, and C. A. Shoemaker.
  !!           _Dynamically dimensioned search algorithm for computationally efficient watershed model calibration_.
  !!           WRR, 43(1), W01413, 2007.
  !!
  !>        \param[inout] "class(optimizee) :: objective"               cost function to search the optimum
  !>        \param[in]  "real(dp),    dimension(:)       :: para"            Initial parameter set.
  !>        \param[in]  "real(dp), dimension(size(para),2), optional :: prange"
  !!                                                                         Lower and upper bound per parameter.
  !>        \param[in]  "interface, optional             :: prange_func"     Interface calculating the
  !!                                                                         feasible range for a parameter
  !!                                                                         at a certain point, if ranges are variable.
  !>        \param[in]  "real(dp), optional              :: temp"            Initial temperature. When absent, at most
  !!                                                                         half the target evaluations are used to
  !!                                                                         estimate it. The fallback is 1.0.
  !>        \param[in]  "real(dp), optional              :: DT"              Geometrical decreement of temperature. \n
  !!                                                                         0.7<DT<0.999. \n
  !!                                                                         DEFAULT: 0.9_dp.
  !>        \param[in]  "integer(i4), optional           :: nITERmax"        Target number of objective evaluations,
  !!                                                                         including initialization, temperature
  !!                                                                         sampling, invalid proposals and the final
  !!                                                                         check. If the best cost improves in the chain
  !!                                                                         that reaches the target, allow one extension
  !!                                                                         of 10% of the target, rounded up. \n
  !!                                                                         DEFAULT: 1000_i4.
  !>        \param[in]  "integer(i4), optional           :: LEN"             Length of Markov Chain. \n
  !!                                                                         DEFAULT: MAX(250_i4, 20_i4 * size(para,1)).
  !>        \param[in]  "integer(i4), optional           :: nST"             Number of consecutive LEN steps. \n
  !!                                                                         DEFAULT: 5_i4.
  !>        \param[in]  "real(dp), optional              :: eps"             Stopping criteria of epsilon decreement of
  !!                                                                         cost function \n
  !!                                                                         DEFAULT: 0.0001_dp
  !>        \param[in]  "real(dp), optional              :: acc"             Stopping criteria for Acceptance Ratio \n
  !!                                                                         acc    <= 0.1_dp \n
  !!                                                                         DEFAULT: 0.1_dp
  !>        \param[in]  "integer(i4/i8), dimension(3), optional      :: seeds"
  !!                                                                         Seeds of random numbers used for random parameter
  !!                                                                         set generation \n
  !!                                                                         DEFAULT: dependent on current time
  !>        \param[in]  "logical, optional                           :: printflag"
  !!                                                                         If .true. detailed command line output is written \n
  !!                                                                         DEFAULT: .false.
  !>        \param[in]  "logical, dimension(size(para)), optional  :: maskpara"
  !!                                                                         maskpara(i) = .true.  --> parameter is optimized \n
  !!                                                                         maskpara(i) = .false. --> parameter is discarded
  !!                                                                                                   from optimiztaion \n
  !!                                                                         DEFAULT: .true.
  !>        \param[in]  "real(dp), dimension(size(para)), optional :: weight"
  !!                                                                         vector of weights per parameter: \n
  !!                                                                         gives the frequency of parameter to be chosen for
  !!                                                                         optimization (will be scaled to a CDF internally) \n
  !!                                                                         eg. [1,2,1] --> parameter 2 is chosen twice as
  !!                                                                         often as parameter 1 and 2 \n
  !!                                                                         DEFAULT: weight = 1.0_dp
  !>        \param[in]  "integer(i4), optional           :: changeParaMode"  which and how many param.are changed in one step \n
  !!                                                                         1 = one parameter \n
  !!                                                                         2 = all parameter \n
  !!                                                                         3 = neighborhood parameter \n
  !!                                                                         DEFAULT: 1_i4
  !>        \param[in]  "logical, optional               :: reflectionFlag"  if new parameter values are Gaussian
  !!                                                                         distributed and reflected (.true.) or
  !!                                                                         uniform in range (.false.) \n
  !!                                                                         DEFAULT: .false.
  !>        \param[in]  "logical, optional               :: pertubFlexFlag"  if pertubation of Gaussian distributed
  !!                                                                         parameter values is constant
  !!                                                                         at 0.2 (.false.) or
  !!                                                                         depends on dR (.true.) \n
  !!                                                                         DEFAULT: .true.
  !>        \param[in]  "logical, optional               :: maxit"           maximizing (.true.) or minimizing (.false.)
  !!                                                                         a function \n
  !!                                                                         DEFAULT: .false. (minimization)
  !>        \param[in]  "real(dp), optional              :: undef_funcval"   objective function value defining invalid
  !!                                                                         model output, e.g. -999.0_dp \n
  !>        \param[in]  "character(len=*) , optional     :: tmp_file"        progress file with evaluation counts
  !>        \param[out]  "real(dp), optional             :: funcbest"        minimized value of cost function
  !>        \param[out]  "real(dp), dimension(:,:), allocatable, optional   :: history"
  !!                                                                         contains one row per chain, including a
  !!                                                                         partial last chain. Columns are the total
  !!                                                                         evaluations so far and the best objective.
  !>        \retval "real(dp) :: parabest(size(para))"                       Parameter set minimizing the cost function.

  !>     \note
  !!           - Either fixed parameter range (`prange`) OR flexible parameter range (function interface `prange_func`)
  !!             has to be given in calling sequence.
  !!           - Only double precision version available.
  !!           - If single precision is needed not only dp has to be replaced by sp
  !!             but also i8 of `save_state` (random number variables) has to be replaced by i4.
  !!           - ParaChangeMode > 1 is not applied in GetTemperature.
  !!           - For Temperature estimation always only one single parameter is changed (ParaChangeMode=1)
  !!             which should give theoretically always the best estimate.
  !!           - `cost_func` and `prange_func` are user defined functions. See interface definition.

  !>    \author Luis Samaniego
  !>    \date Jan 2000
  !>    \date Mar 2003
  !!          - Re-heating

  !>    \author Juliane Mai
  !>    \date Mar 2012
  !!          - Modular version
  !>    \date May 2012
  !!          - sp version
  !!          - documentation

  ! ------------------------------------------------------------------

  INTERFACE anneal
    MODULE PROCEDURE anneal_dp
  END INTERFACE anneal

  ! ------------------------------------------------------------------

  !>        \brief Find initial temperature for simulated annealing.

  !>        \details Determines an initial temperature for Simulated Annealing achieving
  !!         certain acceptance ratio.
  !!
  !!        \b Example
  !!
  !!        User defined function 'cost_dp' which calculates the cost function value for a
  !!        parameter set (the interface given below has to be used for this function!).
  !!
  !!        \code{.f90}
  !!        para = (/ 1.0_dp , 2.0_dp /)
  !!        acc_goal   = 0.95_dp
  !!        prange(1,:) = (/ 0.0_dp, 10.0_dp /)
  !!        prange(2,:) = (/ 0.0_dp, 50.0_dp /)
  !!
  !!        temp = GetTemperature(para, cost_dp, acc_goal, prange)
  !!        \endcode
  !!
  !!        See also test folder for a detailed example, "pf_tests/test_mo_anneal".
  !!
  !!        \b Literature
  !!        1. Walid Ben-Ameur.
  !!           _Compututing the Initial Temperature of Simulated Annealing_.
  !!           Comput. Opt. and App. (2004).
  !!
  !>        \param[in] "real(dp),    dimension(:)   :: paraset"   Initial (valid) parameter set.
  !>        \param[inout] "class(optimizee)         :: objective" cost function to search the optimum
  !>        \param[in] "real(dp)                    :: acc_goal"  Acceptance Ratio which has to be achieved.
  !>        \param[in] "real(dp), dimension(size(para),2), optional :: prange"
  !!                                                                         Lower and upper bound per parameter.
  !>        \param[in] "INTERFACE, optional              :: prange_func"     Interface calculating the
  !!                                                                         feasible range for a parameter
  !!                                                                         at a certain point, if ranges are variable.
  !>        \param[in] "integer(i4), optional            :: samplesize"      Number of iterations the estimation of temperature
  !!                                                                         is based on. \n
  !!                                                                         DEFAULT: Max(20_i4*n,250_i4)
  !>        \param[in] "logical, dimension(size(para)), optional    :: maskpara"
  !!                                                                         maskpara(i) = .true.  --> parameter is optimized. \n
  !!                                                                         maskpara(i) = .false. --> parameter is discarded
  !!                                                                                                   from optimiztaion. \n
  !!                                                                         DEFAULT: .true. .
  !>        \param[in] "INTEGER(I4/I8), dimension(2), optional      :: seeds"
  !!                                                                         Seeds of random numbers used for random parameter
  !!                                                                         set generation. \n
  !!                                                                         DEFAULT: dependent on current time.
  !>        \param[in] "logical, optional                           :: printflag"
  !!                                                                         If .true. detailed command line output is written.
  !!                                                                         DEFAULT: .false. .
  !>        \param[in] "real(dp), dimension(size(para,1)), optional :: weight"
  !!                                                                         Vector of weights per parameter. \n
  !!                                                                         Gives the frequency of parameter to be chosen for
  !!                                                                         optimization (will be scaled to a CDF internally). \n
  !!                                                                         eg. [1,2,1] --> parameter 2 is chosen twice as
  !!                                                                                         often as parameter 1 and 2. \n
  !!                                                                         DEFAULT: weight = 1.0_dp.
  !>        \param[in] "logical, optional                :: maxit"            Minimizing (.false.) or maximizing (.true.)
  !!                                                                          a function. \n
  !!                                                                          DEFAULT: .false. (minimization).
  !>        \param[in] "real(dp), optional               :: undef_funcval"    Objective function value defining invalid
  !!                                                                          model output, e.g. -999.0_dp.

  !>        \retval "real(dp) :: temperature"                                 Temperature achieving a certain
  !!                                                                          acceptance ratio in Simulated Annealing.

  !>        \note
  !!              - Either fixed parameter range (`prange`) OR flexible parameter range (function interface `prange_func`)
  !!                has to be given in calling sequence.
  !!              - Only double precision version available.
  !!              - If single precision is needed not only dp has to be replaced by sp
  !!                but also i8 of `save_state` (random number variables) has to be replaced by i4.
  !!              - ParaChangeMode > 1 is not applied in GetTemperature.
  !!              - For Temperature estimation always only one single parameter is changed (ParaChangeMode=1)
  !!                which should give theoretically always the best estimate.
  !!              - `cost_dp` and `prange_func` are user defined functions. See interface definition.

  !>        \author  Juliane Mai
  !>        \date May 2012

  ! ------------------------------------------------------------------

  INTERFACE GetTemperature
    MODULE PROCEDURE GetTemperature_dp
  END INTERFACE GetTemperature

  PRIVATE

  abstract interface
    subroutine parameter_range(paraset, iPar, rangePar)
      import :: dp, i4
      real(dp), intent(in) :: paraset(:) !< current parameter set
      integer(i4), intent(in) :: iPar !< index of the parameter
      real(dp), intent(out) :: rangePar(2) !< lower and upper bound of the parameter
    end subroutine parameter_range
  end interface

  INTERFACE Generate_Neighborhood_weight
    MODULE PROCEDURE Generate_Neighborhood_weight_dp
  END INTERFACE Generate_Neighborhood_weight

  ! ------------------------------------------------------------------

CONTAINS

  !> \brief Run the annealing search within the objective evaluation budget.
  FUNCTION anneal_dp(objective, para, &   ! obligatory
          prange, prange_func, &   ! optional IN: exactly one of both
          temp, Dt, nITERmax, Len, nST, eps, acc, &   ! optional IN
          seeds, printflag, maskpara, weight, &   ! optional IN
          changeParaMode, reflectionFlag, &   ! optional IN
          pertubFlexFlag, maxit, undef_funcval, &   ! optional IN
          tmp_file, &   ! optional IN
          funcbest, history                          &   ! optional OUT
          ) &
          result(parabest)

    IMPLICIT NONE
    class(optimizee), intent(inout) :: objective                         !< objective to optimize
    procedure(parameter_range), optional :: prange_func                  !< parameter bounds at the current point
    real(dp), dimension(:), intent(in) :: para                         !< initial parameter

    real(dp), optional, dimension(size(para, 1), 2), intent(in) :: prange !< lower and upper limit per parameter
    real(dp), optional, intent(in) :: temp                                !< starting temperature (DEFAULT: estimated)
    real(dp), optional, intent(in) :: Dt                                  !< geometrical decreement, 0.7<DT<0.999 (DEFAULT: 0.9)
    integer(i4), optional, intent(in) :: nITERmax                         !< target objective evaluations (DEFAULT: 1000)
    integer(i4), optional, intent(in) :: Len                              !< Length of Markov Chain,
                                                                          !! DEFAULT: max(250_i4, 20_i4 * size(para,1))
    integer(i4), optional, intent(in) :: nST                              !< Number of consecutive LEN steps! (DEFAULT: 5)
    real(dp), optional, intent(in) :: eps                                 !< epsilon decreement of cost function (DEFAULT: 0.01)
    real(dp), optional, intent(in) :: acc                                 !< Acceptance Ratio, <0.1 stopping criteria
                                                                          !! (DEFAULT: 0.1)
    INTEGER(I8), optional, intent(in) :: seeds(3)                         !< Seeds of random numbers (DEFAULT: Get_timeseed)
    logical, optional, intent(in) :: printflag                            !< If command line output is written (.true.)
                                                                          !!  (DEFAULT: .false.)
    logical, optional, dimension(size(para, 1)), intent(in) :: maskpara   !< true if parameter will be optimized
                                                                          !! false if parameter is discarded in optimization
                                                                          !! (DEFAULT: .true.)
    real(dp), optional, dimension(size(para, 1)), intent(in) :: weight    !< vector of weights per parameter
                                                                          !! gives the frequency of parameter to be
                                                                          !!  chosen for optimization (DEFAULT: uniform)
    integer(i4), optional, intent(in) :: changeParaMode                   !< which and how many param. are changed in a step
                                                                          !!  1 = one parameter 2 = all parameter
                                                                          !!  3 = neighborhood parameter (DEFAULT: 1_i4)
    logical, optional, intent(in) :: reflectionFlag                       !< if new parameter values are selected normal
                                                                          !!  distributed and reflected (.true.) or
                                                                          !!  uniform in range (.false.) (DEFAULT: .false.)
    logical, optional, intent(in) :: pertubFlexFlag                       !< if pertubation of normal distributed parameter
                                                                          !!  values is constant 0.2 (.false.) or
                                                                          !!  depends on dR (.true.) (DEFAULT: .true.)
    logical, optional, intent(in) :: maxit                                !< Maximization or minimization of function
                                                                          !! maximization = .true., minimization = .false.
                                                                          !! (DEFAULT: .false.)
    real(dp), optional, intent(in) :: undef_funcval                       !< objective function value occuring if
                                                                          !!  parameter set leads to  invalid model results,
                                                                          !! e.g. -9999.0_dp! (DEFAULT: not present)
    CHARACTER(LEN = *), optional, intent(in) :: tmp_file                  !< file for temporal output
    real(dp), optional, intent(out) :: funcbest                           !< minimized value of cost function
                                                                          !! (DEFAULT: not present)
    real(dp), optional, dimension(:, :), allocatable, intent(out) :: history !< evaluation count and best cost per chain
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer

    real(dp), dimension(size(para, 1)) :: parabest                     !< parameter set minimizing objective

    integer(i4) :: n              ! Number of parameters
    integer(i4) :: iPar, par      ! counter for parameter
    real(dp), dimension(2) :: iParRange      ! parameter's range
    real(dp) :: T_in           ! Temperature
    real(dp) :: DT_IN          ! configured temperature decrement
    integer(i8) :: nITERmax_in    ! original evaluation target
    integer(i8) :: evaluation_limit, extended_limit, evaluations, final_evaluations
    integer(i4) :: temperature_limit
    integer(i4) :: LEN_IN         ! Length of Markov Chain
    integer(i4) :: nST_in         ! Number of consecutive LEN steps
    real(dp) :: eps_in         ! epsilon decreement of cost function
    real(dp) :: acc_in         ! Acceptance Ratio, <0.1 stopping criteria
    INTEGER(I8) :: seeds_in(3)    ! Seeds of random numbers
    logical :: printflag_in   ! If command line output is written
    logical :: coststatus     ! Checks status of cost function value,
    !                                                          ! i.e. is parameter set is feasible
    logical, dimension(size(para, 1)) :: maskpara_in    ! true if parameter will be optimized
    integer(i4), dimension(:), allocatable :: truepara       ! indexes of parameters to be optimized
    real(dp), dimension(size(para, 1)) :: weight_in      ! CDF of parameter chosen for optimization
    real(dp), dimension(size(para, 1)) :: weightUni      ! uniform CDF of parameter chosen for optimization
    real(dp), dimension(size(para, 1)) :: weightGrad     ! linear combination of weight and weightUni
    integer(i4) :: changeParaMode_inin  ! 1=one, 2=all, 3=neighborhood
    logical :: reflectionFlag_inin  ! true=gaussian distributed and reflected,
    !                                                                ! false=uniform distributed in range
    logical :: pertubFlexFlag_inin  ! variance of normal distributed parameter values
    !                                                                ! .true. = depends on dR, .false. = constant 0.2
    real(dp) :: maxit_in             ! maximization = -1._dp, minimization = 1._dp
    real(dp) :: costbest             ! minimized value of cost function
    real(dp), dimension(:, :), allocatable :: history_out          ! evaluation count and best cost per chain
    integer(i8) :: history_rows

    type paramLim
      real(dp) :: min         ! minimum value
      real(dp) :: max         ! maximum value
      real(dp) :: new         ! new state value
      real(dp) :: old         ! old state value
      real(dp) :: best        ! best value found
      real(dp) :: dMult       ! sensitivity multiplier for parameter search
    end type paramLim
    type (paramLim), dimension (size(para, 1)), target :: gamma ! Parameter

    ! for random numbers
    real(dp) :: RN1, RN2, RN3     ! Random numbers
    integer(I8), dimension(n_save_state) :: save_state_1      ! optional arguments for restarting RN stream 1
    integer(I8), dimension(n_save_state) :: save_state_2      ! optional arguments for restarting RN stream 2
    integer(I8), dimension(n_save_state) :: save_state_3      ! optional arguments for restarting RN stream 3
    ! for dds parameter selection
    logical, dimension(size(para, 1)) :: neighborhood      ! selected parameter in neighborhood
    real(dp) :: pertubationR      ! neighborhood pertubation size parameter

    ! for SA
    integer(i4) :: idummy, i
    real(dp) :: NormPhi
    real(dp) :: ac_ratio, pa
    real(dp) :: fo, fn, df, fBest
    real(dp) :: rho, fInc, fbb, dr
    real(dp), parameter :: small = -700._DP
    integer(i4) :: j, kk
    integer(i4) :: Ipos, Ineg
    integer(i8) :: stagnant_chains, chains_without_acceptance
    integer(i8) :: valid_steps            ! valid chain steps for the proposal schedule

    ! CHECKING OPTIONALS

    n = size(para, 1)

    ! either range or rangfunc has to be given
    if (present(prange) .eqv. present(prange_func)) &
      call error_message('anneal: Either range or prange_func has to be given')

    if (present(Dt)) then
      if ((Dt .lt. 0.7_dp) .or. (Dt .gt. 0.999_dp)) then
        call error_message('Input argument DT must lie between 0.7 and 0.999')
      else
        DT_IN = Dt
      end if
    else
      DT_IN = 0.9_dp
    end if

    if (present(nITERmax)) then
      if (nITERmax .lt. 1_I4) then
        call error_message('Input argument nITERmax must be greater 0')
      else
        nITERmax_in = int(nITERmax, i8)
      end if
    else
      nITERmax_in = 1000_i8
    end if
    evaluation_limit = nITERmax_in
    extended_limit = nITERmax_in + (nITERmax_in + 9_i8) / 10_i8
    ! Preserve the final best-point evaluation when there is room after initialization.
    final_evaluations = min(1_i8, nITERmax_in - 1_i8)

    if (present(Len)) then
      if (Len < 1_i4) &
        call error_message('Input argument LEN must be greater than zero')
      if (Len .lt. Max(20_i4 * n, 250_i4)) then
        call warn_message('WARNING: Input argument LEN should be greater than Max(250,20*N), N=number of parameters')
        LEN_IN = Len
      else
        LEN_IN = Len
      end if
    else
      LEN_IN = Max(20_i4 * n, 250_i4)
    end if

    history_rows = 0_i8
    if (present(history)) allocate(history_out((extended_limit - 1_i8) / LEN_IN + 1_i8, 2))

    if (present(nST)) then
      if (nST < 1_i4) then
        call error_message('Input argument nST must be greater than 0')
      else
        nST_in = nST
      end if
    else
      nST_in = 5_i4
    end if

    if (present(eps)) then
      if (le(eps, 0.0_dp)) then
        call error_message('Input argument eps must be greater than 0')
      else
        eps_in = eps
      end if
    else
      eps_in = 0.0001_dp
    end if

    if (present(acc)) then
      if (le(acc, 0.0_dp)  .or. ge(acc, 1.0_dp)) then
        call error_message('Input argument acc must lie between 0.0 and 1.0')
      else
        acc_in = acc
      end if
    else
      acc_in = 0.1_dp
    end if

    if (present(seeds)) then
      seeds_in = seeds
    else
      ! Seeds depend on actual time
      call get_timeseed(seeds_in)
    end if

    if (present(printflag)) then
      printflag_in = printflag
    else
      printflag_in = .false.
    end if

    if (present(maskpara)) then
      if (count(maskpara) .eq. 0_i4) then
        call error_message('Input argument maskpara: At least one element has to be true')
      else
        maskpara_in = maskpara
      end if
    else
      maskpara_in = .true.
    end if

    maxit_in = 1.0_dp
    if (present(maxit)) then
      if (maxit) maxit_in = -1.0_dp
    end if

    evaluations = 0_i8
    if (present(temp)) then
      if ((temp .lt. 0.0_dp)) then
        call error_message('Input argument temp must be nonnegative')
      else
        T_in = temp
      end if
    else
      ! Temperature estimation needs an initial evaluation and at least one proposal.
      temperature_limit = int(min(2_i8 * LEN_IN + 1_i8, nITERmax_in / 2_i8), i4)
      T_in = 1.0_dp
      if (temperature_limit >= 2_i4) then
        T_in = estimate_temperature(objective, para, 0.95_dp, evaluations, prange = prange, prange_func = prange_func, &
                maskpara = maskpara_in, seeds = seeds_in(1 : 2), printflag = printflag_in, maxit = maxit, &
                undef_funcval = undef_funcval, evaluation_limit = temperature_limit)
      end if
    end if

    if (present(changeParaMode)) then
      changeParaMode_inin = changeParaMode
    else
      changeParaMode_inin = 1_i4
    end if

    if (present(reflectionFlag)) then
      reflectionFlag_inin = reflectionFlag
    else
      reflectionFlag_inin = .false.
    end if

    if (present(pertubFlexFlag)) then
      pertubFlexFlag_inin = pertubFlexFlag
    else
      pertubFlexFlag_inin = .true.
    end if

    ! Temporal file writing
    if(present(tmp_file)) then
      open(unit = 999, file = trim(adjustl(tmp_file)), action = 'write', status = 'unknown')
      write(999, *) '# settings :: general'
      write(999, *) '# nIterations    iseed'
      write(999, *) nITERmax_in, seeds_in
      write(999, *) '# settings :: anneal specific'
      write(999, *) '# sa_tmp'
      write(999, *) T_in
      write(999, *) '# evaluations   bestf   (bestx(j),j=1,nopt)'
      close(999)
    end if

    ! INITIALIZATION

    allocate (truepara(count(maskpara_in)))
    idummy = 0_i4
    do i = 1, N
      if (maskpara_in(i)) then
        idummy = idummy + 1_i4
        truepara(idummy) = i
      end if
    end do

    if (printflag_in) then
      write(diagnostic_text, *) 'Following parameters will be optimized: ', truepara
      call message(trim(diagnostic_text))
    end if

    weight_in = 0.0_dp
    weightUni = 0.0_dp
    if (present(weight)) then
      where (maskpara_in(:))
        weight_in(:) = weight(:)
        weightUni(:) = 1.0_dp
      end where
    else
      where (maskpara_in(:))
        weight_in(:) = 1.0_dp
        weightUni(:) = 1.0_dp
      end where
    end if
    ! scaling the weights
    weight_in = weight_in / sum(weight_in)
    weightUni = weightUni / sum(weightUni)
    ! cummulating the weights
    do i = 2, n
      weight_in(i) = weight_in(i) + weight_in(i - 1)
      weightUni(i) = weightUni(i) + weightUni(i - 1)
    end do

    call xor4096 (seeds_in(1), RN1, save_state = save_state_1)
    call xor4096 (seeds_in(2), RN2, save_state = save_state_2)
    call xor4096g(seeds_in(3), RN3, save_state = save_state_3)
    seeds_in = 0_i8

    ! Start Simulated Annealing routine
    gamma(:)%dmult = 1.0_dp
    gamma(:)%new = para(:)
    gamma(:)%old = para(:)
    gamma(:)%best = para(:)

    ! Generate and evaluate the initial solution state
    costbest = objective%evaluate(gamma(:)%old) * maxit_in
    evaluations = evaluations + 1_i8
    fo = costbest
    if (abs(fo) .lt. tiny(0.0_dp)) fo = 0.0000001_dp * maxit_in

    file_write : if (present(tmp_file)) then
      open(unit = 999, file = trim(adjustl(tmp_file)), action = 'write', position = 'append', recl = (n + 2) * 30)
      write(999, *) evaluations, costbest * maxit_in, gamma(:)%old
      close(999)
    end if file_write

    stagnant_chains = 0_i8
    chains_without_acceptance = 0_i8
    valid_steps = 0_i8
    ac_ratio = 1.0_DP
    ! Storing the best solution so far
    NormPhi = fo * maxit_in
    fo = fo / NormPhi
    fBest = 1.0_dp * maxit_in

    if (printflag_in) then
      write(diagnostic_text, '(A15,E15.7,A4,E15.7,A4)') ' start NSe   = ', fBest * maxit_in, '  ( ', fBest * normPhi &
        * maxit_in, ' )  '
      call message(trim(diagnostic_text))
      write(diagnostic_text, '(I12, 2I5, 4E15.7)') evaluations, 0_i4, 0_i4, 1.0_dp, T_in, &
        fo * normPhi * maxit_in, fBest * normPhi * maxit_in
      call message(trim(diagnostic_text))
    end if

    ! Stop when the budget is exhausted or the chains have converged.
    loopTest : do while (evaluations < evaluation_limit - final_evaluations)
      Ipos = 0_i4
      Ineg = 0_i4
      fbb = fBest
      ! A chain counts feasible steps, while the budget counts every proposal.
      j = 0_i4
      loopLEN : do while (j < LEN_IN .and. evaluations < evaluation_limit - final_evaluations)

        valid_steps = valid_steps + 1_i8

        ! Generate a random subsequent state and evaluate its objective function
        ! (1) Generate new parameter set
        dR = (1.0_DP - real(valid_steps, dp) / real(evaluation_limit, dp))**2.0_DP
        if (.not. ge(dR, 0.05_dp)) dR = 0.05_dp

        if (pertubFlexFlag_inin) then
          pertubationR = max(dR / 5.0_dp, 0.05_dp)
        else
          pertubationR = 0.2_dp
        end if

        ! gradual weights:
        !        acc_ratio close to 1 --> weight
        !        acc_ratio close to 0 --> weight uniform
        ! gradual weighting is linear combination of these two weights
        weightGrad(:) = weightUni(:) + (ac_ratio) * (weight_in(:) - weightUni(:))

        select case(changeParaMode_inin)
        case(1_i4)  ! only one parameter is changed
          ! (1a) Change one parameter traditionally
          call xor4096(seeds_in(2), RN2, save_state = save_state_2)
          iPar = 1_i4
          !
          do while (weightGrad(iPar) .lt. RN2)
            iPar = iPar + 1_i4
          end do
          if (present(prange_func)) then
            call prange_func(gamma(:)%old, iPar, iParRange)
          else
            iParRange(1) = prange(iPar, 1)
            iParRange(2) = prange(iPar, 2)
          end if
          gamma(iPar)%min = iParRange(1)
          gamma(iPar)%max = iParRange(2)
          if (reflectionFlag_inin) then
            call xor4096g(seeds_in(3), RN3, save_state = save_state_3)
            gamma(iPar)%new = parGen_dds_dp(gamma(iPar)%old, pertubationR, &
                    gamma(iPar)%min, gamma(iPar)%max, RN3)
          else
            call xor4096(seeds_in(2), RN2, save_state = save_state_2)
            gamma(iPar)%new = parGen_anneal_dp(gamma(iPar)%old, dR, &
                    gamma(iPar)%min, gamma(iPar)%max, RN2)
          end if
        case(2_i4)  ! all parameter are changed
          do par = 1, size(truepara)
            iPar = truepara(par)
            if (present(prange_func)) then
              call prange_func(gamma(:)%old, iPar, iParRange)
            else
              iParRange(1) = prange(iPar, 1)
              iParRange(2) = prange(iPar, 2)
            end if
            gamma(iPar)%min = iParRange(1)
            gamma(iPar)%max = iParRange(2)
            if (reflectionFlag_inin) then
              call xor4096g(seeds_in(3), RN3, save_state = save_state_3)
              gamma(iPar)%new = parGen_dds_dp(gamma(iPar)%old, pertubationR, &
                      gamma(iPar)%min, gamma(iPar)%max, RN3)
            else
              call xor4096(seeds_in(2), RN2, save_state = save_state_2)
              gamma(iPar)%new = parGen_anneal_dp(gamma(iPar)%old, dR, &
                      gamma(iPar)%min, gamma(iPar)%max, RN2)
            end if
          end do
        case(3_i4)  ! parameter in neighborhood are changed
          ! Generate new neighborhood
          call generate_neighborhood_weight_dp(truepara, weightGrad, save_state_1, &
                  valid_steps, evaluation_limit, neighborhood)
          !
          ! change parameter in neighborhood
          do iPar = 1, n
            if (neighborhood(iPar)) then
              ! find range of parameter
              if (present(prange_func)) then
                call prange_func(gamma(:)%old, iPar, iParRange)
              else
                iParRange(1) = prange(iPar, 1)
                iParRange(2) = prange(iPar, 2)
              end if
              gamma(iPar)%min = iParRange(1)
              gamma(iPar)%max = iParRange(2)
              !
              if (reflectionFlag_inin) then
                ! generate gaussian distributed new parameter value which is reflected if out of bound
                call xor4096g(seeds_in(3), RN3, save_state = save_state_3)
                gamma(iPar)%new = parGen_dds_dp(gamma(iPar)%old, pertubationR, &
                        gamma(iPar)%min, gamma(iPar)%max, RN3)
              else
                ! generate new parameter value uniform distributed in range (no reflection)
                call xor4096(seeds_in(2), RN2, save_state = save_state_2)
                gamma(iPar)%new = parGen_anneal_dp(gamma(iPar)%old, dR, &
                        gamma(iPar)%min, gamma(iPar)%max, RN2)
              end if
            end if
          end do
        end select

        ! (2) Calculate new objective function value
        fn = objective%evaluate(gamma(:)%new) * maxit_in
        evaluations = evaluations + 1_i8
        coststatus = .true.
        if (present(undef_funcval)) then
          if (abs(fn * maxit_in - undef_funcval) .lt. tiny(1.0_dp)) then
            coststatus = .false.
          end if
        end if

        feasible : if (coststatus) then   ! feasible parameter set
          fn = fn / normPhi

          ! Change in cost function value
          df = fn - fo

          ! analyze change in the objective function: df
          if (df < 0.0_DP) then

            ! accept the new state
            Ipos = Ipos + 1_i4
            fo = fn
            gamma(:)%old = gamma(:)%new

            ! keep best solution
            if (fo < fBest) then
              fBest = fo
              gamma(:)%best = gamma(:)%new
            end if
          else
            if (df > eps_in .and. T_in > 0.0_dp) then
              rho = -df / T_in
              if (rho < small) then
                pa = 0.0_DP
              else
                pa = EXP(rho)
              end if
              !
              call xor4096(seeds_in(1), RN1, save_state = save_state_1)
              !
              if (pa > RN1) then
                ! accept new state with certain probability
                Ineg = Ineg + 1_i4
                fo = fn
                ! save old state
                gamma(:)%old = gamma(:)%new
              end if
            end if
          end if
          j = j + 1_i4
        else
          ! function value was not valid
          valid_steps = valid_steps - 1_i8
        end if feasible !valid parameter set

        ! Extend once if the chain that uses the last proposal improved the best cost.
        if (evaluation_limit == nITERmax_in .and. evaluations == evaluation_limit - final_evaluations .and. &
            fBest < fbb) then
          evaluation_limit = extended_limit
          if (printflag_in) then
            write(diagnostic_text, *) 'Evaluation limit increased to ', evaluation_limit
            call message(trim(diagnostic_text))
          end if
        end if
      end do loopLEN

      ! estimate acceptance ratio
      ac_ratio = (real(Ipos, dp) + real(Ineg, dp)) / real(max(j, 1_i4), dp)
      if (Ipos == 0_i4 .and. Ineg == 0_i4) then
        chains_without_acceptance = chains_without_acceptance + 1_i8
      else
        chains_without_acceptance = 0_i8
      end if

      if (present(history)) then
        history_rows = history_rows + 1_i8
        history_out(history_rows, 1) = real(evaluations, dp)
        history_out(history_rows, 2) = maxit_in * fBest * normPhi
      end if

      file_write2 : if (present(tmp_file)) then
        open(unit = 999, file = trim(adjustl(tmp_file)), action = 'write', position = 'append', recl = (n + 2) * 30)
        write(999, *) evaluations, maxit_in * fBest * normPhi, gamma(:)%best
        close(999)
      end if file_write2

      if (printflag_in) then
        write(diagnostic_text, '(I12, 2I5, E15.7, 3E15.7)') evaluations, Ipos, Ineg, ac_ratio, T_in, fo * NormPhi * &
          maxit_in, fBest * NormPhi * maxit_in
        call message(trim(diagnostic_text))
      end if

      ! Reheating has historically been disabled. Apply the usual cooling schedule.
      if (ac_ratio < 0.4_dp) then
        T_in = T_in * 0.995_dp
      else
        T_in = T_in * DT_IN
      end if

      ! Stop after consecutive chains with marginal improvement and low acceptance.
      if (abs(fbb) > tiny(1.0_dp)) then
        fInc = (fbb - fBest) / abs(fbb)
      else if (fBest < fbb) then
        fInc = 1.0_dp
      else
        fInc = 0.0_dp
      end if
      if (fInc < eps_in) then
        stagnant_chains = stagnant_chains + 1_i8
      else
        stagnant_chains = 0_i8
      end if
      if (stagnant_chains > nST_in .and. ac_ratio < acc_in .and. chains_without_acceptance >= nST_in) exit loopTest

    end do loopTest

    parabest = gamma(:)%best
    if (final_evaluations > 0_i8) then
      costbest = objective%evaluate(parabest) * maxit_in
      evaluations = evaluations + 1_i8
    end if
    if (present (funcbest)) then
      funcbest = costbest * maxit_in
    end if
    fo = costbest / NormPhi

    if (printflag_in) then
      call message('   ')
      write(diagnostic_text, '(A15,E15.7)') ' end cost    = ', maxit_in * fBest * normPhi
      call message(trim(diagnostic_text))
      call message('end parameter: ')
      do kk = 1, N
        write(diagnostic_text, '(A10,I3,A3, E15.7)') '    para #', kk, ' = ', gamma(kk)%best
        call message(trim(diagnostic_text))
      end do

      write(diagnostic_text, *) 'Final check:    ', (fo - fBest)
      call message(trim(diagnostic_text))
      write(diagnostic_text, *) 'Total objective evaluations: ', evaluations
      call message(trim(diagnostic_text))
    end if

    if (present(history)) history = history_out(:history_rows, :)

    return

  END FUNCTION anneal_dp

  !> \brief Estimate temperature from the requested number of valid samples.
  real(dp) function GetTemperature_dp(objective, paraset, acc_goal, prange, prange_func, &
          samplesize, maskpara, seeds, printflag, weight, maxit, undef_funcval) result(temperature)
    class(optimizee), intent(inout) :: objective !< objective to sample
    real(dp), intent(in) :: paraset(:) !< valid starting point
    real(dp), intent(in) :: acc_goal !< target acceptance ratio
    real(dp), optional, intent(in) :: prange(size(paraset), 2) !< lower and upper bound per parameter
    procedure(parameter_range), optional :: prange_func !< parameter bounds at the current point
    integer(i4), optional, intent(in) :: samplesize !< number of valid proposals to sample
    logical, optional, intent(in) :: maskpara(size(paraset)) !< active parameters
    integer(i8), optional, intent(in) :: seeds(2) !< random number seeds
    logical, optional, intent(in) :: printflag !< report temperature estimation
    real(dp), optional, intent(in) :: weight(size(paraset)) !< parameter selection weights
    logical, optional, intent(in) :: maxit !< maximize the objective
    real(dp), optional, intent(in) :: undef_funcval !< objective value marking an invalid proposal
    integer(i8) :: evaluations

    temperature = estimate_temperature(objective, paraset, acc_goal, evaluations, prange, prange_func, &
      samplesize, maskpara, seeds, printflag, weight, maxit, undef_funcval)
  end function GetTemperature_dp

  !> \brief Estimate the initial temperature with an optional evaluation budget.
  real(dp) function estimate_temperature(objective, paraset, acc_goal, evaluations, prange, prange_func, &
          samplesize, maskpara, seeds, printflag, weight, maxit, undef_funcval, evaluation_limit) result(temperature)
    use mo_kind, only : dp, i4, i8
    implicit none

    class(optimizee), intent(inout) :: objective                               !< objective to sample
    real(dp), dimension(:), intent(in) :: paraset                               !< a valid parameter set of the model
    real(dp), intent(in) :: acc_goal                                            !< acceptance ratio to achieve
    integer(i8), intent(out) :: evaluations                                    !< actual objective evaluations
    real(dp), optional, dimension(size(paraset, 1), 2), intent(in) :: prange    !< lower and upper limit per parameter
    procedure(parameter_range), optional :: prange_func                       !< parameter bounds at the current point
    integer(i4), optional, intent(in) :: samplesize                             !< size of random set the acc_estimate is based on.
                                                                                !! DEFAULT: Max(250, 20*Number paras)
    logical, optional, dimension(size(paraset, 1)), intent(in) :: maskpara      !< true if parameter will be optimized.
                                                                                !! false if parameter is discarded in optimization.
                                                                                !! DEFAULT: .true.
    integer(i8), optional, dimension(2), intent(in) :: seeds                    !< Seeds of random numbers. DEFAULT: time dependent.
    logical, optional, intent(in) :: printflag                                  !< .true. if detailed temperature estimation is
                                                                                !! printed. DEFAULT: .false.
    real(dp), OPTIONAL, dimension(size(paraset, 1)), INTENT(IN) :: weight       !< vector of weights per parameter gives the
                                                                                !! frequency of parameter to be chosen for
                                                                                !! optimization. DEFAULT: equal weighting
    logical, OPTIONAL, INTENT(IN) :: maxit                                      !< Maxim. or minim. of function
                                                                                !! maximization = .true., minimization = .false. .
                                                                                !! DEFAULT: .false.
    real(dp), OPTIONAL, INTENT(IN) :: undef_funcval                             !< objective function value occuring if
                                                                                !! parameter set leads to invalid model results,
                                                                                !! e.g. -999.0_dp. DEFAULT: not present
    integer(i4), optional, intent(in) :: evaluation_limit                      !< maximum calls, including the initial one
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer

    integer(i4) :: n
    integer(i4) :: samplesize_in, nsamples
    integer(i4) :: i
    integer(i8) :: max_evaluations
    integer(i4) :: iPar
    real(dp), dimension(2) :: iParRange
    real(dp) :: NormPhi
    real(dp) :: fo, fn, dr
    real(dp) :: T

    logical :: coststatus     ! true if model output is valid
    logical, dimension(size(paraset, 1)) :: maskpara_in    ! true if parameter will be optimized
    logical :: printflag_in   ! if detailed estimation of temperature is printed
    real(dp), dimension(size(paraset, 1)) :: weight_in      ! CDF of parameter to chose for optimization
    real(dp) :: maxit_in       ! Maximization or minimization of function:
    !                                                           ! -1 = maxim, 1 = minim

    type paramLim
      real(dp) :: min                 ! minimum value
      real(dp) :: max                 ! maximum value
      real(dp) :: new                 ! new state value
      real(dp) :: old                 ! old state value
      real(dp) :: best                ! best value found
      real(dp) :: dMult               ! sensitivity multiplier
      !                                                               ! for parameter search
    end type paramLim
    type (paramLim), dimension (size(paraset, 1)), target :: gamma    ! Parameter

    ! for random numbers
    INTEGER(I8) :: seeds_in(2)
    real(dp) :: RN1, RN2     ! Random numbers
    integer(I8), dimension(n_save_state) :: save_state_1      ! optional arguments for restarting RN stream 1
    integer(I8), dimension(n_save_state) :: save_state_2      ! optional arguments for restarting RN stream 2

    ! for initial temperature estimate
    real(dp) :: acc_estim  ! estimate of acceptance probability
    ! depends on temperature
    ! goal: find a temperature such that acc_estim ~ 0.9
    real(dp), dimension(:, :), allocatable :: Energy     ! dim(LEN,2) cost function values before (:,1) and
    !                                                   ! after (:,2) transition

    n = size(paraset, 1)

    ! either range or rangfunc has to be given
    if (present(prange) .eqv. present(prange_func)) &
      call error_message('anneal: Either range or prange_func has to be given')

    max_evaluations = huge(0_i8)
    if (present(evaluation_limit)) then
      max_evaluations = int(evaluation_limit, i8)
      samplesize_in = evaluation_limit - 1_i4
    else if (present(samplesize)) then
      if (samplesize .lt. Max(20_i4 * n, 250_i4)) then
        call warn_message('WARNING (GetTemperature): ')
        call warn_message('Input argument samplesize should be greater than Max(250,20*N), N=number of parameters')
      end if
      samplesize_in = samplesize
    else
      samplesize_in = Max(20_i4 * n, 250_i4)
    end if

    if (present(maskpara)) then
      if (count(maskpara) .eq. 0_i4) then
        call error_message('Input argument maskpara: At least one element has to be true')
      else
        maskpara_in = maskpara
      end if
    else
      maskpara_in = .true.
    end if

    if (present(seeds)) then
      seeds_in = seeds
    else
      ! Seeds depend on actual time
      call get_timeseed(seeds_in)
      write(diagnostic_text, *) 'temp: seeds(1)=', seeds_in(1)
      call message(trim(diagnostic_text))
    end if

    if (present(printflag)) then
      printflag_in = printflag
    else
      printflag_in = .false.
    end if

    if (present(maxit)) then
      if (maxit) then
        maxit_in = -1._dp
      else
        maxit_in = 1._dp
      end if
    else
      maxit_in = 1._dp
    end if

    allocate(Energy(samplesize_in, 2))

    weight_in = 0.0_dp
    if (present(weight)) then
      where (maskpara_in(:))
        weight_in(:) = weight(:)
      end where
    else
      where (maskpara_in(:))
        weight_in(:) = 1.0_dp
      end where
    end if
    ! scaling the weights
    weight_in = weight_in / sum(weight_in)
    ! cummulating the weights
    do i = 2, n
      weight_in(i) = weight_in(i) + weight_in(i - 1)
    end do

    ! Setting up the RNG
    ! (1) Seeds depend on actual time or on input seeds
    ! (2) Initialize the streams
    call xor4096(seeds_in(1), RN1, save_state = save_state_1)
    call xor4096(seeds_in(2), RN2, save_state = save_state_2)
    seeds_in = 0_i8
    ! (3) Now ready for calling

    gamma(:)%dmult = 1.0_dp
    gamma(:)%new = paraset(:)
    gamma(:)%old = paraset(:)
    fo = objective%evaluate(paraset) * maxit_in
    evaluations = 1_i8
    if (abs(fo) .lt. tiny(0.0_dp)) fo = 0.0000001_dp * maxit_in
    NormPhi = fo
    fo = fo / NormPhi * maxit_in

    nsamples = 0_i4
    loopSamplesize : do while (nsamples < samplesize_in .and. evaluations < max_evaluations)
      ! Generate a random subsequent state and evaluate its objective function
      ! (1)  Generate new parameter set
      dR = 1.0_DP

      ! (1a) Select parameter to be changed
      call xor4096(seeds_in(1), RN1, save_state = save_state_1)
      iPar = 1_i4
      do while (weight_in(iPar) .lt. RN1)
        iPar = iPar + 1_i4
      end do

      ! (1b) Generate new value of selected parameter
      if (present(prange_func)) then
        call prange_func(gamma(:)%old, iPar, iParRange)
      else
        iParRange(1) = prange(iPar, 1)
        iParRange(2) = prange(iPar, 2)
      end if
      gamma(iPar)%min = iParRange(1)
      gamma(iPar)%max = iParRange(2)
      call xor4096(seeds_in(2), RN2, save_state = save_state_2)
      gamma(iPar)%new = parGen_anneal_dp(gamma(iPar)%old, gamma(iPar)%dMult * dR, &
              gamma(iPar)%min, gamma(iPar)%max, RN2)
      !
      ! (2)  Calculate new objective function value and normalize it
      fn = objective%evaluate(gamma(:)%new) * maxit_in
      evaluations = evaluations + 1_i8
      coststatus = .true.
      if (present(undef_funcval)) then
        if (abs(fn * maxit_in - undef_funcval) .lt. tiny(1.0_dp)) then
          coststatus = .false.
        end if
      end if

      feasible : if (coststatus) then   ! feasible parameter set
        fn = fn / normPhi
        ! Save Energy states of feasible transitions
        ! for adaption of optimal initial temperature
        ! Walid Ben-Ameur: "Comput. the Initial Temperature of Sim. Annealing"
        ! Comput. Opt. and App. 2004
        nsamples = nsamples + 1_i4
        Energy(nsamples, 2) = fn     ! E_max_t
        Energy(nsamples, 1) = fo     ! E_min_t
      end if feasible !valid parameter set
    end do loopSamplesize

    temperature = 1.0_dp
    if (nsamples == 0_i4) return

    associate(samples => Energy(:nsamples, :))
      T = maxval(samples)
      if (T <= 0.0_dp) return

      acc_estim = sum(exp(-(samples(:, 2) / T))) / sum(exp(-(samples(:, 1) / T)))
      if (printflag_in) then
        write(diagnostic_text, *) "acc_estimate = ", acc_estim, "    ( T = ", T, " )"
        call message(trim(diagnostic_text))
      end if
      do while ((acc_estim .lt. 1.0_dp) .and. (abs(acc_estim - acc_goal) .gt. 0.0001_dp))
        T = T * (log(acc_estim) / log(acc_goal))**0.5_dp
        if (all(T .gt. samples(:, 1) / 709._dp) .and. all(T .gt. samples(:, 2) / 709._dp)) then
          acc_estim = sum(exp(-(samples(:, 2) / T))) / sum(exp(-(samples(:, 1) / T)))
          if (printflag_in) then
            write(diagnostic_text, *) "acc_estimate = ", acc_estim, "    ( T = ", T, " )"
            call message(trim(diagnostic_text))
          end if
        else
          T = T / (log(acc_estim) / log(acc_goal))**0.5_dp
          exit
        end if
      end do
      temperature = T
    end associate

  end function estimate_temperature

  !***************************************************
  !*               PRIVATE FUNCTIONS                 *
  !***************************************************

  real(dp) function parGen_anneal_dp(old, dMax, oMin, oMax, RN)
    use mo_kind, only : dp, i4
    implicit none

    real(dp), intent(IN) :: old, dMax, oMin, oMax
    real(dp), intent(IN) :: RN

    ! local variables
    real(dp) :: oi, ox, delta, dMaxScal
    integer(i4) :: iDigit, iszero             ! were intent IN before
    !
    iszero = 1_i4
    iDigit = 8_i4

    oi = oMin
    ox = oMax
    ! scaling (new)
    dMaxScal = dMax * ABS(oMax - oMin)

    if(ge(oi, ox)) then
      parGen_anneal_dp = (oi + ox) / 2.0_DP
    else
      if ((old - dMaxScal) > oi)  oi = old - dMaxScal
      if ((old + dMaxScal) < ox)  ox = old + dMaxScal
      delta = (oi + RN * (ox - oi)) - old
      if (delta > dMaxScal) delta = dMaxScal
      if (delta <-dMaxScal) delta = -dMaxScal
      parGen_anneal_dp = old + dChange_dp(delta, iDigit, isZero)
    end if

    ! Parameter is bounded between Max and Min.
    ! Correction from Kumar and Luis

    if (parGen_anneal_dp < oMin) then
      parGen_anneal_dp = oMin
    elseif(parGen_anneal_dp > oMax)then
      parGen_anneal_dp = oMax
    end if
  end function parGen_anneal_dp

  real(dp) function parGen_dds_dp(old, perturb, oMin, oMax, RN)
    ! PURPOSE:
    !    Perturb variable using a standard normal random number RN
    !    and reflecting at variable bounds if necessary
    !    Tolson et al. (2007): STEP 4
    !
    implicit none

    real(dp), intent(IN) :: old, perturb, oMin, oMax
    real(dp), intent(IN) :: RN

    ! generating new value
    parGen_dds_dp = old + perturb * (oMax - oMin) * RN

    ! reflect one time and set to boundary value
    if (parGen_dds_dp .lt. oMin) then
      parGen_dds_dp = oMin + (oMin - parGen_dds_dp)
      if (parGen_dds_dp .gt. oMax) parGen_dds_dp = oMin
    end if

    if (parGen_dds_dp .gt. oMax) then
      parGen_dds_dp = oMax - (parGen_dds_dp - oMax)
      if (parGen_dds_dp .lt. oMin) parGen_dds_dp = oMax
    end if

  end function parGen_dds_dp

  real(dp) function  dChange_dp(delta, iDigit, isZero)
    use mo_kind, only : i4, i8, dp
    implicit none

    integer(i4), intent(IN) :: iDigit, isZero
    real(dp), intent(IN) :: delta

    ! local variables
    integer(i4) :: ioszt
    integer(I8) :: iDelta

    ioszt = 10**iDigit
    iDelta = int(delta * real(ioszt, dp), i8)
    if(isZero == 1_i4) then
      if(iDelta == 0_i8) then
        if(delta < 0_i4) then
          iDelta = -1_i8
        else
          iDelta = 1_i8
        end if
      end if
    end if
    dChange_dp = real(iDelta, dp) / real(ioszt, dp)
  end function  dChange_dp

  subroutine generate_neighborhood_weight_dp(truepara, cum_weight, save_state_xor, iTotalCounter, &
          nITERmax, neighborhood)
    ! PURPOSE:
    !    generates a new neighborhood
    !    Tolson et al. (2007): STEP 3
    !
    integer(i4), dimension(:), intent(in) :: truepara
    real(dp), dimension(:), intent(in) :: cum_weight
    integer(i8), dimension(n_save_state), intent(inout) :: save_state_xor
    integer(i8), intent(in) :: iTotalCounter
    integer(i8), intent(in) :: nITERmax
    logical, dimension(size(cum_weight)), intent(out) :: neighborhood

    ! local variables
    integer(i4) :: ipar, npar
    integer(i4) :: iSize, size_neighbor
    real(dp) :: prob
    real(dp) :: rn
    real(dp) :: weight, norm
    real(dp), dimension(size(cum_weight)) :: local_cum_weight

    prob = 1.0_dp - Log(real(iTotalCounter, dp)) / Log(real(nITERmax, dp))
    neighborhood = .false.

    npar = size(cum_weight)
    local_cum_weight = cum_weight

    ! How many parameters will be selected for neighborhood?
    size_neighbor = 0_i4
    do ipar = 1, size(truepara)
      call xor4096(0_i8, rn, save_state = save_state_xor)
      if (rn < prob) then
        size_neighbor = size_neighbor + 1_i4
      end if
    end do
    ! at least one...
    size_neighbor = max(1_i4, size_neighbor)

    ! Which parameter will be used for neighborhood?
    do iSize = 1, size_neighbor
      ! (1) generate RN
      call xor4096(0_i8, rn, save_state = save_state_xor)
      !
      ! (2) find location <iPar> in cummulative distribution function
      iPar = 1_i4
      do while (local_cum_weight(iPar) .lt. rn)
        iPar = iPar + 1_i4
      end do
      !
      ! (3) add parameter to neighborhood
      neighborhood(iPar) = .true.
      !
      ! (4) recalculate cummulative distribution function
      ! (4.1) Which weight had iPar?
      if (iPar .gt. 1_i4) then
        weight = local_cum_weight(iPar) - local_cum_weight(iPar - 1)
      else
        weight = local_cum_weight(1)
      end if
      ! (4.2) Substract this weight from cummulative array starting at iPar
      local_cum_weight(iPar : nPar) = local_cum_weight(iPar : nPar) - weight
      ! (4.3) Renormalize cummulative weight to one
      if (count(neighborhood) .lt. size(truepara)) then
        norm = 1.0_dp / local_cum_weight(nPar)
      else
        norm = 1.0_dp
      end if
      local_cum_weight(:) = local_cum_weight(:) * norm
      !
    end do

  end subroutine generate_neighborhood_weight_dp

END MODULE mo_anneal
