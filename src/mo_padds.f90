!> \file mo_padds.f90
!> \copydoc mo_padds

!> \brief Pareto Archived Dynamically Dimensioned Search (PA-DDS)
!> \details This module provides the multi-objective extension of DDS (\ref mo_dds::dds),
!! the Pareto Archived Dynamically Dimensioned Search (PA-DDS) of Asadzadeh and Tolson (2013).
!! It approximates the Pareto front of a user-specified vector of objectives (all minimized)
!! with a budget of `maxiter` objective function evaluations.
!!
!! This is an independent Fortran implementation of the published algorithm (Asadzadeh and Tolson 2013).
!! For comparability, its behaviour is aligned with the PADDS algorithm of the OSTRICH optimization
!! toolkit (L. S. Matott; there based on C++ code of M. Jahanpour): initial sample size, perturbation
!! with reflection/absorption at the bounds, edge handling of the hypervolume contribution and the
!! selection metrics
!! - 0: random selection from the non-dominated archive,
!! - 1: crowding distance,
!! - 2: hypervolume contribution, Monte-Carlo estimate,
!! - 3: hypervolume contribution, exact (default).
!!
!! Differences to the OSTRICH behaviour (all documented in the code):
!! - the duplicate check compares a new solution against the whole non-dominated archive
!!   (OSTRICH only compares against the head of the archive list);
!! - after a solution that is mutually non-dominated with the current solution, the search continues
!!   from the new solution if it entered the non-dominated archive and selects a new current solution
!!   from the archive otherwise, as described in Asadzadeh and Tolson (2013);
!! - the hypervolume reference point is `fmax + 1e-5 * max(|fmax|, 1)` per objective instead of
!!   `1.00001 * fmax`, which is also valid for objectives with negative values;
!! - the exact hypervolume is computed with the WFG algorithm (While et al. 2012) instead of the
!!   HOY/Beume "stream" algorithm. Both are exact.
!!
!! \b Literature
!! 1. Asadzadeh, M., and B. A. Tolson (2013),
!!    _Pareto archived dynamically dimensioned search with hypervolume-based selection for
!!    multi-objective optimization_, Engineering Optimization, 45(12), 1489-1509,
!!    doi:10.1080/0305215X.2012.748046.
!! 2. Tolson, B. A., and C. A. Shoemaker (2007),
!!    _Dynamically dimensioned search algorithm for computationally efficient watershed
!!    model calibration_, Water Resour. Res., 43, W01413, doi:10.1029/2005WR004723.
!! 3. While, L., L. Bradstreet, and L. Barone (2012),
!!    _A fast way of calculating exact hypervolumes_, IEEE Trans. Evol. Comput., 16(1), 86-95.
!! 4. Matott, L. S. (2017), _OSTRICH: an Optimization Software Tool, Documentation and User's Guide_,
!!    Version 17.12.19, University at Buffalo.
!!
!> \authors Mehmet Cüneyd Demirel
!> \date Nov 2026
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_optimization
module mo_padds

  use mo_kind, only : i4, i8, dp
  use mo_forces_message, only : error_message
  use mo_optimizee, only : multi_optimizee
  use mo_xor4096, only : xor4096, xor4096g

  implicit none

  private

  public :: padds              ! Pareto Archived Dynamically Dimensioned Search
  public :: padds_hypervolume  ! exact hypervolume of a point set (minimization)
  public :: padds_nondominated ! mask of non-dominated points of a point set (minimization)
  public :: padds_compromise   ! index of the compromise solution of a front

  integer(i4), parameter, public :: padds_select_random = 0_i4        !< selection metric: random
  integer(i4), parameter, public :: padds_select_crowding = 1_i4      !< selection metric: crowding distance
  integer(i4), parameter, public :: padds_select_hvc_estimate = 2_i4  !< selection metric: HV contribution (Monte Carlo)
  integer(i4), parameter, public :: padds_select_hvc_exact = 3_i4     !< selection metric: HV contribution (exact)

  integer(i4), parameter :: n_mc_dots = 100_i4  ! Monte-Carlo points for the estimated HV contribution (as OSTRICH)

contains

  ! ------------------------------------------------------------------

  !> \brief Pareto Archived Dynamically Dimensioned Search (PA-DDS)

  !> \details Approximates the Pareto front of a vector of objectives (all minimized).
  !!
  !! The objective is the first argument and must extend \ref mo_optimizee::multi_optimizee :
  !! \code{.f90}
  !! use mo_optimizee, only: multi_optimizee
  !! type, extends(multi_optimizee) :: your_optimizee
  !! contains
  !!   ! signature: your_evaluate(self, parameters, values), size(values) = nobj
  !!   procedure :: evaluate_multi => your_evaluate
  !! end type your_optimizee
  !! \endcode
  !!
  !! Algorithm (budget `maxiter` evaluations):
  !! 1. evaluate `pini`;
  !! 2. evaluate `ninit` uniform random samples within `prange` (masked parameters only);
  !! 3. DDS loop: perturb the current solution with probability
  !!    \f$ P_n = 1 - \log(i)/\log(n_{left}) \f$ per parameter, evaluate and update the archive;
  !!    a new current solution is selected from the non-dominated archive with the selection metric
  !!    (roulette wheel) whenever the test solution was dominated.
  !!
  !! \b Example
  !! \code{.f90}
  !! use mo_optimizee, only: multi_function_optimizee
  !! type(multi_function_optimizee) :: obj
  !! real(dp), allocatable :: px(:,:), pf(:,:)
  !! obj%func_pointer => zdt1
  !! call padds(obj, 2_i4, pini, prange, maxiter=2000_i8, seed=1235876_i8, pareto_para=px, pareto_obj=pf)
  !! \endcode
  !!
  !> \param[inout] "class(multi_optimizee) :: objective"         objectives to minimize
  !> \param[in]  "integer(i4) :: nobj"                             number of objectives (>= 2)
  !> \param[in]  "real(dp) :: pini(:)"                             initial parameter set (counts towards the budget)
  !> \param[in]  "real(dp) :: prange(size(pini),2)"                min/max range of parameters
  !> \param[in]  "real(dp), optional :: r"                         DDS perturbation parameter (default: 0.2)
  !> \param[in]  "integer(i8), optional :: seed"                   seed of the random number generator (default: time)
  !> \param[in]  "integer(i8), optional :: maxiter"                total number of evaluations (default: 1000)
  !> \param[in]  "integer(i4), optional :: selection_metric"       0: random, 1: crowding distance,
  !!                                                               2: HV contribution estimate, 3: HV contribution exact (default)
  !> \param[in]  "integer(i8), optional :: ninit"                  number of random initial solutions
  !!                                                               (default: max(5, int(0.005*maxiter)) as OSTRICH)
  !> \param[in]  "logical, optional :: mask(size(pini))"           parameter to be optimized (default: .true.)
  !> \param[in]  "character(len=*), optional :: tmp_file"          file with one line per evaluation:
  !!                                                               iter, nondominated flag, archive size, f(1:nobj), x(:)
  !> \param[in]  "character(len=*), optional :: pareto_file"       file with the final non-dominated archive
  !> \param[out] "real(dp), allocatable, optional :: pareto_para(:,:)"  final Pareto parameter sets (n_pareto, size(pini))
  !> \param[out] "real(dp), allocatable, optional :: pareto_obj(:,:)"   final Pareto objective values (n_pareto, nobj)
  !> \param[out] "real(dp), optional :: pcompromise(size(pini))"   compromise parameter set: archive member with minimal
  !!                                                               Euclidean distance to the ideal point in min-max
  !!                                                               normalized objective space
  !> \param[out] "real(dp), optional :: fcompromise(nobj)"         objective values of the compromise parameter set
  !> \param[in]  "character(len=*), optional :: objective_names(nobj)" names of the objectives, written to the
  !!                                                               headers of tmp_file and pareto_file
  !> \param[out] "real(dp), allocatable, optional :: eval_obj(:,:)" objective values of all evaluations (maxiter, nobj)

  !> \authors Mehmet Cüneyd Demirel
  !> \date Nov 2026
  subroutine padds(objective, nobj, pini, prange, r, seed, maxiter, selection_metric, ninit, mask, &
                   tmp_file, pareto_file, pareto_para, pareto_obj, pcompromise, fcompromise, &
                   objective_names, eval_obj)

    class(multi_optimizee), intent(inout) :: objective !< objectives to minimize
    integer(i4), intent(in) :: nobj !< number of objectives
    real(dp), dimension(:), intent(in) :: pini !< initial parameter set
    real(dp), dimension(:, :), intent(in) :: prange !< min/max range of parameters
    real(dp), optional, intent(in) :: r !< DDS perturbation parameter
    integer(i8), optional, intent(in) :: seed !< seed of the random number generator
    integer(i8), optional, intent(in) :: maxiter !< total number of evaluations
    integer(i4), optional, intent(in) :: selection_metric !< selection metric (0-3)
    integer(i8), optional, intent(in) :: ninit !< number of random initial solutions
    logical, dimension(:), optional, intent(in) :: mask !< parameter to be optimized
    character(len = *), optional, intent(in) :: tmp_file !< file with one line per evaluation
    character(len = *), optional, intent(in) :: pareto_file !< file with the final non-dominated archive
    real(dp), dimension(:, :), allocatable, optional, intent(out) :: pareto_para !< Pareto parameter sets
    real(dp), dimension(:, :), allocatable, optional, intent(out) :: pareto_obj !< Pareto objective values
    real(dp), dimension(:), optional, intent(out) :: pcompromise !< compromise parameter set
    real(dp), dimension(:), optional, intent(out) :: fcompromise !< objective values of compromise
    character(len = *), dimension(:), optional, intent(in) :: objective_names !< names of the objectives
    real(dp), dimension(:, :), allocatable, optional, intent(out) :: eval_obj !< objectives of all evaluations

    ! all evaluated solutions (archive of dominated and non-dominated solutions)
    real(dp), dimension(:, :), allocatable :: xall   ! (npara, maxiter)
    real(dp), dimension(:, :), allocatable :: fall   ! (nobj, maxiter)
    real(dp), dimension(:), allocatable :: zall      ! selection metric value of archive members
    logical, dimension(:), allocatable :: isnd       ! member of the non-dominated archive
    integer(i4), dimension(:), allocatable :: nd     ! indices of non-dominated solutions
    integer(i4) :: nnd                               ! number of non-dominated solutions
    integer(i4) :: neval                             ! number of evaluations so far

    integer(i4) :: npara, ntrue, j, k, icur, dv, dvn_count, ii, flag, unit_tmp
    integer(i4), dimension(:), allocatable :: truepara
    logical, dimension(size(pini)) :: maske
    integer(i8) :: iseed, imaxiter, ininit, i, nleft
    integer(i4) :: imetric
    real(dp) :: ir, pn, ranval
    real(dp), dimension(size(pini)) :: xnew
    real(dp), dimension(nobj) :: fnew
    logical :: zdirty, is_dup, entered
    integer, dimension(8) :: sdate

    ! ---------------------------------------------------------------
    ! check input
    ! ---------------------------------------------------------------
    npara = size(pini)
    if (nobj < 2_i4) call error_message('Error PADDS: nobj must be at least 2')
    if (size(prange, 1) /= npara) call error_message('Error PADDS: size(prange,1) /= size(pini)')
    if (size(prange, 2) /= 2) call error_message('Error PADDS: size(prange,2) /= 2')
    if (any(prange(:, 2) < prange(:, 1))) call error_message('Error PADDS: prange(:,2) < prange(:,1)')
    ir = 0.2_dp
    if (present(r)) ir = r
    if (ir <= 0.0_dp .or. ir > 1.0_dp) call error_message('Error PADDS: perturbation parameter r must be in (0.0, 1.0]')
    imaxiter = 1000_i8
    if (present(maxiter)) imaxiter = maxiter
    if (imaxiter > int(huge(1_i4), i8)) call error_message('Error PADDS: maxiter too large')
    imetric = padds_select_hvc_exact
    if (present(selection_metric)) imetric = selection_metric
    if (imetric < 0_i4 .or. imetric > 3_i4) call error_message('Error PADDS: selection_metric must be 0, 1, 2 or 3')
    ininit = max(5_i8, int(0.005_dp * real(imaxiter, dp), i8))
    if (present(ninit)) ininit = ninit
    if (ininit < 0_i8) call error_message('Error PADDS: ninit must be >= 0')
    if (imaxiter < ininit + 2_i8) call error_message('Error PADDS: maxiter must be at least ninit + 2')
    if (present(pcompromise)) then
      if (size(pcompromise) /= npara) call error_message('Error PADDS: size(pcompromise) /= size(pini)')
    end if
    if (present(fcompromise)) then
      if (size(fcompromise) /= nobj) call error_message('Error PADDS: size(fcompromise) /= nobj')
    end if
    if (present(objective_names)) then
      if (size(objective_names) /= nobj) call error_message('Error PADDS: size(objective_names) /= nobj')
    end if

    maske = .true.
    if (present(mask)) then
      if (size(mask) /= npara) call error_message('Error PADDS: size(mask) /= size(pini)')
      if (count(mask) == 0) call error_message('Error PADDS: at least one element of mask has to be true')
      maske = mask
    end if
    ntrue = count(maske)
    allocate(truepara(ntrue))
    k = 0_i4
    do j = 1, npara
      if (maske(j)) then
        k = k + 1_i4
        truepara(k) = j
      end if
    end do

    ! ---------------------------------------------------------------
    ! seed random numbers
    ! ---------------------------------------------------------------
    iseed = 0_i8
    if (present(seed)) iseed = max(seed, 0_i8)
    if (iseed == 0_i8) then
      call date_and_time(values = sdate)
      iseed = sdate(1) * 31536000000_i8 + sdate(2) * 2592000000_i8 + sdate(3) * 86400000_i8 + &
              sdate(5) * 3600000_i8 + sdate(6) * 60000_i8 + sdate(7) * 1000_i8 + sdate(8)
    end if
    call xor4096(iseed, ranval)
    call xor4096g(iseed, ranval)

    ! ---------------------------------------------------------------
    ! allocate archive
    ! ---------------------------------------------------------------
    allocate(xall(npara, imaxiter), fall(nobj, imaxiter), zall(imaxiter), isnd(imaxiter), nd(imaxiter))
    zall = 0.0_dp
    isnd = .false.
    nnd = 0_i4
    neval = 0_i4

    if (present(tmp_file)) then
      open(newunit = unit_tmp, file = trim(adjustl(tmp_file)), action = 'write', status = 'replace')
      write(unit_tmp, *) '# settings :: general'
      write(unit_tmp, *) '# nIterations    iseed'
      write(unit_tmp, *) imaxiter, iseed
      write(unit_tmp, *) '# settings :: padds specific'
      write(unit_tmp, *) '# nobj   r   selection_metric   ninit'
      write(unit_tmp, *) nobj, ir, imetric, ininit
      call write_objective_names(unit_tmp)
      write(unit_tmp, *) '# iter   nondominated   n_pareto   (f(k),k=1,nobj)   (x(j),j=1,npara)'
      close(unit_tmp)
    end if

    ! ---------------------------------------------------------------
    ! 1. initial solution (counts towards the budget as in OSTRICH)
    ! ---------------------------------------------------------------
    call evaluate_and_store(pini, entered)
    icur = neval
    zdirty = .true.

    ! ---------------------------------------------------------------
    ! 2. random initial solutions
    ! ---------------------------------------------------------------
    do i = 1_i8, ininit
      xnew = pini
      do j = 1, ntrue
        call xor4096(0_i8, ranval)
        xnew(truepara(j)) = prange(truepara(j), 1) + (prange(truepara(j), 2) - prange(truepara(j), 1)) * ranval
      end do
      call evaluate_and_store(xnew, entered)
    end do

    ! ---------------------------------------------------------------
    ! 3. main DDS loop
    ! ---------------------------------------------------------------
    nleft = imaxiter - ininit - 1_i8
    flag = -1_i4   ! start by selecting from the archive
    do i = 1_i8, nleft

      ! select current solution
      if (flag == -1_i4) then
        if (zdirty) then
          call calc_z()
          zdirty = .false.
        end if
        icur = select_from_archive()
      end if

      ! DDS perturbation
      if (nleft > 1_i8) then
        pn = 1.0_dp - log(real(i, dp)) / log(real(nleft, dp))
      else
        pn = 0.0_dp
      end if
      xnew = xall(:, icur)
      dvn_count = 0_i4
      do j = 1, ntrue
        call xor4096(0_i8, ranval)
        if (ranval < pn) then
          dvn_count = dvn_count + 1_i4
          xnew(truepara(j)) = neigh_value(xall(truepara(j), icur), prange(truepara(j), 1), prange(truepara(j), 2), ir)
        end if
      end do
      if (dvn_count == 0_i4) then
        call xor4096(0_i8, ranval)
        dv = truepara(min(int(ranval * real(ntrue, dp), i4) + 1_i4, ntrue))
        xnew(dv) = neigh_value(xall(dv, icur), prange(dv, 1), prange(dv, 2), ir)
      end if

      ! evaluate
      call objective%evaluate_multi(xnew, fnew)
      neval = neval + 1_i4
      xall(:, neval) = xnew
      fall(:, neval) = fnew

      if (dominion_status(fnew, fall(:, icur)) == 2_i4) then
        ! current solution dominates the test solution: select a new one from the archive
        flag = -1_i4
        entered = .false.
      else
        ! duplicate check against the whole non-dominated archive
        is_dup = .false.
        do ii = 1, nnd
          if (all(fall(:, nd(ii)) == fnew)) then
            is_dup = .true.
            exit
          end if
        end do
        if (is_dup) then
          ! keep the current solution, archive unchanged
          flag = 0_i4
          entered = .false.
        else
          entered = update_archive(neval)
          if (entered) then
            ! continue the search from the new non-dominated solution
            icur = neval
            flag = 1_i4
            zdirty = .true.
          else
            flag = -1_i4
          end if
        end if
      end if
      call write_tmp(neval, entered)
    end do

    ! ---------------------------------------------------------------
    ! output
    ! ---------------------------------------------------------------
    if (present(pareto_para)) then
      allocate(pareto_para(nnd, npara))
      do ii = 1, nnd
        pareto_para(ii, :) = xall(:, nd(ii))
      end do
    end if
    if (present(pareto_obj)) then
      allocate(pareto_obj(nnd, nobj))
      do ii = 1, nnd
        pareto_obj(ii, :) = fall(:, nd(ii))
      end do
    end if
    if (present(pcompromise) .or. present(fcompromise)) then
      ii = padds_compromise(fall(:, nd(1 : nnd)))
      if (present(pcompromise)) pcompromise = xall(:, nd(ii))
      if (present(fcompromise)) fcompromise = fall(:, nd(ii))
    end if
    if (present(pareto_file)) then
      open(newunit = unit_tmp, file = trim(adjustl(pareto_file)), action = 'write', status = 'replace', &
           recl = (npara + nobj + 2) * 30)
      write(unit_tmp, *) '# PADDS non-dominated solutions: n_pareto, nobj, npara, compromise index'
      write(unit_tmp, *) nnd, nobj, npara, padds_compromise(fall(:, nd(1 : nnd)))
      call write_objective_names(unit_tmp)
      write(unit_tmp, *) '# eval   (f(k),k=1,nobj)   (x(j),j=1,npara)'
      do ii = 1, nnd
        write(unit_tmp, *) nd(ii), fall(:, nd(ii)), xall(:, nd(ii))
      end do
      close(unit_tmp)
    end if

    if (present(eval_obj)) then
      allocate(eval_obj(neval, nobj))
      eval_obj = transpose(fall(:, 1 : neval))
    end if

    deallocate(xall, fall, zall, isnd, nd, truepara)

  contains

    !> header lines naming the objectives: # f(k) = name
    subroutine write_objective_names(u)
      integer(i4), intent(in) :: u
      integer(i4) :: o
      character(len = 16) :: cnum

      if (.not. present(objective_names)) return
      do o = 1, nobj
        write(cnum, '(i0)') o
        write(u, '(a)') ' # f(' // trim(cnum) // ') = ' // trim(adjustl(objective_names(o)))
      end do
    end subroutine write_objective_names

    !> evaluate x, store it and update the archive (initial phase)
    subroutine evaluate_and_store(x, is_entered)
      real(dp), dimension(:), intent(in) :: x
      logical, intent(out) :: is_entered
      real(dp), dimension(nobj) :: f

      call objective%evaluate_multi(x, f)
      neval = neval + 1_i4
      xall(:, neval) = x
      fall(:, neval) = f
      is_entered = update_archive(neval)
      if (is_entered) zdirty = .true.
      call write_tmp(neval, is_entered)
    end subroutine evaluate_and_store

    !> append one evaluation to the temporary file
    subroutine write_tmp(ie, is_entered)
      integer(i4), intent(in) :: ie
      logical, intent(in) :: is_entered
      integer(i4) :: u, inflag

      if (.not. present(tmp_file)) return
      inflag = 0_i4
      if (is_entered) inflag = 1_i4
      open(newunit = u, file = trim(adjustl(tmp_file)), action = 'write', position = 'append', &
           recl = (npara + nobj + 3) * 30)
      write(u, *) ie, inflag, nnd, fall(:, ie), xall(:, ie)
      close(u)
    end subroutine write_tmp

    !> add solution ie to the archive. Returns .true. if it is non-dominated.
    !> Archive members weakly dominated by the new solution are removed (as OSTRICH UpdateArchive).
    function update_archive(ie) result(is_nondom)
      integer(i4), intent(in) :: ie
      logical :: is_nondom
      integer(i4) :: m, nkeep

      is_nondom = .true.
      nkeep = 0_i4
      do m = 1, nnd
        if (all(fall(:, ie) <= fall(:, nd(m)))) then
          ! new solution dominates (or equals) archive member -> remove member
          isnd(nd(m)) = .false.
        else
          if (all(fall(:, nd(m)) <= fall(:, ie))) is_nondom = .false.
          nkeep = nkeep + 1_i4
          nd(nkeep) = nd(m)
        end if
      end do
      nnd = nkeep
      if (is_nondom) then
        nnd = nnd + 1_i4
        nd(nnd) = ie
        isnd(ie) = .true.
      end if
    end function update_archive

    !> calculate the selection metric Z of the non-dominated archive
    subroutine calc_z()
      select case (imetric)
      case (padds_select_random)
        zall(nd(1 : nnd)) = 1.0_dp
      case (padds_select_crowding)
        call calc_z_crowding()
      case (padds_select_hvc_estimate)
        call calc_z_hvc_estimate()
      case default
        call calc_z_hvc_exact()
      end select
    end subroutine calc_z

    !> crowding distance (as OSTRICH Calc_Z case 1)
    subroutine calc_z_crowding()
      integer(i4), dimension(nnd) :: idx
      integer(i4) :: o, m
      real(dp) :: frange

      zall(nd(1 : nnd)) = 0.0_dp
      do o = 1, nobj
        idx = nd(1 : nnd)
        call sort_index_by(fall(o, :), idx)
        frange = abs(fall(o, idx(1)) - fall(o, idx(nnd)))
        if (frange > 0.0_dp) then
          do m = 2, nnd - 1
            zall(idx(m)) = zall(idx(m)) + abs(fall(o, idx(m - 1)) - fall(o, idx(m + 1))) / frange
          end do
        end if
        if (nnd > 1) zall(idx(1)) = zall(idx(2))
        if (nnd > 2) zall(idx(nnd)) = zall(idx(nnd - 1))
      end do
    end subroutine calc_z_crowding

    !> Monte-Carlo estimate of hypervolume contributions (as OSTRICH Calc_Z case 2)
    subroutine calc_z_hvc_estimate()
      real(dp), dimension(nobj) :: flow, fhigh, dot
      integer(i4) :: m, d, o, ndom, jj
      real(dp) :: best_z

      zall(nd(1 : nnd)) = 0.0_dp
      do o = 1, nobj
        flow(o) = minval(fall(o, nd(1 : nnd)))
        fhigh(o) = maxval(fall(o, nd(1 : nnd)))
      end do
      do d = 1, n_mc_dots
        do o = 1, nobj
          call xor4096(0_i8, ranval)
          dot(o) = flow(o) + (fhigh(o) - flow(o)) * ranval
        end do
        ndom = 0_i4
        jj = 0_i4
        do m = 1, nnd
          if (all(fall(:, nd(m)) <= dot)) then
            ndom = ndom + 1_i4
            jj = nd(m)
            if (ndom > 1_i4) exit
          end if
        end do
        ! this dot is only dominated by archive member jj
        if (ndom == 1_i4) zall(jj) = zall(jj) + 1.0_dp
      end do
      zall(nd(1 : nnd)) = zall(nd(1 : nnd)) / real(n_mc_dots, dp)
      best_z = maxval(zall(nd(1 : nnd)))
      do m = 1, nnd
        if (zall(nd(m)) == 0.0_dp) zall(nd(m)) = 0.5_dp * best_z
      end do
    end subroutine calc_z_hvc_estimate

    !> exact hypervolume contributions (as OSTRICH Calc_Z case 3)
    subroutine calc_z_hvc_exact()
      real(dp), dimension(nobj) :: ref
      real(dp), dimension(:, :), allocatable :: pts, sub
      integer(i4), dimension(nnd) :: idx
      real(dp) :: best_z
      integer(i4) :: m, o, k, ii

      do o = 1, nobj
        ref(o) = maxval(fall(o, nd(1 : nnd)))
        ref(o) = ref(o) + 1.0e-5_dp * max(abs(ref(o)), 1.0_dp)
      end do
      allocate(pts(nobj, nnd))
      pts = fall(:, nd(1 : nnd))

      if (nobj == 2_i4) then
        ! direct sweep: contribution of point m in f1-sorted order
        idx = nd(1 : nnd)
        call sort_index_by(fall(1, :), idx)
        do m = 1, nnd
          if (m < nnd) then
            zall(idx(m)) = fall(1, idx(m + 1)) - fall(1, idx(m))
          else
            zall(idx(m)) = ref(1) - fall(1, idx(m))
          end if
          if (m > 1) then
            zall(idx(m)) = zall(idx(m)) * (fall(2, idx(m - 1)) - fall(2, idx(m)))
          else
            zall(idx(m)) = zall(idx(m)) * (ref(2) - fall(2, idx(m)))
          end if
        end do
      else
        ! exclusive contribution: inclhv(p_m) - HV(limit set of p_m against all other members)
        allocate(sub(nobj, max(nnd - 1, 1)))
        do m = 1, nnd
          k = 0_i4
          do ii = 1, nnd
            if (ii == m) cycle
            k = k + 1_i4
            sub(:, k) = max(pts(:, m), pts(:, ii))
          end do
          zall(nd(m)) = product(ref - pts(:, m)) - padds_hypervolume(sub(:, 1 : k), ref)
        end do
        deallocate(sub)
      end if

      ! taking care of the edges (as OSTRICH): extremes get the best contribution
      best_z = max(maxval(zall(nd(1 : nnd))), 0.0_dp)
      do o = 1, nobj
        m = minloc(pts(o, :), dim = 1)
        zall(nd(m)) = best_z
        m = maxloc(pts(o, :), dim = 1)
        zall(nd(m)) = best_z
      end do
      deallocate(pts)
    end subroutine calc_z_hvc_exact

    !> roulette-wheel selection on Z (as OSTRICH SelectFrom); uniform if all Z are zero
    function select_from_archive() result(isel_out)
      integer(i4) :: isel_out
      real(dp) :: zsum, t, zcum
      integer(i4) :: m

      zsum = sum(zall(nd(1 : nnd)))
      call xor4096(0_i8, ranval)
      if (zsum <= 0.0_dp) then
        isel_out = nd(min(int(ranval * real(nnd, dp), i4) + 1_i4, nnd))
        return
      end if
      t = ranval * zsum
      zcum = 0.0_dp
      isel_out = nd(nnd)
      do m = 1, nnd
        zcum = zcum + zall(nd(m))
        if (zcum >= t) then
          isel_out = nd(m)
          exit
        end if
      end do
    end function select_from_archive

    !> DDS neighbourhood value with reflection or clamping at the bounds (as OSTRICH neigh_value_continuous)
    function neigh_value(s, s_min, s_max, rr) result(snew)
      real(dp), intent(in) :: s, s_min, s_max, rr
      real(dp) :: snew
      real(dp) :: zvalue, p_abs_or_ref

      call xor4096g(0_i8, zvalue)
      snew = s + zvalue * rr * (s_max - s_min)
      call xor4096(0_i8, p_abs_or_ref)
      if (snew < s_min) then
        if (p_abs_or_ref <= 0.5_dp) then
          snew = s_min + (s_min - snew)   ! reflection
        else
          snew = s_min                    ! absorption
        end if
        if (snew > s_max) snew = s_min
      else if (snew > s_max) then
        if (p_abs_or_ref <= 0.5_dp) then
          snew = s_max - (snew - s_max)
        else
          snew = s_max
        end if
        if (snew < s_min) snew = s_max
      end if
    end function neigh_value

  end subroutine padds

  ! ------------------------------------------------------------------

  !> \brief Dominance status of two objective vectors (minimization), as OSTRICH dominion_status
  !> \return 1: f1 weakly dominates f2 (f1 <= f2), 2: f2 weakly dominates f1, 0: mutually non-dominated
  pure function dominion_status(f1, f2) result(ds)
    real(dp), dimension(:), intent(in) :: f1, f2
    integer(i4) :: ds

    if (all(f1 <= f2)) then
      ds = 1_i4
    else if (all(f1 >= f2)) then
      ds = 2_i4
    else
      ds = 0_i4
    end if
  end function dominion_status

  ! ------------------------------------------------------------------

  !> \brief Mask of the non-dominated points of a point set (minimization)
  !> \details Duplicated points are all flagged as non-dominated.
  !> \return logical(size(points,2)) :: .true. if point is not dominated by any other point
  function padds_nondominated(points) result(mask)
    real(dp), dimension(:, :), intent(in) :: points !< points (nobj, npoints)
    logical, dimension(size(points, 2)) :: mask
    integer(i4) :: i, j

    mask = .true.
    do i = 1, size(points, 2)
      do j = 1, size(points, 2)
        if (i == j) cycle
        if (all(points(:, j) <= points(:, i))) then
          if (any(points(:, j) < points(:, i))) then
            mask(i) = .false.
            exit
          end if
        end if
      end do
    end do
  end function padds_nondominated

  ! ------------------------------------------------------------------

  !> \brief Index of the compromise solution of a front
  !> \details Point with minimal Euclidean distance to the ideal point after min-max normalization
  !! of each objective over the given points. Objectives with zero range are ignored.
  !> \return integer(i4) :: index (column) of the compromise point
  function padds_compromise(points) result(ibest)
    real(dp), dimension(:, :), intent(in) :: points !< points (nobj, npoints)
    integer(i4) :: ibest
    real(dp), dimension(size(points, 1)) :: fmin, frange
    real(dp) :: d, dbest
    integer(i4) :: i, o

    fmin = minval(points, dim = 2)
    frange = maxval(points, dim = 2) - fmin
    ibest = 1_i4
    dbest = huge(1.0_dp)
    do i = 1, size(points, 2)
      d = 0.0_dp
      do o = 1, size(points, 1)
        if (frange(o) > 0.0_dp) d = d + ((points(o, i) - fmin(o)) / frange(o))**2
      end do
      if (d < dbest) then
        dbest = d
        ibest = i
      end if
    end do
  end function padds_compromise

  ! ------------------------------------------------------------------

  !> \brief Exact hypervolume of a point set for minimization (WFG algorithm)
  !> \details Volume of the objective space weakly dominated by the points and bounded by `ref`.
  !! Coordinates not strictly better than the reference point contribute nothing.
  !! Uses a sweep for two objectives and the WFG recursion (While et al. 2012) otherwise.
  !> \return real(dp) :: hypervolume
  function padds_hypervolume(points, ref) result(hv)
    real(dp), dimension(:, :), intent(in) :: points !< points (nobj, npoints)
    real(dp), dimension(:), intent(in) :: ref !< reference point (nobj)
    real(dp) :: hv
    real(dp), dimension(:, :), allocatable :: pts
    logical, dimension(size(points, 2)) :: inside
    integer(i4) :: i, n

    if (size(ref) /= size(points, 1)) call error_message('Error padds_hypervolume: size(ref) /= size(points,1)')
    do i = 1, size(points, 2)
      inside(i) = all(points(:, i) < ref)
    end do
    n = count(inside)
    if (n == 0) then
      hv = 0.0_dp
      return
    end if
    allocate(pts(size(points, 1), n))
    n = 0
    do i = 1, size(points, 2)
      if (inside(i)) then
        n = n + 1
        pts(:, n) = points(:, i)
      end if
    end do
    hv = wfg(nondominated_unique(pts), ref)
  end function padds_hypervolume

  !> WFG recursion: sum of exclusive hypervolumes
  recursive function wfg(pts, ref) result(hv)
    real(dp), dimension(:, :), intent(in) :: pts !< non-dominated points inside ref (nobj, n)
    real(dp), dimension(:), intent(in) :: ref
    real(dp) :: hv
    real(dp), dimension(:, :), allocatable :: srt, lim
    integer(i4), dimension(size(pts, 2)) :: idx
    integer(i4) :: n, nobj, i, j

    n = size(pts, 2)
    nobj = size(pts, 1)
    hv = 0.0_dp
    if (n == 0) return
    if (nobj == 1) then
      hv = ref(1) - minval(pts(1, :))
      return
    end if
    if (nobj == 2) then
      hv = hv2d(pts, ref)
      return
    end if
    ! sort by last objective, descending (improves the WFG limit sets)
    do i = 1, n
      idx(i) = i
    end do
    call sort_index_by(-pts(nobj, :), idx)
    allocate(srt(nobj, n))
    srt = pts(:, idx)
    do i = 1, n
      hv = hv + product(ref - srt(:, i))
      if (i < n) then
        allocate(lim(nobj, n - i))
        do j = i + 1, n
          lim(:, j - i) = max(srt(:, i), srt(:, j))
        end do
        hv = hv - wfg(nondominated_unique(lim), ref)
        deallocate(lim)
      end if
    end do
  end function wfg

  !> hypervolume for two objectives by a sweep over f1
  function hv2d(pts, ref) result(hv)
    real(dp), dimension(:, :), intent(in) :: pts
    real(dp), dimension(:), intent(in) :: ref
    real(dp) :: hv
    integer(i4), dimension(size(pts, 2)) :: idx
    integer(i4) :: i
    real(dp) :: prev

    do i = 1, size(pts, 2)
      idx(i) = i
    end do
    call sort_index_by(pts(1, :), idx)
    hv = 0.0_dp
    prev = ref(2)
    do i = 1, size(pts, 2)
      if (pts(2, idx(i)) < prev) then
        hv = hv + (ref(1) - pts(1, idx(i))) * (prev - pts(2, idx(i)))
        prev = pts(2, idx(i))
      end if
    end do
  end function hv2d

  !> strictly non-dominated, duplicate-free subset of a point set
  function nondominated_unique(pts) result(out)
    real(dp), dimension(:, :), intent(in) :: pts
    real(dp), dimension(:, :), allocatable :: out
    logical, dimension(size(pts, 2)) :: keep
    integer(i4) :: i, j, n

    keep = .true.
    do i = 1, size(pts, 2)
      do j = 1, size(pts, 2)
        if (i == j) cycle
        if (.not. keep(j)) cycle
        if (all(pts(:, j) <= pts(:, i))) then
          ! j weakly dominates i; for duplicates keep the first one
          if (any(pts(:, j) < pts(:, i)) .or. j < i) then
            keep(i) = .false.
            exit
          end if
        end if
      end do
    end do
    allocate(out(size(pts, 1), count(keep)))
    n = 0
    do i = 1, size(pts, 2)
      if (keep(i)) then
        n = n + 1
        out(:, n) = pts(:, i)
      end if
    end do
  end function nondominated_unique

  !> stable insertion sort of an index array by key(idx) ascending
  subroutine sort_index_by(key, idx)
    real(dp), dimension(:), intent(in) :: key
    integer(i4), dimension(:), intent(inout) :: idx
    integer(i4) :: i, j, tmp

    do i = 2, size(idx)
      tmp = idx(i)
      j = i - 1
      do while (j >= 1)
        if (key(idx(j)) <= key(tmp)) exit
        idx(j + 1) = idx(j)
        j = j - 1
      end do
      idx(j + 1) = tmp
    end do
  end subroutine sort_index_by

end module mo_padds
