!> \file mo_sensitivity.f90
!> \copybrief mo_sensitivity

!> \brief Local one-at-a-time (OAT) parameter sensitivity by finite differences
!> \details This module computes the local sensitivity of one or several objectives (all of them
!! functions of the parameters) with respect to each parameter, one parameter at a time around a
!! base parameter set. The result is a Jacobian matrix \f$ J_{kj} = \partial f_k / \partial p_j \f$
!! with one row per objective (e.g. 1-KGE of discharge, 1-SPAEF of soil moisture) and one column per parameter.
!!
!! The derivatives are approximated with finite differences, with the options known from the
!! derivative settings of PEST (Doherty 2015):
!! - forward differences (`forcen = sens_forward`, PEST `always_2`): one extra model run per parameter,
!!   \f$ J = (f(p+h) - f(p)) / h \f$;
!! - central differences (`forcen = sens_central`, PEST `always_3`): two extra model runs per parameter,
!!   \f$ J = (f(p+h) - f(p-h)) / (2h) \f$.
!!
!! The increment \f$ h \f$ of a parameter is (PEST `INCTYP`, `DERINC`, `DERINCLB`):
!! - relative (`inctyp = sens_inc_relative`, default): \f$ h = \max(derinc |p|, derinclb) \f$;
!!   if this is zero (parameter value 0 and no lower bound of the increment), the range increment is used;
!! - absolute (`inctyp = sens_inc_absolute`): \f$ h = derinc \f$;
!! - range (`inctyp = sens_inc_range`): \f$ h = derinc (p_{max} - p_{min}) \f$;
!!
!! and the increment never exceeds the parameter range.
!!
!! Parameter bounds are respected; no model run uses a value outside the range
!! (the perturbed values are clamped to the bounds, also against rounding):
!! - forward differences: if \f$ p + h \f$ exceeds the upper bound, the backward difference
!!   \f$ (f(p) - f(p-h)) / h \f$ is used; if both \f$ p + h \f$ and \f$ p - h \f$ are outside the range,
!!   the increment is shortened to the distance to the farther bound, on that side;
!! - central differences: \f$ p \pm h \f$ are cut at the bounds and the derivative is
!!   \f$ (f(p^+) - f(p^-)) / (p^+ - p^-) \f$; for a parameter at a bound this is a one-sided
!!   difference that uses the base run instead of a model run at the same value.
!!
!! An increment so small that the perturbed values round back to the base value stops with an error
!! that names the parameter.
!!
!! Evaluations that return non-finite objective values (NaN, Inf) give non-finite derivatives for
!! that parameter; they are reported, not removed.
!!
!! \ref mo_sensitivity::composite_sensitivity "composite_sensitivity" reduces the Jacobian to one
!! composite scaled sensitivity per parameter (Hill and Tiedeman 2007; PEST: composite sensitivity):
!! \f[ css_j = \sqrt{ \frac{1}{m} \sum_{k=1}^{m} \left( w_k J_{kj} s_j \right)^2 } \f]
!! with objective weights \f$ w_k \f$ (default 1), the number \f$ m \f$ of objectives with
!! positive weight, and the parameter scaling \f$ s_j \f$ (default 1), e.g. \f$ s_j = |p_j| \f$ for
!! the relative sensitivity of PEST, or \f$ s_j = p_{max,j} - p_{min,j} \f$ for a range-scaled sensitivity.
!!
!!
!! \ref mo_sensitivity::composite_sensitivity_pest "composite_sensitivity_pest" gives the composite
!! sensitivity as written by PEST in its sensitivity file (*.sen), without parameter scaling and
!! with the division outside of the square root:
!! \f[ s_j = \frac{1}{m} \sqrt{ \sum_{k=1}^{m} \left( w_k J_{kj} \right)^2 } \f]
!!
!! This is an independent implementation of these published methods in Fortran;
!! it does not contain code from PEST.
!! This module requires `FORCES_WITH_OPTIMIZATION=ON`.
!!
!! \b Literature
!! 1. Doherty, J. (2015), _Calibration and Uncertainty Analysis for Complex Environmental Models_,
!!    Watermark Numerical Computing, Brisbane, Australia. ISBN 978-0-9943786-0-6.
!! 2. Hill, M. C., and C. R. Tiedeman (2007), _Effective Groundwater Model Calibration: With Analysis
!!    of Data, Sensitivities, Predictions, and Uncertainty_, Wiley, Hoboken, NJ. doi:10.1002/0470041080.
!!
!> \authors Mehmet Cüneyd Demirel
!> \date Dec 2026
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_optimization
module mo_sensitivity

  use mo_kind, only : i4, dp
  use mo_forces_message, only : error_message
  use mo_message, only : message
  use mo_string_utils, only : num2str
  use mo_optimizee, only : multi_optimizee
  use, intrinsic :: ieee_arithmetic, only : ieee_is_finite

  implicit none

  private

  public :: oat_jacobian          ! Jacobian of objectives by one-at-a-time finite differences
  public :: oat_increment         ! finite-difference increment of a parameter
  public :: composite_sensitivity ! composite scaled sensitivity of each parameter
  public :: composite_sensitivity_pest ! composite sensitivity as in the PEST sensitivity file (*.sen)
  public :: sensitivity_rank      ! rank of parameters by sensitivity (1 = most sensitive)

  integer(i4), parameter, public :: sens_forward = 2_i4      !< forward differences (PEST: always_2)
  integer(i4), parameter, public :: sens_central = 3_i4      !< central differences (PEST: always_3)
  integer(i4), parameter, public :: sens_inc_relative = 1_i4 !< increment relative to the parameter value
  integer(i4), parameter, public :: sens_inc_absolute = 2_i4 !< absolute increment
  integer(i4), parameter, public :: sens_inc_range = 3_i4    !< increment relative to the parameter range

contains

  ! ------------------------------------------------------------------

  !> \brief Finite-difference increment of a parameter
  !> \details See \ref mo_sensitivity for the increment types.
  !! The result is positive and at most the parameter range \e pmax - \e pmin.
  !> \return real(dp) :: increment
  !> \authors Mehmet Cüneyd Demirel
  !> \date Dec 2026
  pure function oat_increment(p, pmin, pmax, inctyp, derinc, derinclb) result(h)

    real(dp), intent(in) :: p        !< parameter value
    real(dp), intent(in) :: pmin     !< lower bound of the parameter
    real(dp), intent(in) :: pmax     !< upper bound of the parameter (> pmin)
    integer(i4), intent(in) :: inctyp !< increment type: sens_inc_relative, sens_inc_absolute or sens_inc_range
    real(dp), intent(in) :: derinc   !< increment (> 0): fraction of |p|, absolute value or fraction of the range
    real(dp), intent(in) :: derinclb !< lower bound of a relative increment (>= 0)
    real(dp) :: h

    select case (inctyp)
    case (sens_inc_absolute)
      h = derinc
    case (sens_inc_range)
      h = derinc * (pmax - pmin)
    case default
      h = max(derinc * abs(p), derinclb)
      ! parameter value 0 without a lower bound of the increment: use the range
      if (h <= 0.0_dp) h = derinc * (pmax - pmin)
    end select
    h = min(h, pmax - pmin)

  end function oat_increment

  ! ------------------------------------------------------------------

  !> \brief Jacobian of objectives by one-at-a-time finite differences
  !> \details Runs the base parameter set once, then changes one parameter at a time
  !! (one run per parameter with forward differences, two with central differences) and returns
  !! the derivatives of all objectives with respect to all parameters.
  !!
  !! The objective must extend \ref mo_optimizee::multi_optimizee , as for \ref mo_padds::padds :
  !! \code{.f90}
  !! use mo_optimizee, only: multi_optimizee
  !! type, extends(multi_optimizee) :: your_optimizee
  !! contains
  !!   ! signature: your_evaluate(self, parameters, values), size(values) = nobj
  !!   procedure :: evaluate_multi => your_evaluate
  !! end type your_optimizee
  !! \endcode
  !!
  !! Number of evaluations: 1 + n (forward) or 1 + 2n (central) for n parameters in the mask,
  !! minus the runs that coincide with the base run at a bound (central differences).
  !!
  !! Where a difference uses the base run, the optional evaluation values and objectives match
  !! `pbase` and `fbase`, respectively. Each row of the optional evaluation log contains the
  !! evaluation number, parameter index, direction (0 base, 1 up, -1 down), parameter value
  !! and objective values in order.
  !!
  !! \b Example
  !! \code{.f90}
  !! use mo_optimizee, only: multi_function_optimizee
  !! type(multi_function_optimizee) :: obj
  !! real(dp), allocatable :: jac(:,:), css(:)
  !! obj%func_pointer => my_objectives
  !! call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central, derinc=0.01_dp)
  !! css = composite_sensitivity(jac, scale=abs(pbase))
  !! \endcode
  !> \authors Mehmet Cüneyd Demirel
  !> \date Dec 2026
  subroutine oat_jacobian(objective, nobj, pbase, prange, jac, forcen, inctyp, derinc, derinclb, mask, &
                          fbase, fplus, fminus, pplus, pminus, tmp_file, neval)

    class(multi_optimizee), intent(inout) :: objective !< objectives (\ref mo_optimizee::multi_optimizee)
    integer(i4), intent(in) :: nobj !< number of objectives (>= 1)
    real(dp), dimension(:), intent(in) :: pbase !< base parameter set (npara), finite and within prange
    real(dp), dimension(:, :), intent(in) :: prange !< parameter ranges (npara, 2): min (:,1) and max (:,2)
    real(dp), dimension(:, :), allocatable, intent(out) :: jac !< Jacobian (nobj, npara), zero for masked-out parameters.
    integer(i4), optional, intent(in) :: forcen !< sens_forward (always_2) or sens_central (always_3, default)
    integer(i4), optional, intent(in) :: inctyp !< sens_inc_relative (default), sens_inc_absolute or sens_inc_range.
    real(dp), optional, intent(in) :: derinc !< increment (> 0), see \ref oat_increment (default: 0.01)
    real(dp), optional, intent(in) :: derinclb !< lower bound of a relative increment (>= 0, default: 0)
    logical, dimension(:), optional, intent(in) :: mask !< parameters to be analysed (npara) (default: all .true.)
    real(dp), dimension(:), allocatable, optional, intent(out) :: fbase !< objectives of the base run (nobj)
    real(dp), dimension(:, :), allocatable, optional, intent(out) :: fplus !< Objectives at pplus (nobj, npara).
    real(dp), dimension(:, :), allocatable, optional, intent(out) :: fminus !< Objectives at pminus (nobj, npara).
    real(dp), dimension(:), allocatable, optional, intent(out) :: pplus !< Upper evaluation values (npara).
    real(dp), dimension(:), allocatable, optional, intent(out) :: pminus !< Lower evaluation values (npara).
    character(len = *), optional, intent(in) :: tmp_file !< Evaluation log path. Omit to skip logging.
    integer(i4), optional, intent(out) :: neval !< number of evaluations

    integer(i4) :: npara, j, iforcen, iinctyp, ne, nbad, u
    real(dp) :: ideri, iderlb, h, lb, ub, up, down
    logical, dimension(size(pbase)) :: imask
    real(dp), dimension(size(pbase)) :: x, pp, pm
    real(dp), dimension(nobj) :: f0
    real(dp), dimension(nobj, size(pbase)) :: fp, fm

    npara = size(pbase)

    ! optional arguments
    iforcen = sens_central
    if (present(forcen)) iforcen = forcen
    iinctyp = sens_inc_relative
    if (present(inctyp)) iinctyp = inctyp
    ideri = 0.01_dp
    if (present(derinc)) ideri = derinc
    iderlb = 0.0_dp
    if (present(derinclb)) iderlb = derinclb
    imask = .true.
    if (present(mask)) then
      if (size(mask) /= npara) call error_message('oat_jacobian: size(mask) /= size(pbase)')
      imask = mask
    end if

    ! checks
    if (nobj < 1_i4) call error_message('oat_jacobian: nobj must be at least 1')
    if (size(prange, 1) /= npara) call error_message('oat_jacobian: size(prange, 1) /= size(pbase)')
    if (size(prange, 2) /= 2) call error_message('oat_jacobian: size(prange, 2) /= 2')
    if ((iforcen /= sens_forward) .and. (iforcen /= sens_central)) then
      call error_message('oat_jacobian: forcen must be ', trim(num2str(sens_forward)), ' (forward, always_2) or ', &
                         trim(num2str(sens_central)), ' (central, always_3)')
    end if
    if ((iinctyp < sens_inc_relative) .or. (iinctyp > sens_inc_range)) then
      call error_message('oat_jacobian: inctyp must be 1 (relative), 2 (absolute) or 3 (range)')
    end if
    if (.not. (ideri > 0.0_dp)) call error_message('oat_jacobian: derinc must be greater than 0')
    if (.not. (iderlb >= 0.0_dp)) call error_message('oat_jacobian: derinclb must not be negative')
    do j = 1, npara
      if (.not. imask(j)) cycle
      if (.not. (prange(j, 2) > prange(j, 1))) then
        call error_message('oat_jacobian: parameter ', trim(num2str(j)), ': upper bound must be greater than lower bound')
      end if
      if (.not. ieee_is_finite(pbase(j))) then
        call error_message('oat_jacobian: parameter ', trim(num2str(j)), ': base value is not finite')
      end if
      if ((pbase(j) < prange(j, 1)) .or. (pbase(j) > prange(j, 2))) then
        call error_message('oat_jacobian: parameter ', trim(num2str(j)), ': base value outside of its range')
      end if
    end do

    if (present(tmp_file)) then
      open(newunit = u, file = trim(adjustl(tmp_file)), action = 'write', status = 'replace')
      write(u, *) '# settings :: OAT sensitivity'
      write(u, *) '# forcen (2: forward, 3: central)   inctyp (1: relative, 2: absolute, 3: range)   derinc   derinclb'
      write(u, *) iforcen, iinctyp, ideri, iderlb
      write(u, *) '# eval   parameter   direction (0: base, 1: up, -1: down)   parameter value   (f(k),k=1,nobj)'
      close(u)
    end if

    ! base run
    ne = 0_i4
    x = pbase
    call run(0_i4, 0_i4, f0)

    pp = pbase
    pm = pbase
    allocate(jac(nobj, npara))
    jac = 0.0_dp
    do j = 1, npara
      fp(:, j) = f0
      fm(:, j) = f0
    end do

    do j = 1, npara
      if (.not. imask(j)) cycle
      lb = prange(j, 1)
      ub = prange(j, 2)
      h = oat_increment(pbase(j), lb, ub, iinctyp, ideri, iderlb)
      up = ub - pbase(j)     ! room to the upper bound
      down = pbase(j) - lb   ! room to the lower bound

      ! endpoints are clamped to the bounds: pbase +- h can round to just outside the range
      if (iforcen == sens_forward) then
        if (h <= up) then
          pp(j) = min(pbase(j) + h, ub)
        else if (h <= down) then
          pm(j) = max(pbase(j) - h, lb)
        else if (up >= down) then
          pp(j) = ub
        else
          pm(j) = lb
        end if
      else
        pp(j) = min(pbase(j) + h, ub)
        pm(j) = max(pbase(j) - h, lb)
      end if

      if (pp(j) > pbase(j)) then
        x(j) = pp(j)
        call run(j, 1_i4, fp(:, j))
      end if
      if (pm(j) < pbase(j)) then
        x(j) = pm(j)
        call run(j, -1_i4, fm(:, j))
      end if
      x(j) = pbase(j)

      ! the endpoints can round back to the base value for a very small increment
      if (.not. (pp(j) > pm(j))) then
        call error_message('oat_jacobian: parameter ', trim(adjustl(num2str(j))), ': increment ', &
                           trim(adjustl(num2str(h, '(ES12.5)'))), ' is too small for the value ', &
                           trim(adjustl(num2str(pbase(j), '(ES12.5)'))), ' (no change in floating point); ', &
                           'use a larger derinc (or derinclb)')
      end if
      jac(:, j) = (fp(:, j) - fm(:, j)) / (pp(j) - pm(j))
    end do

    ! report non-finite derivatives
    nbad = 0_i4
    do j = 1, npara
      if (.not. imask(j)) cycle
      if (.not. all(ieee_is_finite(jac(:, j)))) nbad = nbad + 1_i4
    end do
    if (nbad > 0_i4) then
      call message('    oat_jacobian: non-finite derivatives (failed model runs) for ', trim(num2str(nbad)), ' parameter(s)')
    end if

    if (present(fbase)) then
      allocate(fbase(nobj))
      fbase = f0
    end if
    if (present(fplus)) then
      allocate(fplus(nobj, npara))
      fplus = fp
    end if
    if (present(fminus)) then
      allocate(fminus(nobj, npara))
      fminus = fm
    end if
    if (present(pplus)) then
      allocate(pplus(npara))
      pplus = pp
    end if
    if (present(pminus)) then
      allocate(pminus(npara))
      pminus = pm
    end if
    if (present(neval)) neval = ne

  contains

    !> \brief Evaluate all objectives at the current parameter set and optionally log the result.
    !> \private
    subroutine run(ipara, direction, f)
      integer(i4), intent(in) :: ipara !< Changed parameter index, or zero for the base run.
      integer(i4), intent(in) :: direction !< Zero for the base run, 1 for an increase, -1 for a decrease.
      real(dp), dimension(:), intent(out) :: f !< Evaluated objectives in objective order.
      integer(i4) :: uu
      real(dp) :: xval

      call objective%evaluate_multi(x, f)
      ne = ne + 1_i4
      if (present(tmp_file)) then
        xval = 0.0_dp
        if (ipara > 0_i4) xval = x(ipara)
        open(newunit = uu, file = trim(adjustl(tmp_file)), action = 'write', position = 'append', status = 'old')
        write(uu, *) ne, ipara, direction, xval, f
        close(uu)
      end if
    end subroutine run

  end subroutine oat_jacobian

  ! ------------------------------------------------------------------

  !> \brief Composite scaled sensitivity of each parameter
  !> \details \f$ css_j = \sqrt{ \frac{1}{m} \sum_k ( w_k J_{kj} s_j )^2 } \f$, see \ref mo_sensitivity.
  !! With a single objective this is the absolute scaled derivative \f$ |J_{1j} s_j| \f$.
  !! Non-finite derivatives give a non-finite value.
  !> \return real(dp), dimension(npara) :: composite scaled sensitivities
  !> \authors Mehmet Cüneyd Demirel
  !> \date Dec 2026
  function composite_sensitivity(jac, scale, weights) result(css)

    real(dp), dimension(:, :), intent(in) :: jac !< Jacobian (nobj, npara), e.g. from \ref oat_jacobian
    real(dp), dimension(:), optional, intent(in) :: scale !< parameter scaling (npara), e.g. |p| (default: 1)
    real(dp), dimension(:), optional, intent(in) :: weights !< objective weights (nobj), >= 0 (default: 1)
    real(dp), dimension(size(jac, 2)) :: css

    real(dp), dimension(size(jac, 1)) :: w
    real(dp), dimension(size(jac, 2)) :: s
    integer(i4) :: j, m

    w = 1.0_dp
    if (present(weights)) then
      if (size(weights) /= size(jac, 1)) call error_message('composite_sensitivity: size(weights) /= size(jac, 1)')
      if (any(weights < 0.0_dp)) call error_message('composite_sensitivity: weights must not be negative')
      w = weights
    end if
    s = 1.0_dp
    if (present(scale)) then
      if (size(scale) /= size(jac, 2)) call error_message('composite_sensitivity: size(scale) /= size(jac, 2)')
      s = scale
    end if
    m = count(w > 0.0_dp)
    if (m < 1_i4) call error_message('composite_sensitivity: at least one weight must be positive')

    do j = 1, size(jac, 2)
      css(j) = sqrt(sum((w * jac(:, j) * s(j))**2, mask = (w > 0.0_dp)) / real(m, dp))
    end do

  end function composite_sensitivity

  ! ------------------------------------------------------------------

  !> \brief Composite sensitivity as written by PEST in its sensitivity file (*.sen)
  !> \details \f$ s_j = \sqrt{ \sum_k ( w_k J_{kj} )^2 } / m \f$ with the number \f$ m \f$ of objectives
  !! with positive weight, see \ref mo_sensitivity. Unscaled; values are comparable with a PEST run
  !! that has the same objectives as observations. Non-finite derivatives give a non-finite value.
  !> \return real(dp), dimension(npara) :: composite sensitivities
  !> \authors Mehmet Cüneyd Demirel
  !> \date Dec 2026
  function composite_sensitivity_pest(jac, weights) result(sens)

    real(dp), dimension(:, :), intent(in) :: jac !< Jacobian (nobj, npara), e.g. from \ref oat_jacobian
    real(dp), dimension(:), optional, intent(in) :: weights !< objective weights (nobj), >= 0 (default: 1)
    real(dp), dimension(size(jac, 2)) :: sens

    real(dp), dimension(size(jac, 1)) :: w
    integer(i4) :: j, m

    w = 1.0_dp
    if (present(weights)) then
      if (size(weights) /= size(jac, 1)) call error_message('composite_sensitivity_pest: size(weights) /= size(jac, 1)')
      if (any(weights < 0.0_dp)) call error_message('composite_sensitivity_pest: weights must not be negative')
      w = weights
    end if
    m = count(w > 0.0_dp)
    if (m < 1_i4) call error_message('composite_sensitivity_pest: at least one weight must be positive')

    do j = 1, size(jac, 2)
      sens(j) = sqrt(sum((w * jac(:, j))**2, mask = (w > 0.0_dp))) / real(m, dp)
    end do

  end function composite_sensitivity_pest

  ! ------------------------------------------------------------------

  !> \brief Rank of parameters by sensitivity
  !> \details Rank 1 is the largest value. Parameters that are not in the mask or have a non-finite
  !! value get rank 0. Equal values keep the parameter order.
  !> \return integer(i4), dimension(npara) :: rank
  !> \authors Mehmet Cüneyd Demirel
  !> \date Dec 2026
  function sensitivity_rank(sens, mask) result(rank)

    real(dp), dimension(:), intent(in) :: sens !< sensitivity of each parameter (npara)
    logical, dimension(:), optional, intent(in) :: mask !< parameters to rank (npara) (default: all .true.)
    integer(i4), dimension(size(sens)) :: rank

    logical, dimension(size(sens)) :: ok
    integer(i4) :: i, j

    ok = ieee_is_finite(sens)
    if (present(mask)) then
      if (size(mask) /= size(sens)) call error_message('sensitivity_rank: size(mask) /= size(sens)')
      ok = ok .and. mask
    end if

    rank = 0_i4
    do i = 1, size(sens)
      if (.not. ok(i)) cycle
      rank(i) = 1_i4
      do j = 1, size(sens)
        if (.not. ok(j)) cycle
        if (sens(j) > sens(i)) then
          rank(i) = rank(i) + 1_i4
        else if ((sens(j) == sens(i)) .and. (j < i)) then
          rank(i) = rank(i) + 1_i4
        end if
      end do
    end do

  end function sensitivity_rank

end module mo_sensitivity
