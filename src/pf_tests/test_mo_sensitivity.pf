module test_mo_sensitivity

  use funit
  use mo_kind, only: i4, dp
  use mo_sensitivity, only: oat_jacobian, oat_increment, composite_sensitivity, composite_sensitivity_pest, sensitivity_rank, &
                            sens_forward, sens_central, sens_inc_relative, sens_inc_absolute, sens_inc_range
  use mo_optimizee, only: multi_function_optimizee

  implicit none

  integer :: n_calls = 0 !< evaluation counter

contains

  ! linear objectives: exact derivatives (2, 3, 0) and (1, -1, 0.5)
  subroutine linear(x, f)
    real(dp), dimension(:), intent(in)  :: x
    real(dp), dimension(:), intent(out) :: f
    n_calls = n_calls + 1
    f(1) = 2.0_dp * x(1) + 3.0_dp * x(2)
    f(2) = x(1) - x(2) + 0.5_dp * x(3)
  end subroutine linear

  ! quadratic objective: derivative 2x
  subroutine quadratic(x, f)
    real(dp), dimension(:), intent(in)  :: x
    real(dp), dimension(:), intent(out) :: f
    n_calls = n_calls + 1
    f(1) = x(1)**2
  end subroutine quadratic

  ! fails (NaN) for x(2) > 1.5
  subroutine linear_nan(x, f)
    use, intrinsic :: ieee_arithmetic, only : ieee_value, ieee_quiet_nan
    real(dp), dimension(:), intent(in)  :: x
    real(dp), dimension(:), intent(out) :: f
    call linear(x, f)
    if (x(2) > 1.5_dp) f = ieee_value(1.0_dp, ieee_quiet_nan)
  end subroutine linear_nan

  @test
  subroutine test_sensitivity_increment()
    ! relative
    @assertEqual(0.02_dp, oat_increment(2.0_dp, 0.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.0_dp), tolerance=1.0e-14_dp)
    @assertEqual(0.02_dp, oat_increment(-2.0_dp, -5.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.0_dp), tolerance=1.0e-14_dp)
    ! relative with lower bound of the increment
    @assertEqual(0.05_dp, oat_increment(2.0_dp, 0.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.05_dp), tolerance=1.0e-14_dp)
    ! relative for value 0: range increment
    @assertEqual(0.1_dp, oat_increment(0.0_dp, 0.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.0_dp), tolerance=1.0e-14_dp)
    ! absolute and range
    @assertEqual(0.3_dp, oat_increment(2.0_dp, 0.0_dp, 10.0_dp, sens_inc_absolute, 0.3_dp, 0.0_dp), tolerance=1.0e-14_dp)
    @assertEqual(0.5_dp, oat_increment(2.0_dp, 1.0_dp, 6.0_dp, sens_inc_range, 0.1_dp, 0.0_dp), tolerance=1.0e-14_dp)
    ! never larger than the range
    @assertEqual(1.0_dp, oat_increment(2.0_dp, 1.5_dp, 2.5_dp, sens_inc_absolute, 3.0_dp, 0.0_dp), tolerance=1.0e-14_dp)
  end subroutine test_sensitivity_increment

  @test
  subroutine test_sensitivity_linear()
    type(multi_function_optimizee) :: obj
    real(dp), dimension(3) :: pbase
    real(dp), dimension(3, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    integer(i4) :: ne
    real(dp), parameter :: t = 1.0e-8_dp

    obj%func_pointer => linear
    pbase = [1.0_dp, 2.0_dp, -1.0_dp]
    prange(:, 1) = [-10.0_dp, -10.0_dp, -10.0_dp]
    prange(:, 2) = [10.0_dp, 10.0_dp, 10.0_dp]

    ! central differences: 1 + 2*3 evaluations
    n_calls = 0
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central, neval=ne)
    @assertEqual(7, ne)
    @assertEqual(7, n_calls)
    @assertEqual([2.0_dp, 3.0_dp, 0.0_dp], jac(1, :), tolerance=t)
    @assertEqual([1.0_dp, -1.0_dp, 0.5_dp], jac(2, :), tolerance=t)

    ! forward differences: 1 + 3 evaluations
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_forward, neval=ne)
    @assertEqual(4, ne)
    @assertEqual([2.0_dp, 3.0_dp, 0.0_dp], jac(1, :), tolerance=t)
    @assertEqual([1.0_dp, -1.0_dp, 0.5_dp], jac(2, :), tolerance=t)

    ! absolute and range increments
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, inctyp=sens_inc_absolute, derinc=0.5_dp)
    @assertEqual([1.0_dp, -1.0_dp, 0.5_dp], jac(2, :), tolerance=t)
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, inctyp=sens_inc_range, derinc=0.05_dp)
    @assertEqual([2.0_dp, 3.0_dp, 0.0_dp], jac(1, :), tolerance=t)
  end subroutine test_sensitivity_linear

  @test
  subroutine test_sensitivity_quadratic()
    type(multi_function_optimizee) :: obj
    real(dp), dimension(1) :: pbase
    real(dp), dimension(1, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac, fplus, fminus
    real(dp), dimension(:), allocatable :: fbase, pplus, pminus

    obj%func_pointer => quadratic
    pbase = [3.0_dp]
    prange(1, :) = [0.0_dp, 10.0_dp]

    ! central differences are exact for a quadratic: 2x
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_central, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      fbase=fbase, fplus=fplus, fminus=fminus, pplus=pplus, pminus=pminus)
    @assertEqual(6.0_dp, jac(1, 1), tolerance=1.0e-10_dp)
    @assertEqual(9.0_dp, fbase(1), tolerance=1.0e-12_dp)
    @assertEqual(3.1_dp, pplus(1), tolerance=1.0e-12_dp)
    @assertEqual(2.9_dp, pminus(1), tolerance=1.0e-12_dp)
    @assertEqual(3.1_dp**2, fplus(1, 1), tolerance=1.0e-12_dp)
    @assertEqual(2.9_dp**2, fminus(1, 1), tolerance=1.0e-12_dp)

    ! forward differences: 2x + h
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=0.1_dp)
    @assertEqual(6.1_dp, jac(1, 1), tolerance=1.0e-10_dp)
  end subroutine test_sensitivity_quadratic

  @test
  subroutine test_sensitivity_bounds()
    type(multi_function_optimizee) :: obj
    real(dp), dimension(1) :: pbase
    real(dp), dimension(1, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    real(dp), dimension(:), allocatable :: pplus, pminus
    integer(i4) :: ne

    obj%func_pointer => quadratic
    prange(1, :) = [0.0_dp, 3.0_dp]

    ! forward at the upper bound: backward difference 2x - h
    pbase = [3.0_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      pplus=pplus, pminus=pminus, neval=ne)
    @assertEqual(5.9_dp, jac(1, 1), tolerance=1.0e-10_dp)
    @assertEqual(3.0_dp, pplus(1), tolerance=1.0e-12_dp)
    @assertEqual(2.9_dp, pminus(1), tolerance=1.0e-12_dp)
    @assertEqual(2, ne)

    ! central at the upper bound: one-sided, base run reused (1 + 1 evaluations)
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_central, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      pplus=pplus, pminus=pminus, neval=ne)
    @assertEqual(5.9_dp, jac(1, 1), tolerance=1.0e-10_dp)
    @assertEqual(2, ne)

    ! central near the lower bound: cut at the bound, (f(p+h) - f(0)) / (p + h)
    pbase = [0.05_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_central, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      pplus=pplus, pminus=pminus)
    @assertEqual(0.0_dp, pminus(1), tolerance=1.0e-12_dp)
    @assertEqual(0.15_dp, pplus(1), tolerance=1.0e-12_dp)
    @assertEqual(0.15_dp, jac(1, 1), tolerance=1.0e-10_dp)

    ! forward: pbase + h would round to just above the upper bound; the endpoint is clamped
    pbase = [-1.0_dp]
    prange(1, :) = [-1.0_dp, 0.1_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=1.1_dp, &
                      pplus=pplus, pminus=pminus)
    @assertTrue(pplus(1) <= 0.1_dp)
    @assertEqual(-1.0_dp, pminus(1), tolerance=0.0_dp)
    prange(1, :) = [0.0_dp, 3.0_dp]

    ! forward, increment larger than both sides: farther bound
    pbase = [1.0_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=2.5_dp, &
                      pplus=pplus, pminus=pminus)
    @assertEqual(3.0_dp, pplus(1), tolerance=1.0e-12_dp)
    @assertEqual(1.0_dp, pminus(1), tolerance=1.0e-12_dp)
    @assertEqual(4.0_dp, jac(1, 1), tolerance=1.0e-10_dp)
  end subroutine test_sensitivity_bounds

  @test
  subroutine test_sensitivity_mask()
    type(multi_function_optimizee) :: obj
    real(dp), dimension(3) :: pbase
    real(dp), dimension(3, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    real(dp), dimension(:), allocatable :: pplus
    integer(i4) :: ne

    obj%func_pointer => linear
    pbase = [1.0_dp, 2.0_dp, -1.0_dp]
    prange(:, 1) = -10.0_dp
    prange(:, 2) = 10.0_dp
    ! the masked-out parameter may even have an invalid range
    prange(2, :) = [5.0_dp, 5.0_dp]

    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central, mask=[.true., .false., .true.], &
                      pplus=pplus, neval=ne)
    @assertEqual(5, ne)
    @assertEqual(0.0_dp, jac(1, 2), tolerance=0.0_dp)
    @assertEqual(0.0_dp, jac(2, 2), tolerance=0.0_dp)
    @assertEqual(2.0_dp, pplus(2), tolerance=0.0_dp)
    @assertEqual([2.0_dp, 1.0_dp], jac(:, 1), tolerance=1.0e-8_dp)
  end subroutine test_sensitivity_mask

  @test
  subroutine test_sensitivity_nan()
    use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
    type(multi_function_optimizee) :: obj
    real(dp), dimension(3) :: pbase
    real(dp), dimension(3, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    integer, dimension(3) :: rank

    obj%func_pointer => linear_nan
    pbase = [1.0_dp, 1.5_dp, -1.0_dp]
    prange(:, 1) = -10.0_dp
    prange(:, 2) = 10.0_dp

    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central)
    @assertTrue(all(ieee_is_finite(jac(:, 1))))
    @assertFalse(all(ieee_is_finite(jac(:, 2))))
    @assertTrue(all(ieee_is_finite(jac(:, 3))))
    rank = sensitivity_rank(composite_sensitivity(jac))
    @assertEqual([1, 0, 2], rank)
  end subroutine test_sensitivity_nan

  @test
  subroutine test_sensitivity_composite()
    real(dp), dimension(2, 3) :: jac
    real(dp), dimension(3) :: css
    integer, dimension(3) :: rank

    jac(1, :) = [2.0_dp, 3.0_dp, 0.0_dp]
    jac(2, :) = [1.0_dp, -1.0_dp, 0.5_dp]

    ! css = sqrt(mean(J**2))
    css = composite_sensitivity(jac)
    @assertEqual([sqrt(2.5_dp), sqrt(5.0_dp), sqrt(0.125_dp)], css, tolerance=1.0e-12_dp)
    ! scaled by parameter values
    css = composite_sensitivity(jac, scale=[1.0_dp, 2.0_dp, 4.0_dp])
    @assertEqual([sqrt(2.5_dp), 2.0_dp * sqrt(5.0_dp), 4.0_dp * sqrt(0.125_dp)], css, tolerance=1.0e-12_dp)
    ! weights: objective with weight 0 does not count
    css = composite_sensitivity(jac, weights=[0.0_dp, 1.0_dp])
    @assertEqual([1.0_dp, 1.0_dp, 0.5_dp], css, tolerance=1.0e-12_dp)

    ! PEST *.sen: sqrt(sum(J**2)) / m, unscaled
    css = composite_sensitivity_pest(jac)
    @assertEqual([sqrt(5.0_dp) / 2.0_dp, sqrt(10.0_dp) / 2.0_dp, 0.25_dp], css, tolerance=1.0e-12_dp)
    css = composite_sensitivity_pest(jac, weights=[2.0_dp, 0.0_dp])
    @assertEqual([4.0_dp, 6.0_dp, 0.0_dp], css, tolerance=1.0e-12_dp)

    ! ranks: 1 = most sensitive, ties keep the order, masked parameters 0
    rank = sensitivity_rank([1.0_dp, 3.0_dp, 2.0_dp])
    @assertEqual([3, 1, 2], rank)
    rank = sensitivity_rank([1.0_dp, 1.0_dp, 2.0_dp])
    @assertEqual([2, 3, 1], rank)
    rank = sensitivity_rank([1.0_dp, 3.0_dp, 2.0_dp], mask=[.true., .false., .true.])
    @assertEqual([2, 0, 1], rank)
  end subroutine test_sensitivity_composite

end module test_mo_sensitivity
