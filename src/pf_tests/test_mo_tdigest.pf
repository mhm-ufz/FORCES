module test_mo_tdigest
  use funit
  use mo_kind, only: i4, dp
  use mo_tdigest, only: tdigest_t
  use ieee_arithmetic, only: ieee_is_nan
  implicit none

contains

  @test
  subroutine test_empty_and_prepare()
    type(tdigest_t) :: digest

    @assertEqual(digest%size(), 0.0_dp)
    @assertTrue(ieee_is_nan(digest%min()))
    @assertTrue(ieee_is_nan(digest%max()))
    @assertTrue(ieee_is_nan(digest%cdf(0.0_dp)))
    @assertTrue(ieee_is_nan(digest%quantile(0.5_dp)))
    call digest%add(-2.0_dp, 0.5_dp)
    @assertFalse(digest%queries_prepared())
    call digest%prepare_queries()
    call digest%prepare_queries()
    @assertTrue(digest%queries_prepared())
    @assertEqual(digest%size(), 0.5_dp)
    @assertEqual(digest%min(), -2.0_dp)
    @assertEqual(digest%max(), -2.0_dp)
    @assertEqual(digest%cdf(-2.0_dp), 0.5_dp)
    @assertEqual(digest%quantile(0.5_dp), -2.0_dp)
    call digest%add(0.0_dp)
    @assertFalse(digest%queries_prepared())
    call digest%init()
    @assertEqual(digest%size(), 0.0_dp)
  end subroutine test_empty_and_prepare

  @test
  subroutine test_fractional_merge_and_ties()
    type(tdigest_t) :: digest, source
    real(dp) :: before, after
    integer(i4) :: i

    do i = 1_i4, 40_i4
      call source%add(0.0_dp, 0.125_dp)
    end do
    call source%add(1.0_dp, 0.25_dp)
    call digest%add(0.0_dp, 0.5_dp)
    call digest%add(2.0_dp, 0.75_dp)
    call digest%merge(source)
    @assertEqual(source%size(), 5.25_dp)
    @assertFalse(source%queries_prepared())
    @assertEqual(digest%size(), 6.5_dp)
    call digest%prepare_queries()
    @assertEqual(digest%cdf(0.0_dp), 2.75_dp/6.5_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%cdf(2.0_dp), 1.0_dp-0.375_dp/6.5_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%quantile(0.7_dp), 0.0_dp)
    @assertEqual(digest%quantile(0.9_dp), 2.0_dp)
    call source%prepare_queries()
    @assertEqual(source%cdf(0.0_dp), 2.5_dp/5.25_dp, tolerance=1.0e-14_dp)

    call digest%init()
    call digest%update([-2.0_dp, 0.0_dp, 0.0_dp, 4.0_dp], 0.5_dp)
    call digest%prepare_queries()
    @assertEqual(digest%cdf(0.0_dp), 0.5_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%quantile(0.25_dp), -2.0_dp)
    @assertEqual(digest%quantile(0.75_dp), 4.0_dp)
    before = -0.7_dp
    after = digest%quantile(digest%cdf(before))
    @assertEqual(after, before, tolerance=1.0e-14_dp)
  end subroutine test_fractional_merge_and_ties

  @test
  subroutine test_update_with_sample_weights()
    type(tdigest_t) :: digest
    real(dp), parameter :: weights(6) = [0.5_dp, -1.0_dp, 2.25_dp, -1.0_dp, 1.25_dp, -1.0_dp]

    call digest%update(values=[0.0_dp, 1.0_dp, 2.0_dp], weights=weights(1::2))
    @assertEqual(digest%size(), 4.0_dp)
    call digest%prepare_queries()
    @assertEqual(digest%cdf(0.0_dp), 0.0625_dp)
    @assertEqual(digest%cdf(1.0_dp), 0.40625_dp)
    @assertEqual(digest%cdf(2.0_dp), 0.84375_dp)
    @assertEqual(digest%quantile(0.40625_dp), 1.0_dp)
  end subroutine test_update_with_sample_weights

  @test
  subroutine test_shared_read_only_batches()
    integer(i4), parameter :: chunks = 16_i4, block_length = 35_i4, n = chunks*block_length
    real(dp), parameter :: points(7) = [1.0_dp, 0.0_dp, 2.0_dp, -1.0_dp, 3.0_dp, 1.5_dp, 1.0_dp]
    type(tdigest_t) :: digest
    real(dp) :: queries(n), serial(n), parallel(n), strided(2*n), quantiles(n)
    integer(i4) :: i, chunk, first, last

    call digest%add(0.0_dp, 2.0_dp)
    call digest%add(1.0_dp, 4.0_dp)
    call digest%add(2.0_dp, 4.0_dp)
    call digest%prepare_queries()
    do i = 1_i4, n
      queries(i) = points(mod(i-1_i4,size(points))+1_i4)
    end do
    call digest%cdf_batch(queries, serial)
    !$omp parallel do default(none) shared(digest, queries, parallel) private(first,last) schedule(static)
    do chunk = 1_i4, chunks
      first = (chunk-1_i4)*block_length + 1_i4
      last = chunk*block_length
      call digest%cdf_batch(queries(first:last), parallel(first:last))
    end do
    !$omp end parallel do
    strided = -1.0_dp
    call digest%cdf_batch(queries, strided(1::2))
    call digest%quantile_batch(serial, quantiles)
    @assertTrue(all(serial == parallel))
    @assertTrue(all(serial == strided(1::2)))
    @assertTrue(all(strided(2::2) == -1.0_dp))
    do i = 1_i4, n
      @assertEqual(serial(i), digest%cdf(queries(i)))
      @assertEqual(quantiles(i), digest%quantile(serial(i)))
    end do
    @assertEqual(serial(:5), [0.4_dp, 0.1_dp, 0.8_dp, 0.0_dp, 1.0_dp], tolerance=1.0e-14_dp)
    @assertEqual(digest%size(), 10.0_dp)
  end subroutine test_shared_read_only_batches

  @test
  subroutine test_against_empirical_ranks()
    integer(i4), parameter :: n = 4096_i4
    real(dp), parameter :: pi = acos(-1.0_dp)
    real(dp), parameter :: probabilities(7) = [0.001_dp, 0.01_dp, 0.1_dp, 0.5_dp, 0.9_dp, 0.99_dp, 0.999_dp]
    type(tdigest_t) :: digest
    real(dp) :: ordered(n), inputs(n), quantiles(7), q, rank, last_cdf, cdf
    integer(i4) :: fixture, i

    do fixture = 1_i4, 3_i4
      do i = 1_i4, n
        q = real(i,dp)/real(n+1_i4,dp)
        select case (fixture)
        case (1)
          ordered(i) = 10.0_dp*q-5.0_dp
        case (2)
          ordered(i) = q**5
        case (3)
          ordered(i) = tan(pi*(q-0.5_dp))
        end select
      end do
      do i = 1_i4, n
        inputs(i) = ordered(mod((i-1_i4)*37_i4,n)+1_i4)
      end do
      call digest%init()
      call digest%update(inputs, 0.3_dp)
      call digest%prepare_queries()
      call digest%quantile_batch(probabilities, quantiles)
      last_cdf = 0.0_dp
      do i = 1_i4, n, 17_i4
        cdf = digest%cdf(ordered(i))
        rank = (real(i,dp)-0.5_dp)/real(n,dp)
        @assertTrue(cdf >= last_cdf)
        @assertEqual(cdf, rank, tolerance=0.015_dp)
        last_cdf = cdf
      end do
      do i = 1_i4, size(probabilities)
        rank = real(count(ordered <= quantiles(i)),dp)/real(n,dp)
        @assertEqual(rank, probabilities(i), tolerance=0.015_dp)
      end do
    end do
  end subroutine test_against_empirical_ranks

  @test
  subroutine test_large_real_weights_and_range()
    type(tdigest_t) :: digest
    real(dp), parameter :: limit = huge(0.0_dp), weight = 2.0_dp**54

    call digest%update([-limit, 0.0_dp, limit], weight)
    call digest%prepare_queries()
    @assertEqual(digest%size(), 3.0_dp*weight)
    @assertEqual(digest%cdf(-limit), 1.0_dp/6.0_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%cdf(0.0_dp), 0.5_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%quantile(0.25_dp), -limit)
    @assertEqual(digest%quantile(0.75_dp), limit)
  end subroutine test_large_real_weights_and_range

  @test
  subroutine test_flat_slopes()
    type(tdigest_t) :: digest
    integer(i4) :: i

    do i = 1_i4, 1000000_i4
      call digest%add(merge(0.0_dp, 1.0_dp, mod(i-1_i4,5_i4) < 2_i4))
    end do
    call digest%prepare_queries()
    @assertEqual(digest%cdf(0.0_dp), 0.2_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%cdf(0.5_dp), 0.4_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%cdf(1.0_dp), 0.7_dp, tolerance=1.0e-14_dp)
    @assertEqual(digest%quantile(0.3_dp), 0.0_dp)
    @assertEqual(digest%quantile(0.41_dp), 1.0_dp)
  end subroutine test_flat_slopes

  @test
  subroutine test_reach_cascade()
    integer(i4), parameter :: reaches = 250_i4
    type(tdigest_t) :: digests(reaches)
    integer(i4) :: id, sample
    real(dp) :: flat(reaches), upstream(reaches), weight, slope

    flat = 0.0_dp
    upstream = 0.0_dp
    do id = 1_i4, reaches
      do sample = 1_i4, 40_i4
        weight = real(1_i4+mod(sample+id,3_i4),dp)*0.25_dp
        slope = 0.0_dp
        if (mod(7_i4*id+11_i4*sample,25_i4) >= 10_i4) slope = real(1_i4+mod(sample*id,97_i4),dp)
        if (slope == 0.0_dp) flat(id) = flat(id) + weight
        upstream(id) = upstream(id) + weight
        call digests(id)%add(slope, weight)
      end do
    end do
    do id = 2_i4, reaches
      call digests(id)%merge(digests(id-1_i4))
      flat(id) = flat(id) + flat(id-1_i4)
      upstream(id) = upstream(id) + upstream(id-1_i4)
    end do
    do id = 1_i4, reaches
      call digests(id)%prepare_queries()
      @assertEqual(digests(id)%size(), upstream(id))
      @assertEqual(digests(id)%cdf(0.0_dp), 0.5_dp*flat(id)/upstream(id), tolerance=1.0e-14_dp)
    end do
  end subroutine test_reach_cascade
end module test_mo_tdigest
