!> \file mo_errormeasures.f90
!> \copybrief mo_errormeasures

!> \brief Calculation of error measures.
!> \details This module contains routines for the masked calculation of
!! error measures like MSE, RMSE, BIAS, SSE, NSE, ...
!> \note all except variance and standard deviation are population and not sample moments,
!!       i.e. they are normally divided by n and not (n-1)
!> \authors Mathias Zink
!> \date Aug 2012
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_statistics
MODULE mo_errormeasures
  use mo_forces_message, only: error_message

  USE mo_kind, ONLY : i4, sp, dp

  IMPLICIT NONE

  PUBLIC :: BIAS                         ! bias
  PUBLIC :: KGE                          ! Kling-Gupta efficiency measure
  PUBLIC :: KGEnocorr                    ! KGE without correlation
  PUBLIC :: KGEprime                     ! modified (prime) KGE with CV-based variability ratio
  PUBLIC :: KGEnp                        ! non-parametric KGE
  PUBLIC :: KGEweighted                  ! weighted/scaled KGE with adjustable component weights
  PUBLIC :: JDKGE                        ! Joint Divergence KGE (KGE' + Jensen-Shannon Divergence on log-flows)
  PUBLIC :: JDKGEweighted                ! weighted/scaled JDKGE with adjustable component weights
  PUBLIC :: LNNSE                        ! Logarithmic Nash Sutcliffe efficiency
  PUBLIC :: MAE                          ! Mean of absolute errors
  PUBLIC :: MSE                          ! Mean of squared errors
  PUBLIC :: NSE                          ! Nash Sutcliffe efficiency
  PUBLIC :: SSE                          ! Sum of squared errors
  PUBLIC :: SAE                          ! Sum of absolute errors
  PUBLIC :: RMSE                         ! Root mean squared error
  PUBLIC :: WNSE                         ! weighted NSE
  PUBLIC :: SPAEF                        ! Spatial Efficiency metric
  PUBLIC :: CA                           ! Classification Accuracy metric

  ! ------------------------------------------------------------------

  !>      \brief Calculates bias.

  !>      \details  Calculates the bias
  !!
  !!      \f[BIAS = \bar y - \bar x\f]
  !!
  !!      Where \f$ \bar y \f$ and \f$ \bar x \f$ are means of the data points.
  !!
  !!      If an optinal mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!      \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!      \b Example
  !!
  !!      \code{.f90}
  !!         vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!         vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!         m   = BIAS(vec1, vec2, mask=(vec >= 0.))
  !!         --> m = 0.0
  !!      \endcode
  !!
  !!     See also example in test directory.


  !>      \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>      \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!         If present, only those locations in vec corresponding to the true values in mask are used.

  !>      \returns    "real(sp/dp) :: BIAS"                     Bias.

  !>     \note
  !!     Input values must be floating points.

  !>      \authors Matthias Zink
  !>      \date Sept 2012
  INTERFACE BIAS
    MODULE PROCEDURE BIAS_sp_1d, BIAS_dp_1d, BIAS_sp_2d, BIAS_dp_2d, BIAS_sp_3d, BIAS_dp_3d
  END INTERFACE BIAS

  ! ------------------------------------------------------------------

  !>        \brief Kling-Gupta-Efficiency measure.

  !>        \details
  !!        The Kling-Gupta model efficiency coefficient \f$ KGE \f$ is
  !!            \f[ KGE = 1 - \sqrt{( (1-r)^2 + (1-\alpha)^2 + (1-\beta)^2 )} \f]
  !!        where \n
  !!            \f$ r \f$      = Pearson product-moment correlation coefficient \n
  !!            \f$ \alpha \f$ = ratio of simulated mean to observed mean  \n
  !!            \f$ \beta  \f$ = ratio of simulated standard deviation to
  !!                             observed standard deviation \n
  !!        This three measures are calculated between two arrays (1d, 2d, or 3d).
  !!        Usually, one is an observation and the second is a modelled variable.\n
  !!
  !!        The higher the KGE the better the observation and simulation are matching.
  !!        The upper limit of KGE is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        KGE you have to use the objective function
  !!            \f[ obj\_value = 1.0 - KGE \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        kge = kge(x,y,mask=mask)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !>        1. Gupta, Hoshin V., et al.
  !!           _"Decomposition of the mean squared error and NSE performance criteria:
  !!           Implications for improving hydrological modelling"_.
  !!           Journal of Hydrology 377.1 (2009): 80-91.
  !!
  !>        \param[in]  "real(sp/dp)   :: x, y"           1D/2D/3D-array with input numbers
  !>        \param[in]  "logical, optional     :: mask"   1D/2D/3D-array of logical values with size(x/y).
  !>        \retval     "real(sp/dp) ::kge"               Kling-Gupta-Efficiency (value less equal 1.0)

  !>       \note Input values must be floating points. \n

  !>        \author Rohini Kumar
  !>        \date August 2014

  !>        \author R. Kumar, J. Mai, & O. Rakovec
  !>        \date Sep. 2014
  !!          - remove double packing of input data (bug)
  !!          - KGE instead of 1.0-KGE
  !!          - 1d, 2d, 3d, version in sp and dp

  INTERFACE KGE
    MODULE PROCEDURE KGE_dp_1d, KGE_dp_2d, KGE_dp_3d, KGE_sp_1d, KGE_sp_2d, KGE_sp_3d
  END INTERFACE KGE

  ! ------------------------------------------------------------------

  !>        \brief Kling-Gupta-Efficiency measure without correlation

  !>        \details The modified Kling-Gupta model efficiency coefficient \f$ KGEnocorr \f$ is
  !!            \f[ KGEnocorr = 1 - \sqrt{( (1-\alpha)^2 + (1-\beta)^2 )} \f]
  !!        where \n
  !!            \f$ \alpha \f$ = ratio of simulated mean to observed mean  \n
  !!            \f$ \beta  \f$ = ratio of simulated standard deviation to
  !!                             observed standard deviation \n
  !!        This two measures are calculated between two arrays (1d, 2d, or 3d).
  !!        Usually, one is an observation and the second is a modelled variable.\n
  !!
  !!        The higher the KGEnocorr the better the observation and simulation are matching.
  !!        The upper limit of KGEnocorr is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        KGEnocorr you have to use the objective function
  !!            \f[ obj\_value = 1.0 - KGEnocorr \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        kgenocorr = kgenocorr(x,y,mask=mask)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !!        1. Gupta, Hoshin V., et al.
  !!           _"Decomposition of the mean squared error and NSE performance criteria:
  !!           Implications for improving hydrological modelling"_.
  !!           Journal of Hydrology 377.1 (2009): 80-91.
  !!
  !>        \param[in]  "real(sp/dp)   :: x, y"           1D/2D/3D-array with input numbers
  !>        \param[in]  "logical, optional     :: mask"   1D/2D/3D-array of logical values with size(x/y).
  !>        \retval     "real(sp/dp) :: kgenocorr"        Kling-Gupta-Efficiency without correlation (value less equal 1.0)

  !>       \note Input values must be floating points. \n

  !>        \author Rohini Kumar
  !>        \date Aug 2014

  !>        \author M. Schroen
  !>        \date Jul 2017
  !!          - add KGEnocorr

  !>        \author R. Kumar, J. Mai, & O. Rakovec
  !>        \date Sep 2014
  !!          - remove double packing of input data (bug)
  !!          - KGE instead of 1.0-KGE
  !!          - 1d, 2d, 3d, version in sp and dp

  INTERFACE KGEnocorr
    MODULE PROCEDURE KGEnocorr_dp_1d, KGEnocorr_dp_2d, KGEnocorr_dp_3d, KGEnocorr_sp_1d, KGEnocorr_sp_2d, KGEnocorr_sp_3d
  END INTERFACE KGEnocorr

  ! ------------------------------------------------------------------

  !>        \brief Modified (prime) Kling-Gupta-Efficiency measure.

  !>        \details
  !!        The modified Kling-Gupta model efficiency coefficient \f$ KGEprime \f$ is
  !!            \f[ KGEprime = 1 - \sqrt{( (1-r)^2 + (1-\gamma)^2 + (1-\beta)^2 )} \f]
  !!        where \n
  !!            \f$ r \f$      = Pearson product-moment correlation coefficient \n
  !!            \f$ \beta  \f$ = ratio of simulated mean to observed mean \n
  !!            \f$ \gamma \f$ = ratio of simulated coefficient of variation to
  !!                             observed coefficient of variation \n
  !!        This three measures are calculated between two arrays (1d, 2d, or 3d).
  !!        Usually, one is an observation and the second is a modelled variable.\n
  !!
  !!        Unlike the original KGE (Gupta et al., 2009), which uses the ratio of the
  !!        raw standard deviations for its variability term, KGEprime uses the ratio
  !!        of the coefficients of variation (\f$ CV = \sigma / \mu \f$). This removes a
  !!        cross-correlation between the variability and bias terms of the original KGE.\n
  !!
  !!        The higher the KGEprime the better the observation and simulation are matching.
  !!        The upper limit of KGEprime is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        KGEprime you have to use the objective function
  !!            \f[ obj\_value = 1.0 - KGEprime \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        kgeprime = kgeprime(x,y,mask=mask)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !>        1. Kling, H., Fuchs, M., & Paulin, M.
  !!           _"Runoff conditions in the upper Danube basin under an ensemble of climate change scenarios"_.
  !!           Journal of Hydrology 424-425 (2012): 264-277.
  !!
  !>        \param[in]  "real(sp/dp)   :: x, y"           1D/2D/3D-array with input numbers
  !>        \param[in]  "logical, optional     :: mask"   1D/2D/3D-array of logical values with size(x/y).
  !>        \retval     "real(sp/dp) :: kgeprime"         modified Kling-Gupta-Efficiency (value less equal 1.0)

  !>       \note Input values must be floating points. \n

  !>        \author Ehsan Modiri
  !>        \date August 2026

  INTERFACE KGEprime
    MODULE PROCEDURE KGEprime_dp_1d, KGEprime_dp_2d, KGEprime_dp_3d, KGEprime_sp_1d, KGEprime_sp_2d, KGEprime_sp_3d
  END INTERFACE KGEprime

  ! ------------------------------------------------------------------

  !>        \brief Non-parametric Kling-Gupta-Efficiency measure.

  !>        \details
  !!        The non-parametric Kling-Gupta model efficiency coefficient \f$ KGEnp \f$ is
  !!            \f[ KGEnp = 1 - \sqrt{( (1-r_s)^2 + (1-\alpha_{np})^2 + (1-\beta)^2 )} \f]
  !!        where \n
  !!            \f$ r_s \f$        = Spearman rank-order correlation coefficient \n
  !!            \f$ \beta  \f$     = ratio of simulated mean to observed mean \n
  !!            \f$ \alpha_{np} \f$ = a non-parametric measure of the flow variability, based on
  !!                                  the (normalized) match of the ascending-sorted (flow-duration-curve)
  !!                                  observed and simulated series:
  !!            \f[ \alpha_{np} = 1 - \frac{1}{2} \sum_{i=1}^{n} \left| \frac{y_i}{n \bar y} - \frac{x_i}{n \bar x} \right| \f]
  !!            with \f$ x_i, y_i \f$ the observed/simulated values sorted in ascending order. \n
  !!        Unlike the original KGE, KGEnp replaces the Pearson correlation and the
  !!        parametric (Gaussian) variability measure by rank-based/non-parametric
  !!        counterparts, making it less sensitive to outliers and distributional assumptions.\n
  !!
  !!        The higher the KGEnp the better the observation and simulation are matching.
  !!        The upper limit of KGEnp is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        KGEnp you have to use the objective function
  !!            \f[ obj\_value = 1.0 - KGEnp \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        kgenp = kgenp(x,y,mask=mask)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !>        1. Pool, S., Vis, M., & Seibert, J.
  !!           _"Evaluating model performance: towards a non-parametric variant of the Kling-Gupta efficiency"_.
  !!           Hydrological Sciences Journal 63.13-14 (2018): 1941-1953.
  !!
  !>        \param[in]  "real(sp/dp)   :: x, y"           1D/2D/3D-array with input numbers
  !>        \param[in]  "logical, optional     :: mask"   1D/2D/3D-array of logical values with size(x/y).
  !>        \retval     "real(sp/dp) :: kgenp"            non-parametric Kling-Gupta-Efficiency (value less equal 1.0)

  !>       \note Input values must be floating points. Ties in the rank correlation are
  !!       handled via averaged (midrank) ranks, as required for Spearman's rho. \n

  !>        \author Ehsan Modiri
  !>        \date August 2026

  INTERFACE KGEnp
    MODULE PROCEDURE KGEnp_dp_1d, KGEnp_dp_2d, KGEnp_dp_3d, KGEnp_sp_1d, KGEnp_sp_2d, KGEnp_sp_3d
  END INTERFACE KGEnp

  ! ------------------------------------------------------------------

  !>        \brief Weighted (scaled) Kling-Gupta-Efficiency measure.

  !>        \details
  !!        The weighted/scaled Kling-Gupta model efficiency coefficient \f$ KGEweighted \f$ is
  !!            \f[ KGEweighted = 1 - \sqrt{( (s_r(1-r))^2 + (s_\alpha(1-\alpha))^2 + (s_\beta(1-\beta))^2 )} \f]
  !!        where \n
  !!            \f$ r \f$      = Pearson product-moment correlation coefficient \n
  !!            \f$ \alpha \f$ = ratio of simulated standard deviation to observed standard deviation \n
  !!            \f$ \beta  \f$ = ratio of simulated mean to observed mean \n
  !!            \f$ s_r, s_\alpha, s_\beta \f$ = user-supplied scaling (weighting) factors for the
  !!                             correlation, variability, and bias terms, respectively \n
  !!        This generalizes the original KGE (Gupta et al., 2009) by allowing each of the three
  !!        components to be weighted independently, e.g. to emphasize the dynamics (variability)
  !!        over the water balance (bias), or vice versa. All weights default to 1.0, in which case
  !!        KGEweighted reduces exactly to the original KGE.\n
  !!
  !!        The higher the KGEweighted the better the observation and simulation are matching.
  !!        The upper limit of KGEweighted is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        KGEweighted you have to use the objective function
  !!            \f[ obj\_value = 1.0 - KGEweighted \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        kgeweighted = kgeweighted(x, y, mask=mask, sr=1.0_dp, salpha=2.0_dp, sbeta=1.0_dp)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !>        1. Gupta, Hoshin V., et al.
  !!           _"Decomposition of the mean squared error and NSE performance criteria:
  !!           Implications for improving hydrological modelling"_.
  !!           Journal of Hydrology 377.1 (2009): 80-91.
  !!
  !>        \param[in]  "real(sp/dp)   :: x, y"              1D/2D/3D-array with input numbers
  !>        \param[in]  "logical, optional     :: mask"      1D/2D/3D-array of logical values with size(x/y).
  !>        \param[in]  "real(sp/dp), optional :: sr"        weight of the correlation term (default 1.0)
  !>        \param[in]  "real(sp/dp), optional :: salpha"    weight of the variability term (default 1.0)
  !>        \param[in]  "real(sp/dp), optional :: sbeta"     weight of the bias term (default 1.0)
  !>        \retval     "real(sp/dp) :: kgeweighted"         weighted Kling-Gupta-Efficiency (value less equal 1.0)

  !>       \note Input values must be floating points. \n

  !>        \author Ehsan Modiri
  !>        \date August 2026

  INTERFACE KGEweighted
    MODULE PROCEDURE KGEweighted_dp_1d, KGEweighted_dp_2d, KGEweighted_dp_3d, &
            KGEweighted_sp_1d, KGEweighted_sp_2d, KGEweighted_sp_3d
  END INTERFACE KGEweighted

  ! ------------------------------------------------------------------

  !>        \brief Joint Divergence Kling-Gupta-Efficiency measure.

  !>        \details
  !!        The Joint Divergence KGE \f$ JDKGE \f$ augments the modified KGE (KGE') with
  !!        a fourth term based on the Jensen-Shannon Divergence (JSD) between the
  !!        log-transformed observed and simulated flow distributions:
  !!            \f[ JDKGE = 1 - \sqrt{( (1-r)^2 + (1-\alpha)^2 + (1-\beta)^2 + JSD^2 )} \f]
  !!        where \n
  !!            \f$ r \f$      = Pearson product-moment correlation coefficient \n
  !!            \f$ \alpha \f$ = ratio of simulated coefficient of variation to
  !!                             observed coefficient of variation (as in KGEprime) \n
  !!            \f$ \beta  \f$ = ratio of simulated mean to observed mean \n
  !!            \f$ JSD \f$    = Jensen-Shannon Divergence (log base 2, bounded in [0,1])
  !!                             between adaptively-binned histograms of the natural-log-
  !!                             transformed observed and simulated series \n
  !!        The JSD term targets a blind spot of KGE': two simulated series can share the
  !!        same correlation, coefficient-of-variation ratio, and mean ratio as the observed
  !!        series, yet still differ in how their values are distributed (e.g. matching vs.
  !!        not matching the observed flow-duration curve shape), which KGE' alone cannot
  !!        detect since it only ever compares two summary numbers (mean, variance) between
  !!        the series. JSD is computed on log-transformed flows (so low and high flows are
  !!        weighted more evenly) and adds sensitivity to exactly that kind of distributional
  !!        mismatch.\n
  !!
  !!        This four measures are calculated between two 1D arrays (observed vs. simulated
  !!        time series). Unlike KGE/KGEprime/KGEnp, JDKGE is not generalized to 2D/3D
  !!        fields, since the JSD component intrinsically requires a single ordered time
  !!        series (for its adaptive, time-scale-aware histogram binning).\n
  !!
  !!        JSD is computed by: (1) discarding timesteps with non-finite or negative values
  !!        in either series and replacing exact zeros with a small \f$ \epsilon \f$ below
  !!        the smallest positive value seen in either series; (2) taking the natural log of
  !!        both series; (3) computing an adaptive number of equal-width bins over the common
  !!        log-range via the Freedman-Diaconis rule (based on the observed series' IQR),
  !!        scaled by a time-step invariance factor \f$ (dt/86400)^{1/3} \f$ and clamped to
  !!        [25, 100] bins; (4) building normalized histograms for both series with additive
  !!        (Laplace) smoothing; (5) computing the Jensen-Shannon Divergence (log base 2)
  !!        between the two resulting discrete distributions.\n
  !!
  !!        The higher the JDKGE the better the observation and simulation are matching.
  !!        The upper limit of JDKGE is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        JDKGE you have to use the objective function
  !!            \f[ obj\_value = 1.0 - JDKGE \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Degenerate \b (zero-variance) \b series \n
  !!        \f$ r \f$ and \f$ \alpha \f$ are mathematically undefined (0/0) when
  !!        either series is constant, and \f$ \beta \f$ is undefined (0/0) when
  !!        both means are exactly zero. Following Knoben et al. (2019, HESS,
  !!        doi:10.5194/hess-23-4323-2019) - who need the same convention to
  !!        derive KGE's mean-flow-benchmark value - these are resolved as r=0
  !!        (a constant series has no fluctuation to correlate against the
  !!        other), \f$ \alpha \f$=1 and \f$ \beta \f$=1 when *both* series are
  !!        degenerate, so JDKGE returns a well-defined, finite value instead of
  !!        NaN in these corner cases.\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        jdkge = jdkge(x, y, mask=mask, dt=86400._dp)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !>        1. Kling, H., Fuchs, M., & Paulin, M.
  !!           _"Runoff conditions in the upper Danube basin under an ensemble of climate change scenarios"_.
  !!           Journal of Hydrology 424-425 (2012): 264-277.
  !!        2. Ficchi, A., Bavera, D., Grimaldi, S., Moschini, F., Pistocchi, A., Russo, C.,
  !!           Salamon, P., & Toreti, A. (2026). Improving low and high flow simulations at
  !!           once: An enhanced metric for hydrological model calibration.
  !!           EGUsphere [preprint]. https://doi.org/10.5194/egusphere-2026-43
  !!        3. Knoben, W.J.M., Freer, J.E., & Woods, R.A. (2019). Technical note:
  !!           Inherent benchmark or not? Comparing Nash-Sutcliffe and Kling-Gupta
  !!           efficiency scores. Hydrology and Earth System Sciences, 23, 4323-4331.
  !!           https://doi.org/10.5194/hess-23-4323-2019
  !!
  !>        \param[in]  "real(sp/dp), dimension(:) :: x, y"   1D-array with observed (x) and
  !!                                                           simulated (y) values
  !>        \param[in]  "logical, optional :: mask"           1D-array of logical values with size(x/y)
  !>        \param[in]  "real(sp/dp), optional :: dt"         timestep of the series in seconds
  !!                                                           (default 86400, i.e. daily)
  !>        \retval     "real(sp/dp) :: jdkge"                Joint Divergence KGE (value less equal 1.0)

  !>       \note Input values must be floating points. Timesteps with non-finite or negative
  !!       values in either series are excluded from the JSD computation only (the r/gamma/beta
  !!       components still follow the standard mask semantics used elsewhere in this module). \n

  !>        \author Ehsan Modiri
  !>        \date August 2026

  INTERFACE JDKGE
    MODULE PROCEDURE JDKGE_dp_1d, JDKGE_sp_1d
  END INTERFACE JDKGE

  ! ------------------------------------------------------------------

  !>        \brief Weighted (scaled) Joint Divergence Kling-Gupta-Efficiency measure.

  !>        \details
  !!        The weighted/scaled Joint Divergence KGE \f$ JDKGEweighted \f$ is
  !!            \f[ JDKGEweighted = 1 - \sqrt{( (s_r(1-r))^2 + (s_\gamma(1-\gamma))^2 + (s_\beta(1-\beta))^2 + (s_{JSD} \cdot JSD)^2 )} \f]
  !!        where \n
  !!            \f$ r \f$      = Pearson product-moment correlation coefficient \n
  !!            \f$ \gamma \f$ = ratio of simulated coefficient of variation to
  !!                             observed coefficient of variation (as in KGEprime/JDKGE) \n
  !!            \f$ \beta  \f$ = ratio of simulated mean to observed mean \n
  !!            \f$ JSD \f$    = Jensen-Shannon Divergence (log base 2, bounded in [0,1])
  !!                             between adaptively-binned histograms of the natural-log-
  !!                             transformed observed and simulated series \n
  !!            \f$ s_r, s_\gamma, s_\beta, s_{JSD} \f$ = user-supplied scaling (weighting) factors
  !!                             for the correlation, variability, bias, and divergence terms,
  !!                             respectively \n
  !!        This generalizes JDKGE (as KGEweighted generalizes KGE) by allowing each of the four
  !!        components to be weighted independently, e.g. to de-emphasize the divergence term
  !!        (\f$ s_{JSD} = 0 \f$ reduces JDKGEweighted exactly to KGEprime) or to emphasize it over
  !!        the other three. All weights default to 1.0, in which case JDKGEweighted reduces
  !!        exactly to JDKGE. Like JDKGE, this is 1D-only for the same reason (the JSD component
  !!        requires a single ordered time series for its time-scale-aware histogram binning).\n
  !!
  !!        The higher the JDKGEweighted the better the observation and simulation are matching.
  !!        The upper limit of JDKGEweighted is 1.\n
  !!
  !!        Therefore, if you apply a minimization algorithm to calibrate regarding
  !!        JDKGEweighted you have to use the objective function
  !!            \f[ obj\_value = 1.0 - JDKGEweighted \f]
  !!        which has then the optimum at 0.0.
  !!        (Like for the NSE where you always optimize 1-NSE.)\n
  !!
  !!        \b Degenerate \b (zero-variance) \b series \n
  !!        \f$ r \f$ and \f$ \gamma \f$ are mathematically undefined (0/0) when
  !!        either series is constant, and \f$ \beta \f$ is undefined (0/0) when
  !!        both means are exactly zero. Following Knoben et al. (2019, HESS,
  !!        doi:10.5194/hess-23-4323-2019) - who need the same convention to
  !!        derive KGE's mean-flow-benchmark value - these are resolved as r=0
  !!        (a constant series has no fluctuation to correlate against the
  !!        other), \f$ \gamma \f$=1 and \f$ \beta \f$=1 when *both* series are
  !!        degenerate, so JDKGEweighted returns a well-defined, finite value
  !!        instead of NaN in these corner cases.\n
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        para = (/ 1., 2, 3., -999., 5., 6. /)
  !!        jdkgeweighted = jdkgeweighted(x, y, mask=mask, dt=86400._dp, sr=1.0_dp, sgamma=1.0_dp, sbeta=1.0_dp, sjsd=0.5_dp)
  !!        \endcode
  !!
  !!        \b Literature
  !!
  !>        1. Kling, H., Fuchs, M., & Paulin, M.
  !!           _"Runoff conditions in the upper Danube basin under an ensemble of climate change scenarios"_.
  !!           Journal of Hydrology 424-425 (2012): 264-277.
  !!        2. Ficchi, A., Bavera, D., Grimaldi, S., Moschini, F., Pistocchi, A., Russo, C.,
  !!           Salamon, P., & Toreti, A. (2026). Improving low and high flow simulations at
  !!           once: An enhanced metric for hydrological model calibration.
  !!           EGUsphere [preprint]. https://doi.org/10.5194/egusphere-2026-43
  !!        3. Knoben, W.J.M., Freer, J.E., & Woods, R.A. (2019). Technical note:
  !!           Inherent benchmark or not? Comparing Nash-Sutcliffe and Kling-Gupta
  !!           efficiency scores. Hydrology and Earth System Sciences, 23, 4323-4331.
  !!           https://doi.org/10.5194/hess-23-4323-2019
  !!
  !>        \param[in]  "real(sp/dp), dimension(:) :: x, y"   1D-array with observed (x) and
  !!                                                           simulated (y) values
  !>        \param[in]  "logical, optional :: mask"           1D-array of logical values with size(x/y)
  !>        \param[in]  "real(sp/dp), optional :: dt"         timestep of the series in seconds
  !!                                                           (default 86400, i.e. daily)
  !>        \param[in]  "real(sp/dp), optional :: sr"         weight of the correlation term (default 1.0)
  !>        \param[in]  "real(sp/dp), optional :: sgamma"     weight of the variability (CV-ratio) term (default 1.0)
  !>        \param[in]  "real(sp/dp), optional :: sbeta"      weight of the bias term (default 1.0)
  !>        \param[in]  "real(sp/dp), optional :: sjsd"       weight of the divergence term (default 1.0)
  !>        \retval     "real(sp/dp) :: jdkgeweighted"        weighted Joint Divergence KGE (value less equal 1.0)

  !>       \note Input values must be floating points. Timesteps with non-finite or negative
  !!       values in either series are excluded from the JSD computation only (the r/gamma/beta
  !!       components still follow the standard mask semantics used elsewhere in this module). \n

  !>        \author Ehsan Modiri
  !>        \date August 2026

  INTERFACE JDKGEweighted
    MODULE PROCEDURE JDKGEweighted_dp_1d, JDKGEweighted_sp_1d
  END INTERFACE JDKGEweighted

  ! ------------------------------------------------------------------

  !>        \brief Logarithmic Nash Sutcliffe Efficiency.

  !>        \details  Calculates the Logarithmic Nash Sutcliffe Efficiency
  !!
  !!        \f[LNNSE = \frac{\sum_i(\ln(y_i) - \ln(x_i))^2}  {\sum_i (\ln(x_i) - \ln(\bar x))^2 }\f]
  !!
  !!        where \f$ x\f$ is the observation and \f$ y\f$ is the modelled data.\n
  !!
  !!        If an optinal mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!        Note that the mask is intent inout, since values which are less or equal zero will be masked additionally.
  !!        \f$ x \f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        m   = LNNSE(vec1, vec2, mask=(vec >= 0.))
  !!        --> m = 1.0
  !!        \endcode
  !!
  !!        See also example in test directory.

  !>      \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>      \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!         If present, only those locations in vec corresponding to the true values in mask are used.

  !>      \retval    "real(sp/dp) :: LNNSE"                     LNNSE.

  !>     \note
  !!     Input values must be floating points.

  !>      \author Juliane Mai
  !>      \date May 2013

  !>      \author Rohini Kumar
  !>      \date May 2013
  !!        - mean of logQ
  INTERFACE LNNSE
    MODULE PROCEDURE LNNSE_sp_1d, LNNSE_dp_1d, LNNSE_dp_2d, LNNSE_sp_2d, LNNSE_sp_3d, LNNSE_dp_3d
  END INTERFACE LNNSE

  ! ------------------------------------------------------------------

  !>        \brief Mean absolute error.

  !>        \details Calculates the mean absolute error,
  !!
  !!        \f[ MAE = \sum_i\frac{|y_i - x_i|}{N_\text{mask}} \f]
  !!
  !!        If an optinal mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!        \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        m   = MAE(vec1, vec2, mask=(vec >= 0.))
  !!        --> m = 0.0
  !!        \endcode
  !!
  !!        See also example in test directory.

  !>      \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>      \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!         If present, only those locations in vec corresponding to the true values in mask are used.

  !>      \returns    "real(sp/dp) :: MAE"                     MAE.

  !>     \note
  !!     Input values must be floating points.

  !>      \authors Matthias Zink
  !>      \date Sept 2012

  ! ------------------------------------------------------------------

  INTERFACE MAE
    MODULE PROCEDURE MAE_sp_1d, MAE_dp_1d, MAE_sp_2d, MAE_dp_2d, MAE_sp_3d, MAE_dp_3d
  END INTERFACE MAE

  ! ------------------------------------------------------------------

  !>        \brief Mean squared error.

  !>        \details Calculates the mean squared error
  !!
  !!        \f[ MSE = \sum_i\frac{(y_i - x_i)^2}{N_\text{mask}} \f]
  !!
  !!        If an optional mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!        x and y can be single or double precision. The result will have the same numerical precision.
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        m   = MSE(vec1, vec2, mask=(vec >= 0.))
  !!        --> m = 0.0
  !!        \endcode
  !!
  !!        See also example in test directory.

  !>      \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>      \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!         If present, only those locations in vec corresponding to the true values in mask are used.
  !>      \retval    "real(sp/dp) :: MSE"                     MSE.

  !>     \note
  !!     Input values must be floating points.

  !>        \authors Matthias Zink
  !>        \date Sept 2012

  ! ------------------------------------------------------------------

  INTERFACE MSE
    MODULE PROCEDURE MSE_sp_1d, MSE_dp_1d, MSE_sp_2d, MSE_dp_2d, MSE_sp_3d, MSE_dp_3d
  END INTERFACE MSE

  ! ------------------------------------------------------------------

  !>        \brief Nash Sutcliffe Efficiency.

  !>        \details Calculates the Nash Sutcliffe Efficiency
  !!
  !!        \f[NSE = \frac{\sum_i(y_i - x_i)^2}  {\sum_i (x_i - \bar x)^2 }\f]
  !!
  !!        where \f$ x\f$ is the observation and \f$ y\f$ is the modelled data.
  !!
  !!        If an optinal mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!        \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!        \b Example
  !!
  !!        \code{.f90}
  !!        vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!        m   = NSE(vec1, vec2, mask=(vec >= 0.))
  !!        --> m = 1.0
  !!        \endcode
  !!
  !!        See also example in test directory.
  !!
  !!        \b Literature
  !!
  !!        1. Nash, J., & Sutcliffe, J. (1970). _River flow forecasting through conceptual models part I: A discussion of
  !!           principles_. Journal of Hydrology, 10(3), 282-290. doi:10.1016/0022-1694(70)90255-6
  !!
  !>      \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>      \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!         If present, only those locations in vec corresponding to the true values in mask are used.
  !>      \retval    "real(sp/dp) :: NSE"                     NSE.

  !>     \note
  !!     Input values must be floating points.

  !>        \authors Matthias Zink
  !>        \date Sept 2012

  ! ------------------------------------------------------------------

  INTERFACE NSE
    MODULE PROCEDURE NSE_sp_1d, NSE_dp_1d, NSE_dp_2d, NSE_sp_2d, NSE_sp_3d, NSE_dp_3d
  END INTERFACE NSE

  ! ------------------------------------------------------------------

  !>     \brief  Sum of absolute errors.

  !>     \details Calculates the sum of absolute errors
  !!
  !!     \f[ SAE = \sum_i|y_i - x_i| \f]
  !!
  !!     If an optional mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!     \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!     \b Example
  !!
  !!     \code{.f90}
  !!     vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!     vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!     m = NSE(vec1, vec2, mask=(vec >= 0.))
  !!     --> m = 0.0
  !!     \endcode
  !!
  !!     See also example in test directory.

  !>     \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>     \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!         If present, only those locations in vec corresponding to the true values in mask are used.

  !>     \returns    "real(sp/dp) :: NSE"                     NSE.

  !>     \note
  !!     Input values must be floating points.

  !>     \authors Matthias Zink
  !>     \date Sept 2012

  ! ------------------------------------------------------------------

  INTERFACE SAE
    MODULE PROCEDURE SAE_sp_1d, SAE_dp_1d, SAE_sp_2d, SAE_dp_2d, SAE_sp_3d, SAE_dp_3d
  END INTERFACE SAE

  ! ------------------------------------------------------------------

  !>    \brief Sum of squared errors

  !>    \details Calculates the sum of squared errors
  !!
  !!    \f[ SSE = \sum_i(y_i - x_i)^2 \f]
  !!
  !!    If an optional mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!    \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!    \b Example
  !!
  !!    \code{.f90}
  !!    vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!    vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!    m   = SSE(vec1, vec2, mask=(vec >= 0.))
  !!    --> m = 0.0
  !!    \endcode
  !!
  !!    See also example in test directory.

  !>    \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>    \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!    If present, only those locations in vec corresponding to the true values in mask are used.
  !>    \retval    "real(sp/dp) :: SSE"                     SSE.

  !>    \note
  !!    Input values must be floating points.

  !>    \authors Matthias Zink
  !>    \date Sept 2012

  ! ------------------------------------------------------------------

  INTERFACE SSE
    MODULE PROCEDURE SSE_sp_1d, SSE_dp_1d, SSE_sp_2d, SSE_dp_2d, SSE_sp_3d, SSE_dp_3d
  END INTERFACE SSE

  ! ------------------------------------------------------------------

  !>    \brief RMS Error.

  !>    \details Calculates the root-mean-square error
  !!
  !!    \f[ RMSE = \sqrt{\frac{\sum_i{(y_i - x_i)^2}} {{N_\text{count}}}} \f]
  !!
  !!    If an optional mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!    \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!    \b Example
  !!
  !!    \code{.f90}
  !!    vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!    vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!    m   = RMSE(vec1, vec2, mask=(vec >= 0.))
  !!    --> m = 0.0
  !!    \endcode
  !!
  !!    See also example in test directory.

  !>    \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>    \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!    If present, only those locations in vec corresponding to the true values in mask are used.
  !>    \retval    "real(sp/dp) :: RMSE"                     RMSE.

  !>    \note
  !!    Input values must be floating points.

  !>    \authors Matthias Zink
  !>    \date Sept 2012

  ! ------------------------------------------------------------------

  INTERFACE RMSE
    MODULE PROCEDURE RMSE_sp_1d, RMSE_dp_1d, RMSE_sp_2d, RMSE_dp_2d, RMSE_sp_3d, RMSE_dp_3d
  END INTERFACE RMSE

  ! ------------------------------------------------------------------

  !>    \brief weighted Nash Sutcliffe Efficiency.

  !>    Calculates the weighted Nash Sutcliffe Efficiency
  !!
  !!    \f[ wNSE = \frac{\sum_i {x_i (y_i - x_i)^2}} {\sum_i{ x_i (x_i - \bar x)^2}} \f]
  !!
  !!    where \f$ x\f$ is the observation and \f$ y\f$ is the modelled data.
  !!    This objective function is introduced in Hundecha and Bardossy, 2004.
  !!
  !!    If an optinal mask is given, the calculations are over those locations that correspond to true values in the mask.
  !!    \f$ x\f$ and \f$ y\f$ can be single or double precision. The result will have the same numerical precision.
  !!
  !!    \b Example
  !!
  !!    \code{.f90}
  !!    vec1 = (/ 1., 2, 3., -999., 5., 6. /)
  !!    vec2 = (/ 1., 2, 3., -999., 5., 6. /)
  !!    m   = wNSE(vec1, vec2, mask=(vec >= 0.))
  !!    --> m = 1.0
  !!    \endcode
  !!
  !!    See also example in test directory.
  !!
  !!    \b Literature
  !!
  !!    1.   Nash, J., & Sutcliffe, J. (1970). _River flow forecasting through conceptual models part I: A discussion of
  !!                principles_. Journal of Hydrology, 10(3), 282-290. doi:10.1016/0022-1694(70)90255-6\n
  !!    2.   Hundecha and Bardossy (2004). _Modeling of the effect of land use changes on the runoff generation of a river
  !!                domain through parameter regionalization of a watershed model_. Journal of Hydrology, 292, 281-295
  !!
  !>    \param[in]  "real(sp/dp), dimension()     :: x, y"    1D/2D/3D-array with input numbers.
  !>    \param[in]  "logical, optional     :: mask"         1D/2D/Array-array of logical values with `size(x/y)`.
  !!    If present, only those locations in vec corresponding to the true values in mask are used.
  !>    \retval    "real(sp/dp) :: wNSE"                     wNSE.

  !>    \note
  !!    Input values must be floating points.

  !>    \authors Matthias Zink & Bjoern Guse
  !>    \date May 2018

  ! ------------------------------------------------------------------

  INTERFACE wNSE
     MODULE PROCEDURE wNSE_sp_1d, wNSE_dp_1d, wNSE_dp_2d, wNSE_sp_2d, wNSE_sp_3d, wNSE_dp_3d
  END INTERFACE wNSE

  ! ------------------------------------------------------------------

  !>        \brief Spatial Efficiency measure.

  !>        \details The Spatial efficiency \f$ SPAEF \f$ is
  !>                     \f[ SPAEF = 1 - \sqrt{( (1-\alpha)^2 + (1-\beta)^2 + (1-\gamma)^2 )} \f]
  !>                 where \n
  !>                     \f$ \alpha \f$ = Pearson product-moment correlation coefficient \n
  !>                     \f$ \beta  \f$ = ratio of simulated coefficient of variation to observed coefficient of variation \n
  !>                     \f$ \gamma \f$ = intersection of simulated and observed histograms \n
  !>                 This three measures are calculated between two arrays (1d, 2d, or 3d).
  !>                 Usually, one is an observation and the second is a modelled variable.\n
  !>
  !>                 The higher the SPAEF the better the observation and simulation are matching.
  !>                 The upper limit of SPAEF is 1.\n
  !>
  !>                 Therefore, if you apply a minimization algorithm to calibrate regarding
  !>                 SPAEF you have to use the objective function
  !>                     \f[ obj\_value = 1.0 - SPAEF \f]
  !>                 which has then the optimum at 0.0.
  !>                 (Like for the NSE where you always optimize 1-NSE.)\n
  !>

  !     INTENT(IN)
  !>        real(sp/dp), dimension(:)     :: x, y    1D-array with input numbers

  !     INTENT(INOUT)
  !         None

  !     INTENT(OUT)
  !         None

  !     INTENT(IN), OPTIONAL
  !>        logical     :: mask(:)     1D-array of logical values with size(x/y).

  !     INTENT(INOUT), OPTIONAL
  !         None

  !     INTENT(OUT), OPTIONAL
  !         None

  !     RETURN
  !>       \return  spaef &mdash; Spatial Efficiency (value less equal 1.0)

  !     RESTRICTIONS
  !>       \note Input values must be floating points. \n

  !     EXAMPLE
  !         para = (/ 1., 2, 3., -999., 5., 6. /)
  !         spaef = spaef(x,y,mask=mask)

  !    LITERATURE
  !         Koch, J., Demirel, M. C., & Stisen, S. (2018). The SPAtial EFficiency metric (SPAEF): 
  !         Multiple-component evaluation of spatial patterns for optimization of hydrological models. 
  !         Geoscientific Model Development, 11(5), 1873–1886. https://doi.org/10.5194/gmd-11-1873-2018

  !>        \authors Pallav Shrestha
  !>        \date December 2024

  INTERFACE SPAEF
    MODULE PROCEDURE SPAEF_dp_1d !, SPAEF_sp_1d
  END INTERFACE SPAEF

  ! ------------------------------------------------------------------

  !>        \brief Classification Accuracy

  !>        \details Classification Accuracy
  !>

  !     INTENT(IN)
  !>        real(sp/dp), dimension(:)     :: x, y    2D-array with input numbers

  !     INTENT(INOUT)
  !         None

  !     INTENT(OUT)
  !         None

  !     INTENT(IN), OPTIONAL
  !>        logical     :: mask(:)     2D-array of logical values with size(x/y).

  !     INTENT(INOUT), OPTIONAL
  !         None

  !     INTENT(OUT), OPTIONAL
  !         None

  !     RETURN
  !>       \return  ms &mdash; Classification Accuracy (value between 0.0 and 1.0)

  !     RESTRICTIONS
  !>       \note Input values must be floating points. \n


  !     HISTORY
  !>        \author Pallav Shrestha, Ehsan Modiri
  !>        \date July 2025

  INTERFACE CA
    MODULE PROCEDURE CA_dp_2d
  END INTERFACE CA

  ! ------------------------------------------------------------------

  !>      \brief Average (tied) ranks of a real array.
  !>      \details Ranks are assigned in ascending order of value. Values that are
  !!               tied (equal) are all assigned the average of the ranks they would
  !!               occupy, following the standard midrank convention required for
  !!               Spearman's rank correlation.
  INTERFACE average_rank
    MODULE PROCEDURE average_rank_sp, average_rank_dp
  END INTERFACE average_rank

  ! ------------------------------------------------------------------

  PRIVATE

  ! ------------------------------------------------------------------

CONTAINS

  ! ------------------------------------------------------------------

  FUNCTION BIAS_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: BIAS_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('BIAS_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('BIAS_sp_1d: number of arguments must be at least 2')
    !
    BIAS_sp_1d = average(y, mask = maske) - average(x, mask = maske)

  END FUNCTION BIAS_sp_1d

  FUNCTION BIAS_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: BIAS_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('BIAS_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('BIAS_dp_1d: number of arguments must be at least 2')
    !
    BIAS_dp_1d = average(y, mask = maske) - average(x, mask = maske)

  END FUNCTION BIAS_dp_1d

  FUNCTION BIAS_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: BIAS_sp_2d

    INTEGER(i4) :: n

    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('BIAS_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('BIAS_sp_2d: number of arguments must be at least 2')
    !
    BIAS_sp_2d = average(reshape(y, (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske, (/size(y, dim = 1) * size(y, dim = 2)/))) - &
            average(reshape(x, (/size(x, dim = 1) * size(x, dim = 2)/)), &
                    mask = reshape(maske, (/size(x, dim = 1) * size(x, dim = 2)/)))
    !
  END FUNCTION BIAS_sp_2d

  FUNCTION BIAS_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: BIAS_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('BIAS_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('BIAS_dp_2d: number of arguments must be at least 2')
    !
    BIAS_dp_2d = average(reshape(y, (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske, (/size(y, dim = 1) * size(y, dim = 2)/))) - &
            average(reshape(x, (/size(x, dim = 1) * size(x, dim = 2)/)), &
                    mask = reshape(maske, (/size(x, dim = 1) * size(x, dim = 2)/)))
    !
  END FUNCTION BIAS_dp_2d

  FUNCTION BIAS_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: BIAS_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), &
            size(x, dim = 2), size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('BIAS_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    !
    ! not really sopisticated, it has to be checked if the 3 numbers of x and y are matching in arry position
    if (n .LE. 1_i4) &
      call error_message('BIAS_sp_3d: number of arguments must be at least 2')
    !
    BIAS_sp_3d = average(reshape(y, (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske, (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) - &
            average(reshape(x, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
                    mask = reshape(maske, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    !
  END FUNCTION BIAS_sp_3d

  FUNCTION BIAS_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: BIAS_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), &
            size(x, dim = 2), size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('BIAS_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    !
    ! not really sopisticated, it has to be checked if the 3 numbers of x and y are matching in arry position
    if (n .LE. 1_i4) &
      call error_message('BIAS_dp_3d: number of arguments must be at least 2')
    !
    BIAS_dp_3d = average(reshape(y, (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske, (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) - &
            average(reshape(x, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
                    mask = reshape(maske, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    !
  END FUNCTION BIAS_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION KGE_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGE_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGE_sp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(x, y, mask = maske) * real(n, sp) / real(n - 1, sp)
    !
    KGE_sp_1d = 1.0 - SQRT(&
            (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - (sigma_Sim / sigma_Obs))**2 + &
                    (1.0_sp - pearson_coor)**2             &
            )

  END FUNCTION KGE_sp_1d

  FUNCTION KGE_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGE_sp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGE_sp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/))) * &
            real(n, sp) / real(n - 1, sp)
    !
    KGE_sp_2d = 1.0 - SQRT(&
            (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - (sigma_Sim / sigma_Obs))**2 + &
                    (1.0_sp - pearson_coor)**2             &
            )

  END FUNCTION KGE_sp_2d

  FUNCTION KGE_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGE_sp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGE_sp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) * &
            real(n, sp) / real(n - 1, sp)
    !
    KGE_sp_3d = 1.0 - SQRT(&
            (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - (sigma_Sim / sigma_Obs))**2 + &
                    (1.0_sp - pearson_coor)**2             &
            )

  END FUNCTION KGE_sp_3d

  FUNCTION KGE_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGE_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGE_dp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(x, y, mask = maske) * real(n, dp) / real(n - 1, dp)
    !
    KGE_dp_1d = 1.0 - SQRT(&
            (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - (sigma_Sim / sigma_Obs))**2 + &
                    (1.0_dp - pearson_coor)**2             &
            )

  END FUNCTION KGE_dp_1d

  FUNCTION KGE_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGE_dp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGE_dp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/))) * &
            real(n, dp) / real(n - 1, dp)
    !
    KGE_dp_2d = 1.0 - SQRT(&
            (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - (sigma_Sim / sigma_Obs))**2 + &
                    (1.0_dp - pearson_coor)**2             &
            )

  END FUNCTION KGE_dp_2d

  FUNCTION KGE_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGE_dp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGE_dp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) * &
            real(n, dp) / real(n - 1, dp)
    !
    KGE_dp_3d = 1.0 - SQRT(&
            (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - (sigma_Sim / sigma_Obs))**2 + &
                    (1.0_dp - pearson_coor)**2             &
            )

  END FUNCTION KGE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION KGEnocorr_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEnocorr_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnocorr_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnocorr_sp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)

    !
    KGEnocorr_sp_1d = 1.0 - SQRT(&
            (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - (sigma_Sim / sigma_Obs))**2 &
            )

  END FUNCTION KGEnocorr_sp_1d

  FUNCTION KGEnocorr_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average, stddev

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEnocorr_sp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnocorr_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnocorr_sp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    !
    KGEnocorr_sp_2d = 1.0 - SQRT(&
            (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - (sigma_Sim / sigma_Obs))**2 &
            )

  END FUNCTION KGEnocorr_sp_2d

  FUNCTION KGEnocorr_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average, stddev

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEnocorr_sp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnocorr_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnocorr_sp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))

    !
    KGEnocorr_sp_3d = 1.0 - SQRT(&
            (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - (sigma_Sim / sigma_Obs))**2 &
            )

  END FUNCTION KGEnocorr_sp_3d

  FUNCTION KGEnocorr_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEnocorr_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnocorr_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnocorr_dp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)

    !
    KGEnocorr_dp_1d = 1.0 - SQRT(&
            (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - (sigma_Sim / sigma_Obs))**2 &
            )

  END FUNCTION KGEnocorr_dp_1d

  FUNCTION KGEnocorr_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average, stddev

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEnocorr_dp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnocorr_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnocorr_dp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    !
    KGEnocorr_dp_2d = 1.0 - SQRT(&
            (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - (sigma_Sim / sigma_Obs))**2 &
            )

  END FUNCTION KGEnocorr_dp_2d

  FUNCTION KGEnocorr_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average, stddev

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEnocorr_dp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnocorr_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnocorr_dp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))

    !
    KGEnocorr_dp_3d = 1.0 - SQRT(&
            (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - (sigma_Sim / sigma_Obs))**2 &
            )

  END FUNCTION KGEnocorr_dp_3d


  ! ------------------------------------------------------------------

  FUNCTION KGEprime_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEprime_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: gamma                ! Ratio of coefficients of variation of y and x

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEprime_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEprime_sp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(x, y, mask = maske) * real(n, sp) / real(n - 1, sp)
    ! Ratio of coefficients of variation (CV = sigma / mu)
    gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    !
    KGEprime_sp_1d = 1.0 - SQRT(&
            (1.0_sp - gamma)**2 + &
                    (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - pearson_coor)**2             &
            )

  END FUNCTION KGEprime_sp_1d

  FUNCTION KGEprime_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEprime_sp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: gamma                ! Ratio of coefficients of variation of y and x

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEprime_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEprime_sp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/))) * &
            real(n, sp) / real(n - 1, sp)
    ! Ratio of coefficients of variation (CV = sigma / mu)
    gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    !
    KGEprime_sp_2d = 1.0 - SQRT(&
            (1.0_sp - gamma)**2 + &
                    (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - pearson_coor)**2             &
            )

  END FUNCTION KGEprime_sp_2d

  FUNCTION KGEprime_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEprime_sp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: gamma                ! Ratio of coefficients of variation of y and x

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEprime_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEprime_sp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) * &
            real(n, sp) / real(n - 1, sp)
    ! Ratio of coefficients of variation (CV = sigma / mu)
    gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    !
    KGEprime_sp_3d = 1.0 - SQRT(&
            (1.0_sp - gamma)**2 + &
                    (1.0_sp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_sp - pearson_coor)**2             &
            )

  END FUNCTION KGEprime_sp_3d

  FUNCTION KGEprime_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEprime_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: gamma                ! Ratio of coefficients of variation of y and x

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEprime_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEprime_dp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(x, y, mask = maske) * real(n, dp) / real(n - 1, dp)
    ! Ratio of coefficients of variation (CV = sigma / mu)
    gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    !
    KGEprime_dp_1d = 1.0 - SQRT(&
            (1.0_dp - gamma)**2 + &
                    (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - pearson_coor)**2             &
            )

  END FUNCTION KGEprime_dp_1d

  FUNCTION KGEprime_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEprime_dp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: gamma                ! Ratio of coefficients of variation of y and x

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEprime_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEprime_dp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/))) * &
            real(n, dp) / real(n - 1, dp)
    ! Ratio of coefficients of variation (CV = sigma / mu)
    gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    !
    KGEprime_dp_2d = 1.0 - SQRT(&
            (1.0_dp - gamma)**2 + &
                    (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - pearson_coor)**2             &
            )

  END FUNCTION KGEprime_dp_2d

  FUNCTION KGEprime_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEprime_dp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: gamma                ! Ratio of coefficients of variation of y and x

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEprime_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEprime_dp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) * &
            real(n, dp) / real(n - 1, dp)
    ! Ratio of coefficients of variation (CV = sigma / mu)
    gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    !
    KGEprime_dp_3d = 1.0 - SQRT(&
            (1.0_dp - gamma)**2 + &
                    (1.0_dp - (mu_Sim / mu_Obs))**2 + &
                    (1.0_dp - pearson_coor)**2             &
            )

  END FUNCTION KGEprime_dp_3d


  ! ------------------------------------------------------------------

  FUNCTION average_rank_sp(x) RESULT(ranks)

    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x
    REAL(sp), DIMENSION(size(x)) :: ranks

    INTEGER(i4), DIMENSION(size(x)) :: idx
    INTEGER(i4) :: n, i, j

    n = size(x)
    idx = sort_index(x)

    i = 1_i4
    do while (i <= n)
      j = i
      do while (j < n)
        if (x(idx(j + 1)) /= x(idx(i))) exit
        j = j + 1_i4
      end do
      ! tied values share the average of the ranks they span
      ranks(idx(i : j)) = real(i + j, sp) / 2.0_sp
      i = j + 1_i4
    end do

  END FUNCTION average_rank_sp

  FUNCTION average_rank_dp(x) RESULT(ranks)

    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x
    REAL(dp), DIMENSION(size(x)) :: ranks

    INTEGER(i4), DIMENSION(size(x)) :: idx
    INTEGER(i4) :: n, i, j

    n = size(x)
    idx = sort_index(x)

    i = 1_i4
    do while (i <= n)
      j = i
      do while (j < n)
        if (x(idx(j + 1)) /= x(idx(i))) exit
        j = j + 1_i4
      end do
      ! tied values share the average of the ranks they span
      ranks(idx(i : j)) = real(i + j, dp) / 2.0_dp
      i = j + 1_i4
    end do

  END FUNCTION average_rank_dp

  FUNCTION KGEnp_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average, correlation
    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEnp_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim         ! Mean of x and y
    REAL(sp) :: beta                   ! Ratio of simulated mean to observed mean
    REAL(sp) :: alpha_np                ! Non-parametric variability measure
    REAL(sp) :: spearman_coor           ! Spearman rank correlation of x and y
    REAL(sp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid   ! packed valid values
    REAL(sp), DIMENSION(:), ALLOCATABLE :: rank_x, rank_y     ! ranks of valid values
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: idx_x, idx_y    ! ascending-sort indices

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnp_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnp_sp_1d: sample size must be at least 2')

    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)

    ! Mean and bias ratio
    mu_Obs = average(x_valid)
    mu_Sim = average(y_valid)
    beta = mu_Sim / mu_Obs

    ! Spearman rank correlation using average (tied) ranks
    idx_x = sort_index(x_valid)
    idx_y = sort_index(y_valid)
    rank_x = average_rank(x_valid)
    rank_y = average_rank(y_valid)
    spearman_coor = correlation(rank_x, rank_y) * real(n, sp) / real(n - 1, sp)

    ! Non-parametric variability measure from ascending-sorted (flow-duration-curve) values
    alpha_np = 1.0_sp - 0.5_sp * SUM(ABS( &
            (y_valid(idx_y) / (real(n, sp) * mu_Sim)) - (x_valid(idx_x) / (real(n, sp) * mu_Obs)) &
            ))

    KGEnp_sp_1d = 1.0 - SQRT(&
            (1.0_sp - spearman_coor)**2 + &
                    (1.0_sp - alpha_np)**2 + &
                    (1.0_sp - beta)**2 &
            )

    deallocate(rank_x, rank_y)

  END FUNCTION KGEnp_sp_1d

  FUNCTION KGEnp_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average, correlation
    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEnp_sp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim         ! Mean of x and y
    REAL(sp) :: beta                   ! Ratio of simulated mean to observed mean
    REAL(sp) :: alpha_np                ! Non-parametric variability measure
    REAL(sp) :: spearman_coor           ! Spearman rank correlation of x and y
    REAL(sp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid   ! packed valid values
    REAL(sp), DIMENSION(:), ALLOCATABLE :: rank_x, rank_y     ! ranks of valid values
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: idx_x, idx_y    ! ascending-sort indices

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnp_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnp_sp_2d: sample size must be at least 2')

    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)

    ! Mean and bias ratio
    mu_Obs = average(x_valid)
    mu_Sim = average(y_valid)
    beta = mu_Sim / mu_Obs

    ! Spearman rank correlation using average (tied) ranks
    idx_x = sort_index(x_valid)
    idx_y = sort_index(y_valid)
    rank_x = average_rank(x_valid)
    rank_y = average_rank(y_valid)
    spearman_coor = correlation(rank_x, rank_y) * real(n, sp) / real(n - 1, sp)

    ! Non-parametric variability measure from ascending-sorted (flow-duration-curve) values
    alpha_np = 1.0_sp - 0.5_sp * SUM(ABS( &
            (y_valid(idx_y) / (real(n, sp) * mu_Sim)) - (x_valid(idx_x) / (real(n, sp) * mu_Obs)) &
            ))

    KGEnp_sp_2d = 1.0 - SQRT(&
            (1.0_sp - spearman_coor)**2 + &
                    (1.0_sp - alpha_np)**2 + &
                    (1.0_sp - beta)**2 &
            )

    deallocate(rank_x, rank_y)

  END FUNCTION KGEnp_sp_2d

  FUNCTION KGEnp_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average, correlation
    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: KGEnp_sp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim         ! Mean of x and y
    REAL(sp) :: beta                   ! Ratio of simulated mean to observed mean
    REAL(sp) :: alpha_np                ! Non-parametric variability measure
    REAL(sp) :: spearman_coor           ! Spearman rank correlation of x and y
    REAL(sp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid   ! packed valid values
    REAL(sp), DIMENSION(:), ALLOCATABLE :: rank_x, rank_y     ! ranks of valid values
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: idx_x, idx_y    ! ascending-sort indices

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnp_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnp_sp_3d: sample size must be at least 2')

    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)

    ! Mean and bias ratio
    mu_Obs = average(x_valid)
    mu_Sim = average(y_valid)
    beta = mu_Sim / mu_Obs

    ! Spearman rank correlation using average (tied) ranks
    idx_x = sort_index(x_valid)
    idx_y = sort_index(y_valid)
    rank_x = average_rank(x_valid)
    rank_y = average_rank(y_valid)
    spearman_coor = correlation(rank_x, rank_y) * real(n, sp) / real(n - 1, sp)

    ! Non-parametric variability measure from ascending-sorted (flow-duration-curve) values
    alpha_np = 1.0_sp - 0.5_sp * SUM(ABS( &
            (y_valid(idx_y) / (real(n, sp) * mu_Sim)) - (x_valid(idx_x) / (real(n, sp) * mu_Obs)) &
            ))

    KGEnp_sp_3d = 1.0 - SQRT(&
            (1.0_sp - spearman_coor)**2 + &
                    (1.0_sp - alpha_np)**2 + &
                    (1.0_sp - beta)**2 &
            )

    deallocate(rank_x, rank_y)

  END FUNCTION KGEnp_sp_3d

  FUNCTION KGEnp_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average, correlation
    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEnp_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim         ! Mean of x and y
    REAL(dp) :: beta                   ! Ratio of simulated mean to observed mean
    REAL(dp) :: alpha_np                ! Non-parametric variability measure
    REAL(dp) :: spearman_coor           ! Spearman rank correlation of x and y
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid   ! packed valid values
    REAL(dp), DIMENSION(:), ALLOCATABLE :: rank_x, rank_y     ! ranks of valid values
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: idx_x, idx_y    ! ascending-sort indices

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnp_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnp_dp_1d: sample size must be at least 2')

    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)

    ! Mean and bias ratio
    mu_Obs = average(x_valid)
    mu_Sim = average(y_valid)
    beta = mu_Sim / mu_Obs

    ! Spearman rank correlation using average (tied) ranks
    idx_x = sort_index(x_valid)
    idx_y = sort_index(y_valid)
    rank_x = average_rank(x_valid)
    rank_y = average_rank(y_valid)
    spearman_coor = correlation(rank_x, rank_y) * real(n, dp) / real(n - 1, dp)

    ! Non-parametric variability measure from ascending-sorted (flow-duration-curve) values
    alpha_np = 1.0_dp - 0.5_dp * SUM(ABS( &
            (y_valid(idx_y) / (real(n, dp) * mu_Sim)) - (x_valid(idx_x) / (real(n, dp) * mu_Obs)) &
            ))

    KGEnp_dp_1d = 1.0 - SQRT(&
            (1.0_dp - spearman_coor)**2 + &
                    (1.0_dp - alpha_np)**2 + &
                    (1.0_dp - beta)**2 &
            )

    deallocate(rank_x, rank_y)

  END FUNCTION KGEnp_dp_1d

  FUNCTION KGEnp_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average, correlation
    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEnp_dp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim         ! Mean of x and y
    REAL(dp) :: beta                   ! Ratio of simulated mean to observed mean
    REAL(dp) :: alpha_np                ! Non-parametric variability measure
    REAL(dp) :: spearman_coor           ! Spearman rank correlation of x and y
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid   ! packed valid values
    REAL(dp), DIMENSION(:), ALLOCATABLE :: rank_x, rank_y     ! ranks of valid values
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: idx_x, idx_y    ! ascending-sort indices

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnp_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnp_dp_2d: sample size must be at least 2')

    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)

    ! Mean and bias ratio
    mu_Obs = average(x_valid)
    mu_Sim = average(y_valid)
    beta = mu_Sim / mu_Obs

    ! Spearman rank correlation using average (tied) ranks
    idx_x = sort_index(x_valid)
    idx_y = sort_index(y_valid)
    rank_x = average_rank(x_valid)
    rank_y = average_rank(y_valid)
    spearman_coor = correlation(rank_x, rank_y) * real(n, dp) / real(n - 1, dp)

    ! Non-parametric variability measure from ascending-sorted (flow-duration-curve) values
    alpha_np = 1.0_dp - 0.5_dp * SUM(ABS( &
            (y_valid(idx_y) / (real(n, dp) * mu_Sim)) - (x_valid(idx_x) / (real(n, dp) * mu_Obs)) &
            ))

    KGEnp_dp_2d = 1.0 - SQRT(&
            (1.0_dp - spearman_coor)**2 + &
                    (1.0_dp - alpha_np)**2 + &
                    (1.0_dp - beta)**2 &
            )

    deallocate(rank_x, rank_y)

  END FUNCTION KGEnp_dp_2d

  FUNCTION KGEnp_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average, correlation
    USE mo_orderpack, ONLY : sort_index

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: KGEnp_dp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim         ! Mean of x and y
    REAL(dp) :: beta                   ! Ratio of simulated mean to observed mean
    REAL(dp) :: alpha_np                ! Non-parametric variability measure
    REAL(dp) :: spearman_coor           ! Spearman rank correlation of x and y
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid   ! packed valid values
    REAL(dp), DIMENSION(:), ALLOCATABLE :: rank_x, rank_y     ! ranks of valid values
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: idx_x, idx_y    ! ascending-sort indices

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEnp_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEnp_dp_3d: sample size must be at least 2')

    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)

    ! Mean and bias ratio
    mu_Obs = average(x_valid)
    mu_Sim = average(y_valid)
    beta = mu_Sim / mu_Obs

    ! Spearman rank correlation using average (tied) ranks
    idx_x = sort_index(x_valid)
    idx_y = sort_index(y_valid)
    rank_x = average_rank(x_valid)
    rank_y = average_rank(y_valid)
    spearman_coor = correlation(rank_x, rank_y) * real(n, dp) / real(n - 1, dp)

    ! Non-parametric variability measure from ascending-sorted (flow-duration-curve) values
    alpha_np = 1.0_dp - 0.5_dp * SUM(ABS( &
            (y_valid(idx_y) / (real(n, dp) * mu_Sim)) - (x_valid(idx_x) / (real(n, dp) * mu_Obs)) &
            ))

    KGEnp_dp_3d = 1.0 - SQRT(&
            (1.0_dp - spearman_coor)**2 + &
                    (1.0_dp - alpha_np)**2 + &
                    (1.0_dp - beta)**2 &
            )

    deallocate(rank_x, rank_y)

  END FUNCTION KGEnp_dp_3d


  ! ------------------------------------------------------------------

  FUNCTION KGEweighted_sp_1d(x, y, mask, sr, salpha, sbeta)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp), OPTIONAL, INTENT(IN) :: sr, salpha, sbeta
    REAL(sp) :: KGEweighted_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: wr, walpha, wbeta    ! scaling weights of the r, alpha, and beta terms

    wr = 1.0_sp
    walpha = 1.0_sp
    wbeta = 1.0_sp
    if (present(sr)) wr = sr
    if (present(salpha)) walpha = salpha
    if (present(sbeta)) wbeta = sbeta

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEweighted_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEweighted_sp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(x, y, mask = maske) * real(n, sp) / real(n - 1, sp)
    !
    KGEweighted_sp_1d = 1.0 - SQRT(&
            (wr * (1.0_sp - pearson_coor))**2 + &
                    (walpha * (1.0_sp - (sigma_Sim / sigma_Obs)))**2 + &
                    (wbeta * (1.0_sp - (mu_Sim / mu_Obs)))**2          &
            )

  END FUNCTION KGEweighted_sp_1d

  FUNCTION KGEweighted_sp_2d(x, y, mask, sr, salpha, sbeta)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp), OPTIONAL, INTENT(IN) :: sr, salpha, sbeta
    REAL(sp) :: KGEweighted_sp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: wr, walpha, wbeta    ! scaling weights of the r, alpha, and beta terms

    wr = 1.0_sp
    walpha = 1.0_sp
    wbeta = 1.0_sp
    if (present(sr)) wr = sr
    if (present(salpha)) walpha = salpha
    if (present(sbeta)) wbeta = sbeta

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEweighted_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEweighted_sp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/))) * &
            real(n, sp) / real(n - 1, sp)
    !
    KGEweighted_sp_2d = 1.0 - SQRT(&
            (wr * (1.0_sp - pearson_coor))**2 + &
                    (walpha * (1.0_sp - (sigma_Sim / sigma_Obs)))**2 + &
                    (wbeta * (1.0_sp - (mu_Sim / mu_Obs)))**2          &
            )

  END FUNCTION KGEweighted_sp_2d

  FUNCTION KGEweighted_sp_3d(x, y, mask, sr, salpha, sbeta)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp), OPTIONAL, INTENT(IN) :: sr, salpha, sbeta
    REAL(sp) :: KGEweighted_sp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: wr, walpha, wbeta    ! scaling weights of the r, alpha, and beta terms

    wr = 1.0_sp
    walpha = 1.0_sp
    wbeta = 1.0_sp
    if (present(sr)) wr = sr
    if (present(salpha)) walpha = salpha
    if (present(sbeta)) wbeta = sbeta

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEweighted_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEweighted_sp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) * &
            real(n, sp) / real(n - 1, sp)
    !
    KGEweighted_sp_3d = 1.0 - SQRT(&
            (wr * (1.0_sp - pearson_coor))**2 + &
                    (walpha * (1.0_sp - (sigma_Sim / sigma_Obs)))**2 + &
                    (wbeta * (1.0_sp - (mu_Sim / mu_Obs)))**2          &
            )

  END FUNCTION KGEweighted_sp_3d

  FUNCTION KGEweighted_dp_1d(x, y, mask, sr, salpha, sbeta)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp), OPTIONAL, INTENT(IN) :: sr, salpha, sbeta
    REAL(dp) :: KGEweighted_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: wr, walpha, wbeta    ! scaling weights of the r, alpha, and beta terms

    wr = 1.0_dp
    walpha = 1.0_dp
    wbeta = 1.0_dp
    if (present(sr)) wr = sr
    if (present(salpha)) walpha = salpha
    if (present(sbeta)) wbeta = sbeta

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEweighted_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEweighted_dp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(x, y, mask = maske) * real(n, dp) / real(n - 1, dp)
    !
    KGEweighted_dp_1d = 1.0 - SQRT(&
            (wr * (1.0_dp - pearson_coor))**2 + &
                    (walpha * (1.0_dp - (sigma_Sim / sigma_Obs)))**2 + &
                    (wbeta * (1.0_dp - (mu_Sim / mu_Obs)))**2          &
            )

  END FUNCTION KGEweighted_dp_1d

  FUNCTION KGEweighted_dp_2d(x, y, mask, sr, salpha, sbeta)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp), OPTIONAL, INTENT(IN) :: sr, salpha, sbeta
    REAL(dp) :: KGEweighted_dp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: wr, walpha, wbeta    ! scaling weights of the r, alpha, and beta terms

    wr = 1.0_dp
    walpha = 1.0_dp
    wbeta = 1.0_dp
    if (present(sr)) wr = sr
    if (present(salpha)) walpha = salpha
    if (present(sbeta)) wbeta = sbeta

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEweighted_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEweighted_dp_2d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    mu_Sim = average(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y(:, :), (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(y, dim = 1) * size(y, dim = 2)/))) * &
            real(n, dp) / real(n - 1, dp)
    !
    KGEweighted_dp_2d = 1.0 - SQRT(&
            (wr * (1.0_dp - pearson_coor))**2 + &
                    (walpha * (1.0_dp - (sigma_Sim / sigma_Obs)))**2 + &
                    (wbeta * (1.0_dp - (mu_Sim / mu_Obs)))**2          &
            )

  END FUNCTION KGEweighted_dp_2d

  FUNCTION KGEweighted_dp_3d(x, y, mask, sr, salpha, sbeta)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp), OPTIONAL, INTENT(IN) :: sr, salpha, sbeta
    REAL(dp) :: KGEweighted_dp_3d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske
    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: wr, walpha, wbeta    ! scaling weights of the r, alpha, and beta terms

    wr = 1.0_dp
    walpha = 1.0_dp
    wbeta = 1.0_dp
    if (present(sr)) wr = sr
    if (present(salpha)) walpha = salpha
    if (present(sbeta)) wbeta = sbeta

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('KGEweighted_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('KGEweighted_dp_3d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    mu_Sim = average(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Standard Deviation
    sigma_Obs = stddev(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    sigma_Sim = stddev(&
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)))
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    pearson_coor = correlation(&
            reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(y, dim = 1) * size(y, dim = 2) * size(y, dim = 3)/))) * &
            real(n, dp) / real(n - 1, dp)
    !
    KGEweighted_dp_3d = 1.0 - SQRT(&
            (wr * (1.0_dp - pearson_coor))**2 + &
                    (walpha * (1.0_dp - (sigma_Sim / sigma_Obs)))**2 + &
                    (wbeta * (1.0_dp - (mu_Sim / mu_Obs)))**2          &
            )

  END FUNCTION KGEweighted_dp_3d


  ! ------------------------------------------------------------------

  !>        \brief Jensen-Shannon Divergence (log base 2) between log-transformed flows.
  !>        \details Private helper used by JDKGE. Implements the 5-step JSD estimation
  !!        of Ficchi et al. (2026): drop non-finite/negative pairs, replace exact zeros
  !!        by a small epsilon, natural-log-transform, adaptively bin (Freedman-Diaconis
  !!        rule with a time-step invariance factor, clamped to [25,100] bins), apply
  !!        Laplace smoothing, and compute the Jensen-Shannon Divergence (log base 2,
  !!        bounded in [0,1]) between the resulting discrete distributions.
  !!        \param[in] "real(dp), dimension(:) :: x, y" already mask-selected observed/simulated pairs
  !!        \param[in] "real(dp) :: dt" timestep of the series in seconds
  FUNCTION jsd_log2_dp(x, y, dt)

    USE mo_percentile, ONLY : percentile
    USE mo_histogram, ONLY : histogram
    USE mo_utils, ONLY : is_finite

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    REAL(dp), INTENT(IN) :: dt
    REAL(dp) :: jsd_log2_dp

    ! local variables
    LOGICAL, DIMENSION(size(x)) :: valid
    REAL(dp), DIMENSION(:), ALLOCATABLE :: xo, xs
    REAL(dp), DIMENSION(:), ALLOCATABLE :: log_o, log_s
    REAL(dp), DIMENSION(:), ALLOCATABLE :: p, q, m
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: c_o, c_s
    REAL(dp) :: eps, min_pos
    REAL(dp) :: x_min, x_max, iqr_o, h_fd, h_min, h, ts_f, w
    INTEGER(i4) :: n, n_raw, n_bins, i
    INTEGER(i4), PARAMETER :: n_min_bins = 25_i4, n_max_bins = 100_i4
    REAL(dp), PARAMETER :: ln2 = 0.69314718055994530942_dp

    ! step 1: keep only finite, non-negative pairs
    valid = is_finite(x) .and. is_finite(y) .and. (x >= 0.0_dp) .and. (y >= 0.0_dp)
    xo = PACK(x, valid)
    xs = PACK(y, valid)
    n = size(xo)
    if (n <= 1_i4) &
      call error_message('jsd_log2_dp: not enough valid, non-negative, finite pairs')

    ! epsilon: below the smallest positive value seen in either series
    min_pos = huge(1.0_dp)
    if (any(xo > 0.0_dp)) min_pos = min(min_pos, minval(xo, mask = xo > 0.0_dp))
    if (any(xs > 0.0_dp)) min_pos = min(min_pos, minval(xs, mask = xs > 0.0_dp))
    if (min_pos >= huge(1.0_dp)) then
      ! No positive value in either series, so every valid pair is exactly
      ! zero: both are the same point mass at zero, so JSD is zero.
      jsd_log2_dp = 0.0_dp
      return
    end if
    eps = min(1.0e-6_dp, 0.1_dp * min_pos)

    ! replace exact zeros (or any residual non-positive values) with eps
    where (xo <= 0.0_dp) xo = eps
    where (xs <= 0.0_dp) xs = eps

    ! step 2: natural-log transform and common support
    log_o = log(xo)
    log_s = log(xs)
    x_min = min(minval(log_o), minval(log_s))
    x_max = max(maxval(log_o), maxval(log_s))

    ! Both series are constant and equal (including both all-zero, since exact
    ! zeros are replaced by the same epsilon), so every valid value collapses
    ! to one point and there is no range left to histogram. Two identical
    ! distributions have zero divergence by definition, so return that
    ! directly instead of calling the histogram on a zero-width range.
    if (x_max <= x_min) then
      jsd_log2_dp = 0.0_dp
      return
    end if

    ! step 3: Freedman-Diaconis bin width, scaled by the time-step invariance factor
    iqr_o = percentile(log_o, 75.0_dp) - percentile(log_o, 25.0_dp)
    if (iqr_o > 0.0_dp) then
      h_fd = 2.0_dp * iqr_o * real(n, dp)**(-1.0_dp / 3.0_dp)
    else
      h_fd = (x_max - x_min) / real(n_min_bins, dp)
    end if
    h_min = min(1.0e2_dp * eps, 1.0e-1_dp)
    h = max(h_fd, h_min)

    ts_f = dt / 86400.0_dp
    n_raw = NINT(ts_f**(1.0_dp / 3.0_dp) * (x_max - x_min) / h, i4)
    n_bins = max(min(n_raw, n_max_bins), n_min_bins)

    ! step 4: log-space histograms, densities, Laplace smoothing, renormalization
    c_o = histogram(log_o, n_bins, x_min, x_max)
    c_s = histogram(log_s, n_bins, x_min, x_max)
    w = (x_max - x_min) / real(n_bins, dp)

    allocate(p(n_bins), q(n_bins), m(n_bins))
    p = real(c_o, dp) / (real(n, dp) * w) + eps
    q = real(c_s, dp) / (real(n, dp) * w) + eps
    p = p / sum(p)
    q = q / sum(q)

    ! step 5: Jensen-Shannon Divergence, log base 2
    m = 0.5_dp * (p + q)
    jsd_log2_dp = 0.0_dp
    do i = 1, n_bins
      if (p(i) > 0.0_dp) jsd_log2_dp = jsd_log2_dp + 0.5_dp * p(i) * log(p(i) / m(i)) / ln2
      if (q(i) > 0.0_dp) jsd_log2_dp = jsd_log2_dp + 0.5_dp * q(i) * log(q(i) / m(i)) / ln2
    end do

  END FUNCTION jsd_log2_dp

  ! ------------------------------------------------------------------

  FUNCTION JDKGE_dp_1d(x, y, mask, dt)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp), OPTIONAL, INTENT(IN) :: dt
    REAL(dp) :: JDKGE_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: gamma                ! Ratio of coefficients of variation of y and x
    REAL(dp) :: beta                 ! Ratio of simulated mean to observed mean
    REAL(dp) :: jsd                  ! Jensen-Shannon Divergence (log base 2) of log-flows
    REAL(dp) :: dt_use               ! timestep in seconds
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid

    dt_use = 86400.0_dp
    if (present(dt)) dt_use = dt

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) /= shape(y))) .OR. (any(shape(x) /= shapemask))) &
      call error_message('JDKGE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n <= 1_i4) &
      call error_message('JDKGE_dp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N.
    ! Undefined (0/0) when either series has zero variance; following Knoben
    ! et al. (2019, HESS, doi:10.5194/hess-23-4323-2019) r=0 is used in that
    ! case, since a constant series carries no fluctuation to correlate
    ! against the other.
    if (sigma_Obs <= 0.0_dp .or. sigma_Sim <= 0.0_dp) then
      pearson_coor = 0.0_dp
    else
      pearson_coor = correlation(x, y, mask = maske) * real(n, dp) / real(n - 1, dp)
    end if
    ! Ratio of coefficients of variation (CV = sigma / mu). Undefined (0/0)
    ! only when both series are constant; treated as gamma=1 (no variability
    ! in either series, so no variability mismatch to report).
    if (sigma_Obs <= 0.0_dp .and. sigma_Sim <= 0.0_dp) then
      gamma = 1.0_dp
    else
      gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    end if
    ! Bias (mean) ratio. Undefined (0/0) only when both means are exactly
    ! zero; treated as beta=1 (both exactly zero mean, so no bias to report).
    if (mu_Obs == 0.0_dp .and. mu_Sim == 0.0_dp) then
      beta = 1.0_dp
    else
      beta = mu_Sim / mu_Obs
    end if

    ! Jensen-Shannon Divergence between log-transformed flow distributions
    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)
    jsd = jsd_log2_dp(x_valid, y_valid, dt_use)

    !
    JDKGE_dp_1d = 1.0_dp - SQRT(&
            (1.0_dp - pearson_coor)**2 + &
                    (1.0_dp - gamma)**2 + &
                    (1.0_dp - beta)**2 + &
                    jsd**2 &
            )

  END FUNCTION JDKGE_dp_1d

  FUNCTION JDKGE_sp_1d(x, y, mask, dt)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp), OPTIONAL, INTENT(IN) :: dt
    REAL(sp) :: JDKGE_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: gamma                ! Ratio of coefficients of variation of y and x
    REAL(sp) :: beta                 ! Ratio of simulated mean to observed mean
    REAL(dp) :: jsd                  ! Jensen-Shannon Divergence (log base 2), computed in double precision
    REAL(dp) :: dt_use               ! timestep in seconds
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid

    dt_use = 86400.0_dp
    if (present(dt)) dt_use = real(dt, dp)

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) /= shape(y))) .OR. (any(shape(x) /= shapemask))) &
      call error_message('JDKGE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n <= 1_i4) &
      call error_message('JDKGE_sp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N.
    ! Undefined (0/0) when either series has zero variance; following Knoben
    ! et al. (2019, HESS, doi:10.5194/hess-23-4323-2019) r=0 is used in that
    ! case, since a constant series carries no fluctuation to correlate
    ! against the other.
    if (sigma_Obs <= 0.0_sp .or. sigma_Sim <= 0.0_sp) then
      pearson_coor = 0.0_sp
    else
      pearson_coor = correlation(x, y, mask = maske) * real(n, sp) / real(n - 1, sp)
    end if
    ! Ratio of coefficients of variation (CV = sigma / mu). Undefined (0/0)
    ! only when both series are constant; treated as gamma=1 (no variability
    ! in either series, so no variability mismatch to report).
    if (sigma_Obs <= 0.0_sp .and. sigma_Sim <= 0.0_sp) then
      gamma = 1.0_sp
    else
      gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    end if
    ! Bias (mean) ratio. Undefined (0/0) only when both means are exactly
    ! zero; treated as beta=1 (both exactly zero mean, so no bias to report).
    if (mu_Obs == 0.0_sp .and. mu_Sim == 0.0_sp) then
      beta = 1.0_sp
    else
      beta = mu_Sim / mu_Obs
    end if

    ! Jensen-Shannon Divergence between log-transformed flow distributions (computed in double precision)
    x_valid = real(PACK(x, maske), dp)
    y_valid = real(PACK(y, maske), dp)
    jsd = jsd_log2_dp(x_valid, y_valid, dt_use)

    !
    JDKGE_sp_1d = 1.0_sp - SQRT(&
            (1.0_sp - pearson_coor)**2 + &
                    (1.0_sp - gamma)**2 + &
                    (1.0_sp - beta)**2 + &
                    real(jsd**2, sp) &
            )

  END FUNCTION JDKGE_sp_1d


  ! ------------------------------------------------------------------

  FUNCTION JDKGEweighted_dp_1d(x, y, mask, dt, sr, sgamma, sbeta, sjsd)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp), OPTIONAL, INTENT(IN) :: dt
    REAL(dp), OPTIONAL, INTENT(IN) :: sr, sgamma, sbeta, sjsd
    REAL(dp) :: JDKGEweighted_dp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(dp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(dp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(dp) :: gamma                ! Ratio of coefficients of variation of y and x
    REAL(dp) :: beta                 ! Ratio of simulated mean to observed mean
    REAL(dp) :: jsd                  ! Jensen-Shannon Divergence (log base 2) of log-flows
    REAL(dp) :: dt_use               ! timestep in seconds
    REAL(dp) :: wr, wgamma, wbeta, wjsd ! scaling weights of the r, gamma, beta, and jsd terms
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid

    wr = 1.0_dp
    wgamma = 1.0_dp
    wbeta = 1.0_dp
    wjsd = 1.0_dp
    if (present(sr)) wr = sr
    if (present(sgamma)) wgamma = sgamma
    if (present(sbeta)) wbeta = sbeta
    if (present(sjsd)) wjsd = sjsd

    dt_use = 86400.0_dp
    if (present(dt)) dt_use = dt

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) /= shape(y))) .OR. (any(shape(x) /= shapemask))) &
      call error_message('JDKGEweighted_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n <= 1_i4) &
      call error_message('JDKGEweighted_dp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N.
    ! Undefined (0/0) when either series has zero variance; following Knoben
    ! et al. (2019, HESS, doi:10.5194/hess-23-4323-2019) r=0 is used in that
    ! case, since a constant series carries no fluctuation to correlate
    ! against the other.
    if (sigma_Obs <= 0.0_dp .or. sigma_Sim <= 0.0_dp) then
      pearson_coor = 0.0_dp
    else
      pearson_coor = correlation(x, y, mask = maske) * real(n, dp) / real(n - 1, dp)
    end if
    ! Ratio of coefficients of variation (CV = sigma / mu). Undefined (0/0)
    ! only when both series are constant; treated as gamma=1 (no variability
    ! in either series, so no variability mismatch to report).
    if (sigma_Obs <= 0.0_dp .and. sigma_Sim <= 0.0_dp) then
      gamma = 1.0_dp
    else
      gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    end if
    ! Bias (mean) ratio. Undefined (0/0) only when both means are exactly
    ! zero; treated as beta=1 (both exactly zero mean, so no bias to report).
    if (mu_Obs == 0.0_dp .and. mu_Sim == 0.0_dp) then
      beta = 1.0_dp
    else
      beta = mu_Sim / mu_Obs
    end if

    ! Jensen-Shannon Divergence between log-transformed flow distributions
    x_valid = PACK(x, maske)
    y_valid = PACK(y, maske)
    jsd = jsd_log2_dp(x_valid, y_valid, dt_use)

    !
    JDKGEweighted_dp_1d = 1.0_dp - SQRT(&
            (wr * (1.0_dp - pearson_coor))**2 + &
                    (wgamma * (1.0_dp - gamma))**2 + &
                    (wbeta * (1.0_dp - beta))**2 + &
                    (wjsd * jsd)**2 &
            )

  END FUNCTION JDKGEweighted_dp_1d

  FUNCTION JDKGEweighted_sp_1d(x, y, mask, dt, sr, sgamma, sbeta, sjsd)

    USE mo_moment, ONLY : average, stddev, correlation

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp), OPTIONAL, INTENT(IN) :: dt
    REAL(sp), OPTIONAL, INTENT(IN) :: sr, sgamma, sbeta, sjsd
    REAL(sp) :: JDKGEweighted_sp_1d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(sp) :: mu_Obs, mu_Sim       ! Mean          of x and y
    REAL(sp) :: sigma_Obs, sigma_Sim ! Standard dev. of x and y
    REAL(sp) :: pearson_coor         ! Pearson Corr. of x and y
    REAL(sp) :: gamma                ! Ratio of coefficients of variation of y and x
    REAL(sp) :: beta                 ! Ratio of simulated mean to observed mean
    REAL(dp) :: jsd                  ! Jensen-Shannon Divergence (log base 2), computed in double precision
    REAL(dp) :: dt_use               ! timestep in seconds
    REAL(sp) :: wr, wgamma, wbeta, wjsd ! scaling weights of the r, gamma, beta, and jsd terms
    REAL(dp), DIMENSION(:), ALLOCATABLE :: x_valid, y_valid

    wr = 1.0_sp
    wgamma = 1.0_sp
    wbeta = 1.0_sp
    wjsd = 1.0_sp
    if (present(sr)) wr = sr
    if (present(sgamma)) wgamma = sgamma
    if (present(sbeta)) wbeta = sbeta
    if (present(sjsd)) wjsd = sjsd

    dt_use = 86400.0_dp
    if (present(dt)) dt_use = real(dt, dp)

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) /= shape(y))) .OR. (any(shape(x) /= shapemask))) &
      call error_message('JDKGEweighted_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n <= 1_i4) &
      call error_message('JDKGEweighted_sp_1d: sample size must be at least 2')

    ! Mean
    mu_Obs = average(x, mask = maske)
    mu_Sim = average(y, mask = maske)
    ! Standard Deviation
    sigma_Obs = stddev(x, mask = maske)
    sigma_Sim = stddev(y, mask = maske)
    ! Pearson product-moment correlation coefficient is with (N-1) not N.
    ! Undefined (0/0) when either series has zero variance; following Knoben
    ! et al. (2019, HESS, doi:10.5194/hess-23-4323-2019) r=0 is used in that
    ! case, since a constant series carries no fluctuation to correlate
    ! against the other.
    if (sigma_Obs <= 0.0_sp .or. sigma_Sim <= 0.0_sp) then
      pearson_coor = 0.0_sp
    else
      pearson_coor = correlation(x, y, mask = maske) * real(n, sp) / real(n - 1, sp)
    end if
    ! Ratio of coefficients of variation (CV = sigma / mu). Undefined (0/0)
    ! only when both series are constant; treated as gamma=1 (no variability
    ! in either series, so no variability mismatch to report).
    if (sigma_Obs <= 0.0_sp .and. sigma_Sim <= 0.0_sp) then
      gamma = 1.0_sp
    else
      gamma = (sigma_Sim / mu_Sim) / (sigma_Obs / mu_Obs)
    end if
    ! Bias (mean) ratio. Undefined (0/0) only when both means are exactly
    ! zero; treated as beta=1 (both exactly zero mean, so no bias to report).
    if (mu_Obs == 0.0_sp .and. mu_Sim == 0.0_sp) then
      beta = 1.0_sp
    else
      beta = mu_Sim / mu_Obs
    end if

    ! Jensen-Shannon Divergence between log-transformed flow distributions (computed in double precision)
    x_valid = real(PACK(x, maske), dp)
    y_valid = real(PACK(y, maske), dp)
    jsd = jsd_log2_dp(x_valid, y_valid, dt_use)

    !
    JDKGEweighted_sp_1d = 1.0_sp - SQRT(&
            (wr * (1.0_sp - pearson_coor))**2 + &
                    (wgamma * (1.0_sp - gamma))**2 + &
                    (wbeta * (1.0_sp - beta))**2 + &
                    (wjsd * real(jsd, sp))**2 &
            )

  END FUNCTION JDKGEweighted_sp_1d


  ! ------------------------------------------------------------------

  FUNCTION LNNSE_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(INOUT) :: mask
    REAL(sp) :: LNNSE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp) :: xmean
    REAL(sp), DIMENSION(size(x)) :: logx, logy, v1, v2
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('LNNSE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
    else
      maske = .true.
    end if

    ! mask all negative and zero entries
    where (x .lt. tiny(1.0_sp) .or. y .lt. tiny(1.0_sp))
      maske = .false.
    end where
    n = count(maske)
    if (n .LE. 1_i4) &
      call error_message('LNNSE_sp_1d: number of arguments must be at least 2')

    ! logarithms
    logx = 0.0_sp
    logy = 0.0_sp
    where (maske)
      logx = log(x)
      logy = log(y)
    end where

    ! mean of x
    xmean = average(logx, mask = maske)

    ! NSE
    v1 = merge(logy - logx, 0.0_sp, maske)
    v2 = merge(logx - xmean, 0.0_sp, maske)
    LNNSE_sp_1d = 1.0_sp - dot_product(v1, v1) / dot_product(v2, v2)

  END FUNCTION LNNSE_sp_1d

  ! ------------------------------------------------------------------

  FUNCTION LNNSE_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(INOUT) :: mask
    REAL(dp) :: LNNSE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(dp) :: xmean
    REAL(dp), DIMENSION(size(x)) :: logx, logy, v1, v2
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('LNNSE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
    else
      maske = .true.
    end if

    ! mask all negative and zero entries
    where (x .lt. tiny(1.0_dp) .or. y .lt. tiny(1.0_dp))
      maske = .false.
    end where
    n = count(maske)
    if (n .LE. 1_i4) &
      call error_message('LNNSE_dp_1d: number of arguments must be at least 2')

    ! logarithms
    logx = 0.0_dp
    logy = 0.0_dp
    where (maske)
      logx = log(x)
      logy = log(y)
    end where

    ! mean of x
    xmean = average(logx, mask = maske)

    ! NSE
    v1 = merge(logy - logx, 0.0_dp, maske)
    v2 = merge(logx - xmean, 0.0_dp, maske)
    LNNSE_dp_1d = 1.0_dp - sum(v1 * v1, mask = maske) / sum(v2 * v2, mask = maske)

  END FUNCTION LNNSE_dp_1d

  ! ------------------------------------------------------------------

  FUNCTION LNNSE_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(INOUT) :: mask
    REAL(sp) :: LNNSE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp) :: xmean
    REAL(sp), DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: logx, logy, v1, v2
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('LNNSE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
    else
      maske = .true.
    end if

    ! mask all negative and zero entries
    where (x .lt. tiny(1.0_sp) .or. y .lt. tiny(1.0_sp))
      maske = .false.
    end where
    n = count(maske)
    if (n .LE. 1_i4) &
      call error_message('LNNSE_sp_2d: number of arguments must be at least 2')

    ! logarithms
    logx = 0.0_sp
    logy = 0.0_sp
    where (maske)
      logx = log(x)
      logy = log(y)
    end where

    ! mean of x
    xmean = average(pack(logx, maske))

    ! NSE
    v1 = merge(logy - logx, 0.0_sp, maske)
    v2 = merge(logx - xmean, 0.0_sp, maske)
    LNNSE_sp_2d = 1.0_sp - sum(v1 * v1, mask = maske) / sum(v2 * v2, mask = maske)

  END FUNCTION LNNSE_sp_2d

  ! ------------------------------------------------------------------

  FUNCTION LNNSE_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(INOUT) :: mask
    REAL(dp) :: LNNSE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(dp) :: xmean
    REAL(dp), DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: logx, logy, v1, v2
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('LNNSE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
    else
      maske = .true.
    end if

    ! mask all negative and zero entries
    where (x .lt. tiny(1.0_dp) .or. y .lt. tiny(1.0_dp))
      maske = .false.
    end where
    n = count(maske)
    if (n .LE. 1_i4) &
      call error_message('LNNSE_dp_2d: number of arguments must be at least 2')

    ! logarithms
    logx = 0.0_dp
    logy = 0.0_dp
    where (maske)
      logx = log(x)
      logy = log(y)
    end where

    ! mean of x
    xmean = average(pack(logx, maske))

    ! NSE
    v1 = merge(logy - logx, 0.0_dp, maske)
    v2 = merge(logx - xmean, 0.0_dp, maske)
    LNNSE_dp_2d = 1.0_dp - sum(v1 * v1, mask = maske) / sum(v2 * v2, mask = maske)

  END FUNCTION LNNSE_dp_2d

  ! ------------------------------------------------------------------

  FUNCTION LNNSE_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(INOUT) :: mask
    REAL(sp) :: LNNSE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp) :: xmean
    REAL(sp), DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: logx, logy, v1, v2
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('LNNSE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
    else
      maske = .true.
    end if

    ! mask all negative and zero entries
    where (x .lt. tiny(1.0_sp) .or. y .lt. tiny(1.0_sp))
      maske = .false.
    end where
    n = count(maske)
    if (n .LE. 1_i4) &
      call error_message('LNNSE_sp_3d: number of arguments must be at least 2')

    ! logarithms
    logx = 0.0_sp
    logy = 0.0_sp
    where (maske)
      logx = log(x)
      logy = log(y)
    end where

    ! mean of x
    xmean = average(pack(logx, maske))

    ! NSE
    v1 = merge(logy - logx, 0.0_sp, maske)
    v2 = merge(logx - xmean, 0.0_sp, maske)
    LNNSE_sp_3d = 1.0_sp - sum(v1 * v1, mask = maske) / sum(v2 * v2, mask = maske)

  END FUNCTION LNNSE_sp_3d

  ! ------------------------------------------------------------------

  FUNCTION LNNSE_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(INOUT) :: mask
    REAL(dp) :: LNNSE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(dp) :: xmean
    REAL(dp), DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: logx, logy, v1, v2
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('LNNSE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
    else
      maske = .true.
    end if

    ! mask all negative and zero entries
    where (x .lt. tiny(1.0_dp) .or. y .lt. tiny(1.0_dp))
      maske = .false.
    end where
    n = count(maske)
    if (n .LE. 1_i4) &
      call error_message('LNNSE_dp_3d: number of arguments must be at least 2')

    ! logarithms
    logx = 0.0_dp
    logy = 0.0_dp
    where (maske)
      logx = log(x)
      logy = log(y)
    end where

    ! mean of x
    xmean = average(pack(logx, maske))

    ! NSE
    v1 = merge(logy - logx, 0.0_dp, maske)
    v2 = merge(logx - xmean, 0.0_dp, maske)
    LNNSE_dp_3d = 1.0_dp - sum(v1 * v1, mask = maske) / sum(v2 * v2, mask = maske)

  END FUNCTION LNNSE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION MAE_sp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: MAE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MAE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1)
    end if
    if (n .LE. 1_i4) &
      call error_message('MAE_sp_1d: number of arguments must be at least 2')
    !
    MAE_sp_1d = SAE_sp_1d(x, y, mask = maske) / real(n, sp)

  END FUNCTION MAE_sp_1d

  FUNCTION MAE_dp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: MAE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MAE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1)
    end if
    if (n .LE. 1_i4) &
      call error_message('MAE_dp_1d: number of arguments must be at least 2')
    !
    MAE_dp_1d = SAE_dp_1d(x, y, mask = maske) / real(n, dp)

  END FUNCTION MAE_dp_1d

  FUNCTION MAE_sp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: MAE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MAE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('MAE_sp_2d: number of arguments must be at least 2')
    !
    MAE_sp_2d = SAE_sp_2d(x, y, mask = maske) / real(n, sp)

  END FUNCTION MAE_sp_2d

  FUNCTION MAE_dp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: MAE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MAE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('MAE_dp_2d: number of arguments must be at least 2')
    !
    MAE_dp_2d = SAE_dp_2d(x, y, mask = maske) / real(n, dp)

  END FUNCTION MAE_dp_2d

  FUNCTION MAE_sp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: MAE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MAE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('MAE_sp_3d: number of arguments must be at least 2')
    !
    MAE_sp_3d = SAE_sp_3d(x, y, mask = maske) / real(n, sp)

  END FUNCTION MAE_sp_3d

  FUNCTION MAE_dp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: MAE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MAE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('MAE_dp_3d: number of arguments must be at least 2')
    !
    MAE_dp_3d = SAE_dp_3d(x, y, mask = maske) / real(n, dp)

  END FUNCTION MAE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION MSE_sp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: MSE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MSE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1)
    end if
    if (n .LE. 1_i4) &
      call error_message('MSE_sp_1d: number of arguments must be at least 2')
    !
    MSE_sp_1d = SSE_sp_1d(x, y, mask = maske) / real(n, sp)

  END FUNCTION MSE_sp_1d

  FUNCTION MSE_dp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: MSE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MSE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1)
    end if
    if (n .LE. 1_i4) &
      call error_message('MSE_dp_1d: number of arguments must be at least 2')
    !
    MSE_dp_1d = SSE_dp_1d(x, y, mask = maske) / real(n, dp)

  END FUNCTION MSE_dp_1d

  FUNCTION MSE_sp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: MSE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MSE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('MSE_sp_2d: number of arguments must be at least 2')
    !
    MSE_sp_2d = SSE_sp_2d(x, y, mask = maske) / real(n, sp)

  END FUNCTION MSE_sp_2d

  FUNCTION MSE_dp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: MSE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MSE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('MSE_dp_2d: number of arguments must be at least 2')
    !
    MSE_dp_2d = SSE_dp_2d(x, y, mask = maske) / real(n, dp)

  END FUNCTION MSE_dp_2d

  FUNCTION MSE_sp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: MSE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MSE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('MSE_sp_3d: number of arguments must be at least 2')
    !
    MSE_sp_3d = SSE_sp_3d(x, y, mask = maske) / real(n, sp)

  END FUNCTION MSE_sp_3d

  FUNCTION MSE_dp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: MSE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('MSE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('MSE_dp_3d: number of arguments must be at least 2')
    !
    MSE_dp_3d = SSE_dp_3d(x, y, mask = maske) / real(n, dp)

  END FUNCTION MSE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION NSE_sp_1d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: NSE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp) :: xmean
    REAL(sp), DIMENSION(size(x)) :: v1, v2
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('NSE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('NSE_sp_1d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(x, mask = maske)
    !
    v1 = merge(y - x, 0.0_sp, maske)
    v2 = merge(x - xmean, 0.0_sp, maske)
    !
    NSE_sp_1d = 1.0_sp - dot_product(v1, v1) / dot_product(v2, v2)

  END FUNCTION NSE_sp_1d

  FUNCTION NSE_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: NSE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(dp) :: xmean
    REAL(dp), DIMENSION(size(x)) :: v1, v2
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('NSE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('NSE_dp_1d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(x, mask = maske)
    !
    v1 = merge(y - x, 0.0_dp, maske)
    v2 = merge(x - xmean, 0.0_dp, maske)
    !
    NSE_dp_1d = 1.0_dp - dot_product(v1, v1) / dot_product(v2, v2)

  END FUNCTION NSE_dp_1d

  FUNCTION NSE_sp_2d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: NSE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp) :: xmean
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('NSE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('NSE_sp_2d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    !
    NSE_sp_2d = 1.0_sp - sum((y - x) * (y - x), mask = maske) / sum((x - xmean) * (x - xmean), mask = maske)
    !
  END FUNCTION NSE_sp_2d

  FUNCTION NSE_dp_2d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: NSE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(dp) :: xmean
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('NSE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('NSE_dp_2d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(reshape(x(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)), &
            mask = reshape(maske(:, :), (/size(x, dim = 1) * size(x, dim = 2)/)))
    !
    NSE_dp_2d = 1.0_dp - sum((y - x) * (y - x), mask = maske) / sum((x - xmean) * (x - xmean), mask = maske)
    !
  END FUNCTION NSE_dp_2d

  FUNCTION NSE_sp_3d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: NSE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp) :: xmean
    LOGICAL, DIMENSION(size(x, dim = 1), &
            size(x, dim = 2), size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('NSE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('NSE_sp_3d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    !
    NSE_sp_3d = 1.0_sp - sum((y - x) * (y - x), mask = maske) / sum((x - xmean) * (x - xmean), mask = maske)
    !
  END FUNCTION NSE_sp_3d

  FUNCTION NSE_dp_3d(x, y, mask)

    USE mo_moment, ONLY : average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: NSE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(dp) :: xmean
    LOGICAL, DIMENSION(size(x, dim = 1), &
            size(x, dim = 2), size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('NSE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('NSE_dp_3d: number of arguments must be at least 2')
    ! Average of x
    xmean = average(reshape(x(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske(:, :, :), (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)))
    !
    NSE_dp_3d = 1.0_dp - sum((y - x) * (y - x), mask = maske) / sum((x - xmean) * (x - xmean), mask = maske)
    !
  END FUNCTION NSE_dp_3d


  ! ------------------------------------------------------------------

  FUNCTION SAE_sp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: SAE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SAE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SAE_sp_1d: number of arguments must be at least 2')
    !
    SAE_sp_1d = sum(abs(y - x), mask = maske)

  END FUNCTION SAE_sp_1d

  FUNCTION SAE_dp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SAE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SAE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SAE_dp_1d: number of arguments must be at least 2')
    !
    SAE_dp_1d = sum(abs(y - x), mask = maske)

  END FUNCTION SAE_dp_1d

  FUNCTION SAE_sp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: SAE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SAE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('SAE_sp_2d: number of arguments must be at least 2')
    !
    SAE_sp_2d = SAE_sp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2)/)))

  END FUNCTION SAE_sp_2d

  FUNCTION SAE_dp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SAE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SAE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('SAE_dp_2d: number of arguments must be at least 2')
    !
    SAE_dp_2d = SAE_dp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2)/)))

  END FUNCTION SAE_dp_2d

  FUNCTION SAE_sp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: SAE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SAE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('SAE_sp_3d: number of arguments must be at least 2')
    !
    SAE_sp_3d = SAE_sp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2) &
                    * size(maske, dim = 3)/)))

  END FUNCTION SAE_sp_3d

  FUNCTION SAE_dp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SAE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SAE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('SAE_dp_3d: number of arguments must be at least 2')
    !
    SAE_dp_3d = SAE_dp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2) &
                    * size(maske, dim = 3)/)))

  END FUNCTION SAE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION SSE_sp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: SSE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    !
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SSE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SSE_sp_1d: number of arguments must be at least 2')
    !
    SSE_sp_1d = sum((y - x)**2_i4, mask = maske)

  END FUNCTION SSE_sp_1d

  FUNCTION SSE_dp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SSE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SSE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SSE_dp_1d: number of arguments must be at least 2')
    !
    SSE_dp_1d = sum((y - x)**2_i4, mask = maske)

  END FUNCTION SSE_dp_1d

  FUNCTION SSE_sp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: SSE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SSE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SSE_sp_2d: number of arguments must be at least 2')
    !
    SSE_sp_2d = SSE_sp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2)/)))

  END FUNCTION SSE_sp_2d

  FUNCTION SSE_dp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SSE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SSE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SSE_dp_2d: number of arguments must be at least 2')
    !
    SSE_dp_2d = SSE_dp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2)/)))

  END FUNCTION SSE_dp_2d

  FUNCTION SSE_sp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: SSE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SSE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SSE_sp_3d: number of arguments must be at least 2')
    !
    SSE_sp_3d = SSE_sp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2)   &
                    * size(maske, dim = 3)/)))

  END FUNCTION SSE_sp_3d

  FUNCTION SSE_dp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SSE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SSE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SSE_dp_3d: number of arguments must be at least 2')
    !
    SSE_dp_3d = SSE_dp_1d(reshape(x, (/size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)/)), &
            reshape(y, (/size(y, dim = 1) * size(y, dim = 2) * size(x, dim = 3)/)), &
            mask = reshape(maske, (/size(maske, dim = 1) * size(maske, dim = 2)   &
                    * size(maske, dim = 3)/)))

  END FUNCTION SSE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION RMSE_sp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: RMSE_sp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('RMSE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1)
    end if
    if (n .LE. 1_i4) &
      call error_message('RMSE_sp_1d: number of arguments must be at least 2')
    !
    RMSE_sp_1d = sqrt(MSE_sp_1d(x, y, mask = maske))

  END FUNCTION RMSE_sp_1d

  FUNCTION RMSE_dp_1d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: RMSE_dp_1d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('RMSE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1)
    end if
    if (n .LE. 1_i4) &
      call error_message('RMSE_dp_1d: number of arguments must be at least 2')
    !
    RMSE_dp_1d = sqrt(MSE_dp_1d(x, y, mask = maske))

  END FUNCTION RMSE_dp_1d

  FUNCTION RMSE_sp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: RMSE_sp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('RMSE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('RMSE_sp_2d: number of arguments must be at least 2')
    !
    RMSE_sp_2d = sqrt(MSE_sp_2d(x, y, mask = maske))

  END FUNCTION RMSE_sp_2d

  FUNCTION RMSE_dp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: RMSE_dp_2d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('RMSE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2)
    end if
    if (n .LE. 1_i4) &
      call error_message('RMSE_dp_2d: number of arguments must be at least 2')
    !
    RMSE_dp_2d = sqrt(MSE_dp_2d(x, y, mask = maske))

  END FUNCTION RMSE_dp_2d

  FUNCTION RMSE_sp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(sp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(sp) :: RMSE_sp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('RMSE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('RMSE_sp_3d: number of arguments must be at least 2')
    !
    RMSE_sp_3d = sqrt(MSE_sp_3d(x, y, mask = maske))

  END FUNCTION RMSE_sp_3d

  FUNCTION RMSE_dp_3d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: RMSE_dp_3d

    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim = 1), size(x, dim = 2), &
            size(x, dim = 3)) :: maske

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('RMSE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x, dim = 1) * size(x, dim = 2) * size(x, dim = 3)
    end if
    if (n .LE. 1_i4) &
      call error_message('RMSE_dp_3d: number of arguments must be at least 2')
    !
    RMSE_dp_3d = sqrt(MSE_dp_3d(x, y, mask = maske))

  END FUNCTION RMSE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION wNSE_sp_1d(x, y, mask)

    USE mo_moment, ONLY: average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:),           INTENT(IN)      :: x, y
    LOGICAL,  DIMENSION(:), OPTIONAL, INTENT(IN)      :: mask
    REAL(sp)                                          :: wNSE_sp_1d

    INTEGER(i4)                            :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    REAL(sp)                               :: xmean
    REAL(sp), DIMENSION(size(x))           :: v1, v2, ww
    LOGICAL,  DIMENSION(size(x))           :: maske

    if (present(mask)) then
       shapemask = shape(mask)
    else
       shapemask =  shape(x)
    end if
    if ( (any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask)) ) &
      call error_message('wNSE_sp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
       maske = mask
       n = count(maske)
    else
       maske = .true.
       n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('wNSE_sp_1d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(x, mask=maske)
    !
    v1 = merge(y - x    , 0.0_sp, maske)
    v2 = merge(x - xmean, 0.0_sp, maske)
    ww = merge(x        , 0.0_sp, maske)
    !
    wNSE_sp_1d = 1.0_sp - dot_product(ww * v1,v1) / dot_product(ww * v2,v2)

  END FUNCTION wNSE_sp_1d

  FUNCTION wNSE_dp_1d(x, y, mask)

    USE mo_moment, ONLY: average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:),           INTENT(IN)      :: x, y
    LOGICAL,  DIMENSION(:), OPTIONAL, INTENT(IN)      :: mask
    REAL(dp)                                          :: wNSE_dp_1d

    INTEGER(i4)                                       :: n
    INTEGER(i4), DIMENSION(size(shape(x)) )           :: shapemask
    REAL(dp)                                          :: xmean
    REAL(dp), DIMENSION(size(x))                      :: v1, v2, ww
    LOGICAL,  DIMENSION(size(x))                      :: maske

    if (present(mask)) then
       shapemask = shape(mask)
    else
       shapemask =  shape(x)
    end if
    if ( (any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask)) ) &
      call error_message('wNSE_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
       maske = mask
       n = count(maske)
    else
       maske = .true.
       n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('wNSE_dp_1d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(x, mask=maske)
    !
    v1 = merge(y - x    , 0.0_dp, maske)
    v2 = merge(x - xmean, 0.0_dp, maske)
    ww = merge(x        , 0.0_dp, maske)
    !
    wNSE_dp_1d = 1.0_dp - dot_product(ww * v1,v1) / dot_product(ww * v2,v2)

  END FUNCTION wNSE_dp_1d

  FUNCTION wNSE_sp_2d(x, y, mask)

    USE mo_moment, ONLY: average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:,:),           INTENT(IN)    :: x, y
    LOGICAL,  DIMENSION(:,:), OPTIONAL, INTENT(IN)    :: mask
    REAL(sp)                                          :: wNSE_sp_2d

    INTEGER(i4)                                       :: n
    INTEGER(i4), DIMENSION(size(shape(x)) )           :: shapemask
    REAL(sp)                                          :: xmean
    LOGICAL, DIMENSION(size(x, dim=1), size(x, dim=2)):: maske

    if (present(mask)) then
       shapemask = shape(mask)
    else
       shapemask =  shape(x)
    end if
    if ( (any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask)) ) &
      call error_message('wNSE_sp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
       maske = mask
       n     = count(maske)
    else
       maske = .true.
       n     = size(x, dim=1) * size(x, dim=2)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('wNSE_sp_2d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(reshape(x(:,:), (/size(x, dim=1)*size(x, dim=2)/)), &
         mask=reshape(maske(:,:), (/size(x, dim=1)*size(x, dim=2)/)))
    !
    wNSE_sp_2d = 1.0_sp - sum(x * (y-x)*(y-x), mask=maske) / sum(x * (x-xmean)*(x-xmean), mask=maske)
    !
  END FUNCTION wNSE_sp_2d

  FUNCTION wNSE_dp_2d(x, y, mask)

    USE mo_moment, ONLY: average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:,:),           INTENT(IN)    :: x, y
    LOGICAL,  DIMENSION(:,:), OPTIONAL, INTENT(IN)    :: mask
    REAL(dp)                                          :: wNSE_dp_2d

    INTEGER(i4)                                       :: n
    INTEGER(i4), DIMENSION(size(shape(x)) )           :: shapemask
    REAL(dp)                                          :: xmean
    LOGICAL, DIMENSION(size(x, dim=1), size(x, dim=2)):: maske

    if (present(mask)) then
       shapemask = shape(mask)
    else
       shapemask =  shape(x)
    end if
    if ( (any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask)) ) &
      call error_message('wNSE_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
       maske = mask
       n     = count(maske)
    else
       maske = .true.
       n     = size(x, dim=1) * size(x, dim=2)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('wNSE_dp_2d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(reshape(x(:,:), (/size(x, dim=1)*size(x, dim=2)/)), &
         mask=reshape(maske(:,:), (/size(x, dim=1)*size(x, dim=2)/)))
    !
    wNSE_dp_2d = 1.0_dp - sum(x * (y-x)*(y-x), mask=maske) / sum(x * (x-xmean)*(x-xmean), mask=maske)
    !
  END FUNCTION wNSE_dp_2d

  FUNCTION wNSE_sp_3d(x, y, mask)

    USE mo_moment, ONLY: average

    IMPLICIT NONE

    REAL(sp), DIMENSION(:,:,:),           INTENT(IN)  :: x, y
    LOGICAL,  DIMENSION(:,:,:), OPTIONAL, INTENT(IN)  :: mask
    REAL(sp)                                          :: wNSE_sp_3d

    INTEGER(i4)                                       :: n
    INTEGER(i4), DIMENSION(size(shape(x)) )           :: shapemask
    REAL(sp)                                          :: xmean
    LOGICAL,  DIMENSION(size(x, dim=1), &
         size(x, dim=2), size(x, dim=3))    :: maske

    if (present(mask)) then
       shapemask = shape(mask)
    else
       shapemask =  shape(x)
    end if
    if ( (any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask)) ) &
      call error_message('wNSE_sp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
       maske = mask
       n     = count(maske)
    else
       maske = .true.
       n     = size(x, dim=1) * size(x, dim=2) * size(x, dim=3)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('wNSE_sp_3d: number of arguments must be at least 2')
    ! mean of x
    xmean = average(reshape(x(:,:,:), (/size(x, dim=1)*size(x, dim=2)*size(x, dim=3)/)), &
         mask=reshape(maske(:,:,:), (/size(x, dim=1)*size(x, dim=2)*size(x, dim=3)/)))
    !
    wNSE_sp_3d = 1.0_sp - sum(x * (y-x)*(y-x), mask=maske) / sum(x * (x-xmean)*(x-xmean), mask=maske)
    !
  END FUNCTION wNSE_sp_3d

  FUNCTION wNSE_dp_3d(x, y, mask)

    USE mo_moment, ONLY: average

    IMPLICIT NONE

    REAL(dp), DIMENSION(:,:,:),           INTENT(IN)  :: x, y
    LOGICAL,  DIMENSION(:,:,:), OPTIONAL, INTENT(IN)  :: mask
    REAL(dp)                                          :: wNSE_dp_3d

    INTEGER(i4)                                       :: n
    INTEGER(i4), DIMENSION(size(shape(x)) )           :: shapemask
    REAL(dp)                                          :: xmean
    LOGICAL,  DIMENSION(size(x, dim=1), &
         size(x, dim=2), size(x, dim=3))    :: maske

    if (present(mask)) then
       shapemask = shape(mask)
    else
       shapemask =  shape(x)
    end if
    if ( (any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask)) ) &
      call error_message('wNSE_dp_3d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
       maske = mask
       n     = count(maske)
    else
       maske = .true.
       n     = size(x, dim=1) * size(x, dim=2) * size(x, dim=3)
    end if
    !
    if (n .LE. 1_i4) &
      call error_message('wNSE_dp_3d: number of arguments must be at least 2')
    ! Average of x
    xmean = average(reshape(x(:,:,:), (/size(x, dim=1)*size(x, dim=2)*size(x, dim=3)/)), &
         mask=reshape(maske(:,:,:), (/size(x, dim=1)*size(x, dim=2)*size(x, dim=3)/)))
    !
    wNSE_dp_3d = 1.0_dp - sum(x * (y-x)*(y-x), mask=maske) / sum(x * (x-xmean)*(x-xmean), mask=maske)
    !
  END FUNCTION wNSE_dp_3d

  ! ------------------------------------------------------------------

  FUNCTION SPAEF_dp_1d(x, y, mask)

    USE mo_moment, ONLY : average, stddev, correlation
    USE mo_standard_score, ONLY : standard_score
    USE mo_histogram, ONLY : histogram

    IMPLICIT NONE

    REAL(dp), DIMENSION(:), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: SPAEF_dp_1d

    ! local variables
    REAL(dp), PARAMETER :: zscore_limit = 6._dp
    INTEGER(i4), PARAMETER :: nbins = 100_i4
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x)) :: maske

    REAL(dp)  :: cv_Obs, cv_Sim! Coef. of variation of x and y
    REAL(dp),    DIMENSION(:), ALLOCATABLE :: x_ss, y_ss               ! z-scores of x and y
    INTEGER(i4), DIMENSION(:), ALLOCATABLE :: x_histogram, y_histogram ! histograms of x and y
    
    REAL(dp) :: alpha         ! Pearson Corr. of x and y
    REAL(dp) :: beta          ! Ratio of coef. of variation of x and y
    REAL(dp) :: gamma         ! Histogram match of x and y

    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('SPAEF_dp_1d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('SPAEF_dp_1d: sample size must be at least 2')

    ! == Calculate alpha
    ! Pearson product-moment correlation coefficient is with (N-1) not N
    alpha = correlation(x, y, mask = maske) * real(n, dp) / real(n - 1, dp)

    ! == Calculate beta
    ! Coefficient of variation
    cv_Obs = stddev(x, mask = maske)/average(x, mask = maske)
    cv_Sim = stddev(y, mask = maske)/average(y, mask = maske)
    ! Beta
    beta = cv_Sim / cv_Obs
    
    ! == Calculate gamma
    ! z-score 
    x_ss = standard_score(x, mask = maske)
    y_ss = standard_score(y, mask = maske)
    ! Histogram
    x_histogram = histogram(x_ss, nbins, -zscore_limit, zscore_limit)
    y_histogram = histogram(y_ss, nbins, -zscore_limit, zscore_limit)
    ! Histogram intersection (fraction)
    gamma = real(SUM(MIN(x_histogram, y_histogram)),dp)/real(SUM(x_histogram),dp)

    ! == Calculate SPAEF
    SPAEF_dp_1d = 1.0 - SQRT(&
            (1.0_dp - alpha)**2 + &
            (1.0_dp - beta )**2 + &
            (1.0_dp - gamma)**2 &
            )

  END FUNCTION SPAEF_dp_1d

  ! ------------------------------------------------------------------

  FUNCTION CA_dp_2d(x, y, mask)

    IMPLICIT NONE

    REAL(dp), DIMENSION(:, :), INTENT(IN) :: x, y
    LOGICAL, DIMENSION(:, :), OPTIONAL, INTENT(IN) :: mask
    REAL(dp) :: CA_dp_2d

    ! local variables
    INTEGER(i4) :: n
    INTEGER(i4), DIMENSION(size(shape(x))) :: shapemask
    LOGICAL, DIMENSION(size(x, dim=1), size(x, dim=2)) :: maske


    if (present(mask)) then
      shapemask = shape(mask)
    else
      shapemask = shape(x)
    end if
    if ((any(shape(x) .NE. shape(y))) .OR. (any(shape(x) .NE. shapemask))) &
      call error_message('CA_dp_2d: shapes of inputs(x,y) or mask are not matching')
    !
    if (present(mask)) then
      maske = mask
      n = count(maske)
    else
      maske = .true.
      n = size(x)
    end if
    if (n .LE. 1_i4) &
      call error_message('CA_dp_2d: sample size must be at least 2')


    ! == Calculate CA
    CA_dp_2d = real(count( maske .and. (x == y) ), dp) / real(n, dp)


  END FUNCTION CA_dp_2d

END MODULE mo_errormeasures
