!> \file mo_mcmc.F90
!> \copybrief mo_mcmc

!> \brief Monte Carlo Markov Chain sampling.
!> \details This module is Monte Carlo Markov Chain sampling of a posterior parameter distribution.
!> \authors Maren Goehler, Juliane Mai
!> \date Aug 2012
!> \copyright Copyright 2005-\today, the CHS Developers, Sabine Attinger: All rights reserved.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_optimization
MODULE mo_mcmc
  use mo_forces_message, only: error_message, message, warn_message

  USE mo_kind, only : i4, i8, dp
  USE mo_rng, only : get_timeseed, rng_state_size, rng_t
  USE mo_append, only : append
  USE mo_moment, only : stddev
  !$ USE omp_lib,    only: OMP_GET_NUM_THREADS
  use mo_optimizee, only : optimizee
#ifdef FORCES_WITH_NETCDF
  use mo_netcdf_wrapper, only : &
          NCW_CLOBBER, NCW_DOUBLE, NCW_GLOBAL, NCW_INT, NCW_NOERR, NCW_UNLIMITED, NCW_WRITE, &
          ncw_close, ncw_create, ncw_def_dim, ncw_def_var, ncw_enddef, ncw_get_var, ncw_inq_dimid, ncw_inq_varid, &
          ncw_inquire_dimension, ncw_inquire_variable, ncw_open, ncw_put_att, ncw_put_var, ncw_strerror
#endif

  IMPLICIT NONE

  PUBLIC :: mcmc          ! Sample posterior parameter distribution (measurement errors are  either known  or modeled)
  PUBLIC :: mcmc_stddev   ! Sample posterior parameter distribution (measurement errors are neither known nor modeled)

  !-----------------------------------------------------------------------------------------------

  !>        \brief This module is Monte Carlo Markov Chain sampling of a posterior parameter distribution
  !!               (measurement errors are either known or modeled).

  !>        \details Sample posterior parameter distribution with Metropolis Algorithm.\n
  !!                 This sampling is performed in two steps, i.e. the burn-in phase for adjusting
  !!                 model dependent parameters for the second step which is the proper
  !!                 sampling using the Metropolis Hastings Algorithm.\n\n
  !!
  !!                 This sampler does not change the best parameter set, i.e.
  !!                 it cannot be used as an optimiser.\n
  !!                 However, the serial and the parallel version give therefore the bitwise same results.\n
  !!
  !!    <b> 1. Burn in phase: Find the optimal step size </b>
  !!
  !!    \b <i>Purpose:</i>
  !!
  !!     Find optimal stepsize for each parameter such that the
  !!     acceptance ratio converges to a value around 0.3.
  !!
  !!    <b> <i>Important variables:</i></b>
  !!
  !!     <b> Variable      </b> | <b> Description                                                     </b>
  !!     ---------------------- | -----------------------------------------------------------------------
  !!     burnin_iter            | length of markov chain performed to calculate acceptance ratio\n
  !!     acceptance ratio       | ratio between accepted jumps and all trials (LEN)\n
  !!     acceptance multiplier  | stepsize of a parameter is multiplied with this value when jump is accepted (initial : 1.01)
  !!     rejection multiplier   | stepsize of a parameter is multiplied with this value when jump is rejected (initial : 0.99
  !!     ^                      | and will never be changed)
  !!     stepsize               | a new parameter value is chosen based on a uniform distribution
  !!     ^                      | pnew_i = pold_i + Unif(-stepsize_i, stepsize_i) (initial : stepsize_i = 1.0 for all i)
  !!
  !!    \b <i>Algorithm:</i>
  !!     <ol>
  !!     <li><i>start a new markov chain of length burnin_iter with initial parameter set is the OPTIMAL one</i>\n
  !!           - select a set of parameters to change:\n
  !!             * accurate --> choose one parameter,\n
  !!             * comput. efficient --> choose all parameters,\n
  !!             * moderate accurate & efficient --> choose half of the parameters\n
  !!           - change parameter(s) based on their stepsize\n
  !!           - decide whether changed parameter set is accepted or rejected:\n
  !!             * \f$ \mathrm{odds Ratio} = \frac{\mathrm{likelihood}(p_{new})}{\mathrm{likelihood}(p_{old})} \f$\n
  !!             * random number r = Uniform[0,1]\n
  !!             * odds Ratio > 0 --> positive accept\n
  !!               odds Ratio > r --> negative accept\n
  !!               odds Ratio < r --> reject\n
  !!           - adapt stepsize of parameters changed:\n
  !!             * accepted step: stepsize_i = stepsize_i * accptance multiplier\n
  !!             * rejected step: stepsize_i = stepsize_i * rejection multiplier\n
  !!           - if step is accepted: for all changed parameter(s) change stepsize\n
  !!
  !!     <li><i>calculate acceptance ratio of the Markov Chain</i>\n
  !!
  !!     <li>adjust acceptance multiplier acc_mult and
  !!           store good ratios in history list\n
  !!           - acceptance ratio < 0.23 --> acc_mult = acc_mult * 0.99\n
  !!                                         delete history list\n
  !!           - acceptance ratio > 0.44 --> acc_mult = acc_mult * 1.01\n
  !!                                         delete history list\n
  !!           - 0.23 < acceptance ratio < 0.44\n
  !!                                         add acceptance ratio to history list\n
  !!
  !!     <li>check if already 10 values are stored in history list and
  !!           if they have converged to a value above 0.3\n
  !!           ( mean above 0.3 and variance less \f$\sqrt{1/12*0.05^2}\f$ = Variance
  !!             of uniform [acc_ratio +/- 2.5%] )\n
  !!           - if check is positive abort and save stepsizes\n
  !!             else goto (1)\n\n
  !!     </ol>
  !!
  !!    <b> 2. Monte Carlo Markov Chain: Sample posterioir distribution of parameter </b>
  !!
  !!    \b <i>Purpose:</i>
  !!
  !!       use the previous adapted stepsizes and perform ONE monte carlo markov chain\n
  !!       the accepted parameter sets show the posterior distribution of parameters
  !!
  !!    <b> <i>Important variables:</i></b>
  !!
  !!       <b> Variable      </b> | <b> Description                                                     </b>
  !!       ---------------------- | -----------------------------------------------------------------------
  !!       iter_mcmc              | length of the markov chain (>> iter_burnin)\n
  !!       stepsize               | a new parameter value is chosen based on a uniform distribution
  !!                                pnew_i = pold_i + Unif(-stepsize_i, stepsize_i) use stepsizes of the burn-in (1)
  !!
  !!    \b <i>Algorithm:</i>
  !!     <ol>
  !!     <li> select a set of parameters to change\n
  !!          * accurate --> choose one parameter,\n
  !!          * comput. efficient --> choose all parameters,\n
  !!          * moderate accurate & efficient --> choose half of the parameters\n
  !!     <li> change parameter(s) based on their stepsize\n
  !!     <li> decide whether changed parameter set is accepted or rejected:\n
  !!          * \f$ \mathrm{odds Ratio} = \frac{\mathrm{likelihood}(p_{new})}{\mathrm{likelihood}(p_{old})} \f$\n
  !!          * random number r = Uniform[0,1]\n
  !!          * odds Ratio > 0 --> positive accept\n
  !!            odds Ratio > r --> negative accept\n
  !!            odds Ratio < r --> reject\n
  !!     <li> if step is accepted: save parameter set\n
  !!     <li> goto (1)\n
  !!     </ol>
  !!
  !!    \b Example
  !!
  !!    \code{.f90}
  !!    call mcmc(  objective, para, rangePar, mcmc_paras, burnin_paras,                  &
  !!                seed_in=seeds, printflag_in=printflag, maskpara_in=maskpara,           &
  !!                tmp_file=tmp_file, loglike_in=loglike,                                 &
  !!                ParaSelectMode_in=ParaSelectMode,                                      &
  !!                iter_burnin_in=iter_burnin, iter_mcmc_in=iter_mcmc,                    &
  !!                chains_in=chains, stepsize_in=stepsize)
  !!    \endcode
  !!    See also example in test directory.
  !!
  !!    \b Literature
  !!
  !!    1.   Gelman et. al (1995)
  !!         _Bayesian Data Analyis_. Chapman & Hall.\n
  !!    2.   Gelman et. al (1997)
  !!         _Efficient Metropolis Jumping Rules: Baysian Statistics 5_. pp. 599-607\n
  !!    3.   Tautenhahn et. al (2012)
  !!         _Beyond distance-invariant survival in inverse recruitment modeling:
  !!         A case study in Siberian Pinus sylvestris forests_. Ecological Modelling, 233,
  !!         90-103. doi:10.1016/j.ecolmodel.2012.03.009.
  !!

  !>    \param[inout] "class(optimizee) :: objective"              Likelihood objective to search the optimum
  !>    \param[in]  "real(dp) :: para(:)"                          Inital parameter set (should be GOOD approximation
  !!                                                                   of best parameter set)
  !>    \param[in]  "real(dp) :: rangePar(size(para),2)"           Min/max range of parameters
  !>    \param[in]  "integer(i8),      optional :: seed_in"        User seed to initialise the random number generator \n
  !!                                                                   (default: none --> initialized with timeseed)
  !>    \param[in]  "logical,          optional :: printflag_in"   Print of output on command line \n
  !!                                                                   (default: .False.)
  !>    \param[in]  "logical,          optional :: maskpara_in(size(para))"
  !!                                                                   Parameter will be sampled (.True.) or not (.False.) \n
  !!                                                                   (default: .True.)
  !>    \param[in]  "character(len=*), optional :: tmp_file"       filename for temporal data saving: \n
  !!                                                                   every iter_mcmc_in iterations parameter sets are
  !!                                                                   appended to this file \n
  !!                                                                   the number of the chain will be prepended to filename \n
  !!                                                                   output format: netcdf \n
  !!                                                                   (default: no file writing)
  !>    \param[in]  "logical,          optional :: loglike_in"     true if loglikelihood function is given instead of
  !!                                                                   likelihood function \n
  !!                                                                   (default: .false.)
  !>    \param[in]  "integer(i4),      optional :: ParaSelectMode_in"
  !!                                                                   How many parameters will be changed at once?
  !!                                                                   - half of the parameter  --> 1_i4
  !!                                                                   - only one parameter     --> 2_i4
  !!                                                                   - all parameter          --> 3_i4
  !!                                                                   (default: 2_i4)
  !>    \param[in]  "integer(i4),      optional :: iter_burnin_in" Length of Markov chains of initial burn-in part \n
  !!                                                                   (default: Max(250, 200*count(maskpara)) )
  !>    \param[in]  "integer(i4),      optional :: iter_mcmc_in"   Length of Markov chains of proper MCMC part \n
  !!                                                                   (default: 1000 * count(maskpara) )
  !>    \param[in]  "integer(i4),      optional :: chains_in"      number of parallel mcmc chains \n
  !!                                                                   (default: 5_i4)
  !>    \param[in]  "real(dp), DIMENSION(size(para,1)), optional :: stepsize_in"
  !!                                                                   stepsize for each parameter \n
  !!                                                                   if given burn-in is discarded \n
  !!                                                                   (default: none --> adjusted in burn-in)
  !>    \param[out]  "real(dp), allocatable :: mcmc_paras(:,:)"    Parameter sets sampled in proper MCMC part of algorithm
  !>    \param[out]  "real(dp), allocatable :: burnin_paras(:,:)"  Parameter sets sampled during burn-in part of algorithm

  !>    \note
  !>    Likelihood objective has to be implented as an extended type of optimizee\n
  !>    The maximal number of parameters is 1000.

  !>        \authors Juliane Mai
  !>        \date Nov 2014

  INTERFACE mcmc
    MODULE PROCEDURE mcmc_dp
  END INTERFACE mcmc

  !-----------------------------------------------------------------------------------------------

  !>        \brief This module is Monte Carlo Markov Chain sampling of a posterior parameter distribution
  !!               (measurement errors are neither known nor modeled).

  !>        \details Sample posterior parameter distribution with Metropolis Algorithm.\n
  !!                 This sampling is performed in two steps, i.e. the burn-in phase for adjusting
  !!                 model dependent parameters for the second step which is the proper
  !!                 sampling using the Metropolis Hastings Algorithm.\n\n

  !>    <b> 1. Burn in phase: Find the optimal step size </b>
  !!
  !!    \b <i>Purpose:</i>
  !!
  !!     Find optimal stepsize for each parameter such that the
  !!     acceptance ratio converges to a value around 0.3.\n
  !!
  !!    <b> <i>Important variables:</i> </b>
  !!
  !!       <b> Variable </b>      |  <b> Description                                                     </b>
  !!       ---------------------- | -----------------------------------------------------------------------
  !!       burnin_iter            | length of markov chain performed to calculate acceptance ratio\n
  !!       acceptance ratio       | ratio between accepted jumps and all trials (LEN)\n
  !!       acceptance multiplier  | stepsize of a parameter is multiplied with this value when jump is accepted (initial : 1.01)
  !!       rejection multiplier   | stepsize of a parameter is multiplied with this value when jump is rejected (initial : 0.99 and
  !!       ^                      | will never be changed)
  !!       stepsize               | a new parameter value is chosen based on a uniform distribution
  !!       ^                      | pnew_i = pold_i + Unif(-stepsize_i, stepsize_i) (initial : stepsize_i = 1.0 for all i)
  !!
  !!    \b <i>Algorithm:</i>
  !!     <ol>
  !!     <li><i>start a new markov chain of length burnin_iter with initial parameter set is the OPTIMAL one</i>\n
  !!           - select a set of parameters to change:\n
  !!             * accurate --> choose one parameter,\n
  !!             * comput. efficient --> choose all parameters,\n
  !!             * moderate accurate & efficient --> choose half of the parameters\n
  !!           - change parameter(s) based on their stepsize\n
  !!           - decide whether changed parameter set is accepted or rejected:\n
  !!             * \f$ \mathrm{odds Ratio} = \frac{\mathrm{likelihood}(p_{new})}{\mathrm{likelihood}(p_{old})} \f$\n
  !!             * random number r = Uniform[0,1]\n
  !!             * odds Ratio > 0 --> positive accept\n
  !!               odds Ratio > r --> negative accept\n
  !!               odds Ratio < r --> reject\n
  !!           - adapt stepsize of parameters changed:\n
  !!             * accepted step: stepsize_i = stepsize_i * accptance multiplier\n
  !!             * rejected step: stepsize_i = stepsize_i * rejection multiplier\n
  !!           - if step is accepted: for all changed parameter(s) change stepsize\n
  !!
  !!     <li><i>calculate acceptance ratio of the Markov Chain</i>\n
  !!
  !!     <li>adjust acceptance multiplier acc_mult and
  !!           store good ratios in history list\n
  !!           - acceptance ratio < 0.23 --> acc_mult = acc_mult * 0.99\n
  !!                                         delete history list\n
  !!           - acceptance ratio > 0.44 --> acc_mult = acc_mult * 1.01\n
  !!                                         delete history list\n
  !!           - 0.23 < acceptance ratio < 0.44\n
  !!                                         add acceptance ratio to history list\n
  !!
  !!     <li>check if already 10 values are stored in history list and
  !!           if they have converged to a value above 0.3\n
  !!           ( mean above 0.3 and variance less \f$\sqrt{1/12*0.05^2}\f$ = Variance
  !!             of uniform [acc_ratio +/- 2.5%] )\n
  !!           - if check is positive abort and save stepsizes\n
  !!             else goto (1)\n\n
  !!     </ol>
  !!
  !!    <b> 2. Monte Carlo Markov Chain: Sample posterioir distribution of parameter </b>
  !!
  !!    \b <i>Purpose:</i>
  !!
  !!       use the previous adapted stepsizes and perform ONE monte carlo markov chain\n
  !!       the accepted parameter sets show the posterior distribution of parameters\n
  !!
  !!    <b> <i>Important variables:</i> </b>
  !!
  !!       <b> Variable </b>      | <b> Description                                                     </b>
  !!       ---------------------- | -----------------------------------------------------------------------
  !!       iter_mcmc              | length of the markov chain (>> iter_burnin)\n
  !!       stepsize               | a new parameter value is chosen based on a uniform distribution
  !!       ^                      | pnew_i = pold_i + Unif(-stepsize_i, stepsize_i) use stepsizes of the burn-in (1)\n
  !!
  !!    \b <i>Algorithm:</i>
  !!     <ol>
  !!     <li> select a set of parameters to change\n
  !!          * accurate --> choose one parameter,\n
  !!          * comput. efficient --> choose all parameters,\n
  !!          * moderate accurate & efficient --> choose half of the parameters\n
  !!     <li> change parameter(s) based on their stepsize\n
  !!     <li> decide whether changed parameter set is accepted or rejected:\n
  !!          * \f$ \mathrm{odds Ratio} = \frac{\mathrm{likelihood}(p_{new})}{\mathrm{likelihood}(p_{old})} \f$\n
  !!          * random number r = Uniform[0,1]\n
  !!          * odds Ratio > 0 --> positive accept\n
  !!            odds Ratio > r --> negative accept\n
  !!            odds Ratio < r --> reject\n
  !!     <li> if step is accepted: save parameter set\n
  !!     <li> goto (1)\n
  !!     </ol>
  !!
  !!    \b Example
  !!
  !!    \code{.f90}
  !!    call mcmc(  objective, para, rangePar, mcmc_paras, burnin_paras,                   &
  !!                seed_in=seeds, printflag_in=printflag, maskpara_in=maskpara,           &
  !!                tmp_file=tmp_file, loglike_in=loglike,                                 &
  !!                ParaSelectMode_in=ParaSelectMode,                                      &
  !!                iter_burnin_in=iter_burnin, iter_mcmc_in=iter_mcmc,                    &
  !!                chains_in=chains, stepsize_in=stepsize)
  !!    \endcode
  !!    See also example in test directory.
  !!
  !!    \b Literature
  !!
  !!    1.  Gelman et. al (1995)
  !!        _Bayesian Data Analyis_. Chapman & Hall.
  !!    2.  Gelman et. al (1997)
  !!        _Efficient Metropolis Jumping Rules: Bayesian Statistics 5_. pp. 599-607
  !!    3.  Tautenhahn et. al (2012)
  !!        _Beyond distance-invariant survival in inverse recruitment modeling:
  !!        A case study in Siberian Pinus sylvestris forests_. Ecological Modelling, 233,
  !!        90-103. doi:10.1016/j.ecolmodel.2012.03.009.
  !!

  !>    \param[inout] "class(optimizee) :: objective"                  Likelihood objective to search the optimum, with
  !>                                                                   type-bound procedure 'evaluate' which calculates likelihood
  !>                                                                   of given parameter set x and given standard deviation sigma
  !>                                                                   and returns optionally the standard deviation stddev_new
  !>                                                                   of the errors using x and
  !>                                                                   likelihood likeli_new using stddev_new

  !>    \param[in]  "real(dp) :: para(:)"                          Inital parameter set (should be GOOD approximation
  !>                                                                   of best parameter set)

  !>    \param[in]  "real(dp) :: rangePar(size(para),2)"           Min/max range of parameters
  !>    \param[in]  "integer(i8),      optional :: seed_in"        User seed to initialise the random number generator \n
  !>                                                                   (default: none --> initialized with timeseed)

  !>    \param[in]  "logical,          optional :: printflag_in"   Print of output on command line \n
  !>                                                                   (default: .False.)

  !>    \param[in]  "logical,          optional :: maskpara_in(size(para))"
  !>                                                                   Parameter will be sampled (.True.) or not (.False.) \n
  !>                                                                   (default: .True.)

  !>    \param[in]  "character(len=*), optional :: tmp_file"       filename for temporal data saving: \n
  !>                                                                   every iter_mcmc_in iterations parameter sets are
  !>                                                                   appended to this file \n
  !>                                                                   the number of the chain will be prepended to filename \n
  !>                                                                   output format: netcdf \n
  !>                                                                   (default: no file writing)

  !>    \param[in]  "logical,          optional :: loglike_in"     true if loglikelihood function is given instead of
  !>                                                                   likelihood function \n
  !>                                                                   (default: .false.)

  !>    \param[in]  "integer(i4),      optional :: ParaSelectMode_in"
  !>                                                                   How many parameters will be changed at once?
  !>                                                                   - half of the parameter  --> 1_i4
  !>                                                                   - only one parameter     --> 2_i4
  !>                                                                   - all parameter          --> 3_i4
  !>                                                                   (default: 2_i4)

  !>    \param[in]  "integer(i4),      optional :: iter_burnin_in" Length of Markov chains of initial burn-in part \n
  !>                                                                   (default: Max(250, 200*count(maskpara)) )

  !>    \param[in]  "integer(i4),      optional :: iter_mcmc_in"   Length of Markov chains of proper MCMC part \n
  !>                                                                   (default: 1000 * count(maskpara) )

  !>    \param[in]  "integer(i4),      optional :: chains_in"      number of parallel mcmc chains \n
  !>                                                                   (default: 5_i4)

  !>    \param[in]  "real(dp), DIMENSION(size(para,1)), optional :: stepsize_in"
  !>                                                                   stepsize for each parameter \n
  !>                                                                   if given burn-in is discarded \n
  !>                                                                   (default: none --> adjusted in burn-in)

  !>    \param[out]  "real(dp), allocatable :: mcmc_paras(:,:)"    Parameter sets sampled in proper MCMC part of algorithm
  !>    \param[out]  "real(dp), allocatable :: burnin_paras(:,:)"  Parameter sets sampled during burn-in part of algorithm

  !>    \note Restrictions: Likelihood has to be defined as a function interface

  !>    \author Maren Goehler
  !>    \date Sep. 2012
  !!        - Created using copy of Simulated Annealing:\n
  !!          - constant temperature T\n
  !!          - burn-in for stepsize adaption\n
  !!          - acceptance/ rejection multiplier\n

  !>    \author Juliane Mai
  !>    \date Sep. 2012
  !!        - Cleaning code and introduce likelihood:\n
  !!          - likelihood instead of objective function\n
  !!          - odds ratio\n
  !!          - convergence criteria for burn-in\n
  !!          - different modes of parameter selection\n
  !!        - OpenMP for chains of MCMC\n
  !!        - optional file for temporal output\n
  !>    \date Nov 2012
  !!        - Temporary file writing as NetCDF
  !>    \date Aug 2013
  !!        - New likelihood interface to reduce number of function evaluations. Only one seed has to be given.\n
  !>    \date Nov 2014
  !!        - add new routine for mcmc:\n
  !!          - mcmc_stddev, i.e. mcmc with likelihood with "faked sigma".\n
  !!          - mcmc,        i.e. mcmc with "real" likelihood (sigma is given by e.g. error model).\n
  !>    \date Apr 2015
  !!        - handling of array-like variables in restart-namelists

  !>    \author Mathias Cuntz and Juliane Mai
  !>    \date Feb 2015
  !!        - restart

  INTERFACE mcmc_stddev
    MODULE PROCEDURE mcmc_stddev_dp
  END INTERFACE mcmc_stddev

  !-----------------------------------------------------------------------------------------------

  PRIVATE

  !-----------------------------------------------------------------------------------------------

CONTAINS

  !-----------------------------------------------------------------------------------------------

  SUBROUTINE mcmc_dp(objective, para, rangePar, &   ! obligatory IN
          mcmc_paras, burnin_paras, &   ! obligatory OUT
          seed_in, printflag_in, maskpara_in, &   ! optional IN
          restart, restart_file, &   ! optional IN: if mcmc is restarted and file which contains restart variables
          tmp_file, &   ! optional IN: filename for temporal output of
          !                                             !              MCMC parasets
          loglike_in, &   ! optional IN: true if loglikelihood is given
          ParaSelectMode_in, &   ! optional IN: (=1) half, (=2) one, (=3) all
          iter_burnin_in, &   ! optional IN: markov length of (1) burn-in
          iter_mcmc_in, &   ! optional IN: markov length of (2) mcmc
          chains_in, &   ! optional IN: number of parallel chains of MCMC
          stepsize_in)                                  ! optional IN: stepsize for each param. (no burn-in)

    IMPLICIT NONE

    class(optimizee), intent(inout) :: objective

    REAL(DP), DIMENSION(:, :), INTENT(IN) :: rangePar           ! range for each parameter
    REAL(DP), DIMENSION(:), INTENT(IN) :: para               ! initial parameter i
    INTEGER(I8), OPTIONAL, INTENT(IN) :: seed_in            ! Seeds of random numbers: dim1=chains, dim2=3
    !                                                                ! (DEFAULT: Get_timeseed)
    LOGICAL, OPTIONAL, INTENT(IN) :: printflag_in       ! If command line output is written (.true.)
    !                                                                ! (DEFAULT: .false.)
    LOGICAL, OPTIONAL, DIMENSION(size(para, 1)), &
            INTENT(IN) :: maskpara_in                                ! true if parameter will be optimized
    !                                                                ! false if parameter is discarded in optimization
    !                                                                ! (DEFAULT = .true.)
    logical, OPTIONAL, INTENT(in) :: restart            ! if .true., start from restart file
    !                                                                ! (DEFAULT: .false.)
    character(len = *), OPTIONAL, INTENT(in) :: restart_file       ! restart file name
    !                                                                ! (DEFAULT: mo_mcmc.restart)
    LOGICAL, OPTIONAL, INTENT(IN) :: loglike_in         ! true if loglikelihood is given instead of likelihood
    !                                                                ! (DEFAULT: .false.)
    INTEGER(I4), OPTIONAL, INTENT(IN) :: ParaSelectMode_in  ! how many parameters changed per iteration:
    !                                                                !   1: half of the parameters
    !                                                                !   2: only one (DEFAULT)
    !                                                                !   3: all
    INTEGER(I4), OPTIONAL, INTENT(IN) :: iter_burnin_in     ! # iterations before checking ac_ratio
    !                                                                ! DEFAULT= MIN(250, 20_i4*n)
    INTEGER(I4), OPTIONAL, INTENT(IN) :: iter_mcmc_in       ! # iterations per chain for posterior sampling
    !                                                                ! DEFAULT= 1000_i4*n
    INTEGER(I4), OPTIONAL, INTENT(IN) :: chains_in          ! number of parallel mcmc chains
    !                                                                ! DEFAULT= 5_i4
    REAL(DP), OPTIONAL, DIMENSION(size(para, 1)), &
            INTENT(IN) :: stepsize_in                                ! stepsize for each parameter
    !                                                                ! if given burn-in is discarded
    CHARACTER(len = *), OPTIONAL, INTENT(IN) :: tmp_file           ! filename for temporal data saving: every iter_mcmc_in
    !                                                                ! iterations parameter sets are appended to this file
    !                                                                ! the number of the chain will be prepended to filename
    !                                                                ! DEFAULT= no file writing
    REAL(DP), DIMENSION(:, :), ALLOCATABLE, INTENT(OUT) :: mcmc_paras
    !                                                                ! array to save para values of MCMC runs,
    !                                                                ! dim1=sets of all chains, dim2=paras
    REAL(DP), DIMENSION(:, :), ALLOCATABLE, INTENT(OUT) :: burnin_paras
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer
    !                                                                ! array to save para values of Burn in run


    ! local variables
    INTEGER(I4) :: n                    ! Number of parameters
    LOGICAL :: printflag            ! If command line output is written
    LOGICAL, DIMENSION(size(para, 1)) :: maskpara             ! true if parameter will be optimized
    LOGICAL, DIMENSION(1000) :: dummy_maskpara       ! dummy mask_para (only for namelist)
    INTEGER(I4), DIMENSION(:), ALLOCATABLE :: truepara             ! indexes of parameters to be optimized
    LOGICAL :: loglike              ! if loglikelihood is given
    LOGICAL :: skip_burnin          ! if stepsize is given --> burnin is skipped
    logical :: itmp_file            ! if temporal results wanted
    character(len = 1024) :: istmp_file           ! local copy of file for temporal results output
    logical :: irestart             ! if restart wanted
    character(len = 1024) :: isrestart_file       ! local copy of restart file name
    character(len = 32) :: rng_algorithm
    integer(i4) :: rng_state_version

    ! for random numbers
    INTEGER(I8), dimension(:, :), allocatable :: seeds                ! Seeds of random numbers: dim1=chains, dim2=3
    REAL(DP) :: RN1, RN2, RN3        ! Random numbers
    integer(I8), dimension(:, :), allocatable :: save_state_1         ! RNG state for stream 1
    integer(I8), dimension(:, :), allocatable :: save_state_2         ! RNG state for stream 2
    integer(I8), dimension(:, :), allocatable :: save_state_3         ! RNG state for stream 3
    !                                                                !     dim1=rng_state_size, dim2=chains
    type(rng_t), dimension(:), allocatable :: rng_1, rng_2, rng_3

    ! Dummies
    REAL(DP), DIMENSION(:, :, :), ALLOCATABLE :: tmp
    integer(I4) :: idummy
    logical :: oddsSwitch1, oddsSwitch2
    character(100) :: str
    ! FOR BURN-IN AND MCMC
    REAL(DP), DIMENSION(:, :, :), ALLOCATABLE :: mcmc_paras_3d        ! array to save para values of MCMC runs,
    !                                                                ! dim1=sets, dim2=paras, dim3=chain
    integer(I4) :: i
    integer(I4), dimension(:), allocatable :: Ipos, Ineg
    logical :: iStop
    INTEGER(I4) :: ParaSelectMode       ! how many parameters are changed per jump
    INTEGER(I4) :: iter_burnin          ! number fo iterations before checking ac_ratio
    INTEGER(I4) :: iter_mcmc            ! number fo iterations for posterior sampling
    INTEGER(I4) :: chains               ! number of parallel mcmc chains
    INTEGER(I4) :: chain                ! counter for chains, 1...chains
    REAL(DP) :: accMult              ! acceptance multiplier for stepsize
    REAL(DP) :: rejMult              ! rejection multiplier for stepsize
    LOGICAL, DIMENSION(size(para, 1)) :: ChangePara           ! logical array to switch if parameter is changed
    INTEGER(I4) :: trial                ! number of trials for burn-in
    REAL(DP), DIMENSION(size(para, 1)) :: stepsize             ! stepsize adjusted by burn-in and used by mcmc
    REAL(DP), DIMENSION(1000) :: dummy_stepsize       ! dummy stepsize (only for namelist)
    REAL(DP), DIMENSION(size(para, 1)) :: paraold              ! old parameter set
    REAL(DP), DIMENSION(size(para, 1)) :: paranew              ! new parameter set
    REAL(DP), DIMENSION(size(para, 1)) :: parabest             ! best parameter set overall
    REAL(DP), DIMENSION(1000) :: dummy_parabest       ! dummy parabest (only for namelist)
    REAL(DP), DIMENSION(size(para, 1)) :: initial_paraset_mcmc ! best parameterset found in burn-in
    REAL(DP), DIMENSION(1000) :: dummy_initial_paraset_mcmc ! dummy initial_paraset_mcmc (only for namelist)
    REAL(DP) :: likeliold            ! likelihood of old parameter set
    REAL(DP) :: likelinew            ! likelihood of new parameter set
    REAL(DP) :: likelibest           ! likelihood of best parameter set overall
    INTEGER(I4) :: markov               ! counter for markov chain
    REAL(DP), DIMENSION(:, :), ALLOCATABLE :: burnin_paras_part    ! accepted parameter sets of one MC in burn-in
    REAL(DP) :: oddsRatio            ! ratio of likelihoods = likelinew/likeliold
    REAL(DP), dimension(:), allocatable :: accRatio             ! acceptance ratio = (pos/neg) accepted/iter_burnin
    REAL(DP) :: accratio_stddev      ! stddev of accRatios in history
    REAL(DP), DIMENSION(:), ALLOCATABLE :: history_accratio     ! history of 'good' acceptance ratios
    INTEGER(I4) :: accratio_n           ! number of 'good' acceptance ratios

    ! for checking convergence of MCMC
    real(dp), allocatable, dimension(:) :: sqrtR
    real(dp), allocatable, dimension(:) :: vDotJ
    real(dp), allocatable, dimension(:) :: s2
    real(dp) :: vDotDot
    real(dp) :: B
    real(dp) :: W
    integer(i4) :: n_start, n_end, iPar
    LOGICAL :: converged            ! if MCMC already converged

    ! for OMP
    integer(i4) :: n_threads

    namelist /restartnml1/ &
            n, printflag, dummy_maskpara, loglike, skip_burnin, &
            iStop, ParaSelectMode, iter_burnin, &
            iter_mcmc, chains, accMult, rejMult, trial, dummy_stepsize, &
            dummy_parabest, likelibest, dummy_initial_paraset_mcmc, &
            accratio_stddev, &
            accratio_n, vDotDot, B, W, converged, &
            n_threads, &
            itmp_file, istmp_file, rng_algorithm, rng_state_version

    namelist /restartnml2/ &
            truepara, seeds, save_state_1, save_state_2, save_state_3, &
            iPos, iNeg, mcmc_paras_3d, &
            accRatio, &
            sqrtR, vDotJ, s2

    ! CHECKING OPTIONALS

    if (present(restart)) then
      irestart = restart
    else
      irestart = .false.
    end if
    rng_algorithm = 'xoshiro256**'
    rng_state_version = 1_i4

    if (present(restart_file)) then
      isrestart_file = restart_file
    else
      isrestart_file = 'mo_mcmc.restart'
    end if

    if (.not. irestart) then

      if (present(tmp_file)) then
        itmp_file = .true.
        istmp_file = tmp_file
      else
        itmp_file = .false.
        istmp_file = ''
      end if

      if (present(loglike_in)) then
        loglike = loglike_in
      else
        loglike = .false.
      end if

      if (present(maskpara_in)) then
        if (count(maskpara_in) .eq. 0_i4) then
          call error_message('Input argument maskpara: At least one element has to be true')
        else
          maskpara = maskpara_in
        end if
      else
        maskpara = .true.
      end if

      allocate (truepara(count(maskpara)))
      idummy = 0_i4
      do i = 1, size(para, 1)
        if (maskpara(i)) then
          idummy = idummy + 1_i4
          truepara(idummy) = i
        end if
      end do

      n = size(truepara, 1)

      if (present(ParaSelectMode_in)) then
        ParaSelectMode = ParaSelectMode_in
      else
        ! change only one parameter per jump
        ParaSelectMode = 2_i4
      end if

      ! after how many iterations do we compute ac_ratio???
      if (present(iter_burnin_in)) then
        if (iter_burnin_in .le. 0_i4)  then
          call error_message('Input argument iter_burn_in must be greater than  0!')
        else
          iter_burnin = iter_burnin_in
        end if
      else
        iter_burnin = Max(250_i4, 1000_i4 * n)
      end if

      ! how many iterations ('jumps') are performed in MCMC
      ! iter_mcmc_in is handled later properly (after acceptance ratio of burn_in is known)
      if (present(iter_mcmc_in)) then
        if (iter_mcmc_in .le. 0_i4)  then
          call error_message('Input argument iter_mcmc must be greater than  0!')
        else
          iter_mcmc = iter_mcmc_in
        end if
      else
        iter_mcmc = 1000_i4 * n
      end if

      if (present(chains_in)) then
        if (chains_in .lt. 2_i4) &
          call error_message('Input argument chains must be at least 2!')
        chains = chains_in
      else
        chains = 5_i4
      end if

      if (present(stepsize_in)) then
        stepsize = stepsize_in
        skip_burnin = .true.
      else
        skip_burnin = .false.
      end if

      if (present(printflag_in)) then
        printflag = printflag_in
      else
        printflag = .false.
      end if

      n_threads = 1
      !$  call message('--------------------------------------------------')
      !$  call message(' This program is parallel.')
      !$OMP parallel
      !$OMP single
      !$    n_threads = OMP_GET_NUM_THREADS()
      !$OMP end single nowait
      !$OMP end parallel
      !$  write(diagnostic_text, *) ' ',chains,' MCMC chains will run in ',n_threads,' threads'
      !$  call message(trim(diagnostic_text))
      !$  call message('--------------------------------------------------')

      if (printflag) then
        write(diagnostic_text, *) 'Following parameters will be sampled with MCMC: ', truepara
        call message(trim(diagnostic_text))
      end if

      allocate(seeds(chains, 3))
      allocate(save_state_1(rng_state_size, chains))
      allocate(save_state_2(rng_state_size, chains))
      allocate(save_state_3(rng_state_size, chains))
      allocate(rng_1(chains), rng_2(chains), rng_3(chains))
      allocate(Ipos(chains), Ineg(chains), accRatio(chains))
      allocate(vDotJ(chains), s2(chains))
      allocate(sqrtR(size(para)))

      Ipos = -9999
      Ineg = -9999
      accRatio = -9999.0_dp
      vDotJ = -9999.0_dp
      s2 = -9999.0_dp
      sqrtR = -9999.0_dp

      if (present(seed_in)) then
        seeds(1, :) = (/ seed_in, seed_in + 1000_i8, seed_in + 2000_i8 /)
      else
        ! Seeds depend on actual time
        call get_timeseed(seeds(1, 1))
        seeds(1, 2 : 3) = [seeds(1, 1) + 1000_i8, seeds(1, 1) + 2000_i8]
      end if
      do chain = 2, chains
        seeds(chain, :) = seeds(chain - 1_i4, :) + 3000_i8
      end do

      do chain = 1, chains
        call rng_1(chain)%initialize(seeds(chain, 1))
        call rng_2(chain)%initialize(seeds(chain, 2))
        call rng_3(chain)%initialize(seeds(chain, 3))
        call rng_1(chain)%uniform(RN1)
        call rng_2(chain)%uniform(RN2)
        call rng_3(chain)%normal(RN3)
      end do
      seeds = 0_i8

      parabest = para

      ! initialize likelihood
      likelibest = objective%evaluate(parabest)

      ! initialize variables for burn-in
      accMult = 1.01_dp
      rejMult = 0.99_dp
      accratio_stddev = 0.0_dp
      accratio_n = 0_i4
      if (skip_burnin) then
        trial = 0_i4
        iStop = .true.
      else
        trial = 1_i4
        iStop = .false.
      end if

      !----------------------------------------------------------------------
      ! (1) BURN IN
      !----------------------------------------------------------------------

      if (.not. skip_burnin) then

        if (printflag) then
          call message('')
          call message('--------------------------------------------------')
          write(diagnostic_text, *) 'Starting Burn-In   (iter_burnin = ', iter_burnin, ')'
          call message(trim(diagnostic_text))
          call message('--------------------------------------------------')
          call message('')
        end if

        ! INITIALIZATION

        ! probably too large, but large enough to store values of one markovchain
        allocate(burnin_paras_part(iter_burnin, size(para)))

        if (allocated(burnin_paras))     deallocate(burnin_paras)
        if (allocated(history_accRatio)) deallocate(history_accRatio)

        ! parabestChanged = .false.
        stepsize = 1.0_dp
        trial = 1_i4
        iStop = .false.

        if (printflag) then
          call message(' ')
          call message('Start Burn-In with: ')
          write(diagnostic_text, *) '   parabest   = ', parabest
          call message(trim(diagnostic_text))
          write(diagnostic_text, *) '   likelihood = ', likelibest
          call message(trim(diagnostic_text))
          call message(' ')
        end if

        ! ----------------------------------------------------------------------------------
        ! repeats until convergence of acceptance ratio or better parameter set was found
        ! ----------------------------------------------------------------------------------
        convergedBURNIN : do while (.not. iStop)

          Ipos = 0_i4   ! positive accepted
          Ineg = 0_i4   ! negative accepted
          paraold = parabest
          likeliold = likelibest

          ! -------------------------------------------------------------------------------
          ! do a short-cut MCMC
          ! -------------------------------------------------------------------------------
          markovchain : do markov = 1, iter_burnin

            ! (A) Generate new parameter set
            ChangePara = .false.
            paranew = paraold
            ! using RN from chain #1
            call GenerateNewParameterset_dp(ParaSelectMode, paraold, truepara, rangePar, stepsize, &
                    rng_2(1), &
                    rng_3(1), &
                    paranew, ChangePara)

            ! (B) new likelihood
            likelinew = objective%evaluate(paranew)

            oddsSwitch1 = .false.
            if (loglike) then
              oddsRatio = likelinew - likeliold
              if (oddsRatio .gt. 0.0_dp) oddsSwitch1 = .true.
            else
              oddsRatio = likelinew / likeliold
              if (oddsRatio .gt. 1.0_dp) oddsSwitch1 = .true.
            end if

            ! (C) Accept or Reject?
            If (oddsSwitch1) then

              ! positive accept
              Ipos(1) = Ipos(1) + 1_i4
              paraold = paranew
              likeliold = likelinew
              where (changePara)
                stepsize = stepsize * accMult
              end where
              if (likelinew .gt. likelibest) then
                parabest = paranew
                likeliold = likelinew
                likelibest = likelinew
                !
                call message('')
                write(diagnostic_text, *) 'best para changed: ', paranew
                call message(trim(diagnostic_text))
                write(diagnostic_text, *) 'likelihood new:    ', likelinew
                call message(trim(diagnostic_text))
                call message('')
              end if
              burnin_paras_part(Ipos(1) + Ineg(1), :) = paranew(:)

            else

              call rng_1(1)%uniform(RN1)
              oddsSwitch2 = .false.
              if (loglike) then
                if (oddsRatio .lt. -700.0_dp) oddsRatio = -700.0_dp     ! to avoid underflow
                if (rn1 .lt. exp(oddsRatio)) oddsSwitch2 = .true.
              else
                if (rn1 .lt. oddsRatio)      oddsSwitch2 = .true.
              end if

              If (oddsSwitch2) then

                ! negative accept
                Ineg(1) = Ineg(1) + 1_i4
                paraold = paranew
                likeliold = likelinew
                where (changePara)
                  stepsize = stepsize * accMult
                end where
                burnin_paras_part(Ipos(1) + Ineg(1), :) = paranew(:)

              else

                ! reject
                where (changePara)
                  stepsize = stepsize * rejMult
                end where

              end if

            end if

          end do markovchain

          accRatio(1) = real(Ipos(1) + Ineg(1), dp) / real(iter_burnin, dp)
          if (printflag) then
            write(str, '(A,I03,A)') '(A7,I4,A15,F5.3,A17,', size(para, 1), '(E9.2,1X),A1)'
            write(diagnostic_text, str) 'trial #', trial, '   acc_ratio = ', accRatio(1), '     (stepsize = ', stepsize, ')'
            call message(trim(diagnostic_text))
          end if

          if (Ipos(1) + Ineg(1) .gt. 0_i4) then
            call append(burnin_paras, burnin_paras_part(1 : Ipos(1) + Ineg(1), :))
          end if

          ! adjust acceptance multiplier
          if (accRatio(1) .lt. 0.234_dp) accMult = accMult * 0.99_dp
          if (accRatio(1) .gt. 0.441_dp) accMult = accMult * 1.01_dp

          ! store good accRatios in history and delete complete history if bad one appears
          if (accRatio(1) .lt. 0.234_dp .or. accRatio(1) .gt. 0.441_dp) then
            if(allocated(history_accRatio)) deallocate(history_accRatio)
          else
            call append(history_accRatio, accRatio(1))
          end if

          ! if in history more than 10 values, check for mean and variance
          if (allocated(history_accRatio)) then
            accRatio_n = size(history_accRatio, 1)
            if (accRatio_n .ge. 10_i4) then
              idummy = accRatio_n - 9_i4
              accRatio_stddev = stddev(history_accRatio(idummy : accRatio_n))

              ! Check of Convergence
              if ((accRatio_stddev .lt. Sqrt(1._dp / 12._dp * 0.05_dp**2))) then
                iStop = .true.
                if (printflag) then
                  call message('')
                  write(diagnostic_text, *) 'STOP BURN-IN with accaptence ratio of ', history_accRatio(accRatio_n)
                  call message(trim(diagnostic_text))
                  write(diagnostic_text, *) 'final stepsize:           ', stepsize
                  call message(trim(diagnostic_text))
                  write(diagnostic_text, *) 'best parameter set found: ', parabest
                  call message(trim(diagnostic_text))
                  write(diagnostic_text, *) 'with likelihood:          ', likelibest
                  call message(trim(diagnostic_text))
                end if
              end if

            end if
          end if

          trial = trial + 1_i4

        end do convergedBURNIN

        ! end do betterParaFound

      end if ! no burn-in skip
      !
      ! ------------------------------------
      ! start initializing things for MCMC, i.e. initialization and allocation
      ! necessary for MCMC restart file
      ! ------------------------------------

      ! allocate arrays which will be used later
      allocate(mcmc_paras_3d(iter_mcmc, size(para), chains))
      mcmc_paras_3d = -9999.0_dp

      vDotDot = -9999.0_dp
      B = -9999.0_dp
      W = -9999.0_dp

      ! just to be sure that all chains start with same initial parameter set
      ! in both parallel and sequential mode
      ! (although in between a new parabest will be found in chains)
      initial_paraset_mcmc = parabest

      Ipos(:) = 0_i4   ! positive accepted
      Ineg(:) = 0_i4   ! negative accepted

      ! if all parameters converged: Sqrt(R_i) < 1.1 (see Gelman et. al: Baysian Data Analysis, p. 331ff)
      converged = .False.

      ! transfer all array-like variables in namelist to fixed-size dummy-arrays
      dummy_maskpara = .false.
      dummy_maskpara(1 : size(para, 1)) = maskpara
      dummy_stepsize = -9999.0_dp
      dummy_stepsize(1 : size(para, 1)) = stepsize
      dummy_parabest = -9999.0_dp
      dummy_parabest(1 : size(para, 1)) = parabest
      dummy_initial_paraset_mcmc = -9999.0_dp
      dummy_initial_paraset_mcmc(1 : size(para, 1)) = initial_paraset_mcmc

      do chain = 1, chains
        call rng_1(chain)%get_state(save_state_1(:, chain))
        call rng_2(chain)%get_state(save_state_2(:, chain))
        call rng_3(chain)%get_state(save_state_3(:, chain))
      end do

      ! write restart
      open(999, file = isrestart_file, status = 'unknown', action = 'write', delim = 'QUOTE')
      write(999, restartnml1)
      write(999, restartnml2)
      close(999)

    else ! --> here starts the restart case

      ! read 1st namelist with allocated/scalar variables
      rng_algorithm = ''
      rng_state_version = 0_i4
      open(999, file = isrestart_file, status = 'old', action = 'read', delim = 'QUOTE')
      read(999, nml = restartnml1)
      close(999)
      if (trim(rng_algorithm) /= 'xoshiro256**' .or. rng_state_version /= 1_i4) then
        call error_message('MCMC restart uses an unsupported RNG state; expected xoshiro256** state version 1.')
      end if

      ! transfer all array-like variables in namelist to fixed-size dummy-arrays
      maskpara = dummy_maskpara(1 : size(para, 1))
      stepsize = dummy_stepsize(1 : size(para, 1))
      parabest = dummy_parabest(1 : size(para, 1))
      initial_paraset_mcmc = dummy_initial_paraset_mcmc(1 : size(para, 1))

      ! allocate global arrays
      allocate(truepara(count(maskpara)))
      allocate(seeds(chains, 3))
      allocate(save_state_1(rng_state_size, chains))
      allocate(save_state_2(rng_state_size, chains))
      allocate(save_state_3(rng_state_size, chains))
      allocate(rng_1(chains), rng_2(chains), rng_3(chains))
      allocate(Ipos(chains), Ineg(chains), accRatio(chains))
      allocate(vDotJ(chains), s2(chains))
      allocate(sqrtR(size(para)))
      if (.not. converged) then
        if (present(iter_mcmc_in)) then
          allocate(mcmc_paras_3d(iter_mcmc - iter_mcmc_in, size(para), chains))
        else
          allocate(mcmc_paras_3d(iter_mcmc - 1000_i4 * n, size(para), chains))
        end if
      else
        allocate(mcmc_paras_3d(iter_mcmc, size(para), chains))
      end if

    end if

    !----------------------------------------------------------------------
    ! (2) MCMC
    !----------------------------------------------------------------------

    if (printflag) then
      call message('')
      call message('--------------------------------------------------')
      write(diagnostic_text, *) 'Starting MCMC  (chains = ', chains, ',   iter_mcmc = ', iter_mcmc, ')'
      call message(trim(diagnostic_text))
      call message('--------------------------------------------------')
      call message('')
    end if

    convergedMCMC : do while (.not. converged)
      ! read restart
      open(999, file = isrestart_file, status = 'unknown', action = 'read', delim = 'QUOTE')
      read(999, restartnml1)
      read(999, restartnml2)
      close(999)
      do chain = 1, chains
        call rng_1(chain)%set_state(save_state_1(:, chain))
        call rng_2(chain)%set_state(save_state_2(:, chain))
        call rng_3(chain)%set_state(save_state_3(:, chain))
      end do

      ! transfer all array-like variables in namelist to fixed-size dummy-arrays
      maskpara = dummy_maskpara(1 : size(para, 1))
      stepsize = dummy_stepsize(1 : size(para, 1))
      parabest = dummy_parabest(1 : size(para, 1))
      initial_paraset_mcmc = dummy_initial_paraset_mcmc(1 : size(para, 1))

      ! resize mcmc_paras_3d
      ! iter_mcmc was increased  --> indicates new length of mcmc_paras_3d
      ! Minval(Ipos+Ineg)        --> indicates old length of mcmc_paras_3d
      idummy = minval(Ipos + Ineg)
      if ((iter_mcmc - idummy) > 0) then
        allocate(tmp(idummy, size(para), chains))
        tmp(:, :, :) = mcmc_paras_3d(1 : idummy, :, :)
        deallocate(mcmc_paras_3d)
        allocate(mcmc_paras_3d(iter_mcmc, size(para), chains))
        mcmc_paras_3d(1 : idummy, :, :) = tmp(:, :, :)
        deallocate(tmp)
      end if

      !$OMP parallel default(shared) &
      !$OMP private(chain, paraold, paranew, likeliold, likelinew, oddsSwitch1, oddsSwitch2, RN1, oddsRatio, ChangePara, diagnostic_text)
      !$OMP do
      parallelchain : do chain = 1, chains

        if (Ipos(chain) + Ineg(chain) .eq. 0_i4) then
          paraold = initial_paraset_mcmc ! = parabest of burn-in
        else
          paraold = mcmc_paras_3d(Ipos(chain) + Ineg(chain), :, chain)
        end if
        likeliold = objective%evaluate(paraold)

        markovchainMCMC : do

          ! (A) Generate new parameter set
          ChangePara = .false.
          paranew = paraold

          call GenerateNewParameterset_dp(ParaSelectMode, paraold, truepara, rangePar, stepsize, &
                  rng_2(chain), &
                  rng_3(chain), &
                  paranew, ChangePara)

          ! (B) new likelihood
          likelinew = objective%evaluate(paranew)
          oddsSwitch1 = .false.
          if (loglike) then
            oddsRatio = likelinew - likeliold
            if (oddsRatio .gt. 0.0_dp) oddsSwitch1 = .true.
          else
            oddsRatio = likelinew / likeliold
            if (oddsRatio .gt. 1.0_dp) oddsSwitch1 = .true.
          end if

          ! (C) Accept or Reject?
          If (oddsSwitch1) then

            ! positive accept
            Ipos(chain) = Ipos(chain) + 1_i4
            paraold = paranew
            likeliold = likelinew
            mcmc_paras_3d(Ipos(chain) + Ineg(chain), :, chain) = paranew(:)

            if (printflag) then
              if ((Ipos(chain) + Ineg(chain) .gt. 0_i4) .and. &
                      (mod(Ipos(chain) + Ineg(chain), 10000_i4)) .eq. 0) then
                write(diagnostic_text, *) 'Chain ', chain, ': Done ', Ipos(chain) + Ineg(chain), ' samples ...'
                call message(trim(diagnostic_text))
              end if
            end if

            ! If the following code block is not commented
            ! then mcmc can be used as an optimiser as well
            ! and not 'only' for determination of parameter uncertainties.
            ! However, then the serial and the parallel versions give different results.
            ! if (likelinew .gt. likelibest) then
            !    parabest   = paranew
            !    likelibest = likelinew
            !    if (printflag) then
            !       write(*,*) ''
            !       write(*,*) 'best para changed: ',paranew
            !       write(*,*) 'likelihood new:    ',likelinew
            !       write(*,*) ''
            !    end if
            ! end if

          else

            call rng_1(chain)%uniform(RN1)
            oddsSwitch2 = .false.
            if (loglike) then
              if (rn1 .lt. exp(oddsRatio)) oddsSwitch2 = .true.
            else
              if (rn1 .lt. oddsRatio)      oddsSwitch2 = .true.
            end if

            If (oddsSwitch2) then

              ! negative accept
              Ineg(chain) = Ineg(chain) + 1_i4
              paraold = paranew
              likeliold = likelinew
              mcmc_paras_3d(Ipos(chain) + Ineg(chain), :, chain) = paranew(:)

              if (printflag) then
                if ((Ipos(chain) + Ineg(chain) .gt. 0_i4) .and. &
                        (mod(Ipos(chain) + Ineg(chain), 10000_i4)) .eq. 0) then
                  write(diagnostic_text, *) 'Chain ', chain, ': Done ', Ipos(chain) + Ineg(chain), ' samples ...'
                  call message(trim(diagnostic_text))
                end if
              end if

            end if

          end if

          ! enough samples were found
          if ((Ipos(chain) + Ineg(chain) .gt. 0_i4) .and. &
                  (mod(Ipos(chain) + Ineg(chain), iter_mcmc) .eq. 0_i4)) exit

        end do markovchainMCMC

      end do parallelchain
      !$OMP end do
      !$OMP end parallel

#ifdef FORCES_WITH_NETCDF
      ! write parameter sets to temporal file
      if (itmp_file) then
        do chain = 1, chains
          if (present(iter_mcmc_in)) then
            call write_mcmc_tmp_netcdf(istmp_file, chain, &
                    mcmc_paras_3d(iter_mcmc - iter_mcmc_in + 1_i4 : iter_mcmc, :, chain))
          else
            call write_mcmc_tmp_netcdf(istmp_file, chain, &
                    mcmc_paras_3d(iter_mcmc - (1000_i4 * n) + 1_i4 : iter_mcmc, :, chain))
          end if
        end do
      end if
#else
      if (itmp_file) &
        call warn_message("MCMC: FORCES was compiled without NetCDF support but you set 'tmp_file'; skipping temporary output")
#endif

      ! test for convergence: Gelman et. al: Baysian Data Analysis, p. 331ff
      !    sqrt(R) = sqrt( ( (n-1)/n * W + 1/n * B ) / W ) < 1.1 for each parameter
      !    n ... last half of the sequence
      !    W ... within sequence variance
      !    B ... between chain variance

      if (printflag) then
        call message(' ')
        call message('Checking for convergence ....')
      end if
      sqrtR = 0.0_dp
      n_end = minval(Ipos + Ineg)
      n_start = n_end / 2_i4 + 1_i4

      do iPar = 1, size(truepara)

        ! Between chain variances
        do chain = 1, chains
          vDotJ(chain) = 1.0_dp / real(n_end - n_start + 1_i4, dp) * &
                  sum(mcmc_paras_3d(n_start : n_end, truepara(iPar), chain))
        end do
        vDotDot = 1.0_dp / real(chains, dp) * sum(vDotJ)
        B = real(n_end - n_start + 1_i4, dp) / real(chains - 1_i4, dp) * &
                sum((vDotJ - vDotDot) * (vDotJ - vDotDot))

        ! Within chain variances
        do chain = 1, chains
          s2(chain) = 1.0_dp / real(n_end - n_start, dp) * &
                  sum((mcmc_paras_3d(n_start : n_end, truepara(iPar), chain) - vDotJ(chain))**2)
        end do
        W = 1.0_dp / real(chains, dp) * Sum(s2)

        ! ratio sqrtR
        if ((w .lt. tiny(1.0_dp)) .and. (b .lt. tiny(1.0_dp))) then
          ! Mathematica says that this is the limit, if w and b both go to zero
          sqrtR(truepara(iPar)) = sqrt(real(n_end - n_start, dp) / real(n_end - n_start + 1_i4, dp))
        else if (w .lt. tiny(1.0_dp)) then
          sqrtR(truepara(iPar)) = 2.0_dp ! sentinal failing value, if W is zero but B is not zero
        else
          sqrtR(truepara(iPar)) = real(n_end - n_start, dp) / real(n_end - n_start + 1_i4, dp) * W + &
                  1.0_dp / real(n_end - n_start + 1_i4, dp) * B
          sqrtR(truepara(iPar)) = sqrt(sqrtR(truepara(iPar)) / W)
        end if
      end do
      if (printflag) then
        do i = 1, size(para)
          if (sqrtR(i) .gt. 1.1_dp) then
            write(diagnostic_text, *) '   sqrtR para #', i, ' : ', sqrtR(i), '  <-- FAILED'
            call message(trim(diagnostic_text))
          else
            write(diagnostic_text, *) '   sqrtR para #', i, ' : ', sqrtR(i)
            call message(trim(diagnostic_text))
          end if
        end do
      end if
      if (all(sqrtR .lt. 1.1_dp)) then
        converged = .true.
        if (printflag) then
          call message('   --> converged (all less than 1.1)')
          call message(' ')
        end if
      else
        ! increase number of iterations
        if (present(iter_mcmc_in)) then
          iter_mcmc = iter_mcmc + iter_mcmc_in
        else
          iter_mcmc = iter_mcmc + 1000_i4 * n
        end if

        if (printflag) then
          call message('   --> not converged (not all less than 1.1)')
          write(diagnostic_text, *) '       increasing iterations to ', iter_mcmc
          call message(trim(diagnostic_text))
          call message(' ')
        end if
      end if

      ! transfer all array-like variables in namelist to fixed-size dummy-arrays
      dummy_maskpara = .false.
      dummy_maskpara(1 : size(para, 1)) = maskpara
      dummy_stepsize = -9999.0_dp
      dummy_stepsize(1 : size(para, 1)) = stepsize
      dummy_parabest = -9999.0_dp
      dummy_parabest(1 : size(para, 1)) = parabest
      dummy_initial_paraset_mcmc = -9999.0_dp
      dummy_initial_paraset_mcmc(1 : size(para, 1)) = initial_paraset_mcmc

      do chain = 1, chains
        call rng_1(chain)%get_state(save_state_1(:, chain))
        call rng_2(chain)%get_state(save_state_2(:, chain))
        call rng_3(chain)%get_state(save_state_3(:, chain))
      end do

      ! write restart
      open(999, file = isrestart_file, status = 'unknown', action = 'write', delim = 'QUOTE')
      write(999, restartnml1)
      write(999, restartnml2)
      close(999)

    end do convergedMCMC

    ! read restart
    open(999, file = isrestart_file, status = 'unknown', action = 'read', delim = 'QUOTE')
    read(999, restartnml1)
    read(999, restartnml2)
    close(999)

    ! transfer all array-like variables in namelist to fixed-size dummy-arrays
    maskpara = dummy_maskpara(1 : size(para, 1))
    stepsize = dummy_stepsize(1 : size(para, 1))
    parabest = dummy_parabest(1 : size(para, 1))
    initial_paraset_mcmc = dummy_initial_paraset_mcmc(1 : size(para, 1))

    ! reshape of mcmc_paras_3d: return only 2d matrix mcmc_paras
    allocate(mcmc_paras(size(mcmc_paras_3d, 1) * size(mcmc_paras_3d, 3), size(mcmc_paras_3d, 2)))
    do chain = 1, chains
      mcmc_paras((chain - 1_i4) * size(mcmc_paras_3d, 1) + 1_i4 : chain * size(mcmc_paras_3d, 1), :) = mcmc_paras_3d(:, :, chain)
    end do

    RETURN
  END SUBROUTINE mcmc_dp

  SUBROUTINE mcmc_stddev_dp(objective, para, rangePar, &   ! obligatory IN
          mcmc_paras, burnin_paras, &   ! obligatory OUT
          seed_in, printflag_in, maskpara_in, &   ! optional IN
          tmp_file, &   ! optional IN : filename for temporal output of
          !                                             !               MCMC parasets
          loglike_in, &   ! optional IN : true if loglikelihood is given
          ParaSelectMode_in, &   ! optional IN : (=1) half, (=2) one, (=3) all
          iter_burnin_in, &   ! optional IN : markov length of (1) burn-in
          iter_mcmc_in, &   ! optional IN : markov length of (2) mcmc
          chains_in, &   ! optional IN : number of parallel chains of MCMC
          stepsize_in)                                  ! optional_IN : stepsize for each param. (no burn-in)

    IMPLICIT NONE

    class(optimizee), intent(inout) :: objective

    REAL(DP), DIMENSION(:, :), INTENT(IN) :: rangePar           ! range for each parameter
    REAL(DP), DIMENSION(:), INTENT(IN) :: para               ! initial parameter i
    INTEGER(I8), OPTIONAL, INTENT(IN) :: seed_in           ! Seeds of random numbers: dim1=chains, dim2=3
    !                                                                ! (DEFAULT: Get_timeseed)
    LOGICAL, OPTIONAL, INTENT(IN) :: printflag_in       ! If command line output is written (.true.)
    !                                                                ! (DEFAULT: .false.)
    LOGICAL, OPTIONAL, DIMENSION(size(para, 1)), &
            INTENT(IN) :: maskpara_in                                ! true if parameter will be optimized
    !                                                                ! false if parameter is discarded in optimization
    !                                                                ! DEFAULT = .true.
    LOGICAL, OPTIONAL, INTENT(IN) :: loglike_in         ! true if loglikelihood is given instead of likelihood
    !                                                                ! DEFAULT: .false.
    INTEGER(I4), OPTIONAL, INTENT(IN) :: ParaSelectMode_in  ! how many parameters changed per iteration:
    !                                                                !   1: half of the parameters
    !                                                                !   2: only one (DEFAULT)
    !                                                                !   3: all
    INTEGER(I4), OPTIONAL, INTENT(IN) :: iter_burnin_in     ! # iterations before checking ac_ratio
    !                                                                ! DEFAULT= MIN(250, 20_i4*n)
    INTEGER(I4), OPTIONAL, INTENT(IN) :: iter_mcmc_in       ! # iterations per chain for posterior sampling
    !                                                                ! DEFAULT= 1000_i4*n
    INTEGER(I4), OPTIONAL, INTENT(IN) :: chains_in          ! number of parallel mcmc chains
    !                                                                ! DEFAULT= 5_i4
    REAL(DP), OPTIONAL, DIMENSION(size(para, 1)), &
            INTENT(IN) :: stepsize_in                                ! stepsize for each parameter
    !                                                                ! if given burn-in is discarded
    CHARACTER(len = *), OPTIONAL, INTENT(IN) :: tmp_file           ! filename for temporal data saving: every iter_mcmc_in
    !                                                                ! iterations parameter sets are appended to this file
    !                                                                ! the number of the chain will be prepended to filename
    !                                                                ! DEFAULT= no file writing
    REAL(DP), DIMENSION(:, :), ALLOCATABLE, INTENT(OUT) :: mcmc_paras
    !                                                                ! array to save para values of MCMC runs,
    !                                                                ! dim1=sets of all chains, dim2=paras
    REAL(DP), DIMENSION(:, :), ALLOCATABLE, INTENT(OUT) :: burnin_paras
    character(len=32000) :: diagnostic_text ! Local reusable diagnostic formatting buffer
    !                                                                ! array to save para values of Burn in run


    ! local variables
    INTEGER(I4) :: n           ! Number of parameters
    LOGICAL :: printflag   ! If command line output is written
    LOGICAL, DIMENSION(size(para, 1)) :: maskpara    ! true if parameter will be optimized
    INTEGER(I4), DIMENSION(:), ALLOCATABLE :: truepara    ! indexes of parameters to be optimized
    LOGICAL :: loglike     ! if loglikelihood is given

    ! for random numbers
    INTEGER(I8), dimension(:, :), allocatable :: seeds             ! Seeds of random numbers: dim1=chains, dim2=3
    REAL(DP) :: RN1, RN2, RN3     ! Random numbers
    type(rng_t), dimension(:), allocatable :: rng_1, rng_2, rng_3

    ! Dummies
    REAL(DP), DIMENSION(:, :, :), ALLOCATABLE :: tmp
    integer(I4) :: idummy
    logical :: oddsSwitch1, oddsSwitch2
    character(100) :: str
    ! FOR BURN-IN AND MCMC
    REAL(DP), DIMENSION(:, :, :), ALLOCATABLE :: mcmc_paras_3d     ! array to save para values of MCMC runs,
    !                                                                   ! dim1=sets, dim2=paras, dim3=chain
    integer(I4) :: i
    integer(I4), dimension(:), allocatable :: Ipos, Ineg
    logical :: iStop
    INTEGER(I4) :: ParaSelectMode    ! how many parameters are changed per jump
    INTEGER(I4) :: iter_burnin       ! number fo iterations before checking ac_ratio
    INTEGER(I4) :: iter_mcmc         ! number fo iterations for posterior sampling
    INTEGER(I4) :: chains            ! number of parallel mcmc chains
    INTEGER(I4) :: chain             ! counter for chains, 1...chains
    REAL(DP) :: accMult           ! acceptance multiplier for stepsize
    REAL(DP) :: rejMult           ! rejection multiplier for stepsize
    LOGICAL, DIMENSION(size(para, 1)) :: ChangePara        ! logical array to switch if parameter is changed
    INTEGER(I4) :: trial             ! number of trials for burn-in
    REAL(DP), DIMENSION(size(para, 1)) :: stepsize          ! stepsize adjusted by burn-in and used by mcmc
    REAL(DP), DIMENSION(size(para, 1)) :: paraold           ! old parameter set
    REAL(DP), DIMENSION(size(para, 1)) :: paranew           ! new parameter set
    REAL(DP), DIMENSION(size(para, 1)) :: parabest          ! best parameter set overall
    REAL(DP), DIMENSION(size(para, 1)) :: initial_paraset_mcmc ! best parameterset found in burn-in
    REAL(DP) :: stddev_data       ! approximated stddev of data for best paraset found
    LOGICAL :: parabestChanged   ! if better parameter set was found during burn-in
    REAL(DP) :: likeliold         ! likelihood of old parameter set
    REAL(DP) :: likelinew         ! likelihood of new parameter set
    REAL(DP) :: likelibest        ! likelihood of best parameter set overall
    REAL(DP) :: stddev_new        ! standard deviation of errors with current parameter set
    REAL(DP) :: likeli_new        ! likelihood using stddev_new instead of stddev_data
    INTEGER(I4) :: markov            ! counter for markov chain
    REAL(DP), DIMENSION(:, :), ALLOCATABLE :: burnin_paras_part ! accepted parameter sets of one MC in burn-in
    REAL(DP) :: oddsRatio         ! ratio of likelihoods = likelinew/likeliold
    REAL(DP), dimension(:), allocatable :: accRatio          ! acceptance ratio = (pos/neg) accepted/iter_burnin
    REAL(DP) :: accratio_stddev   ! stddev of accRatios in history
    REAL(DP), DIMENSION(:), ALLOCATABLE :: history_accratio  ! history of 'good' acceptance ratios
    INTEGER(I4) :: accratio_n        ! number of 'good' acceptance ratios
    !REAL(DP), DIMENSION(:,:), ALLOCATABLE          :: history_stepsize  ! history of 'good' stepsizes

    ! for checking convergence of MCMC
    real(dp), allocatable, dimension(:) :: sqrtR
    real(dp), allocatable, dimension(:) :: vDotJ
    real(dp), allocatable, dimension(:) :: s2
    real(dp) :: vDotDot
    real(dp) :: B
    real(dp) :: W
    integer(i4) :: n_start, n_end, iPar
    LOGICAL :: converged         ! if MCMC already converged

    ! for OMP
    !$  integer(i4)                           :: n_threads

    ! CHECKING OPTIONALS

    if (present(loglike_in)) then
      loglike = loglike_in
    else
      loglike = .false.
    end if

    if (present(maskpara_in)) then
      if (count(maskpara_in) .eq. 0_i4) then
        call error_message('Input argument maskpara: At least one element has to be true')
      else
        maskpara = maskpara_in
      end if
    else
      maskpara = .true.
    end if

    allocate (truepara(count(maskpara)))
    idummy = 0_i4
    do i = 1, size(para, 1)
      if (maskpara(i)) then
        idummy = idummy + 1_i4
        truepara(idummy) = i
      end if
    end do

    n = size(truepara, 1)

    if (present(ParaSelectMode_in)) then
      ParaSelectMode = ParaSelectMode_in
    else
      ! change only one parameter per jump
      ParaSelectMode = 2_i4
    end if

    ! after how many iterations do we compute ac_ratio???
    if (present(iter_burnin_in)) then
      if (iter_burnin_in .le. 0_i4)  then
        call error_message('Input argument iter_burn_in must be greater than  0!')
      else
        iter_burnin = iter_burnin_in
      end if
    else
      iter_burnin = Max(250_i4, 1000_i4 * n)
    end if

    ! how many iterations ('jumps') are performed in MCMC
    ! iter_mcmc_in is handled later properly (after acceptance ratio of burn_in is known)
    if (present(iter_mcmc_in)) then
      if (iter_mcmc_in .le. 0_i4)  then
        call error_message('Input argument iter_mcmc must be greater than  0!')
      else
        iter_mcmc = iter_mcmc_in
      end if
    else
      iter_mcmc = 1000_i4 * n
    end if

    if (present(chains_in)) then
      if (chains_in .lt. 2_i4) &
        call error_message('Input argument chains must be at least 2!')
      chains = chains_in
    else
      chains = 5_i4
    end if

    if (present(stepsize_in)) then
      stepsize = stepsize_in
    end if

    if (present(printflag_in)) then
      printflag = printflag_in
    else
      printflag = .false.
    end if

    !$  call message('--------------------------------------------------')
    !$  call message(' This program is parallel.')
    !$OMP parallel
    !$OMP single
    !$    n_threads = OMP_GET_NUM_THREADS()
    !$OMP end single nowait
    !$OMP end parallel
    !$  write(diagnostic_text, *) ' ',chains,' MCMC chains will run in ',n_threads,' threads'
    !$  call message(trim(diagnostic_text))
    !$  call message('--------------------------------------------------')

    if (printflag) then
      write(diagnostic_text, *) 'Following parameters will be sampled with MCMC: ', truepara
      call message(trim(diagnostic_text))
    end if

    allocate(seeds(chains, 3))
    allocate(rng_1(chains), rng_2(chains), rng_3(chains))
    allocate(Ipos(chains), Ineg(chains), accRatio(chains))
    allocate(vDotJ(chains), s2(chains))
    allocate(sqrtR(size(para)))

    if (present(seed_in)) then
      seeds(1, :) = (/ seed_in, seed_in + 1000_i8, seed_in + 2000_i8 /)
    else
      ! Seeds depend on actual time
      call get_timeseed(seeds(1, 1))
      seeds(1, 2 : 3) = [seeds(1, 1) + 1000_i8, seeds(1, 1) + 2000_i8]
    end if
    do chain = 2, chains
      seeds(chain, :) = seeds(chain - 1_i4, :) + 3000_i8
    end do

    do chain = 1, chains
      call rng_1(chain)%initialize(seeds(chain, 1))
      call rng_2(chain)%initialize(seeds(chain, 2))
      call rng_3(chain)%initialize(seeds(chain, 3))
      call rng_1(chain)%uniform(RN1)
      call rng_2(chain)%uniform(RN2)
      call rng_3(chain)%normal(RN3)
    end do
    seeds = 0_i8

    parabest = para
    ! write(*,*) parabest

    ! initialize likelihood and sigma
    likelibest = objective%evaluate(parabest, 1.0_dp, stddev_new, likeli_new)
    likelibest = likeli_new
    stddev_data = stddev_new

    ! initialize variables for burn-in
    accMult = 1.01_dp
    rejMult = 0.99_dp
    accratio_stddev = 0.0_dp
    accratio_n = 0_i4
    if (present(stepsize_in)) then
      trial = 0_i4
      iStop = .true.
    else
      trial = 1_i4
      iStop = .false.
    end if

    !----------------------------------------------------------------------
    ! (1) BURN IN
    !----------------------------------------------------------------------

    if (.not. present(stepsize_in)) then
      if (printflag) then
        call message('')
        call message('--------------------------------------------------')
        write(diagnostic_text, *) 'Starting Burn-In   (iter_burnin = ', iter_burnin, ')'
        call message(trim(diagnostic_text))
        call message('--------------------------------------------------')
        call message('')
      end if

      ! INITIALIZATION

      ! probably too large, but large enough to store values of one markovchain
      allocate(burnin_paras_part(iter_burnin, size(para)))

      parabestChanged = .true.

      ! -------------------------------------------------------------------------------------
      ! restarts if a better parameter set was found in between
      ! -------------------------------------------------------------------------------------
      betterParaFound : do while (parabestChanged)

        if (allocated(burnin_paras))     deallocate(burnin_paras)
        if (allocated(history_accRatio)) deallocate(history_accRatio)

        parabestChanged = .false.
        stepsize = 1.0_dp
        trial = 1_i4
        iStop = .false.
        !stddev_data = stddev_function(parabest)
        !likelibest  = likelihood(parabest,stddev_data,stddev_new=stddev_new,likeli_new=likeli_new)
        !likelibest  = likeli_new
        !stddev_data = stddev_new

        if (printflag) then
          call message(' ')
          call message('Restart Burn-In with new approximation of std.dev. of data: ')
          write(diagnostic_text, *) '   parabest   = ', parabest
          call message(trim(diagnostic_text))
          write(diagnostic_text, *) '   stddev     = ', stddev_data
          call message(trim(diagnostic_text))
          write(diagnostic_text, *) '   likelihood = ', likelibest
          call message(trim(diagnostic_text))
          write(diagnostic_text, *) '   ssq        = ', -2.0_dp * stddev_data**2 * likelibest
          call message(trim(diagnostic_text))
          call message(' ')
        end if


        ! ----------------------------------------------------------------------------------
        ! repeats until convergence of acceptance ratio or better parameter set was found
        ! ----------------------------------------------------------------------------------
        convergedBURNIN : do while ((.not. iStop) .and. (.not. parabestChanged))

          Ipos = 0_i4   ! positive accepted
          Ineg = 0_i4   ! negative accepted
          paraold = parabest
          likeliold = likelibest !likelihood(paraold,stddev_data)

          ! -------------------------------------------------------------------------------
          ! do a short-cut MCMC
          ! -------------------------------------------------------------------------------
          markovchain : do markov = 1, iter_burnin

            ! (A) Generate new parameter set
            ChangePara = .false.
            paranew = paraold
            ! using RN from chain #1
            call GenerateNewParameterset_dp(ParaSelectMode, paraold, truepara, rangePar, stepsize, &
                    rng_2(1), &
                    rng_3(1), &
                    paranew, ChangePara)

            ! (B) new likelihood
            likelinew = objective%evaluate(paranew, stddev_data, stddev_new, likeli_new)

            oddsSwitch1 = .false.
            if (loglike) then
              oddsRatio = likelinew - likeliold
              if (oddsRatio .gt. 0.0_dp) oddsSwitch1 = .true.
            else
              oddsRatio = likelinew / likeliold
              if (oddsRatio .gt. 1.0_dp) oddsSwitch1 = .true.
            end if
            ! write(*,*) 'oddsRatio = ',oddsRatio

            ! (C) Accept or Reject?
            If (oddsSwitch1) then

              ! positive accept
              Ipos(1) = Ipos(1) + 1_i4
              paraold = paranew
              likeliold = likelinew
              where (changePara)
                stepsize = stepsize * accMult
              end where
              if (likelinew .gt. likelibest) then
                parabest = paranew
                likeliold = likeli_new !JM
                ! Here the sigma is reset!
                likelibest = likeli_new
                stddev_data = stddev_new
                !
                parabestChanged = .true.
                call message('')
                write(diagnostic_text, *) 'best para changed: ', paranew
                call message(trim(diagnostic_text))
                write(diagnostic_text, *) 'likelihood new:    ', likelinew
                call message(trim(diagnostic_text))
                call message('')
              end if
              burnin_paras_part(Ipos(1) + Ineg(1), :) = paranew(:)
              ! write(*,*) 'positive accept'

            else

              call rng_1(1)%uniform(RN1)
              oddsSwitch2 = .false.
              if (loglike) then
                if (oddsRatio .lt. -700.0_dp) oddsRatio = -700.0_dp     ! to avoid underflow
                if (rn1 .lt. exp(oddsRatio)) oddsSwitch2 = .true.
              else
                if (rn1 .lt. oddsRatio)      oddsSwitch2 = .true.
              end if

              If (oddsSwitch2) then

                ! negative accept
                Ineg(1) = Ineg(1) + 1_i4
                paraold = paranew
                likeliold = likelinew
                ! stddev_data     = stddev_new !JM
                where (changePara)
                  stepsize = stepsize * accMult
                end where
                burnin_paras_part(Ipos(1) + Ineg(1), :) = paranew(:)
                ! write(*,*) 'negative accept'

              else

                ! reject
                where (changePara)
                  stepsize = stepsize * rejMult
                end where
                ! write(*,*) 'reject'

              end if

            end if

            ! write(*,*) ''

          end do markovchain

          accRatio(1) = real(Ipos(1) + Ineg(1), dp) / real(iter_burnin, dp)
          if (printflag) then
            write(str, '(A,I03,A)') '(A7,I4,A15,F5.3,A17,', size(para, 1), '(E9.2,1X),A1)'
            write(diagnostic_text, str) 'trial #', trial, '   acc_ratio = ', accRatio(1), '     (stepsize = ', stepsize, ')'
            call message(trim(diagnostic_text))
          end if

          if (Ipos(1) + Ineg(1) .gt. 0_i4) then
            call append(burnin_paras, burnin_paras_part(1 : Ipos(1) + Ineg(1), :))
          end if

          ! adjust acceptance multiplier
          if (accRatio(1) .lt. 0.234_dp) accMult = accMult * 0.99_dp
          if (accRatio(1) .gt. 0.441_dp) accMult = accMult * 1.01_dp

          ! store good accRatios in history and delete complete history if bad one appears
          if (accRatio(1) .lt. 0.234_dp .or. accRatio(1) .gt. 0.441_dp) then
            if(allocated(history_accRatio)) deallocate(history_accRatio)
          else
            call append(history_accRatio, accRatio(1))
          end if

          ! if in history more than 10 values, check for mean and variance
          if (allocated(history_accRatio)) then
            accRatio_n = size(history_accRatio, 1)
            if (accRatio_n .ge. 10_i4) then
              idummy = accRatio_n - 9_i4
              accRatio_stddev = stddev(history_accRatio(idummy : accRatio_n))

              ! Check of Convergence
              if ((accRatio_stddev .lt. Sqrt(1._dp / 12._dp * 0.05_dp**2))) then
                iStop = .true.
                if (printflag) then
                  call message('')
                  write(diagnostic_text, *) 'STOP BURN-IN with accaptence ratio of ', history_accRatio(accRatio_n)
                  call message(trim(diagnostic_text))
                  write(diagnostic_text, *) 'final stepsize: ', stepsize
                  call message(trim(diagnostic_text))
                  if (parabestChanged) then
                    write(diagnostic_text, *) 'better parameter set was found: ', parabest
                    call message(trim(diagnostic_text))
                    write(diagnostic_text, *) 'with likelihood: ', likelibest
                    call message(trim(diagnostic_text))
                  end if
                end if
              end if

            end if
          end if

          trial = trial + 1_i4

        end do convergedBURNIN

      end do betterParaFound

    end if

    !----------------------------------------------------------------------
    ! (2) MCMC
    !----------------------------------------------------------------------

    ! just to be sure that all chains start with same initial parameter set
    ! in both parallel and sequential mode
    ! (although in between a new parabest will be found in chains)
    initial_paraset_mcmc = parabest

    if (printflag) then
      call message('')
      call message('--------------------------------------------------')
      write(diagnostic_text, *) 'Starting MCMC  (chains = ', chains, ',   iter_mcmc = ', iter_mcmc, ')'
      call message(trim(diagnostic_text))
      call message('--------------------------------------------------')
      call message('')
    end if
    Ipos(:) = 0_i4   ! positive accepted
    Ineg(:) = 0_i4   ! negative accepted

    ! if all parameters converged: Sqrt(R_i) < 1.1 (see Gelman et. al: Baysian Data Analysis, p. 331ff
    converged = .False.

    convergedMCMC : do while (.not. converged)

      if (.not. allocated(mcmc_paras_3d)) then
        ! first mcmc iterations for all chains
        ! probably too large, but will be resized at the end
        allocate(mcmc_paras_3d(iter_mcmc, size(para), chains))
      else
        ! later mcmc iterations for all chains: iter_mcmc was increased
        idummy = Minval(Ipos + Ineg)

        ! resize mcmc_paras_3d
        allocate(tmp(idummy, size(para), chains))
        tmp(:, :, :) = mcmc_paras_3d(1 : idummy, :, :)
        deallocate(mcmc_paras_3d)
        allocate(mcmc_paras_3d(iter_mcmc, size(para), chains))
        mcmc_paras_3d(1 : idummy, :, :) = tmp(:, :, :)
        deallocate(tmp)
      end if

      !$OMP parallel default(shared) &
      !$OMP private(chain, paraold, paranew, likeliold, likelinew, oddsSwitch1, oddsSwitch2, RN1, oddsRatio, ChangePara, diagnostic_text)
      !$OMP do
      parallelchain : do chain = 1, chains

        if (Ipos(chain) + Ineg(chain) .eq. 0_i4) then
          paraold = initial_paraset_mcmc ! = parabest of burn-in
        else
          paraold = mcmc_paras_3d(Ipos(chain) + Ineg(chain), :, chain)
        end if
        likeliold = objective%evaluate(paraold, stddev_data)

        markovchainMCMC : do

          ! (A) Generate new parameter set
          ChangePara = .false.
          paranew = paraold

          call GenerateNewParameterset_dp(ParaSelectMode, paraold, truepara, rangePar, stepsize, &
                  rng_2(chain), &
                  rng_3(chain), &
                  paranew, ChangePara)

          ! (B) new likelihood
          likelinew = objective%evaluate(paranew, stddev_data)
          oddsSwitch1 = .false.
          if (loglike) then
            oddsRatio = likelinew - likeliold
            if (oddsRatio .gt. 0.0_dp) oddsSwitch1 = .true.
          else
            oddsRatio = likelinew / likeliold
            if (oddsRatio .gt. 1.0_dp) oddsSwitch1 = .true.
          end if

          ! (C) Accept or Reject?
          If (oddsSwitch1) then

            ! positive accept
            Ipos(chain) = Ipos(chain) + 1_i4
            paraold = paranew
            likeliold = likelinew
            mcmc_paras_3d(Ipos(chain) + Ineg(chain), :, chain) = paranew(:)

            if (printflag) then
              if ((Ipos(chain) + Ineg(chain) .gt. 0_i4) .and. &
                      (mod(Ipos(chain) + Ineg(chain), 10000_i4)) .eq. 0) then
                write(diagnostic_text, *) 'Chain ', chain, ': Done ', Ipos(chain) + Ineg(chain), ' samples ...'
                call message(trim(diagnostic_text))
              end if
            end if

            ! The best state is only used for diagnostics after burn-in.
            if (printflag) then
              !$OMP critical(mcmc_stddev_best)
              if (likelinew .gt. likelibest) then
                parabest = paranew
                likelibest = likelinew
                call message('')
                write(diagnostic_text, *) 'best para changed: ', paranew
                call message(trim(diagnostic_text))
                write(diagnostic_text, *) 'likelihood new:    ', likelinew
                call message(trim(diagnostic_text))
                call message('')
              end if
              !$OMP end critical(mcmc_stddev_best)
            end if

          else

            call rng_1(chain)%uniform(RN1)
            oddsSwitch2 = .false.
            if (loglike) then
              if (rn1 .lt. exp(oddsRatio)) oddsSwitch2 = .true.
            else
              if (rn1 .lt. oddsRatio)      oddsSwitch2 = .true.
            end if

            If (oddsSwitch2) then

              ! negative accept
              Ineg(chain) = Ineg(chain) + 1_i4
              paraold = paranew
              likeliold = likelinew
              mcmc_paras_3d(Ipos(chain) + Ineg(chain), :, chain) = paranew(:)

              if (printflag) then
                if ((Ipos(chain) + Ineg(chain) .gt. 0_i4) .and. &
                        (mod(Ipos(chain) + Ineg(chain), 10000_i4)) .eq. 0) then
                  write(diagnostic_text, *) 'Chain ', chain, ': Done ', Ipos(chain) + Ineg(chain), ' samples ...'
                  call message(trim(diagnostic_text))
                end if
              end if

            end if

          end if

          ! enough samples were found
          if ((Ipos(chain) + Ineg(chain) .gt. 0_i4) .and. &
                  (mod(Ipos(chain) + Ineg(chain), iter_mcmc) .eq. 0_i4)) exit

        end do markovchainMCMC

      end do parallelchain
      !$OMP end do
      !$OMP end parallel

#ifdef FORCES_WITH_NETCDF
      ! write parameter sets to temporal file
      if (present(tmp_file)) then
        do chain = 1, chains
          if (present(iter_mcmc_in)) then
            call write_mcmc_tmp_netcdf(tmp_file, chain, &
                    mcmc_paras_3d(iter_mcmc - iter_mcmc_in + 1_i4 : iter_mcmc, :, chain))
          else
            call write_mcmc_tmp_netcdf(tmp_file, chain, &
                    mcmc_paras_3d(iter_mcmc - (1000_i4 * n) + 1_i4 : iter_mcmc, :, chain))
          end if
        end do
      end if
#else
      if (present(tmp_file)) &
        call warn_message("MCMC: FORCES was compiled without NetCDF support but you set 'tmp_file'; skipping temporary output")
#endif

      ! test for convergence: Gelman et. al: Baysian Data Analysis, p. 331ff
      !    sqrt(R) = sqrt( ( (n-1)/n * W + 1/n * B ) / W ) < 1.1 for each parameter
      !    n ... last half of the sequence
      !    W ... within sequence variance
      !    B ... between chain variance

      if (printflag) then
        call message(' ')
        call message('Checking for convergence ....')
      end if
      sqrtR = 0.0_dp
      n_end = minval(Ipos + Ineg)
      n_start = n_end / 2_i4 + 1_i4

      do iPar = 1, size(truepara)

        ! Between chain variances
        do chain = 1, chains
          vDotJ(chain) = 1.0_dp / real(n_end - n_start + 1_i4, dp) * &
                  sum(mcmc_paras_3d(n_start : n_end, truepara(iPar), chain))
        end do
        vDotDot = 1.0_dp / real(chains, dp) * sum(vDotJ)
        B = real(n_end - n_start + 1_i4, dp) / real(chains - 1_i4, dp) * &
                sum((vDotJ - vDotDot) * (vDotJ - vDotDot))

        ! Within chain variances
        do chain = 1, chains
          s2(chain) = 1.0_dp / real(n_end - n_start, dp) * &
                  sum((mcmc_paras_3d(n_start : n_end, truepara(iPar), chain) - vDotJ(chain))**2)
        end do
        W = 1.0_dp / real(chains, dp) * Sum(s2)

        ! ratio sqrtR
        if ((w .lt. tiny(1.0_dp)) .and. (b .lt. tiny(1.0_dp))) then
          ! Mathematica says that this is the limit, if w and b both go to zero
          sqrtR(truepara(iPar)) = sqrt(real(n_end - n_start, dp) / real(n_end - n_start + 1_i4, dp))
        else if (w .lt. tiny(1.0_dp)) then
          sqrtR(truepara(iPar)) = 2.0_dp ! sentinal failing value, if W is zero but B is not zero
        else
          sqrtR(truepara(iPar)) = real(n_end - n_start, dp) / real(n_end - n_start + 1_i4, dp) * W + &
                  1.0_dp / real(n_end - n_start + 1_i4, dp) * B
          sqrtR(truepara(iPar)) = sqrt(sqrtR(truepara(iPar)) / W)
        end if
      end do
      if (printflag) then
        do i = 1, size(para)
          if (sqrtR(i) .gt. 1.1_dp) then
            write(diagnostic_text, *) '   sqrtR para #', i, ' : ', sqrtR(i), '  <-- FAILED'
            call message(trim(diagnostic_text))
          else
            write(diagnostic_text, *) '   sqrtR para #', i, ' : ', sqrtR(i)
            call message(trim(diagnostic_text))
          end if
        end do
      end if
      if (all(sqrtR .lt. 1.1_dp)) then
        converged = .true.
        if (printflag) then
          call message('   --> converged (all less than 1.1)')
          call message(' ')
        end if
      else
        ! increase number of iterations
        if (present(iter_mcmc_in)) then
          iter_mcmc = iter_mcmc + iter_mcmc_in
        else
          iter_mcmc = iter_mcmc + 1000_i4 * n
        end if

        if (printflag) then
          call message('   --> not converged (not all less than 1.1)')
          write(diagnostic_text, *) '       increasing iterations to ', iter_mcmc
          call message(trim(diagnostic_text))
          call message(' ')
        end if
      end if

    end do convergedMCMC

    ! reshape of mcmc_paras_3d: return only 2d matrix mcmc_paras
    allocate(mcmc_paras(size(mcmc_paras_3d, 1) * size(mcmc_paras_3d, 3), size(mcmc_paras_3d, 2)))
    do chain = 1, chains
      mcmc_paras((chain - 1_i4) * size(mcmc_paras_3d, 1) + 1_i4 : chain * size(mcmc_paras_3d, 1), :) = mcmc_paras_3d(:, :, chain)
    end do

    RETURN
  END SUBROUTINE mcmc_stddev_dp

  !***************************************************
  !*               PRIVATE FUNCTIONS                 *
  !***************************************************

  !
  real(DP) function parGen_dp(old, dMax, oMin, oMax, RN, inbound)
    use mo_kind, only : dp
    implicit none
    !
    REAL(DP), intent(IN) :: old, dMax, oMin, oMax
    REAL(DP), intent(IN) :: RN
    LOGICAL, OPTIONAL, INTENT(OUT) :: inbound

    ! local
    LOGICAL :: inbound2
    !
    inbound2 = .true.
    parGen_dp = old + (rn * 2.0_dp * dMax - dMax)

    if (parGen_dp < oMin) then
      parGen_dp = oMin
      inbound2 = .false.
    elseif(parGen_dp > oMax)then
      parGen_dp = oMax
      inbound2 = .false.
    end if

    if (present(inbound)) inbound = inbound2

  end function parGen_dp

  ! ************************************************************************
  ! normalized Parameter Change
  ! ************************************************************************

  real(DP) function parGenNorm_dp(old, dMax, oMin, oMax, RN, inbound)
    use mo_kind, only : dp
    implicit none
    !
    REAL(DP), intent(IN) :: old, dMax, oMin, oMax
    REAL(DP), intent(IN) :: RN
    LOGICAL, OPTIONAL, INTENT(OUT) :: inbound

    ! LOCAL VARIABLES
    REAL(DP) :: RN_scale   ! scaled RN
    REAL(DP) :: old_scaled ! for normalization
    LOGICAL :: inbound2

    inbound2 = .true.

    !(1) normalize
    old_scaled = (old - oMin) / (oMax - oMin)

    !(2) scale RN = [-dMax, dMax]
    !RN_scale = (RN * 2.0_dp * dMax) - dMax
    !(2) scale RN distrib. N(0, dMax)
    RN_scale = (RN * dMax)

    !(3) generate new parameter value + check inbound
    parGenNorm_dp = old_scaled + RN_scale
    !    Parameter is bounded between Max and Min.
    ! if (parGenNorm_dp < 0.0_dp) then
    !    parGenNorm_dp = 0.0_dp
    !    inbound2 = .false.
    ! elseif(parGenNorm_dp > 1.0_dp)then
    !    parGenNorm_dp = 1.0_dp
    !    inbound2 = .false.
    ! end if

    if (present(inbound)) inbound = inbound2

    !(4) convert back to original range
    parGenNorm_dp = parGenNorm_dp * (oMax - oMin) + oMin

  end function parGenNorm_dp

#ifdef FORCES_WITH_NETCDF
  subroutine write_mcmc_tmp_netcdf(tmp_file, chain, values)

    character(len = *), intent(in) :: tmp_file
    integer(i4), intent(in) :: chain
    real(dp), dimension(:, :), intent(in) :: values

    character(len = 1024) :: output_file
    integer(i4) :: status, ncid, x_dimid, y_dimid, time_dimid, x_varid, y_varid, time_varid, varid
    integer(i4) :: x_len, y_len, time_len, xtype, ndims, dimids(3), coord_index
    integer(i4), allocatable :: x_values(:), y_values(:)
    logical :: exists

    output_file = mcmc_tmp_chain_filename(tmp_file, chain)
    inquire(file = trim(output_file), exist = exists)

    if (exists) then
      status = ncw_open(trim(output_file), NCW_WRITE, ncid)
      call check_mcmc_netcdf(status, "opening " // trim(output_file))
      status = ncw_inq_dimid(ncid, "x", x_dimid)
      call check_mcmc_netcdf(status, "inquiring x dimension")
      status = ncw_inq_dimid(ncid, "y", y_dimid)
      call check_mcmc_netcdf(status, "inquiring y dimension")
      status = ncw_inq_dimid(ncid, "time", time_dimid)
      call check_mcmc_netcdf(status, "inquiring time dimension")
      status = ncw_inq_varid(ncid, "x", x_varid)
      call check_mcmc_netcdf(status, "inquiring x variable")
      status = ncw_inq_varid(ncid, "y", y_varid)
      call check_mcmc_netcdf(status, "inquiring y variable")
      status = ncw_inq_varid(ncid, "time", time_varid)
      call check_mcmc_netcdf(status, "inquiring time variable")
      status = ncw_inq_varid(ncid, "var", varid)
      call check_mcmc_netcdf(status, "inquiring var variable")
      status = ncw_inquire_dimension(ncid, x_dimid, len = x_len)
      call check_mcmc_netcdf(status, "inquiring x length")
      status = ncw_inquire_dimension(ncid, y_dimid, len = y_len)
      call check_mcmc_netcdf(status, "inquiring y length")
      status = ncw_inquire_dimension(ncid, time_dimid, len = time_len)
      call check_mcmc_netcdf(status, "inquiring time length")
      if (x_len /= int(size(values, 1), i4) .or. y_len /= int(size(values, 2), i4)) &
        call error_message("MCMC NetCDF: x/y dimensions in '", trim(output_file), "' do not match current MCMC output")
      status = ncw_inquire_variable(ncid, varid, xtype = xtype, ndims = ndims, dimids = dimids)
      call check_mcmc_netcdf(status, "inquiring var variable")
      if (xtype /= NCW_DOUBLE .or. ndims /= 3_i4 .or. any(dimids /= [x_dimid, y_dimid, time_dimid])) &
        call error_message("MCMC NetCDF: variable 'var' in '", trim(output_file), "' has an incompatible schema")
    else
      status = ncw_create(trim(output_file), NCW_CLOBBER, ncid)
      call check_mcmc_netcdf(status, "creating " // trim(output_file))
      status = ncw_def_dim(ncid, "x", int(size(values, 1), i4), x_dimid)
      call check_mcmc_netcdf(status, "defining x dimension")
      status = ncw_def_dim(ncid, "y", int(size(values, 2), i4), y_dimid)
      call check_mcmc_netcdf(status, "defining y dimension")
      status = ncw_def_dim(ncid, "time", NCW_UNLIMITED, time_dimid)
      call check_mcmc_netcdf(status, "defining time dimension")
      status = ncw_def_var(ncid, "x", NCW_INT, x_dimid, x_varid)
      call check_mcmc_netcdf(status, "defining x variable")
      status = ncw_def_var(ncid, "y", NCW_INT, y_dimid, y_varid)
      call check_mcmc_netcdf(status, "defining y variable")
      status = ncw_def_var(ncid, "time", NCW_INT, time_dimid, time_varid)
      call check_mcmc_netcdf(status, "defining time variable")
      status = ncw_def_var(ncid, "var", NCW_DOUBLE, [x_dimid, y_dimid, time_dimid], varid)
      call check_mcmc_netcdf(status, "defining var variable")
      status = ncw_put_att(ncid, NCW_GLOBAL, "chain_id", chain)
      call check_mcmc_netcdf(status, "writing chain_id attribute")
      status = ncw_enddef(ncid)
      call check_mcmc_netcdf(status, "leaving define mode")

      allocate(x_values(size(values, 1)), y_values(size(values, 2)))
      x_values = [(coord_index, coord_index = 1_i4, int(size(values, 1), i4))]
      y_values = [(coord_index, coord_index = 1_i4, int(size(values, 2), i4))]
      status = ncw_put_var(ncid, x_varid, x_values)
      call check_mcmc_netcdf(status, "writing x coordinate")
      status = ncw_put_var(ncid, y_varid, y_values)
      call check_mcmc_netcdf(status, "writing y coordinate")
      time_len = 0_i4
    end if

    status = ncw_put_var(ncid, time_varid, [time_len + 1_i4], start = [time_len + 1_i4], cnt = [1_i4])
    call check_mcmc_netcdf(status, "writing time coordinate")
    status = ncw_put_var(ncid, varid, values, &
            start = [1_i4, 1_i4, time_len + 1_i4], cnt = [int(size(values, 1), i4), int(size(values, 2), i4), 1_i4])
    call check_mcmc_netcdf(status, "writing MCMC parameters")
    status = ncw_close(ncid)
    call check_mcmc_netcdf(status, "closing " // trim(output_file))

  end subroutine write_mcmc_tmp_netcdf

  function mcmc_tmp_chain_filename(tmp_file, chain) result(output_file)

    character(len = *), intent(in) :: tmp_file
    integer(i4), intent(in) :: chain
    character(len = 1024) :: output_file

    character(len = 32) :: chain_text
    integer(i4) :: slash_pos

    write(chain_text, '(I0)') chain
    slash_pos = index(trim(tmp_file), '/', .true.)
    if (slash_pos > 0_i4) then
      output_file = trim(tmp_file(:slash_pos)) // trim(chain_text) // "_" // trim(tmp_file(slash_pos + 1:))
    else
      output_file = trim(chain_text) // "_" // trim(tmp_file)
    end if

  end function mcmc_tmp_chain_filename

  subroutine check_mcmc_netcdf(status, context)

    integer(i4), intent(in) :: status
    character(len = *), intent(in) :: context

    if (status /= NCW_NOERR) &
      call error_message("MCMC NetCDF: ", trim(context), ": ", trim(ncw_strerror(status)))

  end subroutine check_mcmc_netcdf
#endif

  recursive subroutine GenerateNewParameterset_dp(ParaSelectMode, paraold, truepara, rangePar, stepsize, &
          rng_2, rng_3, paranew, ChangePara)

    integer(i4), intent(in) :: ParaSelectMode
    real(dp), dimension(:), intent(in) :: paraold
    integer(i4), dimension(:), intent(in) :: truepara
    real(dp), dimension(:, :), intent(in) :: rangePar
    real(dp), dimension(:), intent(in) :: stepsize
    type(rng_t), intent(inout) :: rng_2
    type(rng_t), intent(inout) :: rng_3
    real(dp), dimension(size(paraold)), intent(out) :: paranew
    logical, dimension(size(paraold)), intent(out) :: ChangePara

    ! local variables
    REAL(DP) :: RN2, RN3
    logical :: inbound
    integer(i4) :: i, iPar

    paranew = paraold
    ChangePara = .False.

    select case(ParaSelectMode)
    case(1_i4) ! change half of the parameters
      do i = 1, size(truepara)
        call rng_2%uniform(RN2)
        if (RN2 > 0.5_dp) then
          iPar = truepara(i)
          inbound = .false.
          call rng_3%uniform(RN3)
          paranew(iPar) = parGenNorm_dp(paraold(iPar), stepsize(iPar), rangePar(iPar, 1), rangePar(iPar, 2), RN3, inbound)
          ChangePara(iPar) = .True.
        end if
      end do
      ! if no parameter was selected, recall and change one
      if (count(ChangePara) .eq. 0_i4) then
        call rng_2%uniform(RN2)
        iPar = truepara(int((RN2 * real(size(truepara), dp)) + 1.0_dp, i4))
        inbound = .false.
        call rng_3%uniform(RN3)
        paranew(iPar) = parGenNorm_dp(paraold(iPar), stepsize(iPar), rangePar(iPar, 1), rangePar(iPar, 2), RN3, inbound)
        ChangePara(iPar) = .True.
      end if

    case(2_i4)     ! change only one
      call rng_2%uniform(RN2)
      iPar = truepara(int((RN2 * real(size(truepara), dp)) + 1.0_dp, i4))
      inbound = .false.
      call rng_3%normal(RN3)
      paranew(iPar) = parGenNorm_dp(paraold(iPar), stepsize(iPar), rangePar(iPar, 1), rangePar(iPar, 2), RN3, inbound)
      ! write(*,*) 'p_old(',iPar,') = ',paraold(iPar)
      ! write(*,*) 'p_new(',iPar,') = ',paranew(iPar)
      ChangePara(iPar) = .True.

    case(3_i4)    ! change all
      do i = 1, size(truepara)
        iPar = truepara(i)
        inbound = .false.
        do while(.not. inbound)
          call rng_3%normal(RN2)
          paranew(iPar) = parGenNorm_dp(paraold(iPar), stepsize(iPar), rangePar(iPar, 1), rangePar(iPar, 2), RN3, inbound)
        end do
        ChangePara(iPar) = .True.
      end do

    end select

  end subroutine GenerateNewParameterset_dp

END MODULE mo_mcmc
