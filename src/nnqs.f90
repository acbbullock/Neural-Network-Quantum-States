module nnqs
  !-------------------------------------------------------------------------------------------------------------------
  !! This module contains an implementation of the stochastic optimization algorithm for learning the ground state
  !! of the Ising spin model by representing the wave-functions ψ(s,α) as a type RestrictedBoltzmannMachine.
  !-------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: iso_fortran_env, only: rk=>real32, ik=>int8, int64, compiler_version, compiler_options
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_support_underflow_control, ieee_set_underflow_mode
  use io_fortran_lib, only: echo, LF, str, to_file                                     !! I/O procedures and constants
  use nnqs_lapack, only: ppsv                                !! Routine for solving linear systems with packed storage
  use nnqs_images, only: my_image, image_count, sum_images, sync_with_first                  !! Operations over images
  implicit none (type,external)                                                     !! No implicit types or interfaces
  private                             !! All objects in scope are inaccessible outside of scope unless declared public

  !! Public API list ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  public :: RestrictedBoltzmannMachine

  !! Definitions and Interfaces ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  type RestrictedBoltzmannMachine
    private
    integer :: v_units = 0                                                                !! Number of visible units
    integer :: h_units = 0                                                                 !! Number of hidden units
    real(rk),    allocatable, dimension(:)   :: a                                               !! Visible layer biases
    complex(rk), allocatable, dimension(:)   :: b                                                !! Hidden layer biases
    complex(rk), allocatable, dimension(:,:) :: w                                                            !! Weights
    character(len=1) :: alignment = 'N'                                               !! For tracking spin alignment
    logical          :: initialized = .false.                                               !! Initialization status
    contains
      private
      procedure, pass(self), public :: stochastic_optimization                          !! Public training routine
      procedure, pass(self), public :: log_amplitude                                          !! ln ψ(s) for one s
      procedure, pass(self), public :: prob_ratio                           !! Probability ratio |ψ(s_2)/ψ(s_1)|^2
      procedure, pass(self), public :: ising_energy                                          !! Ising local energy
      procedure, pass(self), public :: sample_distribution                      !! MCMC routine for sampling |ψ|^2
      procedure, pass(self), public :: init                                              !! Initialization routine
      procedure, pass(self), public :: reconfiguration_step          !! Direction of the step for weights and biases
      procedure, pass(self)         :: propagate                        !! Routine for updating weights and biases
  end type RestrictedBoltzmannMachine

  interface RestrictedBoltzmannMachine
    procedure :: new_rbm                                              !! Constructor function with same name as type
  end interface

  contains !!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  pure recursive type(RestrictedBoltzmannMachine) function new_rbm(v_units, h_units, a, b, w) result(new)
    !---------------------------------------------------------------------------------------------------------------
    !! Function for constructing a RestrictedBoltzmannMachine
    !!
    !! With a, b and w, the machine holds those parameters, so that log_amplitude, prob_ratio and ising_energy can
    !! evaluate it. stochastic_optimization always starts from its own initial parameters.
    !---------------------------------------------------------------------------------------------------------------
    integer, intent(in) :: v_units, h_units                       ! Number of visible and hidden units to initialize
    real(rk),    optional, intent(in) :: a(:)                                                 !! Visible layer biases
    complex(rk), optional, intent(in) :: b(:), w(:,:)                               !! Hidden layer biases, weights

    new%v_units = v_units                       !! Set number of visible units (always equal to the number of spins)
    new%h_units = h_units                    !! Set number of hidden units (chosen arbitrarily to optimize learning)

    if ( .not. (present(a) .or. present(b) .or. present(w)) ) return

    if ( .not. (present(a) .and. present(b) .and. present(w)) ) then
      error stop LF//'FATAL: Give all of a, b and w, or none of them.'
    end if
    if ( (size(a) /= v_units) .or. (size(b) /= h_units) .or. any(shape(w) /= [h_units, v_units]) ) then
      error stop LF//'FATAL: a, b and w must have shapes (v_units), (h_units) and (h_units, v_units).'
    end if

    new%a = a; new%b = b; new%w = w
    new%initialized = .true.
  end function new_rbm

  pure recursive complex(rk) function log_amplitude(self, s) result(log_psi)
    !---------------------------------------------------------------------------------------------------------------
    !! The logarithm of the unnormalized amplitude ψ(s) = exp(a·s) Π_i (1 + exp(θ_i)), with θ = conjg(b) + ws as in
    !! the sampler and the local energy. Its imaginary part is defined up to a multiple of 2π.
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(in) :: self                                       !! Boltzmann machine
    integer(ik), contiguous, dimension(:), intent(in) :: s                                   !! Configuration of 0s and 1s

    log_psi = sum(self%a*real(s, kind=rk)) + sum(softplus(conjg(self%b) + matmul(self%w, real(s, kind=rk))))
  end function log_amplitude

  impure recursive subroutine stochastic_optimization(self, ising_params)
    !---------------------------------------------------------------------------------------------------------------
    !! Public routine for training RBM
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(inout) :: self                                    !! Boltzmann machine
    real(rk), contiguous, dimension(:), intent(in)   :: ising_params                             !! Ising parameters

    integer(ik), allocatable, dimension(:)   :: start_sample                         !! Start sample for Monte Carlo
    integer(ik), allocatable, dimension(:,:) :: samples                                      !! Sample storage array
    integer :: epoch, max_epochs, num_samples, n              !! Loop variable, max epochs, number of samples, spins

    complex(rk), allocatable, dimension(:)   :: e_loc                                              !! Local energies
    real(rk),    allocatable, dimension(:)   :: corrs                                        !! Sample correlations
    real(rk),    allocatable, dimension(:,:) :: energies, correlations             !! Energy and correlation storage
    real(rk) :: energy, sqerr, stderr, variance, tau, dtau, acc                                   !! Recording variables

    character(len=:), allocatable :: logfile, logmsg                                          !! Recording variables
    character(len=10)             :: date, time                                                     !! Date and time
    character(len=1000)           :: errmsg                                                         !! Error message
    integer :: stat                                                                                    !! Error stat

    integer(int64) :: t1, t2, rate                                                                !! Clock variables
    real(rk)       :: wall_time                                                                   !! Clock variables

    if ( my_image() == 1 ) then                                       !! Check validity of Ising strength parameters
      if ( size(ising_params) /= 2 ) then
        error stop  LF//'FATAL: Invalid size for ising_params... size must be (2).'// &
              LF//'USAGE: ising_params=[J,B] where J is the neighbor coupling strength and B '// &
                'is the transverse field strength.'//LF
      end if
      if ( abs(ising_params(2)) >= 1.0_rk ) then
        error stop LF//'FATAL: Invalid field strength parameter... try again with |B| < 1.'//LF
      end if
    end if
    call sync_with_first()                                                    !! Other images wait for image 1

    !! In long ordered chains, many derivatives of ln ψ and their products are too small for a normalized number.
    !! Processors compute with such subnormal numbers very slowly, so they are set to zero. ifx does so by default,
    !! and other compilers don't. The previous mode returns with the end of this procedure.
    if ( ieee_support_underflow_control(1.0_rk) ) call ieee_set_underflow_mode(gradual=.false.)

    if ( ising_params(1) < 0.0_rk ) then                                          !! Check sign of coupling strength
      self%alignment = 'A'                                                          !! Anti-ferromagnetic if J < 0
    else
      self%alignment = 'F'                                                               !! Ferromagnetic if J > 0
    end if

    n = self%v_units                                                                          !! Get number of spins
    max_epochs = 1000                                                                          !! Set maximum epochs
    num_samples = 256                                                            !! Set number of samples to produce
    stat = 0                                                                                !! Initialize error stat

    call self%init(ising_params=ising_params, stat=stat, errmsg=errmsg)              !! Initialize Boltzmann machine

    !! Allocate work arrays across all images:
    allocate(start_sample(n), samples(num_samples,n), source=0_ik, stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    allocate(e_loc(num_samples), source=(0.0_rk,0.0_rk), stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    allocate(corrs(n), source=0.0_rk, stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    call random_sample(start_sample)                                                !! Randomize the starting sample

    if ( my_image() == 1 ) then                                                         !! Do preparation on image 1
      !! Allocate storage arrays on image 1:
      allocate(energies(max_epochs,4), correlations(n,max_epochs), source=0.0_rk, stat=stat, errmsg=errmsg)
      if (stat /= 0) error stop LF//errmsg                                                     !! Check allocation

      logfile = 'optimization_results.log'                                                         !! Set log file
      call date_and_time(date=date, time=time)                                                !! Get date and time

      logmsg = 'Stochastic Optimization - date: '//trim(adjustl(date))//' | time: '//time//& !! Training log title
           LF//repeat('-', ncopies=59)//LF

      call echo(logmsg, file=logfile)                                                              !! Echo to file
      write(unit=*, fmt='(a)') logmsg                                                         !! Print log message

      call system_clock(t1, count_rate=rate)                                                        !! Start timer
    end if
    call sync_with_first()                                                    !! Other images wait for image 1

    tau = 0.0_rk                                                                           !! Start of imaginary time

    learning: do epoch = 1, max_epochs                                                             !! Begin learning
      !! Average the parameters across images, so that every image samples the same ψ. Each image then takes
      !! its own step from its own samples, and the next average combines those steps.
      call sum_images(self%a); self%a = self%a/image_count()                 !! Average visible biases across images
      call sum_images(self%b); self%b = self%b/image_count()                  !! Average hidden biases across images
      call sum_images(self%w); self%w = self%w/image_count()                      !! Average weights across images

      call self%sample_distribution(ising_params=ising_params, &                                         !! Inputs
                      start_sample=start_sample, &                                  !! Input/outputs
                      samples=samples, e_loc=e_loc, corrs=corrs, &                  !! Array outputs
                      energy=energy, sqerr=sqerr, &                                !! Scalar outputs
                      stat=stat, errmsg=errmsg)                  !! Error vars for local allocations

      !! The variance of the whole complex local energy is that of H in the state ψ, and it is zero for an exact
      !! eigenstate. The square error above uses the real part alone, which is what averages to the energy.
      variance = var(e_loc%re) + var(e_loc%im)

      call sum_images(energy); energy = energy/image_count()                       !! Average energy across images
      call sum_images(sqerr);  stderr = sqrt(sqerr)/image_count()                   !! Average error across images
      call sum_images(variance); variance = variance/image_count()                     !! Average variance across images
      call sum_images(corrs);  corrs = corrs/image_count()                   !! Average correlations across images

      if ( my_image() == 1 ) then                                                  !! Do data recording on image 1
        energies(epoch,:) = [energy, stderr, variance, tau]                   !! Record energy, error, variance and time
        correlations(:,epoch) = corrs                                          !! Record correlations to storage

        !! Write progress report ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        logmsg = '    Epoch '//str(epoch)//': E[ψ(α(τ='//str(tau, fmt='f', decimals=3)//'))] = '// &
             str(energy, fmt='f', decimals=3)//' ± '//str(stderr, fmt='f', decimals=3)

        call echo(logmsg, logfile)                                                         !! Record log message
        write(unit=*, fmt='(a)') logmsg                                                     !! Print log message

        if ( ieee_is_nan(energy) ) error stop LF//'FATAL: Numerical instability.'           !! Error termination
      end if
      call sync_with_first()                                                  !! Other images wait for image 1

      acc = 1.0_rk - real(count(samples == 0_ik), kind=rk)/size(samples)              !! Get ground state accuracy
      call sum_images(acc); acc = acc/image_count()                              !! Average accuracy across images
      if ( epoch == max_epochs ) exit learning                                                     !! Exit condition

      call self%propagate(ising_params=ising_params, e_loc=e_loc, samples=samples, dtau=dtau)   !! Update parameters
      call sum_images(dtau); tau = tau + dtau/image_count()          !! Images average their steps, so also their times
    end do learning

    if ( my_image() == 1 ) then                                                !! Do finalization and I/O on image 1
      call system_clock(t2); wall_time = real(t2-t1, kind=rk)/real(rate, kind=rk)                 !! Get time in s

      logmsg = LF//'    Optimization time: '//str(wall_time, fmt='f', decimals=3)//' seconds for n = '// &
             str(n)//' spins.'// &
           LF//'    Ground state energy: E[ψ(α(τ → ∞))] = '//str(energy, fmt='f', decimals=3)// &
             ' ± '//str(stderr, fmt='f', decimals=3)//' for J = '// &
             str(ising_params(1), fmt='f', decimals=1)//' and B = '// &
             str(ising_params(2), fmt='f', decimals=1)// &
           LF//'    Ground state accuracy: '//str(acc, fmt='f', decimals=6)//LF// &
           LF//'    This program was built and run with compiler "'//compiler_version()//'" '// &
             'using compiler options "'//compiler_options()//'".'//LF

      call echo(logmsg, logfile)                                                             !! Record log message
      write(unit=*, fmt='(a)') logmsg                                                         !! Print log message

      !! Write data to files:
      call to_file(energies(:epoch,:), './data/energies_'//self%alignment//'.csv', &
             header=[character(len=8) :: 'Energy', 'Error', 'Variance', 'Tau'])
      call to_file(correlations(:,:epoch), './data/correlations_'//self%alignment//'.csv', header=['Epoch'] )

      !! The network as it was sampled in the last epoch, as named arrays that new_rbm and numpy.load can take:
      call to_file(self%a, './data/network_'//self%alignment//'.npz', name='a')
      call to_file(self%b, './data/network_'//self%alignment//'.npz', name='b')
      call to_file(self%w, './data/network_'//self%alignment//'.npz', name='w')
    end if
  end subroutine stochastic_optimization

  impure recursive subroutine init(self, ising_params, stat, errmsg)
    !---------------------------------------------------------------------------------------------------------------
    !! Procedure for initialization
    !!
    !! In the disordered phase, |B| >= |J|, the initial state favors neither spin direction. In the ordered phase, it is
    !! the best state in which every spin is tilted on its own, with nearly all spins at 1. From a state without a
    !! preferred direction, parts of a long chain can order in opposite ways, and the walls between them are slow to go.
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(inout) :: self                                    !! Boltzmann machine
    real(rk), contiguous, dimension(:), intent(in) :: ising_params                               !! Ising parameters
    integer,             intent(inout) :: stat                                                         !! Error stat
    character(len=1000), intent(inout) :: errmsg                                                    !! Error message

    integer  :: n, m, i, j                                                                !! Size and loop variables
    real(rk) :: tilt                                               !! Field over twice the coupling, |B|/(2|J|)

    n = self%v_units                                                                          !! Get number of spins
    m = self%h_units                                                                   !! Get number of hidden units

    if ( my_image() == 1 ) then
      if ( (n < 1) .or. (m < 1) ) then
        error stop LF//'FATAL: Structure has not been instantiated or has invalid number of units.'
      end if
    end if
    call sync_with_first()                                                    !! Other images wait for image 1

    if ( self%initialized ) then
      deallocate(self%a, self%b, self%w, stat=stat, errmsg=errmsg)
      if (stat /= 0) error stop LF//errmsg                                                     !! Check allocation
      self%initialized = .false.
    end if

    !! Allocate class components:
    allocate(self%a(n), source=0.0_rk, stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    allocate(self%b(m), source=(0.0_rk,0.0_rk), stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    allocate(self%w(m,n), source=(0.0_rk,0.0_rk), stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    !! Random weights set the hidden units apart. If they start alike, they get nearly the same steps, and training in
    !! the disordered phase ends much further from the ground state.
    do j = 1, n
      do i = 1, m
        self%w(i,j) = cmplx( gauss(mu=0.0_rk, sig=0.01_rk), gauss(mu=0.0_rk, sig=0.01_rk), kind=rk )
      end do
    end do

    !! These biases center each s_j about 1/2: up to a constant, ln ψ(s) = Σ_i ln cosh(Σ_j w_ij (s_j - 1/2)/2) plus a
    !! phase, which favors neither spin direction.
    self%a(:) = -0.5_rk*sum(self%w%re, dim=1)
    self%b(:) = -0.5_rk*conjg(sum(self%w, dim=2))

    !! Spins that each have the average <σ_j> = -M contribute -J M^2 for each pair and -B sqrt(1 - M^2) for each spin to
    !! the energy. In a long chain it is lowest at M^2 = 1 - (B/2J)^2. The amplitudes for s_j = 1 and 0 then have the
    !! ratio exp(a_j) = sqrt((1 + M)/(1 - M)), so a_j = artanh(M) = arcosh(2J/B). It is kept finite for B = 0.
    if ( abs(ising_params(2)) < abs(ising_params(1)) ) then
      tilt = max(0.5_rk*abs(ising_params(2)/ising_params(1)), 1e-3_rk)
      self%a(:) = self%a + acosh(1.0_rk/tilt)
    end if

    self%initialized = .true.
  end subroutine init

  impure recursive subroutine sample_distribution(self, ising_params, start_sample, samples, &
                          e_loc, corrs, energy, sqerr, stat, errmsg)
    !---------------------------------------------------------------------------------------------------------------
    !! Markov Chain Monte Carlo procedure for sampling |ψ|^2 with Metropolis-Hastings algorithm
    !!
    !! One chain runs through the whole of training. Each call continues it from start_sample, takes 5n steps to
    !! re-equilibrate after the last parameter update, then records a sample after every sweep of n steps, and
    !! leaves the chain's last configuration in start_sample for the next call.
    !!
    !! Both the steps and the local energies need ψ(s')/ψ(s) for configurations s' that differ from s in one spin j.
    !! With g_i = exp(θ_i)/(1 + exp(θ_i)), the derivative of ln ψ with respect to conjg(b_i), that ratio is
    !!
    !!   ψ(s')/ψ(s) = exp(±a_j) Π_i (1 + g_i d_ij),   d_ij = exp(±w_ij) - 1,
    !!
    !! with + for flipping s_j from 0 to 1 and - for 1 to 0. The exponentials depend on the parameters alone, so they
    !! are computed once per call, and a step takes only multiplications. prob_ratio and ising_energy compute the same
    !! quantities from ln ψ.
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(in) :: self                              !! Distribution to be sampled
    real(rk),    contiguous, dimension(:),   intent(in)    :: ising_params                       !! Ising parameters
    integer(ik), contiguous, dimension(:),   intent(inout) :: start_sample           !! Where the chain continues from
    integer(ik), contiguous, dimension(:,:), intent(out)   :: samples                              !! Output samples
    complex(rk), contiguous, dimension(:),   intent(out)   :: e_loc                                !! Local energies
    real(rk),    contiguous, dimension(:),   intent(out)   :: corrs                           !! Sample correlations
    real(rk),            intent(out)   :: energy, sqerr                              !! Energy average, square error
    integer,             intent(inout) :: stat                                                         !! Error stat
    character(len=1000), intent(inout) :: errmsg                                                    !! Error message

    integer(ik), allocatable, dimension(:)     :: s                                          !! Sample storage array
    complex(rk), allocatable, dimension(:)     :: theta, g                              !! θ = b + ws and sigmoid(θ)
    real(rk),    allocatable, dimension(:,:)   :: exp_a                           !! exp(±a_j) for s_j = 0 and s_j = 1
    complex(rk), allocatable, dimension(:,:,:) :: d                        !! exp(±w_ij) - 1 for s_j = 0 and s_j = 1
    real(rk),    allocatable, dimension(:,:)   :: r                                     !! Random numbers for a sweep

    integer :: n, m, num_samples                                            !! Number of spins, hidden units, samples
    integer :: k, step                                                                              !! Loop variables

    n = self%v_units                                                                          !! Get number of spins
    m = self%h_units                                                                   !! Get number of hidden units
    num_samples = size(samples, dim=1)                                               !! Number of samples to produce

    !! Allocate local work arrays:
    allocate(s(n), source=0_ik, stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    allocate(theta(m), g(m), d(m,n,0:1), source=(0.0_rk,0.0_rk), stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    allocate(exp_a(n,0:1), r(2,n), source=0.0_rk, stat=stat, errmsg=errmsg)
    if (stat /= 0) error stop LF//errmsg                                                         !! Check allocation

    s(:) = start_sample                                                         !! Continue the chain where it ended
    theta(:) = conjg(self%b) + matmul(self%w, real(s, kind=rk))              !! θ for the current parameters and s

    exp_a(:,0) = exp(self%a);         exp_a(:,1) = exp(-self%a)                    !! Factors for flipping each spin
    d(:,:,0) = exp(self%w) - 1.0_rk;  d(:,:,1) = exp(-self%w) - 1.0_rk

    !! Thermalization ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    thermalize: do step = 1, 5
      call sweep()
    end do thermalize
    !! End thermalization

    !! Stationary sampling ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    stationary_sampling: do k = 1, num_samples
      call sweep()                                                                !! One sweep between samples
      samples(k,:) = s                                                                !! Transfer sample to output
      e_loc(k) = local_energy()                                                               !! Local energy of s
    end do stationary_sampling
    !! End stationary sampling ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    start_sample = s                                                            !! Where the next call continues from

    call get_correlations(samples, corrs=corrs, alignment=self%alignment)        !! Get spin correlations of samples
    energy = sum(e_loc%re)/num_samples                                                        !! Average of energies
    sqerr = var(e_loc%re)/num_samples                                                    !! Square error of energies

    contains

      impure subroutine sweep()
        !! n steps, each proposing to flip one spin at random. The flip from s to s' is accepted with probability
        !! min(1, |ψ(s')/ψ(s)|^2).
        complex(rk) :: ratio                                                                        !! ψ(s')/ψ(s)
        integer     :: t, j, s_j                                     !! Loop variable, random index, spin at index

        call random_number(r)                                       !! Sample from uniform distribution on [0,1)
        g(:) = sigmoid(theta)                              !! Start afresh, so that rounding errors don't build up

        do t = 1, n
          j = floor(n*r(1,t)) + 1; s_j = s(j)                                             !! Generate random index
          ratio = exp_a(j,s_j)*flip_ratio(g, d(:,j,s_j))

          if ( r(2,t) < ratio%re**2 + ratio%im**2 ) then                              !! M-H acceptance criterion
            theta(:) = theta + (1 - 2*s_j)*self%w(:,j)                                !! θ for the flipped sample
            g(:) = g*(1.0_rk + d(:,j,s_j))/(1.0_rk + g*d(:,j,s_j))                     !! sigmoid(θ) for the new θ
            s(j) = 1_ik - s(j)                                                                    !! Update sample
          end if
        end do
      end subroutine sweep

      pure complex(rk) function local_energy()
        !! Local energy of s, as in ising_energy, with the ratios ψ(s')/ψ(s) from the factors above. Like there, the
        !! signs of J and B are left out.
        integer :: j

        local_energy = (0.0_rk,0.0_rk)
        do j = 1, n
          local_energy = local_energy + exp_a(j,s(j))*flip_ratio(g, d(:,j,s(j)))
        end do
        local_energy = -abs(ising_params(2))*local_energy &
                       -abs(ising_params(1))*sum( (1.0_rk - 2.0_rk*s(1:n-1))*(1.0_rk - 2.0_rk*s(2:n)) )
      end function local_energy
  end subroutine sample_distribution

  pure recursive complex(rk) function flip_ratio(g, d) result(ratio)
    !---------------------------------------------------------------------------------------------------------------
    !! The product Π_i (1 + g_i d_i) over the hidden units
    !!
    !! Compilers don't reorder a product on their own, which leaves it to be computed one factor at a time. Here it is
    !! split into independent products over every 16th factor, which vector instructions compute side by side. They
    !! are then multiplied in pairs until one is left. The real and imaginary parts are written out for the same reason.
    !---------------------------------------------------------------------------------------------------------------
    complex(rk), contiguous, dimension(:), intent(in) :: g, d                                    !! g_i and d_i above

    integer, parameter :: lanes = 16                              !! Number of independent products, a power of two
    real(rk) :: re(lanes), im(lanes), f_re, f_im, tmp                     !! Products, factor, temporary real part
    integer  :: i, l, width                                              !! Loop variables, number of products left

    re = 1.0_rk; im = 0.0_rk

    do i = 0, size(g)-1, lanes
      do l = 1, min(lanes, size(g)-i)
        f_re = 1.0_rk + g(i+l)%re*d(i+l)%re - g(i+l)%im*d(i+l)%im
        f_im =          g(i+l)%re*d(i+l)%im + g(i+l)%im*d(i+l)%re
        tmp   = re(l)*f_re - im(l)*f_im
        im(l) = re(l)*f_im + im(l)*f_re
        re(l) = tmp
      end do
    end do

    width = lanes/2
    do while ( width >= 1 )
      do l = 1, width
        tmp   = re(l)*re(l+width) - im(l)*im(l+width)
        im(l) = re(l)*im(l+width) + im(l)*re(l+width)
        re(l) = tmp
      end do
      width = width/2
    end do

    ratio = cmplx(re(1), im(1), kind=rk)
  end function flip_ratio

  pure recursive subroutine prob_ratio(self, ind, s1, s2, theta1, theta2, p)
    !---------------------------------------------------------------------------------------------------------------
    !! Function for computing the ratio of probabilities |ψ(s_2)/ψ(s_1)|^2 for two given configurations
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(in) :: self                                       !! Boltzmann machine
    integer, intent(in) :: ind
    integer(ik), contiguous, dimension(:), intent(in)    :: s1, s2                                 !! Configurations
    complex(rk), contiguous, dimension(:), intent(in)    :: theta1                       !! Cached value of b + ws_1
    complex(rk), contiguous, dimension(:), intent(inout) :: theta2                              !! Value of b + ws_2
    real(rk), intent(out) :: p

    complex(rk) :: prob_amplitude_ratio                                                             !! ψ(s_2)/ψ(s_1)
    real(rk)    :: s                                                                                           !! ±1

    s = real(s2(ind) - s1(ind), kind=rk)
    theta2 = theta1 + self%w(:,ind)*s                                                                !! Get b + ws_2
    prob_amplitude_ratio = exp(self%a(ind)*s + sum(softplus(theta2) - softplus(theta1)))                !! ψ ratio
    p = real(conjg(prob_amplitude_ratio)*prob_amplitude_ratio, kind=rk)                         !! |ψ(s_2)/ψ(s_1)|^2
  end subroutine prob_ratio

  pure recursive subroutine ising_energy(self, s, theta, ising_params, s_map, softplus_theta, energy)
    !---------------------------------------------------------------------------------------------------------------
    !! Function for calculating local energy of configuration s in Ising model
    !!
    !! The local energy is complex for a complex ψ. Its real part averages to the energy, and the whole of it enters
    !! the forces.
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(in) :: self                                       !! Boltzmann machine
    integer(ik), contiguous, dimension(:), intent(in)    :: s                                 !! Configuration input
    complex(rk), contiguous, dimension(:), intent(in)    :: theta                          !! Cached value of b + ws
    real(rk),    contiguous, dimension(:), intent(in)    :: ising_params                         !! Ising parameters
    real(rk),    contiguous, dimension(:), intent(inout) :: s_map                                         !! s -> ±1
    complex(rk), contiguous, dimension(:), intent(inout) :: softplus_theta                         !! ln(1 + exp(θ))
    complex(rk), intent(out) :: energy                                                               !! Ising energy

    real(rk)    :: J_str, B_str, e_coupling                                   !! Ising params, energy of couplings
    complex(rk) :: field_couplings, e_transverse                                 !! Field couplings, energy of field
    integer     :: j, n, m                                           !! Loop variable, number of spins, hidden units

    n = self%v_units                                                                          !! Get number of spins
    m = self%h_units                                                                   !! Get number of hidden units
    !! Flipping every other spin maps the chain with J < 0 onto the chain with |J|, so the network always learns
    !! the ferromagnetic ground state, and get_correlations staggers the correlations back for J < 0. Rotating
    !! every spin about z likewise changes the sign of B.
    J_str = abs(ising_params(1)); B_str = abs(ising_params(2))           !! Set coupling strength and field strength
    e_coupling = 0.0_rk; e_transverse = (0.0_rk,0.0_rk)                                                !! Initialize

    s_map = -2.0_rk*s + 1.0_rk                                                              !! Map {0,1} -> {1.,-1.}
    softplus_theta = softplus(theta)                                                   !! ln(1 + exp(θ)) for input s

    field_couplings = (0.0_rk,0.0_rk)
    do j = 1, n
      field_couplings = field_couplings + exp( self%a(j)*s_map(j) + &                     !! ψ(s')/ψ(s) for all s'
      sum(softplus(theta + self%w(:,j)*s_map(j)) - softplus_theta) )
    end do

    e_coupling = -J_str*sum(s_map(1:n-1)*s_map(2:n))                    !! Local energy due to neighbor interactions
    e_transverse = -B_str*field_couplings                                    !! Local energy due to transverse field
    energy = e_coupling + e_transverse              !! Local energy is sum of coupling and transverse field energies
  end subroutine ising_energy

  pure recursive subroutine propagate(self, ising_params, e_loc, samples, dtau)
    !---------------------------------------------------------------------------------------------------------------
    !! Procedure for updating parameters according to stochastic optimization update rule
    !!
    !! Each parameter block takes the step -δτ S^{-1} F of stochastic reconfiguration. ψ depends on conjg(b), so
    !! F_b is the derivative of the energy with respect to b and the step for b is conjugated.
    !!
    !! The blocks are solved separately, so where their parameters change ψ in similar ways, each block corrects the
    !! same error, and the combined step can be up to about n times too long. In the ordered phase that is harmless: the
    !! long early steps align the chain, and the shift δ holds the steps back once the spins hardly fluctuate. In the
    !! disordered phase, |B| >= |J|, it makes training diverge, so there the time step is shortened whenever ln ψ would
    !! change by more than max_change, as the standard deviation over the samples. That is δτ sqrt(x^† S x) with the
    !! full S, the distance between the states before and after the step. It grows as sqrt(n) for a given change per spin.
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(inout) :: self                                    !! Boltzmann machine
    real(rk),    contiguous, dimension(:),   intent(in)  :: ising_params                         !! Ising parameters
    complex(rk), contiguous, dimension(:),   intent(in)  :: e_loc                                  !! Local energies
    integer(ik), contiguous, dimension(:,:), intent(in)  :: samples                                !! Network inputs
    real(rk),                                intent(out) :: dtau                         !! Time step that was taken

    real(rk),    allocatable, dimension(:)   :: x_a                                               !! Direction for a
    complex(rk), allocatable, dimension(:)   :: x_b                                               !! Direction for b
    complex(rk), allocatable, dimension(:,:) :: x_w                                               !! Direction for w
    real(rk) :: max_change, change                                         !! Limit and size of the change of ln ψ

    allocate(x_a(self%v_units), x_b(self%h_units), x_w(self%h_units,self%v_units))
    call self%reconfiguration_step(e_loc=e_loc, samples=samples, x_a=x_a, x_b=x_b, x_w=x_w, change=change)

    dtau = 0.01_rk                                                                               !! Longest time step
    max_change = 0.05_rk*sqrt(real(self%v_units, kind=rk))                      !! Largest change of ln ψ in one step

    if ( abs(ising_params(2)) >= abs(ising_params(1)) ) then                                   !! Disordered phase
      if ( dtau*change > max_change ) dtau = max_change/change                                 !! Shorten a long step
    end if

    self%a(:) = self%a - dtau*x_a                                                           !! Update visible biases
    self%b(:) = self%b - dtau*conjg(x_b)                       !! Update hidden biases; ψ depends on conjg(b), not b
    self%w(:,:) = self%w - dtau*x_w                                                                !! Update weights
  end subroutine propagate

  pure recursive subroutine reconfiguration_step(self, e_loc, samples, x_a, x_b, x_w, change)
    !---------------------------------------------------------------------------------------------------------------
    !! The direction x = S^{-1} F of stochastic reconfiguration for each parameter block, from the samples and their
    !! local energies
    !!
    !! The derivative of ln ψ with respect to w_ij is s_j g_i, where g_i is the one with respect to conjg(b_i). With s_j
    !! as 0 or 1, that is g_i/2 + (s_j - 1/2) g_i, so the blocks for all n spins would contain the same g_i/2. Their steps
    !! would add up to about n/2 times the right one along g_i, and they would treat the two spin directions differently.
    !! Disordered chains of more than 64 spins then become unstable.
    !!
    !! So each spin is measured from its average <s_j>, and the derivatives are (s_j - <s_j>) g_i, which hardly overlap with
    !! g_i. That is a change of variables: with c = conjg(b) + Σ_j <s_j> w_j, θ = conjg(b) + ws = c + Σ_j (s_j - <s_j>) w_j.
    !! The blocks solve for the steps of c and w, and the step for b then follows from both.
    !!
    !! If most spins are alike, the few samples with the rarer value of s_j make up nearly all of the block of S for spin j,
    !! and they can be fewer than the hidden units. A step from such a block mostly fits noise, and long chains become
    !! unstable near the critical point. So the blocks are taken as S_j = v <conjg(g_i) g_i'>, where v is the average
    !! variance of the spins. All samples count in it, and it is the same for every spin. K-FAC, a method for training
    !! neural networks (Martens and Grosse, arXiv:1503.05671), splits its matrices into two factors in the same way.
    !---------------------------------------------------------------------------------------------------------------
    class(RestrictedBoltzmannMachine), intent(in) :: self                                       !! Boltzmann machine
    complex(rk), contiguous, dimension(:),   intent(in)  :: e_loc                                  !! Local energies
    integer(ik), contiguous, dimension(:,:), intent(in)  :: samples                                !! Network inputs
    real(rk),    contiguous, dimension(:),   intent(out) :: x_a                                   !! Direction for a
    complex(rk), contiguous, dimension(:),   intent(out) :: x_b                                   !! Direction for b
    complex(rk), contiguous, dimension(:,:), intent(out) :: x_w                                   !! Direction for w
    real(rk),                                intent(out) :: change   !! Standard deviation of the change of ln ψ per
                                                                     !! unit time over the samples

    real(rk),    allocatable, dimension(:,:)   :: O_a                           !! Log derivatives with respect to a
    complex(rk), allocatable, dimension(:,:)   :: O_b                           !! Log derivatives with respect to b
    real(rk),    allocatable, dimension(:)     :: y_a, S_a                      !! Solution, packed SR matrix for a
    real(rk),    allocatable, dimension(:,:)   :: G_a                                          !! Full matrix for a
    complex(rk), allocatable, dimension(:)     :: F_a                          !! Forces for a, of the complex energies
    complex(rk), allocatable, dimension(:)     :: F_b, S_b                               !! Forces, SR matrix for b
    complex(rk), allocatable, dimension(:)     :: S_w                       !! Packed SR matrix for w, for all spins
    complex(rk), allocatable, dimension(:,:)   :: O_k                                    !! O_b with samples as columns
    real(rk),    allocatable, dimension(:)     :: mean_a                                            !! Averages of O_a
    complex(rk), allocatable, dimension(:)     :: mean_b                                            !! Averages of O_b
    complex(rk), allocatable, dimension(:)     :: dE                                     !! Centered local energies
    complex(rk), allocatable, dimension(:)     :: log_change     !! Change of ln ψ(s^k) per unit time for each sample

    real(rk) :: covar_norm, delta                                                   !! Normalization, regularization
    real(rk) :: v                                                                       !! Average variance of the spins
    integer  :: n, m, num_samples, i, ii, j, ind                                            !! Sizes, loop variables

    n = self%v_units                                                                          !! Get number of spins
    m = self%h_units                                                                   !! Get number of hidden units

    num_samples = size(samples, dim=1)                                                      !! Get number of samples
    covar_norm  = 1.0_rk/(num_samples - 1)                                    !! Set sample covariance normalization

    delta   = 1e-3_rk                                                                !! Set regularization parameter

    allocate(O_a(num_samples,n), O_b(num_samples,m), log_change(num_samples), F_b(m), S_b((m*(m+1))/2))
    allocate(mean_a(n), mean_b(m), S_w((m*(m+1))/2))

    !! Center the local energies. They are large compared with their spread, so the first pass leaves a rounding error of
    !! the average, which would add to the forces. The second pass removes it.
    dE = e_loc - sum(e_loc)/num_samples
    dE = dE - sum(dE)/num_samples

    !! Logarithmic Derivatives ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    O_a(:,:) = real(samples, kind=rk)                                         !! O_a(k,j) = 𝜕/𝜕a_j ln ψ(s^k) = s_j^k

    O_b(:,:) = matmul(O_a, transpose(self%w))                                              !! ws^k for all samples k
    do concurrent (i = 1:m) shared(O_b, self)
      O_b(:,i) = sigmoid(conjg(self%b(i)) + O_b(:,i))   !! O_b(k,i) = 𝜕/𝜕b_i ln ψ(s^k) = exp(θ_i^k)/(1 + exp(θ_i^k))
    end do

    !! 𝜕/𝜕w_ij ln ψ(s^k) = (s_j^k - <s_j>) O_b(k,i) at constant c, so these derivatives are not stored.

    do concurrent (j = 1:n) shared(O_a, mean_a)
      mean_a(j) = sum(O_a(:,j))/num_samples
      O_a(:,j) = O_a(:,j) - mean_a(j)                                         !! Center each column about its mean
    end do

    do concurrent (i = 1:m) shared(O_b, mean_b)
      mean_b(i) = sum(O_b(:,i))/num_samples
      O_b(:,i) = O_b(:,i) - mean_b(i)                                         !! Center each column about its mean
    end do
    !! End Logarithmic Derivatives ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    !! Solve for a ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if ( n <= num_samples ) then
      G_a = matmul(transpose(O_a), O_a)*covar_norm                                                 !! Covariance S
      y_a = matmul(dE%re, O_a)*covar_norm                              !! F(j) = Re⟨Δ∂_{a_j}^† ΔH⟩ for real a
    else
      !! S has a row for each spin, but its rank is below the number of samples. With the rows of X as the centered
      !! samples, (X^T X + δ)^{-1} X^T y = X^T (X X^T + δ)^{-1} y, and the matrix on the right has a row for each sample.
      G_a = matmul(O_a, transpose(O_a))*covar_norm
      y_a = dE%re*covar_norm
    end if

    allocate(S_a((size(y_a)*(size(y_a)+1))/2))
    ind = 1
    do j = 1, size(y_a)
      G_a(j,j) = G_a(j,j) + delta                                               !! Add regularization to diagonals
      S_a(ind:ind+size(y_a)-j) = G_a(j:,j)                                                 !! Pack lower triangle
      ind = ind + size(y_a)-j+1
    end do

    call ppsv(AP=S_a, x=y_a, uplo='L')                                     !! Stochastic reconfiguration x = S^{-1}F
    if ( n <= num_samples ) then
      x_a(:) = y_a
    else
      x_a(:) = matmul(y_a, O_a)
    end if
    !! End Solve for a ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    !! Solve for b ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    do concurrent (i = 1:m) shared(O_b, F_b, dE)
      F_b(i) = sum(conjg(O_b(:,i))*dE)*covar_norm                                     !! F(i) = ⟨Δ∂_{b_i}^† ΔH⟩
    end do

    do concurrent (ii = 1:m, i = 1:m, i >= ii) shared(S_b, O_b) local(ind)
      ind = m*(ii-1) - ((ii-2)*(ii-1))/2 + (i-ii) + 1                                      !! Packed index mapping
      S_b(ind) = sum(conjg(O_b(:,i))*O_b(:,ii))*covar_norm                                           !! Covariance
    end do

    v = sum(mean_a*(1.0_rk - mean_a))/n                              !! s_j is 0 or 1, so its variance is <s_j>(1 - <s_j>)

    do concurrent (ii = 1:m, i = 1:m, i >= ii) shared(S_b, S_w, mean_b, v) local(ind)
      ind = m*(ii-1) - ((ii-2)*(ii-1))/2 + (i-ii) + 1
      S_w(ind) = v*( S_b(ind) + conjg(mean_b(i))*mean_b(ii)*num_samples*covar_norm )             !! v <conjg(g_i) g_ii>
      if (i == ii) then                                                         !! Add regularization to diagonals
        S_b(ind) = S_b(ind)%re + delta
        S_w(ind) = S_w(ind)%re + delta
      end if
    end do

    x_b(:) = F_b
    call ppsv(AP=S_b, x=x_b, uplo='L')                                     !! Stochastic reconfiguration x = S^{-1}F
    !! End Solve for b ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    !! Solve for w ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    !! The forces are covariances of (s_j - <s_j>) O_b with the local energies. O_b hardly fluctuates late in training, so
    !! they are written with the centered O_b and its average, which keeps the rounding errors small.
    O_k = transpose(O_b)
    F_a = matmul(dE, O_a)*covar_norm
    x_w(:,:) = matmul(conjg(O_k)*spread(dE, dim=1, ncopies=m), O_a)*covar_norm           !! F(i,j) = ⟨Δ∂_{w_{ij}}^† ΔH⟩
    do concurrent (j = 1:n) shared(x_w, F_a, mean_b)
      x_w(:,j) = x_w(:,j) + conjg(mean_b)*F_a(j)
    end do

    call ppsv(AP=S_w, x=x_w, uplo='L')                 !! Stochastic reconfiguration x = S^{-1}F, for all spins at once
    !! End Solve for w ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    !! The blocks above give the steps for c = conjg(b) + Σ_j <s_j> w_j and for w, and x_b becomes the step for b:
    x_b(:) = x_b - matmul(x_w, mean_a)

    !! Size of the step ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    !! The change of ln ψ along x_a, x_b and x_w, up to a constant that centering removes, with s_j = O_a + <s_j>:
    log_change(:) = sum((O_k + spread(mean_b, dim=2, ncopies=num_samples))*matmul(x_w, transpose(O_a)), dim=1)
    log_change(:) = log_change - sum(log_change)/num_samples
    log_change(:) = log_change + matmul(O_a, x_a) + matmul(O_b, x_b + matmul(x_w, mean_a))
    change = sqrt(sum(log_change%re**2 + log_change%im**2)*covar_norm)
    !! End Size of the step ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  end subroutine reconfiguration_step

  impure recursive subroutine random_sample(s)
    !---------------------------------------------------------------------------------------------------------------
    !! Subroutine for generating a random sample
    !---------------------------------------------------------------------------------------------------------------
    integer(ik), contiguous, dimension(:), intent(inout) :: s

    real, dimension(size(s)) :: r

    call random_number(r)
    s = nint(r, kind=ik)
  end subroutine random_sample

  pure elemental complex(rk) function softplus(z)
    !---------------------------------------------------------------------------------------------------------------
    !! ln(1 + exp(z)) without overflow: for Re(z) > 0 it is computed as z + ln(1 + exp(-z)). The two forms can
    !! differ by a multiple of 2πi, which leaves ψ unchanged.
    !---------------------------------------------------------------------------------------------------------------
    complex(rk), intent(in) :: z

    if ( z%re > 0.0_rk ) then
      softplus = z + log(1.0_rk + exp(-z))
    else
      softplus = log(1.0_rk + exp(z))
    end if
  end function softplus

  pure elemental complex(rk) function sigmoid(z)
    !---------------------------------------------------------------------------------------------------------------
    !! exp(z)/(1 + exp(z)) without overflow: for Re(z) > 0 it is computed as 1/(1 + exp(-z)).
    !---------------------------------------------------------------------------------------------------------------
    complex(rk), intent(in) :: z

    if ( z%re > 0.0_rk ) then
      sigmoid = 1.0_rk/(1.0_rk + exp(-z))
    else
      sigmoid = exp(z)/(1.0_rk + exp(z))
    end if
  end function sigmoid

  pure recursive real(rk) function var(x) result(variance)
    !---------------------------------------------------------------------------------------------------------------
    !! Function for calculating sample variance of a real vector using canonical two-pass algorithm
    !---------------------------------------------------------------------------------------------------------------
    real(rk), contiguous, dimension(:), intent(in) :: x
    variance = sum( (x - sum(x)/size(x))**2 )/(size(x)-1)
  end function var

  pure recursive subroutine get_correlations(samples, corrs, alignment)
    !---------------------------------------------------------------------------------------------------------------
    !! Function for calculating spin-spin correlations of sampled configurations given alignment 'F' or 'A'
    !---------------------------------------------------------------------------------------------------------------
    integer(ik), contiguous, dimension(:,:), intent(inout), target :: samples                       !! Input samples
    real(rk),    contiguous, dimension(:),   intent(out)           :: corrs                   !! Output correlations
    character(len=1), intent(in) :: alignment                                                      !! Spin alignment

    integer(ik), pointer, dimension(:) :: ref_spin, current_spin                              !! Sample row pointers
    integer :: j, n, num_samples, agrees, disagrees                               !! Loop, size, and count variables

    nullify(ref_spin); nullify(current_spin)                                                  !! Initialize pointers
    n = size(samples, dim=2)                                                                  !! Get number of spins
    num_samples = size(samples, dim=1)                                                      !! Get number of samples
    ref_spin => samples(:,n/2+1)                                                        !! Set an odd reference spin
    corrs(n/2+1) = 1.0_rk                                      !! Reference spin is perfectly correlated with itself

    do j = 1, n; if (j == (n/2+1)) cycle
      current_spin => samples(:,j)                                                                    !! j-th spin

      if ( (alignment == 'A') .and. (mod(j,2) == 0) ) then                      !! Count agreements with reference
        agrees = count( (1_ik - current_spin) == ref_spin )
      else
        agrees = count( current_spin == ref_spin )
      end if

      disagrees = num_samples - agrees                                       !! Count disagreements with reference
      corrs(j) = real(agrees - disagrees, kind=rk)/num_samples                           !! Proportional agreement
    end do

    nullify(ref_spin); nullify(current_spin)                                                     !! Nullify pointers
  end subroutine get_correlations

  impure recursive real(rk) function gauss(mu, sig) result(gauss_res)
    !---------------------------------------------------------------------------------------------------------------
    !! Samples random numbers from the standard Normal (Gaussian) Distribution with the given mean and sigma.
    !! Uses the Acceptance-complement ratio from W. Hoermann and G. Derflinger.
    !! This is one of the fastest existing methods for generating normal random variables.
    !!
    !! REFERENCE:  - W. Hoermann and G. Derflinger (1990):
    !!               The ACR Method for generating normal random variables,
    !!               OR Spektrum 12 (1990), 181-185.
    !!
    !! Implementation taken from <https://root.cern.ch/doc/master/TRandom_8cxx_source.html#l00274>
    !! UNURAN (c) 2000  W. Hoermann & J. Leydold, Institut f. Statistik, WU Wien
    !---------------------------------------------------------------------------------------------------------------
    real(rk), intent(in) :: mu, sig

    real(rk) :: kC1, kC2, kC3, kD1, kD2, kD3, kHm, kZm, kHp, kZp, kPhln, kHm1
    real(rk) :: kHp1, kHzm, kHzmp, kAs, kBs, kCs, kB, kX0, kYm, kS, kT
    real(rk) :: rn, x, y, z, res

    kC1   = 1.448242853_rk
    kC2   = 3.307147487_rk
    kC3   = 1.46754004_rk
    kD1   = 1.036467755_rk
    kD2   = 5.295844968_rk
    kD3   = 3.631288474_rk
    kHm   = 0.483941449_rk
    kZm   = 0.107981933_rk
    kHp   = 4.132731354_rk
    kZp   = 18.52161694_rk
    kPhln = 0.4515827053_rk
    kHm1  = 0.516058551_rk
    kHp1  = 3.132731354_rk
    kHzm  = 0.375959516_rk
    kHzmp = 0.591923442_rk

    kAs = 0.8853395638_rk
    kBs = 0.2452635696_rk
    kCs = 0.2770276848_rk
    kB  = 0.5029324303_rk
    kX0 = 0.4571828819_rk
    kYm = 0.187308492_rk
    kS  = 0.7270572718_rk
    kT  = 0.03895759111_rk

    outer: do
      call random_number(y)

      if ( y > kHm1 ) then
        res = kHp*y - kHp1; exit outer
      else if ( y < kZm ) then
        rn = kZp*y - 1.0_rk

        if ( rn > 0.0_rk ) then
          res = 1.0_rk + rn; exit outer
        else
          res = -1.0_rk + rn; exit outer
        end if
      else if ( y < kHm ) then
        call random_number(rn)
        rn = rn - 1.0_rk + rn

        if ( rn > 0.0_rk ) then
          z = 2.0_rk - rn
        else
          z = -2.0_rk - rn
        end if

        if ( (kC1-y)*(kC3+abs(z)) < kC2 ) then
          res = z; exit outer
        else
          x = rn*rn
          if ( (y+kD1)*(kD3+x) < kD2 ) then
            res = rn; exit outer
          else if ( kHzmp-y < exp(-(z*z+kPhln)/2.0_rk) ) then
            res = z; exit outer
          else if ( y+kHzm < exp(-(x+kPhln)/2.0_rk) ) then
            res = rn; exit outer
          end if
        end if
      end if

      inner: do
        call random_number(x); call random_number(y)
        y = kYm*y
        z = kX0 - kS*x - y

        if ( z > 0.0_rk ) then
          rn = 2.0_rk + y/x
        else
          x = 1.0_rk - x
          y = kYm - y
          rn = -( 2.0_rk + y/x )
        end if

        if ( (y-kAs+x)*(kCs+x)+kBs < 0.0_rk ) then
          res = rn; exit inner
        else if ( y < x+kT ) then
          if ( rn*rn < 4.0_rk*(kB-log(x)) ) then
            res = rn; exit inner
          end if
        end if
      end do inner

      exit outer
    end do outer

    gauss_res = res*sig + mu
  end function gauss

end module nnqs
