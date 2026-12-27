program test_nnqs
  !-------------------------------------------------------------------------------------------------------------------
  !! Checks the building blocks of the optimization against independent calculations: the LAPACK interface against
  !! systems with known solutions, and the network's probability ratios and local energies against values computed
  !! directly from ln ψ for random parameters. The sampler is checked against the exact probabilities |ψ|^2 of a chain
  !! small enough to enumerate, and the optimization step against the same formulas in double precision.
  !-------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: iso_fortran_env, only: rk=>real32, dp=>real64, ik=>int8, output_unit
  use nnqs, only: RestrictedBoltzmannMachine
  use nnqs_lapack, only: ppsv
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  implicit none (type,external)

  real(rk), parameter :: tol = 1e-4_rk                                     !! Relative tolerance in single precision
  integer :: failures

  failures = 0
  call random_init(repeatable=.true., image_distinct=.true.)

  call test_ppsv_real()
  call test_ppsv_complex()
  call test_prob_ratio()
  call test_ising_energy()
  call test_large_parameters()
  call test_init(J=-0.5_rk, B=0.8_rk)
  call test_init(J=-0.5_rk, B=0.3_rk)
  call test_init(J=0.5_rk,  B=0.0_rk)
  call test_sampler(n=6,  m=5,  num_samples=200000)
  call test_sampler(n=40, m=37, num_samples=500)
  call test_sampler_large_parameters()
  call test_step(n=12, m=9,  num_samples=100, order=0.5_rk,  offset=0.0_rk)
  call test_step(n=30, m=8,  num_samples=100, order=0.8_rk,  offset=-500.0_rk)
  call test_step(n=30, m=8,  num_samples=100, order=0.98_rk, offset=-500.0_rk)
  call test_step(n=70, m=20, num_samples=50,  order=0.98_rk, offset=-500.0_rk)
  call test_step_symmetry()

  if ( failures > 0 ) then
    write(output_unit, '(i0,a)') failures, ' check(s) failed.'
    error stop 1
  end if
  write(output_unit, '(a)') 'All checks passed.'

  contains !!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  subroutine check(ok, label, err)
    logical,      intent(in) :: ok
    character(*), intent(in) :: label
    real(rk),     intent(in) :: err

    if ( ok ) then
      write(output_unit, '(a,es9.2,a)') 'PASS  '//label//'  (relative error ', err, ')'
    else
      write(output_unit, '(a,es9.2,a,es9.2,a)') 'FAIL  '//label//'  (relative error ', err, ', tolerance ', tol, ')'
      failures = failures + 1
    end if
  end subroutine check

  pure integer function packed(i, j, n)
    !! Index of A(i,j), i >= j, in the lower triangle of an n x n matrix in packed storage
    integer, intent(in) :: i, j, n
    packed = i + ((j-1)*(2*n-j))/2
  end function packed

  subroutine test_ppsv_real()
    integer, parameter :: n = 7
    real(rk) :: m(n,n), a(n,n), ap((n*(n+1))/2), x_true(n), x(n), err
    integer  :: i, j

    call random_number(m); call random_number(x_true)
    a = matmul(transpose(m), m)
    do i = 1, n; a(i,i) = a(i,i) + 1.0_rk; end do                                    !! Symmetric positive definite
    x = matmul(a, x_true)
    do j = 1, n; do i = j, n; ap(packed(i,j,n)) = a(i,j); end do; end do

    call ppsv(AP=ap, x=x, uplo='L')
    err = norm2(x - x_true)/norm2(x_true)
    call check(err < tol, 'ppsv solves a real symmetric positive definite system', err)
  end subroutine test_ppsv_real

  subroutine test_ppsv_complex()
    integer, parameter :: n = 7
    real(rk)    :: re(n,n), im(n,n), xr(n), xi(n), err
    complex(rk) :: m(n,n), a(n,n), ap((n*(n+1))/2), x_true(n), x(n), columns(n,3), columns_true(n,3)
    integer     :: i, j

    call random_number(re); call random_number(im); m = cmplx(re, im, kind=rk)
    call random_number(xr); call random_number(xi); x_true = cmplx(xr, xi, kind=rk)
    a = matmul(conjg(transpose(m)), m)
    do i = 1, n; a(i,i) = a(i,i) + 1.0_rk; end do                                  !! Hermitian positive definite
    x = matmul(a, x_true)
    do j = 1, n; do i = j, n; ap(packed(i,j,n)) = a(i,j); end do; end do

    call ppsv(AP=ap, x=x, uplo='L')
    err = sqrt(sum(abs(x - x_true)**2)/sum(abs(x_true)**2))
    call check(err < tol, 'ppsv solves a complex Hermitian positive definite system', err)

    columns_true(:,1) = x_true; columns_true(:,2) = (0.0_rk,1.0_rk)*x_true(n:1:-1); columns_true(:,3) = m(:,1)
    columns = matmul(a, columns_true)
    do j = 1, n; do i = j, n; ap(packed(i,j,n)) = a(i,j); end do; end do
    call ppsv(AP=ap, x=columns, uplo='L')
    err = sqrt(sum(abs(columns - columns_true)**2)/sum(abs(columns_true)**2))
    call check(err < tol, 'ppsv solves a complex system for several right-hand sides', err)
  end subroutine test_ppsv_complex

  subroutine random_machine(n, m, psi, a, b, w)
    !! A machine with parameters drawn uniformly from [-0.5, 0.5), real and imaginary parts alike
    integer, intent(in) :: n, m
    type(RestrictedBoltzmannMachine), intent(out) :: psi
    real(rk),    intent(out) :: a(n)
    complex(rk), intent(out) :: b(m), w(m,n)
    real(rk) :: br(m), bi(m), wr(m,n), wi(m,n)

    call random_number(a); call random_number(br); call random_number(bi)
    call random_number(wr); call random_number(wi)
    a = a - 0.5_rk
    b = cmplx(br - 0.5_rk, bi - 0.5_rk, kind=rk)
    w = cmplx(wr - 0.5_rk, wi - 0.5_rk, kind=rk)
    psi = RestrictedBoltzmannMachine(v_units=n, h_units=m, a=a, b=b, w=w)
  end subroutine random_machine

  subroutine random_configuration(s)
    integer(ik), intent(out) :: s(:)
    real(rk) :: r(size(s))
    call random_number(r)
    s = merge(1_ik, 0_ik, r < 0.5_rk)
  end subroutine random_configuration

  subroutine test_prob_ratio()
    integer, parameter :: n = 8, m = 5, trials = 20
    type(RestrictedBoltzmannMachine) :: psi
    real(rk)    :: a(n), p, p_direct, err, worst
    complex(rk) :: b(m), w(m,n), theta1(m), theta2(m)
    integer(ik) :: s1(n), s2(n)
    integer     :: trial, ind

    call random_machine(n, m, psi, a, b, w)
    worst = 0.0_rk
    do trial = 1, trials
      call random_configuration(s1)
      theta1 = conjg(b) + matmul(w, real(s1, kind=rk))
      do ind = 1, n
        s2 = s1; s2(ind) = 1_ik - s2(ind)
        call psi%prob_ratio(ind=ind, s1=s1, s2=s2, theta1=theta1, theta2=theta2, p=p)
        p_direct = exp(2.0_rk*real(psi%log_amplitude(s2) - psi%log_amplitude(s1), kind=rk))
        worst = max(worst, abs(p - p_direct)/p_direct)
      end do
    end do
    err = worst
    call check(err < tol, 'prob_ratio equals |ψ(s2)/ψ(s1)|^2 for every single flip', err)
  end subroutine test_prob_ratio

  subroutine test_ising_energy()
    !! For H = -J Σ σz_j σz_{j+1} - B Σ σx_j with open ends, the local energy of s is
    !! E(s) = -J Σ σ_j σ_{j+1} - B Σ_j ψ(s^j)/ψ(s), where σ_j = 1 - 2 s_j and s^j is s with spin j flipped.
    !! The local energy is complex, and both parts are checked.
    integer, parameter :: n = 8, m = 5, trials = 20
    real(rk), parameter :: J = 0.7_rk, B = 0.3_rk
    type(RestrictedBoltzmannMachine) :: psi
    real(rk)    :: a(n), sigma(n), s_map(n), err, worst
    complex(rk) :: bias(m), w(m,n), theta(m), softplus_theta(m), field, energy, e_direct
    integer(ik) :: s(n), s_flip(n)
    integer     :: trial, k

    call random_machine(n, m, psi, a, bias, w)
    worst = 0.0_rk
    do trial = 1, trials
      call random_configuration(s)
      theta = conjg(bias) + matmul(w, real(s, kind=rk))
      call psi%ising_energy(s=s, theta=theta, ising_params=[J, B], s_map=s_map, softplus_theta=softplus_theta, &
                           energy=energy)

      sigma = 1.0_rk - 2.0_rk*real(s, kind=rk)
      field = (0.0_rk, 0.0_rk)
      do k = 1, n
        s_flip = s; s_flip(k) = 1_ik - s_flip(k)
        field = field + exp(psi%log_amplitude(s_flip) - psi%log_amplitude(s))
      end do
      e_direct = -J*sum(sigma(1:n-1)*sigma(2:n)) - B*field
      worst = max(worst, abs(energy - e_direct)/max(abs(e_direct), 1.0_rk))
    end do
    err = worst
    call check(err < tol, 'ising_energy equals the local energy of the transverse-field Ising chain', err)
  end subroutine test_ising_energy

  subroutine test_large_parameters()
    !! Hidden units with |Re θ| far beyond the range of exp in single precision (about 88) must still give finite
    !! amplitudes, ratios and local energies. Each hidden unit then contributes about θ_i or about 0 to ln ψ.
    integer, parameter :: n = 6, m = 4
    real(rk), parameter :: J = 0.7_rk, B = 0.3_rk
    type(RestrictedBoltzmannMachine) :: psi
    real(rk)    :: a(n), s_map(n), p, err
    complex(rk) :: bias(m), w(m,n), theta(m), theta2(m), softplus_theta(m), energy, log_psi, expected
    integer(ik) :: s(n), s2(n)
    logical     :: ok

    a = 0.1_rk
    bias = [(-200.0_rk, 0.3_rk), (200.0_rk, 0.6_rk), (-200.0_rk, 0.9_rk), (200.0_rk, 1.2_rk)]   !! |Re θ| ≈ 200
    w = (0.01_rk, 0.02_rk)
    psi = RestrictedBoltzmannMachine(v_units=n, h_units=m, a=a, b=bias, w=w)

    s = [1_ik, 0_ik, 1_ik, 1_ik, 0_ik, 0_ik]
    theta = conjg(bias) + matmul(w, real(s, kind=rk))
    log_psi = psi%log_amplitude(s)
    expected = sum(a*real(s, kind=rk)) + sum(merge(theta, (0.0_rk,0.0_rk), theta%re > 0.0_rk))
    err = abs(exp(log_psi - expected) - 1.0_rk)                       !! Equal up to a multiple of 2πi in the phase

    s2 = s; s2(2) = 1_ik
    call psi%prob_ratio(ind=2, s1=s, s2=s2, theta1=theta, theta2=theta2, p=p)
    call psi%ising_energy(s=s, theta=theta, ising_params=[J, B], s_map=s_map, softplus_theta=softplus_theta, &
                          energy=energy)

    ok = (err < tol) .and. ieee_is_finite(p) .and. ieee_is_finite(energy%re) .and. ieee_is_finite(energy%im)
    call check(ok, 'large parameters give finite amplitudes, ratios and local energies', err)
  end subroutine test_large_parameters

  subroutine test_init(J, B)
    !! The exact energy of the initial state, over all configurations of a short chain. In the disordered phase every spin
    !! points along the field, so the energy is -|B| for each spin. In the ordered phase each spin has the average
    !! -M in the best product state, M^2 = 1 - (B/2J)^2, which gives -|J| M^2 for each pair and -|B| sqrt(1 - M^2) for each
    !! spin. The small random weights change the energy a little.
    real(rk), intent(in) :: J, B
    integer,  parameter  :: n = 10, m = 6
    type(RestrictedBoltzmannMachine) :: psi
    real(dp)    :: p, norm, energy, average, expected, M2
    integer(ik) :: s(n), s_flip(n)
    integer     :: stat, c, k
    real(rk)    :: err
    character(len=1000) :: errmsg
    character(len=40)   :: label

    psi = RestrictedBoltzmannMachine(v_units=n, h_units=m)
    stat = 0
    call psi%init(ising_params=[J, B], stat=stat, errmsg=errmsg)

    norm = 0.0_dp; energy = 0.0_dp; average = 0.0_dp
    do c = 0, 2**n-1
      s = [(int(ibits(c, k-1, 1), kind=ik), k = 1, n)]
      p = exp(2.0_dp*real(psi%log_amplitude(s), kind=dp))
      norm = norm + p
      average = average - p*sum(1.0_dp - 2.0_dp*s)/n
      energy = energy - p*abs(J)*sum((1.0_dp - 2.0_dp*s(1:n-1))*(1.0_dp - 2.0_dp*s(2:n)))
      do k = 1, n
        s_flip = s; s_flip(k) = 1_ik - s_flip(k)
        energy = energy - p*abs(B)*real(exp(psi%log_amplitude(s_flip) - psi%log_amplitude(s)), kind=dp)
      end do
    end do

    M2 = 0.0_dp
    if ( abs(B) < abs(J) ) M2 = 1.0_dp - (0.5_dp*B/J)**2
    expected = -abs(J)*(n-1)*M2 - abs(B)*n*sqrt(1.0_dp - M2)
    err = real(max(abs(energy/norm/expected - 1.0_dp), abs(average/norm - sqrt(M2))), kind=rk)
    write(label, '(a,f4.1,a,f3.1)') 'J = ', J, ', B = ', B
    call check(err < 0.02_rk, 'training starts from the right product state, '//trim(label), err)
  end subroutine test_init

  subroutine sample(psi, n, B, samples, e_loc)
    !! Runs the sampler of the training on psi, from a random configuration. As in training, the chain continues over
    !! many calls with 250 samples each.
    type(RestrictedBoltzmannMachine), intent(in) :: psi
    integer,     intent(in)  :: n
    real(rk),    intent(in)  :: B
    integer(ik), intent(out), contiguous :: samples(:,:)
    complex(rk), intent(out), contiguous :: e_loc(:)
    integer, parameter :: batch = 250
    integer(ik) :: start(n), part(min(batch, size(e_loc)),n)
    real(rk)    :: corrs(n), energy, sqerr
    integer     :: stat, k, last
    character(len=1000) :: errmsg

    call random_configuration(start)
    do k = 1, size(e_loc), size(part, dim=1)
      last = k + size(part, dim=1) - 1
      call psi%sample_distribution(ising_params=[0.7_rk, B], start_sample=start, samples=part, e_loc=e_loc(k:last), &
                                   corrs=corrs, energy=energy, sqerr=sqerr, stat=stat, errmsg=errmsg)
      samples(k:last,:) = part
    end do
  end subroutine sample

  subroutine test_sampler(n, m, num_samples)
    !! The local energies that the sampler returns must be those of the samples it returns. If the chain is short, each
    !! configuration must also come up as often as |ψ|^2 says. The total variation distance between the two
    !! distributions is then only statistical, about 0.5 sqrt(2^n/num_samples) times the effect of autocorrelation.
    integer, intent(in)  :: n, m, num_samples
    real(rk), parameter  :: B = 0.3_rk
    type(RestrictedBoltzmannMachine) :: psi
    real(rk)    :: a(n), s_map(n), err, distance, limit
    real(dp)    :: p(0:2**min(n,10)-1), counts(0:2**min(n,10)-1)
    complex(rk) :: bias(m), w(m,n), softplus_theta(m), energy
    integer(ik), allocatable :: samples(:,:)
    complex(rk), allocatable :: e_loc(:)
    integer(ik) :: s(n)
    integer     :: k, c, j
    character(len=16) :: label

    allocate(samples(num_samples,n), e_loc(num_samples))
    call random_machine(n, m, psi, a, bias, w)
    if ( n > 10 ) then                                         !! Weights small enough that the long chain still moves
      a = 0.2_rk*a; bias = 0.2_rk*bias; w = 0.2_rk*w
      psi = RestrictedBoltzmannMachine(v_units=n, h_units=m, a=a, b=bias, w=w)
    end if
    call sample(psi, n, B, samples, e_loc)
    write(label, '(i0,a,i0)') n, ' x ', m

    err = 0.0_rk
    do k = 1, num_samples, max(1, num_samples/500)
      s = samples(k,:)
      call psi%ising_energy(s=s, theta=conjg(bias) + matmul(w, real(s, kind=rk)), ising_params=[0.7_rk, B], &
                            s_map=s_map, softplus_theta=softplus_theta, energy=energy)
      err = max(err, abs(e_loc(k) - energy)/max(abs(energy), 1.0_rk))
    end do
    call check(err < tol, 'the sampler returns the local energies of its samples, '//trim(label), err)

    err = real(count(samples(2:,:) /= samples(:num_samples-1,:)), kind=rk)/size(samples)        !! Fraction of changes
    call check(err > 0.05_rk, 'the sampler moves between configurations, '//trim(label), err)

    if ( n > 10 ) return
    counts = 0.0_dp
    do k = 1, num_samples
      c = sum([(samples(k,j)*2**(j-1), j = 1, n)])
      counts(c) = counts(c) + 1.0_dp/num_samples
    end do
    do c = 0, 2**n-1
      s = [(int(ibits(c, j-1, 1), kind=ik), j = 1, n)]
      p(c) = exp(2.0_dp*real(psi%log_amplitude(s), kind=dp))
    end do
    distance = real(0.5_dp*sum(abs(counts - p/sum(p))), kind=rk)
    limit = 3.0_rk*0.5_rk*sqrt(real(2**n, kind=rk)/num_samples)
    call check(distance < limit, 'the sampler visits every configuration as often as |ψ|^2 says, '//trim(label), &
               distance)
  end subroutine test_sampler

  subroutine test_sampler_large_parameters()
    !! The sampler must stay finite where exp(θ) overflows, like the procedures above
    integer, parameter :: n = 6, m = 4
    type(RestrictedBoltzmannMachine) :: psi
    integer(ik) :: samples(200,n)
    complex(rk) :: bias(m), w(m,n), e_loc(200)
    real(rk)    :: a(n)

    a = 0.1_rk; w = (0.01_rk, 0.02_rk)
    bias = [(-200.0_rk, 0.3_rk), (200.0_rk, 0.6_rk), (-200.0_rk, 0.9_rk), (200.0_rk, 1.2_rk)]
    psi = RestrictedBoltzmannMachine(v_units=n, h_units=m, a=a, b=bias, w=w)
    call sample(psi, n, 0.3_rk, samples, e_loc)
    call check(all(ieee_is_finite(e_loc%re)) .and. all(ieee_is_finite(e_loc%im)), &
               'the sampler gives finite local energies for large parameters', 0.0_rk)
  end subroutine test_sampler_large_parameters

  subroutine test_step(n, m, num_samples, order, offset)
    !! The step x = (S + δ)^{-1} F of each parameter block against its definition, in double precision and with every
    !! logarithmic derivative stored. `order` is the probability that s_j = 1. Late in training nearly all spins are
    !! alike and the local energies are large compared with their spread, here through `offset`. The step then depends on
    !! small differences between large numbers, and an error in them is divided by the small shift δ.
    !!
    !! The derivatives for w_ij are (s_j - <s_j>) g_i, and the blocks of S for w are v <conjg(g_i) g_i'> for every spin, with
    !! the average variance v of the spins. Since θ = c + Σ_j (s_j - <s_j>) w_j, the derivatives for b belong to c, and the
    !! step for b is the one for c less Σ_j <s_j> times the one for w_j.
    integer,  intent(in) :: n, m, num_samples
    real(rk), intent(in) :: order, offset
    type(RestrictedBoltzmannMachine) :: psi
    real(rk)    :: a(n), x_a(n), r(num_samples,n), e(num_samples,2), change, err
    complex(rk) :: b(m), w(m,n), x_b(m), x_w(m,n), e_loc(num_samples)
    integer(ik) :: samples(num_samples,n)
    complex(dp) :: theta(num_samples,m), O_b(num_samples,m), dE(num_samples), y_a(n), y_b(m), y_w(m,n), dlog(num_samples)
    complex(dp) :: O_w(num_samples,m), S_w(m,m)
    real(dp)    :: s(num_samples,n), s_mean(n), v
    integer     :: i, j
    character(len=60) :: label

    call random_machine(n, m, psi, a, b, w)
    call random_number(r); call random_number(e)
    samples = merge(1_ik, 0_ik, r < order)
    e_loc = cmplx(offset + e(:,1), e(:,2) - 0.5_rk, kind=rk)
    call psi%reconfiguration_step(e_loc=e_loc, samples=samples, x_a=x_a, x_b=x_b, x_w=x_w, change=change)

    dE = e_loc; dE = dE - sum(dE)/num_samples
    do i = 1, m
      theta(:,i) = conjg(b(i)) + matmul(real(samples, kind=dp), cmplx(w(i,:), kind=dp))
    end do
    O_b = exp(theta)/(1.0_dp + exp(theta))

    s_mean = sum(real(samples, kind=dp), dim=1)/num_samples
    s = samples - spread(s_mean, 1, num_samples)
    v = sum(s**2)/size(s)

    dlog = (0.0_dp,0.0_dp)
    call solve(covariance(cmplx(s, kind=dp)), cmplx(s, kind=dp), cmplx(dE%re, kind=dp), y_a, dlog)
    call solve(covariance(O_b), O_b, dE, y_b, dlog)
    S_w = v*matmul(conjg(transpose(O_b)), O_b)/(num_samples-1)
    do j = 1, n
      O_w = spread(s(:,j), 2, m)*O_b
      call solve(S_w, O_w, dE, y_w(:,j), dlog)
    end do
    y_b = y_b - matmul(y_w, s_mean)

    write(label, '(i0,a,i0,a,i0,a,f4.2)') n, ' x ', m, ', ', num_samples, ' samples, average spin ', sum(s_mean)/n
    err = real(sqrt(sum(abs(x_a - y_a)**2)/sum(abs(y_a)**2)), kind=rk)
    call check(err < tol, 'the step for a solves its equation, '//trim(label), err)
    err = real(sqrt(sum(abs(x_b - y_b)**2)/sum(abs(y_b)**2)), kind=rk)
    call check(err < tol, 'the step for b solves its equation, '//trim(label), err)
    err = real(sqrt(sum(abs(x_w - y_w)**2)/sum(abs(y_w)**2)), kind=rk)
    call check(err < tol, 'the step for w solves its equation, '//trim(label), err)
    err = real(abs(change/sqrt(sum(abs(dlog)**2)/(num_samples-1)) - 1.0_dp), kind=rk)
    call check(err < tol, 'the size of the step is the spread of its change of ln ψ, '//trim(label), err)
  end subroutine test_step

  subroutine test_step_symmetry()
    !! Which of the two spin directions is called 1 must not matter. With s -> 1 - s, the parameters -a, b + conjg(Σ_j w_j)
    !! and -w give the same ψ, up to a constant. The step from the flipped samples must then be the flipped step. It isn't if
    !! the derivatives for w are s_j g_i with s_j as 0 or 1.
    integer, parameter :: n = 24, m = 8, num_samples = 100
    type(RestrictedBoltzmannMachine) :: psi, flipped
    real(rk)    :: a(n), x_a(n), y_a(n), r(num_samples,n), e(num_samples,2), change, change_flipped, err
    complex(rk) :: b(m), w(m,n), x_b(m), y_b(m), x_w(m,n), y_w(m,n), e_loc(num_samples)
    integer(ik) :: samples(num_samples,n)

    call random_machine(n, m, psi, a, b, w)
    flipped = RestrictedBoltzmannMachine(v_units=n, h_units=m, a=-a, b=b+conjg(sum(w, dim=2)), w=-w)
    call random_number(r); call random_number(e)
    samples = merge(1_ik, 0_ik, r < 0.8_rk)
    e_loc = cmplx(e(:,1), e(:,2) - 0.5_rk, kind=rk)

    call psi%reconfiguration_step(e_loc=e_loc, samples=samples, x_a=x_a, x_b=x_b, x_w=x_w, change=change)
    samples = 1_ik - samples
    call flipped%reconfiguration_step(e_loc=e_loc, samples=samples, x_a=y_a, x_b=y_b, x_w=y_w, &
                                      change=change_flipped)

    err = max( norm2(x_a + y_a)/norm2(x_a), sqrt(sum(abs(x_w + y_w)**2)/sum(abs(x_w)**2)), &
               sqrt(sum(abs(x_b + sum(x_w, dim=2) - y_b)**2)/sum(abs(y_b)**2)), abs(change_flipped/change - 1.0_rk) )
    call check(err < tol, 'the step treats both spin directions alike', err)
  end subroutine test_step_symmetry

  pure function covariance(O) result(S)
    !! The covariances of the columns of O with each other
    complex(dp), intent(in) :: O(:,:)
    complex(dp) :: S(size(O,2),size(O,2)), D(size(O,1),size(O,2))

    D = O - spread(sum(O, dim=1)/size(O,1), 1, size(O,1))
    S = matmul(conjg(transpose(D)), D)/(size(O,1)-1)
  end function covariance

  subroutine solve(S, O, dE, x, dlog)
    !! Solves (S + δ) x = F by Cholesky factorization, where F holds the covariances of the columns of O with dE, and adds
    !! the change of ln ψ along x, for each sample, to dlog
    complex(dp), intent(in)    :: S(:,:), O(:,:), dE(:)
    complex(dp), intent(out)   :: x(:)
    complex(dp), intent(inout) :: dlog(:)
    complex(dp) :: D(size(O,1),size(O,2)), L(size(O,2),size(O,2))
    integer     :: i, k, n

    n = size(O,2)
    D = O - spread(sum(O, dim=1)/size(O,1), 1, size(O,1))
    L = S
    x = matmul(conjg(transpose(D)), dE)/(size(O,1)-1)
    do i = 1, n
      L(i,i) = L(i,i) + 1e-3_rk                                                      !! The shift δ of the program
    end do

    do i = 1, n
      L(i,i) = sqrt(real(L(i,i), kind=dp) - sum(abs(L(i,1:i-1))**2))
      do k = i+1, n
        L(k,i) = (L(k,i) - sum(L(k,1:i-1)*conjg(L(i,1:i-1))))/L(i,i)
      end do
      x(i) = (x(i) - sum(L(i,1:i-1)*x(1:i-1)))/L(i,i)
    end do
    do i = n, 1, -1
      x(i) = (x(i) - sum(conjg(L(i+1:n,i))*x(i+1:n)))/L(i,i)
    end do
    dlog = dlog + matmul(D, x)
  end subroutine solve

end program test_nnqs
