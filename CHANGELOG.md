# Changelog

## [Unreleased]

Training is now stable for the longer disordered chains, and more accurate near the critical point
([#18](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/18)). With as many hidden units as spins and
1000 epochs on four images, eight of eight runs with 128 spins at $B = 1.6J$ end 0.25% above the exact energy. For 64
spins and $B$ from $J$ to $1.2J$, the energy ends 0.3% to 0.4% too high instead of 1% to 1.5%. The energy no longer jumps
in any of the chains tested.

### Fixed

- The step for the weights corrected the same error once for every spin, because it took their derivatives with spins of
  0 or 1. It went much too far and treated the two spin directions differently. Now each spin is measured from its average.
- In the ordered phase, the step for a spin's weights was determined by the few samples in which the spin has its rarer
  value. The blocks of $S$ for the weights are now a product of two averages over all samples.

### Changed

- For $|B| < |J|$, training starts from the best state in which every spin is tilted on its own. Before, the starting
  state had no preferred direction at any field.
- The time step is limited at every field, not only for $|B| \geq |J|$.
- Training is faster, because the blocks for the weights are the same for every spin and need only one factorization. With
  ifx and four images, 1024 spins with 64 hidden units take 51 seconds instead of 127, and 128 spins with 128 hidden units
  take 22 seconds instead of 172.
- `init` is public and takes `ising_params`.
- The data and figures are regenerated. The training curve and the variance now show two chains of 128 spins, one in each
  phase, and the energy of the best product state. The long chains at $B = 0.2J$ shown before now start where they used to
  end, because the best product state is as good as the trained network there.
- In the disordered phase, training on one image with few hidden units no longer stays close to the best product state. For
  64 spins with 16 hidden units at $B = 1.6J$, the energy ends 2.9% to 3.1% above the exact one instead of 5.9% to 6.9%.

### Known issues

- At the critical point, $B = J$, distant spins stay too strongly correlated at all lengths tried, 64 to 256 spins. For
  64 spins, the correlation far from the middle spin is 0.43, where the exact value is 0.18.
- Close to the critical point, longer chains need more epochs and more hidden units. At $B = J$, 256 spins with 256 hidden
  units end 0.8% to 1.1% above the exact energy after 1000 epochs, and 0.4% above it after 4000. At $B = 0.9J$, 1024 spins
  with 64 hidden units stay at the best product state, 1.1% above the exact energy, even with 4000 epochs. There, 256 spins
  end 1.1% above it with 16 hidden units and 0.1% above it with 256.

## [2.2.0] - 2026-12-25

Training is 7 to 52 times faster, depending on the compiler and the chain, and as accurate as before. The README's
1024-spin chain takes two minutes on four images instead of 38, and `data/generate.sh` trains everything in `data` in
about two minutes on 16 cores.

### Added

- `energies_*.csv` has two new columns: the variance of the local energy, which is zero for an exact eigenstate, and the
  imaginary time.
- `network_*.npz` holds the trained network. NumPy reads it, and `RestrictedBoltzmannMachine` takes its arrays back.
- The README has a Results section. It compares the network with exact correlations and with all 4,096 probabilities of a
  12-spin chain, and shows the variance during training. The learning curve also shows the average order.
- `sample_distribution` and `reconfiguration_step` are public. New tests compare the sampler with the exact
  probabilities of a small chain, and the optimization step with double precision.

### Changed

- The Markov chain and the local energies need no exponentials or logarithms for each flipped spin, only
  multiplications. With ifx, those functions took about 80% of the time.
- The step for the weights no longer stores their derivatives for every sample. For 1024 spins and 64 hidden units, an
  image needs 31 MB of memory instead of 158 MB. The step's rounding errors are also smaller.
- When there are fewer samples than spins, the step for the visible biases is solved with one equation per sample instead
  of one per spin.
- The linear systems are solved with LAPACK's `ppsv` instead of its expert driver `ppsvx`.
- Subnormal numbers are set to zero during training. gfortran and flang computed with them very slowly.
- The data and figures are regenerated. The long chains end 0.003% above the exact energy, as before.
- IO-Fortran-Library is upgraded to 2.4.0.

### Known issues

- Near the critical point, $B$ from $J$ to $1.2J$, the energy of the 64-spin chain is still 1% to 1.5% above the exact
  value. For $B$ from about $0.8J$ to $1.2J$, it can jump by a few percent from one epoch to the next
  ([#18](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/18)).
- Training can become unstable for disordered chains longer than 64 spins, in this version and in 2.1.0 alike. With 128
  spins, 128 hidden units and four images at $B = 1.6J$, six of eight runs ended 3% to 26% above the exact energy, and
  the other two 0.4% and 1.4% above it. More epochs don't help. This is also part of
  [#18](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/18).
- The error bars don't account for the autocorrelation of the Markov chain. In the data here, the energies of successive
  epochs scatter up to 1.9 times as much as the error bars say, and up to 2.7 times near the critical point.

## [2.1.0] - 2026-12-21

The network now learns the disordered phase of a 64-spin chain. For $B$ from $1.3J$ to $1.9J$, its energy ends 0.1% to
0.5% above the exact value, against 3% to 5% before.

### Fixed

- The weights start as centered random numbers. They used to start nearly equal, so the hidden units got nearly the same
  updates. With 64 spins, 64 hidden units and one image at $B = 1.6J$, the random start ends 0.4% above the exact
  energy, and the old one 0.9% to 2.3%
  ([#11](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/11)).
- In the disordered phase, $|B| \geq |J|$, the time step is shortened when one step would change the wave function too
  much. With the block-diagonal $S$, training could diverge there.

### Changed

- The field sweep in `data/field_sweep` uses 64 hidden units for its 64 spins instead of 16. With 16, the energy stays
  close to that of the best product state, which stays ordered up to $B = 2J$, whichever way the weights start.
- The field sweep figure also shows the best product state (mean field), the baseline a network has to beat.
- The imaginary time in the training log adds up the time steps actually taken.
- The data and figures are regenerated. The long chains end as close to the exact energy as before.

### Known issues

- Near the critical point, $B$ from $J$ to $1.2J$, the energy of the 64-spin chain is still 1% to 1.6% above the exact
  value, and it can jump by a few percent from one epoch to the next
  ([#18](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/18)).
- Longer disordered chains train more slowly. With 128 spins, 128 hidden units and four images at $B = 1.6J$, the energy
  is 1.4% above the exact value after 1000 epochs and still falling.
- The error bars don't account for the autocorrelation of the Markov chain, so they are too small.

## [2.0.0] - 2026-11-12

The training now reaches the exact ground state. On the README's chains, 1024 spins with $J = -0.5$ and 1000 spins
with $J = 0.5$, both at $B = 0.1$, the energy ends within 0.003% of the exact value, against about 0.8% before. The
project also builds with any Fortran 2018 compiler and any LAPACK, on Linux, macOS and Windows.

### Fixed

- The sampler ran a short chain from the same configuration every time, with a burn-in and spacing that shrank
  with each epoch to almost nothing. It now runs one continuous Markov chain with a fixed burn-in of $5n$ steps and
  $n$ steps between samples. The old sampler gave energies below the exact ground state, error bars of zero, and
  trained toward the classical all-up state.
- $\theta$ is recomputed from the current parameters each epoch. It was cached and never updated.
- The step for the hidden biases is conjugated, since they enter $\psi$ as $\bar b$. The imaginary part of $b$
  was moving uphill.
- The forces keep the imaginary part of the local energy.
- $\ln(1 + e^\theta)$ and the sigmoid are evaluated without overflow, which caused NaN energies on long chains.
- Training runs for all its epochs. It stopped early once 99.99% of the sampled spins were up, which is the
  classical state rather than the ground state.
- The biases are averaged across coarray images as well as the weights, so the images no longer drift apart.
- The reported wall time is no longer negative with gfortran.

### Changed

- Plain stochastic reconfiguration replaces stochastic reconfiguration with Adam, which trapped long chains in the
  classical state.
- The weight "kick" applied when the error bars were small is removed. It destroyed the converged state.
- Each epoch draws 256 samples on each image instead of 16.
- The demo program takes the chain as arguments: `fpm run -- spins hidden_units J B`.
- The build uses LAPACK's Fortran 77 interface, linked as `lapack` and `blas`, instead of Intel's LAPACK95 module.
  Coarrays are optional, turned on by defining `NNQS_COARRAY`.
- The data and figures are regenerated with the fixed training. The correlations are stored gzipped, and
  `data/generate.sh` regenerates everything.

### Added

- CI with gfortran 15 and 16, ifx and flang on Linux, gfortran on macOS and Windows, and four coarray images with
  ifx and with gfortran and OpenCoarrays.
- A test suite, run with `fpm test`.
- `log_amplitude`, a public method that returns $\ln \psi(s)$ for a configuration $s$.
- `CITATION.cff`.

### Known issues

- In the disordered phase, $B > J$, the network stays too ordered, and its energy is 2% to 5% above the exact value
  ([#11](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/11)).
- The error bars don't account for the autocorrelation of the Markov chain, so they are too small.

## [1.0.5] - 2026-11-11

An archival release of the project as it stood in March 2024, with the results shown in its README. It needs
Intel's toolchain; the [release notes](https://github.com/acbbullock/Neural-Network-Quantum-States/releases/tag/v1.0.5)
explain how to build it today.

[2.1.0]: https://github.com/acbbullock/Neural-Network-Quantum-States/compare/v2.0.0...v2.1.0
[2.0.0]: https://github.com/acbbullock/Neural-Network-Quantum-States/compare/v1.0.5...v2.0.0
[1.0.5]: https://github.com/acbbullock/Neural-Network-Quantum-States/releases/tag/v1.0.5
