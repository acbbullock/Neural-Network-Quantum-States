# Numerical experiments

This directory holds the code and results of the tests behind the training fixes in v2.0.0 (#10, #12). It also has
the tests of the disordered phase in issue #11. It isn't part of the program, and fpm in the project root doesn't
build it.

## Layout

- `ablation/` is the 1.0.5 code with a preprocessor switch for each fix, so any combination can be built.
  - `app/main.f90` trains one machine and prints a `RESULT` line. The line gives the Monte Carlo energy and its
    standard error, and the exact energy of the chain. For $n \le 16$ it also gives the exact energy of the
    trained state, summed over all $2^n$ configurations.
  - `app/gradcheck.f90` compares the forces for $b$ and $w$ with finite differences of the exact energy. It is how
    the uphill step for $\mathrm{Im}\,b$ was found.
  - `build.sh` builds the variants into `bin/`.
  - `run1.sh` runs one job.
  - `summarize.py` tabulates a results file.
  - `jobsN.txt` and `resultsN.txt` hold the inputs and outputs of each experiment. Experiments 8 and 9 were started
    without a jobs file; their configurations can be read from the results lines.
- `fixed/` is the fixed code as of #12, with the same command line and `RESULT` line. Its variant is called
  `clean`.
- `v2/` is the released v2.0.0 code with switches that put each defect back, run the full $S$, or drop the sign
  gauge. The teaching paper (branch `paper`, `paper/main.tex`) cites it for its ablation table, its comparison of the
  full and block-diagonal $S$, and the antiferromagnet without the gauge. See [v2.0.0 experiments](#v200-experiments).

- `mean_field/` holds the tests behind the fix for issue #11: why training stopped at the best product state, and which
  start and step limit get it out. See [The mean-field trap](#the-mean-field-trap).

## Switches and variants

| Switch | Fix |
|---|---|
| `FIX_SAMPLER` | One continuous Markov chain, burn-in $5n$, $n$ steps between samples |
| `FIX_THETA` | Recompute $\theta$ from the current parameters |
| `FIX_BCONJ` | Conjugate the step for $b$ |
| `FIX_ADAM` | $\lvert x\rvert^2$ in Adam's second moment |
| `FIX_ELOC` | Keep $\mathrm{Im}\,E_\mathrm{loc}$ in the forces |
| `FIX_STABLE` | Overflow-free $\ln(1+e^\theta)$ and sigmoid |
| `NO_ADAM` | Plain stochastic reconfiguration |
| `NO_KICK` | No weight kick |
| `FULL_SR` | Full stochastic reconfiguration through the $N_s \times N_s$ system (Woodbury), instead of the block-diagonal $S$ |

| Variant | Switches |
|---|---|
| `base` | none (the 1.0.5 code) |
| `theta` | `FIX_THETA` |
| `all` | `FIX_THETA FIX_ADAM FIX_ELOC FIX_BCONJ` |
| `all5` | `all` + `FIX_STABLE` |
| `all6` | `all5` + `FIX_SAMPLER` |
| `samp` | `FIX_STABLE FIX_SAMPLER` |
| `sr` | `all6` + `NO_ADAM` |
| `srnk` | `sr` + `NO_KICK`: every fix |
| `srnk_dp` | `srnk` in double precision |
| `fsr` | `srnk` + `FULL_SR` |
| `nk_only` | `NO_ADAM NO_KICK` alone |
| `no_SAMPLER`, `no_THETA`, `no_BCONJ`, `no_ELOC`, `no_STABLE` | `srnk` without that fix |
| `clean` | the code in `fixed/` |

## Running

From `ablation/`, with fpm 0.13 as `fpm-13`, gfortran and LAPACK:

```bash
./build.sh                   # every variant, or name some: ./build.sh srnk fsr clean
mkdir -p runs
./run1.sh srnk 64 16 0.5 0.1 1000 256 1 0          # variant n m J B epochs samples seed early_exit [dtau]
xargs -P 6 -L 1 ./run1.sh < jobs7.txt > my7.txt    # a whole experiment, six jobs at a time
python3 summarize.py my7.txt
```

`summarize.py` prints one row per configuration. It gives the median relative error of the Monte Carlo energy and
its range over seeds, the error of the exact state energy for small $n$, and the number of NaN runs. `se/spread`
is the reported standard error divided by the spread over seeds; a value far below 1 means the error bars are too
small. It also gives the largest drift of the cached $\theta$.

## Experiments

| File | What it tests |
|---|---|
| `results1.txt` | `base`, `theta`, `all` with 16 samples: the fixes to $\theta$, Adam, $E_\mathrm{loc}$ and $b$, without the sampler fix |
| `results3.txt` | `samp`, `all5`, `all6` with 16 and 256 samples |
| `results4.txt` | `all6` against `sr` (Adam removed), and $\Delta\tau$ of 0.01, 0.05 and 0.1 |
| `results5.txt` | `srnk` (kick removed) and `srnk_dp` (double precision) |
| `results6.txt` | `fsr` against `srnk` at the critical point $B = 0.5$, and 1024 spins with `base` and `srnk` |
| `results7.txt` | Leave-one-out ablation: `nk_only` and each `no_*` |
| `results8.txt` | `clean`, the fixed code, with 16 and 256 samples |
| `results9.txt` | The disordered phase, $B = 0.8$ and $0.95$: `clean` with more epochs, larger $\Delta\tau$ and 64 hidden units, and `fsr` |

All runs use $J = -0.5$ except `results9.txt`, which uses $J = 0.5$; the energy is the same for either sign.

## v2.0.0 experiments

`v2/src/nnqs.F90` is `src/nnqs.f90` of v2.0.0 with these additions. With no switch defined it runs the released
algorithm: seed 1 of $n = 64$, $m = 16$, $B = 0.8$ gives the same energy, to the last digit, as `clean`.

- Run settings (`cfg_max_epochs`, `cfg_num_samples`, `cfg_dtau`) and the results the driver prints. A NaN energy ends
  training instead of stopping the program, so that the run still prints its `RESULT` line.
- The switches:

| Switch | Effect |
|---|---|
| `BREAK_SAMPLER` | The 1.0.5 sampler: burn-in $2001 - 2\,\mathrm{epoch}$, every sample restarted from the same configuration, $2n - \min(2\,\mathrm{epoch}, 2n-1)$ steps per sample |
| `BREAK_THETA` | $\theta$ carried over from the previous parameters instead of recomputed |
| `BREAK_BCONJ` | Step for $b$ not conjugated |
| `BREAK_ELOC` | $\mathrm{Im}\,E_\mathrm{loc}$ dropped from the forces |
| `BREAK_STABLE` | $\ln(1+e^z)$ and $e^z/(1+e^z)$ in their overflowing forms |
| `FULL_SR` | The full $S$ instead of the block-diagonal $S$, with the same $\delta = 10^{-3}$. Every complex parameter is split into its real and imaginary parts, so the step is a real $2N \times 2N$ solve (Woodbury) |
| `NO_GAUGE` | Train on the signed $J$, with no sublattice flip, and no staggering of the correlations |

Variants: `v2` (no switch), `no_SAMPLER`, `no_THETA`, `no_BCONJ`, `no_ELOC`, `no_STABLE` (one switch each), `none`
(all five `BREAK_*`), `v2_dp` (`v2` in double precision), `fsr` (`FULL_SR`) and `nogauge` (`NO_GAUGE`).

`app/main.f90` is the driver of `fixed/` with `nnqs n m J B epochs samples seed [dtau]` (no early exit). For
$n \le 16$ it also prints the exact energy of the trained state, using the signed $J$ for `nogauge`.

From `v2/`, with fpm 0.13 as `fpm-13`, gfortran and LAPACK:

```bash
./build.sh                                         # every variant, or name some: ./build.sh v2 fsr
./runall.sh                                        # jobs_long, jobs_fullsr64 and jobs_ablation_small into results.txt
xargs -P 6 -L 1 ./run1.sh < jobs_gauge.txt > results_gauge.txt
python3 summarize.py results.txt
```

All runs use 1000 epochs, 256 samples, $\Delta\tau = 0.01$, one image, gfortran 16.2 and single precision (except
`v2_dp`). `summarize.py` prints one row per configuration: the median relative error of the final Monte Carlo
energy and its range over seeds, the median error of the exact energy of the trained state for $n \le 16$, how many
runs stopped with an error (`FAIL`), ended in NaN, or ended below $E_0$, and the median standard error divided by the
spread over seeds.

| File | What it tests |
|---|---|
| `jobs_ablation_small.txt`, part of `jobs_long.txt` | Leave-one-out ablation at $J = -0.5$, $B = 0.1$ and $0.5$: $n = 12$, $m = 12$ (10 seeds), $n = 64$, $m = 4$ and $n = 256$, $m = 16$ (5 seeds) |
| `jobs_fullsr64.txt`, part of `jobs_long.txt` | `fsr` against `v2` at $J = 0.5$: $n = 64$, $m = 16$ at seven fields (5 seeds), $n = 256$, $m = 16$ at $B = 0.1, 0.5, 0.8$ (3 seeds) |
| `jobs_gauge.txt` | `nogauge` at $J = -0.5$, $B = 0.1$: $n = 12$ (10 seeds), $n = 64$, $m = 16$ (5 seeds, with `v2` for comparison), $n = 256$, $m = 16$ (3 seeds) |

Since `v2` uses only $|J|$, its runs at $J = 0.5$ and $J = -0.5$ with the same seed are identical.

## The mean-field trap

The energies of the block-diagonal runs in `v2/results.txt` and `ablation/results9.txt` equal those of the best product
state (mean field), in which every spin is tilted on its own. For 64 spins, $J = 0.5$ and one image, the median error is
2.3% against 2.1% for the product state at $B = 0.5$, and 7.1% against 6.9% at $B = 0.8$. The long chains of v2.0.0
end there too: 0.0028% against 0.0025% for 1024 spins at $B = 0.1$. That state stays ordered up to $B = 2J$, which is
why the network looked too ordered (issue #11).

`mean_field/src/nnqs.F90` is `v2/src/nnqs.F90` with more settings, read from the environment by `app/main.f90`. With
none of them set, it is v2.0.0.

| Setting | Effect |
|---|---|
| `SIG` | Weights start as random numbers of this standard deviation, real and imaginary, with biases that center each $s_j$ about 1/2, so the start favors no spin direction. 0 is the start of v2.0.0 |
| `MU` | Adds this multiple of the uniform weight of v2.0.0, $0.01 - 0.005i$, without centering it |
| `DELTA`, `REL` | Diagonal shift, absolute (default $10^{-3}$) and relative to $S_{kk}$ |
| `LIMIT=1` | Time step times $\min(1, \gamma)$, where $\gamma = \mathrm{Re}(x^\dagger F)/(x^\dagger S x)$ with the full $S$ is the length along the block-diagonal step $x$ that fits imaginary-time evolution best |
| `LIMIT=2` | Time step shortened so that $\delta\tau \sqrt{x^\dagger S x}$ is at most `CAP` |
| `LIMIT=3` | Time step times $\gamma$ |
| `LIMIT=4` | Time step shortened so that $\delta\tau \sqrt{x^\dagger S x}$ is at most `CAP` times the standard deviation of $E_\mathrm{loc}$ |
| `LIMIT=5` | Time step at most `CAP` times $\gamma$ |

`build.sh` builds the variants, `run1.sh` runs one job, and `collect.py` tabulates run folders. Each file in `jobs/` is one
experiment, and its lines are arguments of `run1.sh`. The variant names in them (`v2`, `fast`, `lim`, ...) are the
builds at the time, which differ only in which settings existed and in compiler flags; names ending in `fsr` use the full
$S$. All runs use $J = 0.5$, one image and single precision, with $\Delta\tau = 0.01$ unless a ninth number gives it.

`results_01_to_03.txt` has the `RESULT` lines of the first three experiments, with the energy of the last epoch.
`results_04_to_18.txt` and `results_19.txt` have the rest, averaged over the last 64 epochs, next to the error of the product state. Many of
these runs are short tests of stability and are not converged.

What they show:

- **Start** (`01`, `02`, `04`). At $B = 0.8$ with 64 spins and 64 hidden units, the start of v2.0.0 ends 22% and 43% too
  high after 500 epochs without a step limit, and the centered random start (`SIG=0.1`) 0.6% and 0.9%. With 16 hidden
  units the random start still leaves 5%: they are too few for the correlations between neighbors.
- **Start against hidden units** (`19`). The controlled comparison: 64 spins at $B = 0.8$ with the step limit of v2.1.0,
  1000 epochs and three seeds. With 16 hidden units, the start of v2.0.0 ends 6.3% to 6.8% too high and the random
  start of v2.1.0 (`SIG=0.01`) 6.1% to 6.7%, both near the product state's 6.9%. With 32 they end at 4.3% to 4.8% and
  1.8% to 3.1%, and with 64 at 0.9% to 2.3% and 0.41% to 0.42%. So too few hidden units are the main cause, and the
  nearly uniform start is the second.
- **Double-counting** (`06`). For 64 spins $\gamma$ is about 1/25 at $B = 0.95$, and in the ordered phase it gets as small
  as about $1/n$. The blocks each correct the same error, so the step is $1/\gamma$ times too long.
- **Divergence** (`04`, `15`, `17`). With $\Delta\tau = 0.01$ and no limit, 128 spins diverge at $B = 0.8$ and $0.95$, and
  so do 64 spins at $B = 0.95$ with `SIG=0.1`. Halving the time step only delays it for 128 spins at $B = 0.95$.
- **Ordered phase** (`06`, `09`, `13`, `16`). Here the long early steps are what aligns the chain. A cap below about 1.6
  makes 256 spins at $B = 0.1$ oscillate, and the best-fit step leaves them unordered. Without a limit they settle.
- **The rule** (`10`, `16`, `17`). `LIMIT=2` with `CAP` $= 0.05\sqrt{n}$, only where $|B| \geq |J|$. For 64 spins it gives
  0.41% to 0.42% at $B = 0.8$ and 0.23% to 0.27% at $B = 0.95$ after 1000 epochs,
  the same as without a limit, and it keeps the `SIG=0.1` runs from diverging.
- **Larger disordered chains** (`18`). With 64 hidden units and one image, 128 spins under the limit first
  improve and then drift away. Averaged over 100 epochs, the error at $B = 0.8$ falls to 6.6% (product state: 6.9%) and at
  $B = 0.95$ to 5.3% (6.4%), and both end above 11%. With 128 hidden units on four images, the program of the
  `mean-field-trap` branch, which has this start and limit, reaches 1.4% at $B = 0.8$, averaged over the last 100 epochs,
  and is still improving (`energies_n128_m128_B0.80_4images.csv`).
- **Critical point** (`04`, `05`, `12`). At $B = 0.5$ with 64 hidden units and a random start (`SIG=0.1`), the
  block-diagonal $S$ ends 1.8% to 1.9% too high after 400 epochs, with $\Delta\tau$ of 0.01 or 0.003. The full $S$ with
  $\Delta\tau = 0.05$ gives 0.76% and 0.77% after 500 epochs from the start of v2.0.0, and 0.99% and 1.22% from the random start, whose correlations change sign along the chain, as
  with a domain wall.
