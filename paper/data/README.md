# Results of the comparisons in the paper

Each row is one run with J = 0.5 and 256 samples per image, built with ifx 2026.3, of 1000 epochs unless stated.
`error_percent` is the energy above the exact ground-state energy. `step` is `2.2.0` for that release of the program, and
`new` for the main branch after it, whose step for the weights is described in Sec. V E of the paper.

- `start_and_hidden_units.csv`: Table II. 64 spins at B = 0.8 on one image, averaged over the last 64 epochs. Both programs
  got a switch for the `uniform` start: a = b = 0, and weights with normal real parts (mean 0.01, standard deviation 1e-4)
  and imaginary parts (mean -0.005, standard deviation 1e-5). `random` is the start of the program itself.
- `longer_chains.csv`: the runs with 128 and 256 spins quoted in Secs. VII C and D. As many hidden units as spins, four
  images, averaged over the 128 epochs up to `epochs`. Runs 2 and 3 with 256 spins went on to 4000 epochs and have a row
  for each; their program differs from the main branch only in the number of epochs. `jumps` counts the epochs after the
  first 100 in which the energy rose by more than 1% of the exact energy.
