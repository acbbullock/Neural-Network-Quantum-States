#!/usr/bin/env python3
"""collect.py DIR...: one line per run folder made by run1.sh, with the error of the energy averaged over the last 64
epochs, next to the error of the best product state. Needs numpy.

E0 is minus the sum of the singular values of the bidiagonal matrix with B on the diagonal and J above it. The product
state (mean field) has every spin tilted on its own: energy -J sum z_j z_(j+1) - B sum sqrt(1 - z_j^2), minimized."""
import functools, re, sys
from pathlib import Path
import numpy as np

J = 0.5

@functools.cache
def exact(n, B):
    return -np.linalg.svd(np.diag([B]*n) + np.diag([J]*(n-1), 1), compute_uv=False).sum()

@functools.cache
def product(n, B):
    z = np.ones(n)
    while True:
        h = np.zeros(n); h[1:] += J*z[:-1]; h[:-1] += J*z[1:]
        new = h/np.sqrt(h*h + B*B)
        if abs(new - z).max() < 1e-10: break
        z = new
    return -J*(z[1:]*z[:-1]).sum() - B*np.sqrt(1 - z*z).sum()

print(f"{'run':58s} {'epochs':>6s} {'error %':>9s} {'+-':>7s} {'product %':>9s} {'min corr':>8s}")
for d in sorted(Path(p) for p in sys.argv[1:]):
    log = (d/'optimization_results.log')
    if not log.exists(): continue
    E = np.array([float(x) for x in re.findall(r'\)\] = (\S+)', log.read_text())])
    if len(E) < 20: continue
    n, B = int(re.search(r'_n(\d+)', d.name)[1]), float(re.search(r'_B([\d.]+)', d.name)[1])
    e0, t = exact(n, B), E[-64:]
    corr = ''
    if (f := d/'data'/'correlations_F.csv').exists():                 # Lowest correlation with the middle spin
        C = np.loadtxt(f, delimiter=',', skiprows=1); C = C if C.shape[0] == n else C.T
        corr = f"{C[:, -64:].mean(axis=1).min():.3f}"
    print(f"{d.name:58s} {len(E):6d} {100*(t.mean()-e0)/-e0:9.4f} {100*t.std()/len(t)**.5/-e0:7.4f} "
          f"{100*(product(n, B)-e0)/-e0:9.4f} {corr:>8s}")
