# Learning Quantum States with Neural Networks

[![CI](https://github.com/acbbullock/Neural-Network-Quantum-States/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/acbbullock/Neural-Network-Quantum-States/actions/workflows/ci.yml)
[![Latest release](https://img.shields.io/github/v/release/acbbullock/Neural-Network-Quantum-States)](https://github.com/acbbullock/Neural-Network-Quantum-States/releases/latest)
[![License: MIT](https://img.shields.io/github/license/acbbullock/Neural-Network-Quantum-States)](LICENCE)
[![Fortran 2018](https://img.shields.io/badge/Fortran-2018-734f96)](https://fortran-lang.org)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24154188.svg)](https://doi.org/10.5281/zenodo.24154188)

A restricted Boltzmann machine with complex parameters, used as a
variational wavefunction, learns the ground state of the
one-dimensional transverse-field Ising model. It is trained by
variational Monte Carlo with stochastic reconfiguration, written in
standard Fortran 2018, and runs in parallel on any number of coarray
images. The model can be solved exactly, so every result here is
measured against the exact ground-state energy.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="data/training_dark.svg">
  <img alt="Error of the energy while training two chains: both networks start near the energy of the best product state and end far below it, 0.25% and 0.10% above the exact ground-state energy" src="data/training_light.svg">
</picture>

Figure 1: Training the network on two chains of 128 spins with $J =
0.5$, one in each phase, with 128 hidden units and 256 samples per epoch
on each of four images. The chain maps to free fermions, so its exact
ground-state energy is known. The dotted lines are the best product
state, in which every spin is tilted on its own. At $B = 0.8$ the network
ends 0.25% above the exact energy, where the product state is 6.9% above
it. At $B = 0.45$, just below the critical point $B = J$, training starts
from the product state, 1.2% above, and ends 0.10% above.
[Results](#results) has more figures.

## Quick start

With [fpm](https://github.com/fortran-lang/fpm), a Fortran compiler
(gfortran 15 or later, ifx or flang) and LAPACK:

```bash
git clone https://github.com/acbbullock/Neural-Network-Quantum-States
cd Neural-Network-Quantum-States
fpm test
fpm run --profile release -- 64 16 0.5 0.1
```

The last line trains a chain of 64 spins with 16 hidden units, $J =
0.5$ and $B = 0.1$ in a few seconds on one core. It ends within 0.02%
of the exact energy, $-31.831$, and writes its energies to `data/energies_F.csv`,
replacing the committed file (`git restore data` puts it back).
[Building with fpm](#building-with-fpm) explains how to run on many
images.

## Contents

1. [Introduction](#introduction)
2. [Restricted Boltzmann Machines](#restricted-boltzmann-machines)
3. [Neural Network Quantum States](#neural-network-quantum-states)
4. [Transverse Field Ising Model](#transverse-field-ising-model)
5. [Stochastic Optimization](#stochastic-optimization)
6. [Derivation of Optimization
   Algorithm](#derivation-of-optimization-algorithm)
7. [Fortran Implementation](#fortran-implementation)
8. [Results](#results)
9. [Building with fpm](#building-with-fpm)
10. [Citing](#citing)

## Introduction

Quantum mechanics emerges from classical mechanics by the relaxation of
commutativity among the observables as assumed by classical probability
theory. The most striking consequence of this relaxation is the
insufficiency of real-valued probability distributions to encode the
interference phenomena observed by experiment. In response, we
generalize the notion of probability distributions from real-valued
distributions over the set of possible outcomes which combine convexly,
to complex-valued distributions over the set of possible outcomes which
combine linearly. The complex-valued probabilities are able to encode
the observed interference patterns in their relative phases. Such
quantum probability distributions describe our knowledge of possible
outcomes of measurements on systems which cannot be said to be in a
definite state prior to measurement.

The increase in predictive power offered by quantum mechanics came with
the price of computational difficulties. Unlike the classical world,
whose dimensionality scales additively with the number of subsystems,
the dimensionality scaling of quantum systems is multiplicative. Thus,
even small systems quickly become intractable without approximation
techniques. Luckily, it is rarely the case that knowledge of the full
state space is required to accurately model a given system, as most
information may be contained in a relatively small subspace. Many of the
most successful approximation techniques of the last century, such as
Born–Oppenheimer and variational techniques like Density Functional
Theory, rely on this convenient notion for their success. With the rapid
development of machine learning, a field which specializes in
dimensionality reduction and feature extraction of very large datasets,
it is natural to apply these novel techniques for dealing with the
canonical large data problem of the physical sciences.

## Restricted Boltzmann Machines

The Universal Approximation Theorems are a collection of results
concerning the ability of artificial neural networks to arbitrarily
approximate different classes of functions. In particular, the
Restricted Boltzmann Machine (RBM) is a shallow two-layer network
consisting of $n$ input nodes or *visible units*, and $m$ output nodes
or *hidden units* such that each input $v \in \\{0,1\\}^n$ and output $h
\in \\{0,1\\}^m$ are Boolean vectors of respective length. Letting
$\mathcal{M}$ be a parameter manifold with points $\alpha \in
\mathcal{M}$, the RBM is characterized by such parameters $\alpha =
\\{a,b,w\\}$ where $a \in \mathbb{R}^n$ are the visible layer biases, $b
\in \mathbb{R}^m$ are the hidden layer biases, and $w \in \mathbb{R}^{m
\times n}$ are the weights which fully connect the layers. The network
is "restricted" in the sense that there are no intra-layers connections.

Let $V = \\{0,1\\}^n$ be the set of inputs, let $H = \\{0,1\\}^m$ be the
set of outputs, and let $X = V \times H$ be the set of pairs. Then the
RBM is a universal approximator of Boltzmann probability distributions
$p(\alpha):X \to [0,1]$ at each $\alpha \in \mathcal{M}$ defined by
    $$X \ni (v,h) \mapsto p(v,h,\alpha) =
    \frac{\exp[-E(v,h,\alpha)]}{Z(\alpha)} = \frac{\exp(a^\perp v +
    b^\perp h + h^\perp wv)}{\sum_{(v',h') \in X} \exp(a^\perp v' +
    b^\perp h' + {h'}^\perp wv')} \in [0,1]$$
where $E(v,h,\alpha) = -a^\perp v - b^\perp h - h^\perp wv$ is the
parametrized Boltzmann energy and $Z(\alpha) = \sum_{(v',h') \in X}
\exp(a^\perp v' + b^\perp h' + {h'}^\perp wv')$ is the partition
function which normalizes the probabilities, with $\perp$ denoting the
matrix transpose. From the joint probability distribution $p(\alpha)$,
we may construct the marginal distributions as the restrictions
$p_V(\alpha):V \to [0,1]$ and $p_H(\alpha): H \to [0,1]$ at each $\alpha
\in \mathcal{M}$, given by the partial sums
    $$p_V(v,\alpha) = \sum_{h \in H} p(v,h,\alpha)\~\~,\~\~p_H(h,\alpha)
    = \sum_{v \in V} p(v,h,\alpha)$$
over $H$ and $V$ respectively. Due to the restricted nature of the RBM,
the units of each layer are conditionally independent given the other
layer, such that the conditional probabilities are the products
    $$p(h|v,\alpha) = \prod_{i=1}^m p(h_i|v,\alpha)~~,~~p(v|h,\alpha)
    = \prod_{j=1}^n p(v_j|h,\alpha)$$
of the probabilities of the individual units, where $p(h_i=1|v,\alpha)
= 1/(1 + \exp[-(b_i + \sum_j w_{ij} v_j)])$ and $p(v_j=1|h,\alpha) =
1/(1 + \exp[-(a_j + \sum_i h_i w_{ij})])$ are the activation
probabilities. The traditional method for training an RBM
involves [Hinton](https://en.wikipedia.org/wiki/Geoffrey_Hinton)'s
Contrastive Divergence technique, which will not be covered here.

## Neural Network Quantum States

The RBM is a natural choice for representing wave-functions of systems
of spin $\frac{1}{2}$ particles where each input vector represents a
configuration of $n$ spins. Ultimately, we seek to solve the
time-independent Schrödinger equation $H\ket{\psi_0} = E_0\ket{\psi_0}$
for the ground state $\ket{\psi_0}$ and its corresponding energy $E_0$
for a given system having Hamiltonian $H$. We take a variational
approach by proposing a parametrized trial state as a vector-valued
mapping $\ket{\psi}:\mathcal{M} \to \mathcal{H}$ on a low-dimensional
parameter manifold $\mathcal{M}$ of points $\alpha \in \mathcal{M}$ to
a $2^n$-dimensional state space $\mathcal{H}$ and propose infinitesimal
variations to $\alpha \in \mathcal{M}$ until $\ket{\psi(\alpha)} \approx
\ket{\psi_0}$.

Letting $S = \\{0,1\\}^n$ be the set of inputs of the RBM, we may choose
an orthonormal basis $\\{\ket{s}\\} \subset \mathcal{H}$ labeled by the
configurations $s \in S$ such that the trial state at $\alpha \in
\mathcal{M}$ is a linear combination $\ket{\psi(\alpha)} = \sum_{s \in
S} \psi(s,\alpha) \ket{s} \in \mathcal{H}$, where the components
$\psi(s,\alpha) \in \mathbb{C}$ are wave-functions of the configurations
$s \in S$ at each $\alpha \in \mathcal{M}$.

The trial state wave-functions $\psi(\alpha):S \to \mathbb{C}$ are
represented as a Restricted Boltzmann Machine with complex parameters
$\alpha = \\{a,b,w\\}$, constructed as the marginal distribution on the
inputs of the RBM. With inputs $S = \\{0,1\\}^n$ and outputs $H =
\\{0,1\\}^m$, the RBM with complex parameters is a universal
approximator of complex probability distributions $\Psi(\alpha):S \times
H \to \mathbb{C}$ at each $\alpha \in \mathcal{M}$ such that the trial
state wave-functions $\psi(\alpha):S \to \mathbb{C}$ at each $\alpha \in
\mathcal{M}$ are the marginal distribution defined by
    $$S \ni s \mapsto \psi(s,\alpha) = \sum_{h \in H} \Psi(s,h,\alpha) =
    \sum_{h \in H} \exp(a^\dagger s + b^\dagger h + h^\dagger ws) =
    \exp(a^\dagger s) \sum_{h \in H} \exp(b^\dagger h + h^\dagger ws) =
    \exp\bigg(\sum_{j=1}^n a_j^\*s_j\bigg) \sum_{h \in H}
    \exp\bigg(\sum_{i=1}^m b_i^\*h_i + \sum_{i=1}^m h_i \sum_{j=1}^n
    w_{ij} s_j\bigg) = \exp\bigg(\sum_{j=1}^n a_j^\*s_j\bigg) \sum_{h
    \in H} \prod_{i=1}^m \exp\bigg(b_i^\*h_i + h_i \sum_{j=1}^n w_{ij}
    s_j\bigg) = \exp\bigg(\sum_{j=1}^n a_j^\* s_j\bigg) \prod_{i=1}^m
    \sum_{h_i=0}^1 \exp\bigg(b_i^\*h_i + h_i \sum_{j=1}^n w_{ij}
    s_j\bigg) = \exp\bigg(\sum_{j=1}^n a_j^\* s_j\bigg) \prod_{i=1}^m
    \bigg[ 1 + \exp\bigg(b_i^\* + \sum_{j=1}^n w_{ij} s_j\bigg)\bigg]
    \in \mathbb{C}$$
where we ignore the normalization factor of the wave-function, and where
$\dagger$ represents the matrix conjugate transpose. By the Born rule,
the real, normalized probability distribution $p(\alpha):S \to [0,1]$
associated to the wave-function $\psi(\alpha)$ at each $\alpha \in
\mathcal{M}$ is defined by $S \ni s \mapsto p(s,\alpha) =
|\psi(s,\alpha)|^2/\sum_{s' \in S} |\psi(s',\alpha)|^2 \in [0,1]$.

The variational energy functional $E[\psi(\alpha)]$ associated to the
variational state $\ket{\psi(\alpha)}$ at each $\alpha \in \mathcal{M}$
is the statistical expectation $E[\psi(\alpha)] = \langle H
\rangle_{\psi(\alpha)}$ of the Hamiltonian $H$ in the state
$\ket{\psi(\alpha)}$, given by
    $$E[\psi(\alpha)] = \frac{\langle \psi(\alpha), H\psi(\alpha)
    \rangle}{\langle \psi(\alpha), \psi(\alpha) \rangle} =
    \frac{\sum_{s,s' \in S} \psi^\* (s,\alpha) H_{ss'}
    \psi(s',\alpha)}{\sum_{s' \in S} |\psi(s',\alpha)|^2} =
    \frac{\sum_{s \in S} |\psi(s,\alpha)|^2 \left(\sum_{s' \in S}
    H_{ss'} \frac{\psi(s',\alpha)}{\psi(s,\alpha)}\right)}{\sum_{s' \in
    S} |\psi(s',\alpha)|^2} = \sum_{s \in S} p(s,\alpha)
    E_{\text{loc}}(s,\alpha)$$
where we define the variational local energies $E_{\text{loc}}(s,\alpha)
= \sum_{s' \in S} H_{ss'} \frac{\psi(s',\alpha)}{\psi(s,\alpha)}$, with
$H_{ss'}$ being the matrix element of $H$ in between the states
$\ket{s}$ and $\ket{s'}$. Thus $E[\psi(\alpha)] = \sum_{s \in S}
p(s,\alpha) E_{\text{loc}}(s,\alpha)$ is the statistical expectation of
the local energies weighted by the real probability distribution
$p(\alpha):S \to [0,1]$.

## Transverse Field Ising Model

In this demonstration, we assume the prototypical Ising spin model for a
one-dimensional lattice of spin $\frac{1}{2}$ particles, whose
Hamiltonian is a $2^n \times 2^n$ matrix given by
    $$H = -J \sum_{j=1}^{n-1} \sigma_z^{(j)} \sigma_z^{(j+1)} - B
    \sum_{j=1}^n \sigma_x^{(j)}$$
where we use the shorthand notation $\sigma_z^{(j)} \sigma_z^{(j+1)} =
I^{(1)} \otimes \cdots \otimes \sigma_z^{(j)} \otimes \sigma_z^{(j+1)}
\otimes \cdots \otimes I^{(n)}$ to denote the tensor product of the $2
\times 2$ identity matrix with the Pauli matrix $\sigma_z$ located at
positions $j$ and $j+1$, and where $\sigma_x^{(j)} = I^{(1)} \otimes
\cdots \otimes \sigma_x^{(j)} \otimes \cdots \otimes I^{(n)}$ denotes
$\sigma_x$ at position $j$. The constant $J$ represents the nearest
neighbor coupling strength, and $B$ represents the strength of the
transverse field, which the program restricts to $|B| < 1$. The chain
is ordered for $|B| < |J|$ and disordered for $|B| > |J|$, with a
quantum critical point at $|B| = |J|$. When $J>0$, nearest neighbors tend to align
parallel (ferromagnetic), and tend to align anti-parallel when $J<0$
(anti-ferromagnetic). The local energy of a configuration $s \in S$ in
the Ising model can be seen to be
    $$E_{\text{loc}}(s,\alpha) =-J \sum_{j=1}^{n-1} \sigma_j
    \sigma_{j+1} - B \sum_{s' \in S_f}
    \frac{\psi(s',\alpha)}{\psi(s,\alpha)}$$
where $\sigma_j = -2s_j + 1 \in \\{1,-1\\}$ and $S_f$ consists of $n$
configurations in which each respective spin in the configuration $s$
has been inverted.

## Stochastic Optimization

Evaluating the energy functional $E[\psi(\alpha)] = \sum_{s \in S}
p(s,\alpha) E_{\text{loc}}(s,\alpha)$ at each $\alpha \in \mathcal{M}$
involves an explicit calculation of the distribution $p(\alpha):S \to
[0,1]$ for each $s \in S$ and a sum over $2^n$ states. Using Monte Carlo
methods, we may draw $N$ possibly overlapping samples $\tilde{S}$ from
$S$ according to the distribution $p(\alpha)$ such that the drawn
samples $\tilde{S}$ are represented in proportion to their contribution
to $p(\alpha)$. In other words, the samples drawn will tend to be from
regions of $S$ associated with the highest probabilities and which
therefore contribute the most to $E[\psi(\alpha)]$. We may then make the
reasonable approximation
    $$E[\psi(\alpha)] \approx \frac{1}{N} \sum_{s \in \tilde{S}}
    E_{\text{loc}}(s,\alpha)$$
of the energy functional as a simple average of the local energies over
the drawn samples $\tilde{S}$ weighted by equal probabilities $1/N$. The
samples can be drawn using the well-known Metropolis-Hastings algorithm,
a Markov Chain Monte Carlo algorithm of the following form:

```fortran
SUBROUTINE metropolis_hastings:
    markov_chain(1) ← random_sample(n)
    FOR i ∈ [2,N] DO
        s ← markov_chain(i-1)
        rind ← random_index(lo=1, hi=n)
        s_prop ← invert_spin(config=s, at=rind)
        IF r_unif(0,1) < |ψ(s_prop)/ψ(s)|^2 THEN
            markov_chain(i) ← s_prop
        ELSE
            markov_chain(i) ← s
        END IF
    END FOR
    RETURN markov_chain
END SUBROUTINE metropolis_hastings
```

In practice, we allow for a thermalization period, or "burn-in" period,
during which the sampling process moves the initial random sample into
the stationary distribution before we can begin recording samples. As we
can see, the acceptance probabilities in the Metropolis-Hastings
algorithm and the form of the local energy involve only ratios of the
wave-functions $\psi(s,\alpha)$ for different configurations, and
therefore we are justified in ignoring the normalization factor in our
derivation of $\psi(s,\alpha)$. Once all samples are drawn, we may
estimate the energy functional as an average of the local energies over
the drawn samples.

The stochastic optimization algorithm is a first order optimization that
involves infinitesimal variations to the parameters $\alpha \in
\mathcal{M}$ according to the update rule
    $$\alpha \leftarrow \alpha + \delta\alpha$$
where the variation $\delta\alpha$ is in the direction opposite the
generalized forces $F(\alpha)$ having components
    $$F_l(\alpha) = \langle \partial_l^\dagger H \rangle_{\psi(\alpha)}
    - \langle \partial_l^\dagger \rangle_{\psi(\alpha)} \langle H
    \rangle_{\psi(\alpha)} = \frac{\langle \partial_l \psi(\alpha), H
    \psi(\alpha) \rangle}{\langle \psi(\alpha), \psi(\alpha) \rangle} -
    \frac{\langle \partial_l \psi(\alpha), \psi(\alpha) \rangle}{\langle
    \psi(\alpha), \psi(\alpha) \rangle} \frac{\langle \psi(\alpha), H
    \psi(\alpha) \rangle}{\langle \psi(\alpha), \psi(\alpha) \rangle} =
    \sum_{s \in S} p(s,\alpha) O_l^\*(s,\alpha) E_{\text{loc}}(s,
    \alpha) - \bigg[ \sum_{s \in S} p(s,\alpha) O_l^\*(s,\alpha) \bigg]
    \bigg[ \sum_{s \in S} p(s,\alpha) E_{\text{loc}}(s,\alpha) \bigg]
    \approx \frac{1}{N} \sum_{s \in \tilde{S}} O_l^\*(s,\alpha)
    E_{\text{loc}}(s, \alpha) - \bigg[ \frac{1}{N} \sum_{s \in
    \tilde{S}} O_l^\*(s,\alpha) \bigg] \bigg[ \frac{1}{N} \sum_{s \in
    \tilde{S}} E_{\text{loc}}(s, \alpha) \bigg]$$
where we define the logarithmic derivatives
    $$O_l(s,\alpha) = \frac{\partial}{\partial \alpha_l} \ln \psi(s,
    \alpha) = \frac{1}{\psi(s, \alpha)} \frac{\partial}{\partial
    \alpha_l} \psi(s, \alpha)$$
of the variational wave-functions $\psi(s, \alpha)$ in terms of diagonal
operators $O_l$ given by $O_l \psi(s, \alpha) = O_l(s,\alpha)$. In
statistical terms, the forces $F_l$ are the expected values of the
product of deviation operators $\Delta \partial_l^\dagger =
\partial_l^\dagger - \langle \partial_l^\dagger \rangle_{\psi(\alpha)}$
and $\Delta H = H - \langle H \rangle_{\psi(\alpha)}$ in the variational
state $\ket{\psi(\alpha)}$. i.e.
    $$F_l(\alpha) = \langle \Delta \partial_l^\dagger \Delta H
    \rangle_{\psi(\alpha)} = \langle \partial_l^\dagger H - \langle
    \partial_l^\dagger \rangle_{\psi(\alpha)} H - \partial_l^\dagger
    \langle H \rangle_{\psi(\alpha)} + \langle \partial_l^\dagger
    \rangle_{\psi(\alpha)} \langle H \rangle_{\psi(\alpha)}
    \rangle_{\psi(\alpha)} = \langle \partial_l^\dagger H
    \rangle_{\psi(\alpha)} - \langle \partial_l^\dagger
    \rangle_{\psi(\alpha)} \langle H \rangle_{\psi(\alpha)}$$
as a correlation function. We then  pre-condition the forces $F(\alpha)$
with a Hermitian positive-definite matrix $S^{-1}(\alpha)$ prior to
updating the parameters $\alpha \in \mathcal{M}$, such that the update
rule is
    $$\alpha \leftarrow \alpha + \delta\alpha = \alpha - \delta\tau
    S^{-1}(\alpha) F(\alpha)$$
for some small time step $\delta \tau > 0$, where the matrix $S(\alpha)$
    is known as the stochastic reconfiguration matrix whose components
    are the correlation functions
    $$S_{kl}(\alpha) = \langle \Delta \partial_k^\dagger \Delta
    \partial_l \rangle_{\psi(\alpha)} = \langle \partial_k^\dagger
    \partial_l \rangle_{\psi(\alpha)} - \langle \partial_k^\dagger
    \rangle_{\psi(\alpha)} \langle \partial_l \rangle_{\psi(\alpha)} =
    \frac{\langle \partial_k \psi(\alpha), \partial_l \psi(\alpha)
    \rangle}{\langle \psi(\alpha), \psi(\alpha) \rangle} - \frac{\langle
    \partial_k \psi(\alpha), \psi(\alpha) \rangle}{\langle \psi(\alpha),
    \psi(\alpha) \rangle} \frac{\langle \psi(\alpha), \partial_l
    \psi(\alpha) \rangle}{\langle \psi(\alpha), \psi(\alpha) \rangle} =
    \sum_{s \in S} p(s,\alpha) O_k^\*(s,\alpha) O_l(s,\alpha) - \bigg[
    \sum_{s \in S} p(s,\alpha) O_k^\*(s,\alpha) \bigg] \bigg[ \sum_{s
    \in S} p(s,\alpha) O_l(s,\alpha) \bigg] \approx \frac{1}{N} \sum_{s
    \in \tilde{S}} O_k^\*(s,\alpha) O_l(s,\alpha) - \bigg[ \frac{1}{N}
    \sum_{s \in \tilde{S}} O_k^\*(s,\alpha) \bigg] \bigg[ \frac{1}{N}
    \sum_{s \in \tilde{S}} O_l(s,\alpha) \bigg]$$
of the derivative deviations.

## Derivation of Optimization Algorithm

Let $V$ be a neighborhood of a point $\alpha \in \mathcal{M}$ with a
local chart of coordinate functions $\alpha_l:\mathcal{M} \to
\mathbb{C}$ such that $\alpha_l(\alpha) = 0$ is the origin of the local
coordinate system. To derive the stochastic optimization update rule, we
first expand the function $\ket{\psi}:\mathcal{M} \to \mathcal{H}$ in a
Taylor series
    $$\ket{\psi} = \ket{\psi(\alpha)} + \sum_l \frac{\partial}{\partial
    \alpha_l} \ket{\psi(\alpha)} \alpha_l + \frac{1}{2} \sum_{kl}
    \frac{\partial^2}{\partial \alpha_k \partial \alpha_l}
    \ket{\psi(\alpha)} \alpha_k \alpha_l + \cdots$$
about $\alpha \in \mathcal{M}$. At some nearby point $\alpha +
\delta\alpha \in V$, we have
    $$\ket{\psi(\alpha + \delta\alpha)} = \ket{\psi(\alpha)} + \sum_l
    \delta\alpha_l \frac{\partial}{\partial \alpha_l} \ket{\psi(\alpha)}
    + \frac{1}{2} \sum_{kl} \delta\alpha_k \delta\alpha_l
    \frac{\partial^2}{\partial \alpha_k \partial \alpha_l}
    \ket{\psi(\alpha)} + \cdots \in \mathcal{H}$$
where $\delta\alpha_l \in \mathbb{C}$ is an infinitesimal variation in
the $l$-th direction, which is approximated to first order as an affine
function
    $$\ket{\psi(\alpha + \delta\alpha)} \approx \ket{\psi(\alpha)} +
    \sum_l \delta\alpha_l \frac{\partial}{\partial \alpha_l}
    \ket{\psi(\alpha)} \in \mathcal{H}$$
on $V$. Here, the $\delta\alpha_l$ represent the amount of change to
$\alpha$ in each direction needed to linearly approximate the function
$\ket{\psi}$ at $\alpha + \delta\alpha \in V$ from the neighboring point
$\alpha \in \mathcal{M}$, so that the affine approximation becomes exact
in the limit $\delta\alpha_l \to 0$.

Similarly, we define a path $\alpha:[\tau, \tau + \delta \tau] \to
\mathcal{M}$ in $\mathcal{M}$ where $\delta\tau > 0$ such that
$\alpha(\tau) = \alpha \in \mathcal{M}$ and $\alpha(\tau + \delta \tau)
= \alpha + \delta\alpha \in V$, and expand the path about $\tau \in
\mathbb{R}$ to see
    $$\alpha(\tau + \delta \tau) = \alpha(\tau) + \delta\tau \frac{d
    \alpha}{d\tau}(\tau) + \frac{\delta\tau^2}{2} \frac{d^2
    \alpha}{d\tau^2}(\tau) + \cdots \approx \alpha(\tau) + \delta\tau
    \frac{d \alpha}{d\tau}(\tau) \in \mathcal{M}$$
which is an affine function on the closed interval $[\tau, \tau + \delta
\tau] \subset \mathbb{R}$. Evaluating $\ket{\psi}:\mathcal{M} \to
\mathcal{H}$ at $\alpha(\tau + \delta \tau) \in V$, we find that
    $$\ket{\psi(\alpha(\tau + \delta \tau))} \approx
    \ket{\psi(\alpha(\tau))} + \delta\tau
    \frac{d}{d\tau}\ket{\psi(\alpha(\tau))} \in  \mathcal{H}$$
is an affine function on $V$ which becomes exact in the limit
$\delta\tau \to 0$. We may compare the first order terms of
$\ket{\psi(\alpha(\tau + \delta \tau))}$ and $\ket{\psi(\alpha +
\delta\alpha)}$ to find that
    $$\delta \tau \frac{d}{d\tau} \ket{\psi(\alpha(\tau))} = \delta \tau
    \sum_l \frac{\partial}{\partial \alpha_l} \ket{\psi(\alpha(\tau))}
    \frac{d \alpha_l}{d\tau}(\tau) = \sum_l \delta\alpha_l(\tau)
    \frac{\partial}{\partial \alpha_l} \ket{\psi(\alpha(\tau))}$$
is a linear combination of the tangent vectors $\frac{d
\alpha_l}{d\tau}(\tau)$ at $\alpha(\tau) \in \mathcal{M}$, so that the
total variation $\delta\alpha(\tau) = \delta \tau \frac{d
\alpha}{d\tau}(\tau)$ needed to linearly approximate the function
$\ket{\psi}$ at $\alpha(\tau + \delta\tau) \in V$ from the neighboring
point $\alpha(\tau) \in \mathcal{M}$ at time $\tau$ is in the direction
of the tangent vector $\frac{d \alpha}{d\tau}(\tau)$ at $\alpha(\tau)
\in \mathcal{M}$ such that
    $$\alpha(\tau + \delta \tau) \approx \alpha(\tau) +
    \delta\alpha(\tau) = \alpha(\tau) + \delta \tau \frac{d
    \alpha}{d\tau}(\tau)$$
is the infinitesimal change in the parameters $\alpha(\tau) \in
\mathcal{M}$ at time $\tau$ over the interval $[\tau, \tau + \delta
\tau]$. Letting $T_\alpha \mathcal{M}$ denote the tangent space of
$\mathcal{M}$ at $\alpha(\tau) \in \mathcal{M}$ and $T_{\psi(\alpha)}
\mathcal{H}$ denote the tangent space of $\mathcal{H}$ at
$\ket{\psi(\alpha(\tau))} \in \mathcal{H}$, we push forward the local
vector field $\frac{d \alpha}{d\tau}$ on $V \subset \mathcal{M}$ to the
local vector field $\frac{d}{d\tau} \ket{\psi(\alpha)}$ on the image
$\tilde{V} = \ket{\psi(V)} \subset \mathcal{H}$ of $V$ under the mapping
$\ket{\psi}:\mathcal{M} \to \mathcal{H}$, and note that
    $$\frac{d}{d\tau} \ket{\psi(\alpha(\tau))} \in T_{\psi(\alpha)}
    \tilde{V}$$
is the pushforward of the tangent vector $\frac{d \alpha}{d\tau}(\tau)
\in T_\alpha \mathcal{M}$ at $\alpha(\tau) \in \mathcal{M}$.

By the time-dependent Schrödinger equation, the state
$\ket{\psi(\alpha(t))} \in \mathcal{H}$ at some time $t$ will evolve
according to $i \frac{d}{dt} \ket{\psi(\alpha(t))} = H
\ket{\psi(\alpha(t))}$, which is satisfied (up to a constant) by the
propagator $U(t_2 - t_1) = \exp[-i(t_2-t_1)H]$ given the Hamiltonian
$H$. Here, the Hamiltonian $H$ is the infinitesimal generator of the
one-parameter unitary group of time translations whose elements are the
unitary transformations $U(t_2 - t_1):\mathcal{H} \to \mathcal{H}$ on
the state space $\mathcal{H}$ for any $t_1, t_2 \in \mathbb{R}$. By
performing a Wick rotation $\tau = it$, the state
$\ket{\psi(\alpha(\tau))} \in \mathcal{H}$ at some imaginary time $\tau$
will evolve according to the imaginary-time Schrödinger equation
$-\frac{d}{d\tau} \ket{\psi(\alpha(\tau))} = H
\ket{\psi(\alpha(\tau))}$, which is satisfied (up to a constant) by the
non-unitary propagator $U(\tau_2 - \tau_1) = \exp[-(\tau_2-\tau_1)H]$.
Taking $\tau_1 = \tau$ and $\tau_2 = \tau + \delta\tau$, we propagate
the state $\ket{\psi(\alpha(\tau))} \in \mathcal{H}$ by
    $$\ket{\psi(\alpha(\tau + \delta \tau))} = U(\delta\tau)
    \ket{\psi(\alpha(\tau))} = \ket{\psi(\alpha(\tau))} - \delta \tau H
    \ket{\psi(\alpha(\tau))} + \frac{(-\delta\tau)^2}{2}H^2
    \ket{\psi(\alpha(\tau))} + \cdots \approx \ket{\psi(\alpha(\tau))} -
    \delta \tau H \ket{\psi(\alpha(\tau))} \in \mathcal{H}$$
approximated to first order over the interval $[\tau, \tau + \delta
\tau]$, which becomes exact in the limit $\delta\tau \to 0$. Enforcing a
different normalization for the propagator, we may also evolve the state
$\ket{\psi(\alpha(\tau))} \in \mathcal{H}$ according to $-
\Delta\frac{d}{d\tau} \ket{\psi(\alpha(\tau))} = \Delta H
\ket{\psi(\alpha(\tau))}$ involving the deviations $\Delta
\frac{d}{d\tau} = \frac{d}{d\tau} - \left\langle \frac{d}{d\tau}
\right\rangle_{\psi(\alpha)}$ and $\Delta H = H - \langle H
\rangle_{\psi(\alpha)}$, which is often more advantageous in a
stochastic framework.

To determine the actual form of the tangent vector $\frac{d
\alpha}{d\tau}(\tau) \in T_\alpha \mathcal{M}$ at time $\tau$, we impose
the constraint that the projection
    $$\left\langle \frac{d}{d\tau} \psi(\alpha(\tau)), \bigg[ \Delta
    \frac{d}{d\tau} + \Delta H \bigg] \psi(\alpha(\tau)) \right\rangle =
    0$$
of the state $[ \Delta \frac{d}{d\tau} + \Delta H ]
\ket{\psi(\alpha(\tau))} \in T_{\psi(\alpha)} \mathcal{H}$ onto the
tangent vector $\frac{d}{d\tau} \ket{\psi(\alpha(\tau))} \in
T_{\psi(\alpha)} \tilde{V}$ vanishes, a type of Galerkin condition known
as the Dirac-Frenkel-McLachlan variational principle. This condition is
motivated by the fact that the subspace $\tilde{V} \subset \mathcal{H}$
is typically of much smaller dimension than $\mathcal{H}$ itself since
$\mathcal{M}$ is typically of much smaller dimension than $\mathcal{H}$
as manifolds, resulting in a situation where the tangent vector
$\frac{d}{d\tau} \ket{\psi(\alpha(\tau))}  \in T_{\psi(\alpha)}
\tilde{V}$ is contained to a low dimensional subspace but $H
\ket{\psi(\alpha(\tau))} \in T_{\psi(\alpha)} \mathcal{H}$ is not
necessarily contained to this subspace. In order for the imaginary-time
Schrödinger equation $-\frac{d}{d\tau} \ket{\psi(\alpha(\tau))} = H
\ket{\psi(\alpha(\tau))}$ to hold, we must have that the norm of the
state $[\frac{d}{d\tau} + H] \ket{\psi(\alpha(\tau))}$ is vanishing, or
equivalently that its projection onto the subspace containing
$\frac{d}{d\tau} \ket{\psi(\alpha(\tau))}$ is vanishing, i.e. that there
is no overlap between $[\frac{d}{d\tau} + H] \ket{\psi(\alpha(\tau))}$
and $\frac{d}{d\tau} \ket{\psi(\alpha(\tau))}$. The same argument holds
for the state $[\Delta\frac{d}{d\tau} + \Delta H]
\ket{\psi(\alpha(\tau))}$ formed by the deviation operators. From the
overlap condition, we have explicitly
    $$0 = \sum_k \frac{d \alpha_k^\*}{d\tau}(\tau)
    \frac{\partial}{\partial \alpha_k} \bra{\psi(\alpha(\tau))} \bigg[
    \sum_l \frac{d \alpha_l}{d\tau}(\tau) \frac{\partial}{\partial
    \alpha_l} \ket{\psi(\alpha(\tau))} - \sum_l \frac{d
    \alpha_l}{d\tau}(\tau) \langle \partial_l \rangle_{\psi(\alpha)}
    \ket{\psi(\alpha(\tau))} + H \ket{\psi(\alpha(\tau))} - \langle H
    \rangle_{\psi(\alpha)} \ket{\psi(\alpha(\tau))} \bigg] = \sum_k
    \frac{d \alpha_k^\*}{d\tau}(\tau) \bigg[ \sum_l \frac{d
    \alpha_l}{d\tau}(\tau) \langle \partial_k^\dagger \partial_l
    \rangle_{\psi(\alpha)} - \sum_l \frac{d \alpha_l}{d\tau}(\tau)
    \langle \partial_k^\dagger \rangle_{\psi(\alpha)} \langle \partial_l
    \rangle_{\psi(\alpha)} + \langle \partial_k^\dagger H
    \rangle_{\psi(\alpha)} - \langle \partial_k^\dagger
    \rangle_{\psi(\alpha)} \langle H \rangle_{\psi(\alpha)} \bigg] =
    \sum_k \frac{d \alpha_k^\*}{d\tau}(\tau) \bigg[ \sum_l \frac{d
    \alpha_l}{d\tau}(\tau) S_{kl}(\alpha) + F_k(\alpha) \bigg]$$
which is true when each term is identically zero, i.e. when
    $$\sum_l \frac{d \alpha_l}{d\tau}(\tau) S_{kl}(\alpha) = -
    F_k(\alpha)$$
is true. This system of linear equations can be written in matrix form
as
    $$S(\alpha) \frac{d \alpha}{d\tau}(\tau) = -F(\alpha)$$
whose formal solution is
    $$\frac{d \alpha}{d\tau}(\tau) = - S^{-1}(\alpha) F(\alpha)$$
such that
    $$\alpha(\tau + \delta \tau) \approx \alpha(\tau) +
    \delta\alpha(\tau) = \alpha(\tau) + \delta \tau \frac{d
    \alpha}{d\tau}(\tau) = \alpha(\tau) - \delta \tau S^{-1}(\alpha)
    F(\alpha)$$
is the infinitesimal change in the parameters $\alpha(\tau) \in
\mathcal{M}$ due to the non-unitary, imaginary-time evolution of the
state $\ket{\psi(\alpha(\tau))}$ over the interval $[\tau, \tau + \delta
\tau]$.

It must be noted that the initialization of the parameters can have a
dramatic effect on the performance of the algorithm. The initial state
$\ket{\psi(\alpha(0))}$ must be chosen such that $\langle \psi_0,
\psi(\alpha(0)) \rangle \neq 0$, or else learning is not possible. The
more overlap there is with the ground state, the more efficient the
algorithm will be. With at least some overlap, we will expect that
$\ket{\psi(\alpha(\tau))} \to \ket{\psi_0}$ as $\tau \to \infty$ for a
sufficiently small time step $\delta\tau$. This can be seen by noting
the change in the energy functional over the interval $[\tau, \tau +
\delta \tau]$, by taking the expectation of $H$ in the state
$\ket{\psi(\alpha(\tau + \delta\tau))} \approx \ket{\psi(\alpha(\tau))}
- \delta \tau \Delta H \ket{\psi(\alpha(\tau))} =
\ket{\psi(\alpha(\tau))} + \delta \tau \Delta \frac{d}{d\tau}
\ket{\psi(\alpha(\tau))}$, i.e.
    $$E[\psi(\alpha(\tau + \delta\tau))] = E[\psi(\alpha(\tau))] -
    2\delta\tau F^\dagger(\alpha) S^{-1}(\alpha) F(\alpha) +
    \mathcal{O}(\delta\tau^2)$$
where $\mathcal{O}(\delta\tau^2)$ denotes the term involving
$\delta\tau^2$. Since $\delta\tau > 0$ and $S(\alpha)$ is
positive-definite, the second term will be strictly negative, such that
the change in energy $E[\psi(\alpha(\tau + \delta\tau))] -
E[\psi(\alpha(\tau))] < 0$ for a sufficiently small time step
$\delta\tau$.

## Fortran Implementation

We implement the stochastic optimization algorithm as a type-bound
procedure of a type `RestrictedBoltzmannMachine`:

```fortran
type RestrictedBoltzmannMachine
    private
    integer :: v_units = 0                                                !! Number of visible units
    integer :: h_units = 0                                                 !! Number of hidden units
    real(kind=rk),    allocatable, dimension(:)   :: a                        !! Visible biases
    complex(kind=rk), allocatable, dimension(:)   :: b                         !! Hidden biases
    complex(kind=rk), allocatable, dimension(:,:) :: w                               !! Weights
    character(len=1) :: alignment = 'N'                               !! For tracking spin alignment
    logical          :: initialized = .false.                               !! Initialization status
    contains
        private
        procedure, pass(self), public :: stochastic_optimization          !! Public training routine
        procedure, pass(self), public :: log_amplitude                          !! ln ψ(s) for one s
        procedure, pass(self), public :: prob_ratio               !! Probability ratio p(s_2)/p(s_1)
        procedure, pass(self), public :: ising_energy                          !! Ising local energy
        procedure, pass(self), public :: sample_distribution       !! MCMC routine for sampling p(s)
        procedure, pass(self), public :: reconfiguration_step  !! Direction of the step for a, b, w
        procedure, pass(self), public :: init                              !! Initialization routine
        procedure, pass(self)         :: propagate        !! Routine for updating weights and biases
end type RestrictedBoltzmannMachine
```

In practice, we define the visible layer biases `a` as type `real` due
to the fact that the logarithmic derivatives $O_{a_j}(s,a,b,w) = s_j$
are real for all $j \in [1,n]$ such that the imaginary component will
remain zero over the course of learning. Each epoch takes the plain
stochastic reconfiguration step $\delta\alpha = -\delta\tau
S^{-1}(\alpha) F(\alpha)$ with no momentum, where $\delta\tau = 0.01$
unless the step is limited as described below. The step uses a block-diagonal approximation of
$S(\alpha)$ rather than the full matrix derived above: one block for
the visible biases $a$, one for the hidden biases $b$, and one $m
\times m$ block for the weights $w_{ij}$ of each visible unit $j$, so
the correlations between blocks are neglected. Since $a$ is real, its
block uses the real parts of $S$ and $F$. A shift of $10^{-3}$ is added
to the diagonal of each block, which is then solved with LAPACK's
packed positive-definite solver.

Since the blocks are solved separately, blocks that change the
wave-function in similar ways each correct the same error, and together
they step too far. So it matters which variables the blocks belong to.
The derivative with respect to $w_{ij}$ is $s_j g_i$, where $g_i$ is the
one with respect to $b_i^\*$. With $s_j \in \\{0,1\\}$, it is $\frac{1}{2}
g_i + (s_j - \frac{1}{2}) g_i$, and the first term is the same for all
$n$ spins. The steps for the weights would then add up to about $n/2$
times the right one along $g_i$, and they would drive the two spin
directions apart, although the energy treats them alike.

The program therefore measures each spin from its average over the
samples and uses the derivatives $(s_j - \langle s_j \rangle) g_i$, which
have little in common with $g_i$. This doesn't change the network, only
the variables the step is solved in. They are $w_{ij}$ and $c_i = b_i^\* +
\sum_j \langle s_j \rangle w_{ij}$, since $\theta_i = b_i^\* + \sum_j w_{ij}
s_j = c_i + \sum_j w_{ij} (s_j - \langle s_j \rangle)$. The step for
$b_i^\*$ is the one for $c_i$ less $\sum_j \langle s_j \rangle \delta
w_{ij}$.

In the ordered phase, a spin has its rarer value in only a few samples,
often fewer than there are hidden units. They would make up nearly all of
its block of $S(\alpha)$, and the step would mostly fit noise. So the
blocks for the weights are approximated as a product of two averages,
    $$S_{ii'} = v \langle g_i^\* g_{i'} \rangle, \qquad v = \frac{1}{n}
    \sum_{j=1}^n \langle s_j \rangle (1 - \langle s_j \rangle)$$
where $v$ is the average variance of the spins. Every sample counts in
both, and the block is the same for all spins, so it is factorized only
once per epoch. [K-FAC](https://arxiv.org/abs/1503.05671), a method for
training neural networks, approximates its matrices in the same way.

The blocks still have small parts in common, so the program also
shortens $\delta\tau$ whenever the change of $\ln \psi(s)$ in one step,
$\delta\tau \sum_l O_l(s,\alpha) [S^{-1}(\alpha) F(\alpha)]_l$, would have
a standard deviation over the samples above $0.05 \sqrt{n}$. With the full
matrix $S(\alpha)$, that standard deviation is the distance between the
states before and after the step.

The following is a dependency tree for the type-bound procedures:

```text
RestrictedBoltzmannMachine
    |---stochastic_optimization
    |   |---init
    |   |---sample_distribution
    |   |---propagate
    |   |   |---reconfiguration_step
```

Training doesn't call `log_amplitude`, `prob_ratio` and `ising_energy`.
They evaluate a given network directly from $\ln \psi$, and the tests
compare the faster calculations below with them.

Training needs a great many ratios
$\psi(s',\alpha)/\psi(s,\alpha)$ for configurations $s'$ that differ
from $s$ in a single spin $j$. Each step of the Markov chain needs one,
and each local energy needs $n$. With $\theta_i = b_i^\* + \sum_j w_{ij}
s_j$, such a ratio is
    $$\frac{\psi(s',\alpha)}{\psi(s,\alpha)} = e^{\pm a_j}
    \prod_{i=1}^m \frac{1 + e^{\theta_i \pm w_{ij}}}{1 + e^{\theta_i}}
    = e^{\pm a_j} \prod_{i=1}^m \left[ 1 + g_i \left( e^{\pm w_{ij}} -
    1 \right) \right], \qquad g_i = \frac{e^{\theta_i}}{1 +
    e^{\theta_i}}$$
where the sign is positive if $s_j$ goes from $0$ to $1$, and negative
otherwise. The exponentials of the parameters are the same for all
samples, so `sample_distribution` computes them once per epoch, and each
ratio then takes only multiplications. When a flip is accepted, $g_i$
becomes $g_i e^{\pm w_{ij}} / [1 + g_i (e^{\pm w_{ij}} - 1)]$. It is
computed afresh from $\theta_i$ after every $n$ steps, so that rounding
errors don't build up.

The block for the biases $a$ has $n$ rows, but its rank is less than the
number of samples $N$. If $n > N$, the program solves an equivalent
system with $N$ rows instead. Neither this nor the formula for the
ratios changes the algorithm, only the rounding errors.

The `stochastic_optimization` routine takes advantage of the coarray
features of Fortran 2008 and, in particular, the collective subroutine
extensions of Fortran 2018, allowing for many images of the program to
run concurrently with collective communication. Each image runs its own
Markov chain, and at the start of every epoch the biases and weights are
averaged across images, so every image samples the same wave-function
and training follows the average of their steps.

From a main program, we simply need to initialize the random number
generator, instantiate a `RestrictedBoltzmannMachine`, and call the
`stochastic_optimization` routine with the desired Ising model
parameters:

```fortran
call random_init(repeatable=.false., image_distinct=.true.)
psi = RestrictedBoltzmannMachine(v_units, h_units)
call psi%stochastic_optimization( ising_params=[J, B] )
```

At the end of training, the program writes three files to the `data`
folder. Their names end in `A` for an antiferromagnetic chain, $J < 0$,
and in `F` for a ferromagnetic one:

* `energies_*.csv` has a row for each epoch, with the energy, its
  statistical error, the variance of the local energy and the imaginary
  time $\tau$. The steps vary in length, so the time isn't proportional
  to the epoch.
* `correlations_*.csv` has the correlation of every spin with the middle
  one, with sites in rows and epochs in columns.
* `network_*.npz` has the trained network, as arrays `a`, `b` and `w`
  that `numpy.load` reads. Passing them to `RestrictedBoltzmannMachine`
  as `a`, `b` and `w` gives a network that `log_amplitude` can evaluate.

Note: with `init`, the real and imaginary parts of each weight are drawn
from a Gaussian distribution with mean $0$ and standard deviation
$0.01$, using a routine adapted from
[ROOT](https://root.cern.ch/doc/master/TRandom_8cxx_source.html#l00274).
The biases are set to $a_j = -\frac{1}{2} \sum_i \text{Re}\, w_{ij}$ and
$b_i^\* = -\frac{1}{2} \sum_j w_{ij}$, so that the initial state favors
neither spin direction. In the ordered phase, $|B| < |J|$, $\text{arcosh}
|2J/B|$ is then added to every $a_j$, which gives the best product state,
in which every spin is tilted on its own. Otherwise, parts of a long
chain can order in opposite ways, and the walls between them are slow to
go. The random weights set the hidden units apart, since units that start
out exactly alike would always receive the same updates.

In the disordered phase, use about as many hidden units as spins. For 64
spins with $J = 0.5$ and $B = 0.8$, the energy ends 0.15% above the exact
one with 64 hidden units, and 2.7% above it with 16.

## Results

The figures here, like Figure 1, compare the network with exact results.
`Rscript data_visualization.R` draws them from the files in `data`.

Deep in the ordered phase, much longer chains are easy. By default the
program trains an antiferromagnetic chain of 1024 spins with 64 hidden
units, $J = -0.5$ and $B = 0.1$. That takes 51 seconds on four images with
ifx, and the energy ends 0.003% above the exact one. But so does the best
product state, from which training starts. A small error at a weak field
therefore doesn't show that the network has learned any correlations, and
the figures use stronger fields.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="data/correlations_dark.svg">
  <img alt="Correlation against distance at three fields: the network follows the exact values in the ordered and the disordered phase" src="data/correlations_light.svg">
</picture>

Figure 2: Correlation with the middle spin against the distance from it,
in chains of 64 spins with $J = 0.5$ and 64 hidden units, each trained
at its own field $B$. In the disordered phase the correlations die out
over a few sites, and the network follows them. In the product state,
the best state in which every spin is tilted on its own, they stay
almost constant up to the ends of the chain.
Not shown is the critical point, $B = J$. There the network still
overestimates the correlations of distant spins, which are 0.43 on
average at 16 or more sites from the middle, against 0.18 exactly
([#18](https://github.com/acbbullock/Neural-Network-Quantum-States/issues/18)).

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="data/small_chain_dark.svg">
  <img alt="Probability of each of the 4,096 configurations of 12 spins, from the network against the exact value: the points lie along the diagonal" src="data/small_chain_light.svg">
</picture>

Figure 3: Probability of every configuration of 12 spins with $J = 0.5$
and $B = 0.8$, from a network with 12 hidden units and from the exact
ground state. The overlap $|\langle \psi_0, \psi \rangle|^2$ of the two
normalized states is 99.9%, and the configurations that hold 95% of the
exact probability come out within 23% of it, nine in ten of them within
8%. The two likeliest are the fully aligned ones, and both come out 10%
too low. The program doesn't impose the symmetry that makes the two equal.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="data/variance_dark.svg">
  <img alt="Variance of the energy per spin during training: it falls by factors of about 24 and 7 and levels off with the energy" src="data/variance_light.svg">
</picture>

Figure 4: Variance of the local energy, divided by the number of spins,
while training the two chains of Figure 1. The local energy of an exact
eigenstate is the same for every configuration, so its variance is zero.
Here it falls by factors of about 24 and 7 and levels off at about the
same epochs as the error in Figure 1. The variance needs no exact solution, so
it can also show when training has converged in models that have none. It
shows only that the state is close to an eigenstate, not which one.

## Building with fpm

The project builds with [fpm](https://github.com/fortran-lang/fpm) and
any Fortran 2018 compiler that supports locality specifiers on `do
concurrent`, which for gfortran means version 15 or later. CI tests
gfortran 15 and 16, Intel ifx and LLVM flang on Linux, gfortran on
macOS and Windows, and runs on four images with ifx and with gfortran
and OpenCoarrays. fpm fetches the one
Fortran dependency,
[IO-Fortran-Library](https://github.com/acbbullock/IO-Fortran-Library).
The project also needs LAPACK, installed as `liblapack` and `libblas`:

* Linux: reference LAPACK or OpenBLAS, such as Ubuntu's `liblapack-dev`
  or Fedora's `lapack-devel`.
* macOS: nothing to install, as Apple's Accelerate framework provides
  both.
* Windows: `mingw-w64-ucrt-x86_64-lapack` in MSYS2.

From the project root, run the tests and then the program with

```bash
fpm test
fpm run --profile release
```

Built this way, the program runs as a single image and needs no coarray
support. To run $n$ images in parallel, define `NNQS_COARRAY` and turn on
the compiler's coarray features. With ifx, use

```bash
fpm run --compiler ifx --flag "-DNNQS_COARRAY -coarray=shared -coarray-num-images=n -O2"
```

With gfortran and [OpenCoarrays](http://www.opencoarrays.org), use

```bash
fpm run --compiler ci/fpm-caf --flag "-DNNQS_COARRAY -O2" --runner "cafrun -n n"
```

where `ci/fpm-caf` runs OpenCoarrays' `caf` wrapper for fpm. fpm passes
`-cpp` when it links, and `caf` takes `-cpp` to mean it is only compiling,
so it would leave out its libraries. With gfortran 15 or later,
OpenCoarrays 2.10.3 or later is needed, built with MPICH rather than
Open MPI.

Here, `n` is the number of images to run, which generally should equal
the number of CPU cores available. LLVM flang can build only the
single-image program, because it doesn't yet ship a coarray runtime.

The program trains the chain of 1024 spins described in
[Results](#results) by default, and any other chain with `fpm run --
spins hidden_units J B`. It writes its energies
and correlations to `./data`, which must exist. `data/generate.sh`
regenerates the data, and `Rscript data_visualization.R` redraws the
figures with base R alone.

With ifx, the `do concurrent` loops can also be offloaded to an Intel
GPU by adding `-fiopenmp -fopenmp-targets=spir64
-fopenmp-target-do-concurrent` to the flags. Choose the device with the
`OMP_DEFAULT_DEVICE` environment variable.

## Citing

If you use this code in published work, please cite it. Each release
is archived on Zenodo, and
[10.5281/zenodo.24154188](https://doi.org/10.5281/zenodo.24154188)
always refers to the latest version; Zenodo lists a DOI for each
version too. GitHub's "Cite this repository" button, from
[CITATION.cff](CITATION.cff), gives the reference in APA and BibTeX
form.
