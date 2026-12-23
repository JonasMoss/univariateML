# Random d/p/q sweep

Truth tables check fixed points. This sweep evaluates every base family's
density, CDF and quantile at random parameters and arguments, looks for
contradictions, and sends what it finds to a high-precision referee.

```bash
just dpqr-sweep                                  # all families, five minutes, one core
just dpqr-sweep --seed 7 --budget 60 gamma beta  # seed, time budget, family filter
just dpqr-sweep --rev 195bd8076                  # the library of another commit
just dpqr-sweep --case 7/gamma/mixed/12          # one case again
just dpqr-sweep --replay pgamma 2 3 1 1 0        # one printed call again, 120 s for the referee
```

The first run also compiles two drivers. The exit code is 1 when an error is
confirmed. Every report line is a complete call: function, argument, parameters
in dossier order, `lower_tail` and `log` (0 before `log` for a density). A case
depends only on seed, family, regime and index. A time budget changes how many
cases run, not what they contain, and `--cases N` fixes the number instead.
Python needs `mpmath`, `sympy` and `yaml`, as for `just dpqr-truth`.

## What it does

1. [driver.py](driver.py) reads the signatures in each `dpqr.hpp` and builds
   the normal library and one with double-only Boost. A family it cannot call
   is reported as `NOT COVERED`; today there is none. Each call may take one CPU
   second.
2. [points.py](points.py) draws parameters from the dossier domains, without
   naming any family. The regimes are reported separately: `ordinary`, `mixed`
   (one extreme coordinate) and `extreme`. Arguments lie between and beyond the
   quantiles and next to finite support ends.
3. [checks.py](checks.py) compares in contract units: natural against log scale,
   the two tails, monotone CDF and quantile, mass against CDF jumps, density
   integrals against CDF differences, quantile round trips, and the two builds.
4. [referee.py](referee.py) judges flagged calls with the family's `truth.py`
   at 80 or more digits. A miss counts as `conditioning` when moving one input
   by one ulp moves the exact answer at least half as far. A second opinion
   sums or integrates the dossier density alone. If it accepts the value, the
   verdict is `undecided`: the two references disagree.
5. A blind audit sends about 1000 to 3000 unflagged values to the referee.

| verdict | meaning |
|---|---|
| `ERROR`, `ERROR (double build)` | misses the contract against the referee, beyond conditioning |
| `hang`, `slow`, `crash` | no answer in 10 s; answer after 1 s; process died |
| `suspect` | misses the exact value, but conditioning was not settled in time: replay it |
| `undecided`, `not judged` | the referee had no answer, or the budget ran out |
| `conditioning`, `within contract` | not errors |
| `refused` | NaN: compare with the limits in the family's README |

## What it cannot see

- An error on which density, both tails, quantile and both builds agree. Only
  the blind audit can meet it, at a few dozen values per family and run.
- A shared mistake in the dossier density and `truth.py`.
- Regions that random draws rarely enter: overflow beyond 1e100 in the
  parameters, narrow joint regimes, special equalities between parameters.
- Whether a NaN could have been answered.
- Modifier families such as `tbinom` and `tpois`, samplers and fitters.

A clean run is therefore no proof of accuracy.

## Power on the old library

Five runs (seeds 301 to 305, 300 s each, 7279 cases per regime) on `195bd8076`,
before the December fixes, against the d/p/q rows of the
[silent-failures table](../silent-failures/README.md). The ranges in `points.py`
were fixed before these runs. The label `suspect` came later; such classes were
then flagged as `undecided`, and the calls marked † were confirmed by replay.

| listed error | found | not found |
|---|---|---|
| `bnbinom` p, q | yes†, also at ordinary shapes | |
| `hyper` p, q | yes† | |
| `skellam` p, q | only the double build's error and the slowness | wrong median at rates 1e11 |
| `binom`, `nbinom` p | both | |
| `bbinom`, `bnbinom`, `cmb` d | `bnbinom` | `bbinom`, `cmb` |
| `st` p, q | NaN, reported as `refused` | |
| `gev`, `gpd`, `triang`, `huber` | `gev`, `gpd` | `triang`, `huber` |
| `pareto4` d | yes | |
| `lst`, `ht`, `std`, `naka` log tails | `lst`, `naka` | `ht`, `std` |
| hangs of `phyper`, `pnhyper`, `dpig` | all three, through the quantiles; `pig` as `slow` | |

Counting each family in a row separately, 13 of 21 were found outright, 2 more
(`st`, `skellam`) only by a symptom, and 6 were missed. A further 300 s on the
missed families alone (seed 401) found `ht`. The misses are sampling: about 80
cases per family and regime rarely hit an overflow near 1e308 (`triang`, `huber`),
one parameter near 1e17 beside a moderate one (`bbinom`, `cmb`), or a log tail
below -700 at large degrees of freedom (`std`). More seeds help; one run does not
settle a family.

## Triage of `a34204873`

Seeds 11 and 21 to 24 on that commit, then 501 to 504, 601 to 604, 701, 702 and
801 to 803 during and after the fixes, and 801 and 901 to 903 on `d1fde79d5`. Every confirmed class:

| family | error | state |
|---|---|---|
| `gamma`, `invgamma`, `lgamma` | NaN at subnormal or very large quotients | fixed |
| `st` | p, d zero and q infinite where the standardized value overflows | fixed |
| `sstd` | the same: q infinite, p and d NaN | fixed |
| `dnorm` | lattice unit lost above 2^53: CDF 0.5 at the location | fixed |
| `nsbeta` | quantile beside `max` carried the rounding of `min` | fixed |
| `tlambda` | density at `mu` when the support is narrower than one ulp | fixed |
| `betapr`, `gb2`, `fpareto`, `genbeta` | quantile wrong or 0 at tiny shapes, in `special/beta_tails.hpp` | fixed |
| `bnbinom` | lower tail cut short at sizes above about 1e30, and tails 1 and 0 at the mean when `alpha` is below one ulp of `size`, in `special/count_tails.hpp` | fixed |
| `dgamma` | p and d lose the rounding of `x*rate` at large shapes and counts above 2^53: density 0, infinite or off by any factor | fixed |
| `lgser` | upper tail built from a subnormal power, relative error 1e-8 | fixed |

The `dgamma` error covered about 40% of a grid with counts up to 1e60 and shapes
up to 1e30, yet only the blind audit of seed 801 met it. Both builds and both
tails shared the mistake, which is the first blind spot listed above.

The regression tests are in the families' `test.cpp`. Not errors:

- `plgamma` at a shape of 1.3e15 (seed 903) is 3e-9 off, where one ulp of the
  shape or the rate moves it by 1.5e-8.
- `qbnbinom` takes about 1 s at some parameters near 1e-70 (seed 903).
- `cmp` quantiles at `nu` near 0.1 took up to 4 s in the normal build, 0.3 s in the
  double-only one.
- NaN margins of concentrated shapes (`betapr`, `gb2`, `genbeta`, `fpareto`,
  `nsbeta`), skew centering (`snorm`, `sged`, `sstd`), `ged`, `nig` and the `cmp`
  work budget are described in those dossiers.
- `gengamma` at a `sigma` far below one ulp of `mu`: the result belongs to a `mu`
  within one ulp, but the peak is narrower than the steps of the referee.
- `ht` and `st` quantiles return NaN at degrees of freedom around 1e-27 and
  below. No dossier says so yet.
