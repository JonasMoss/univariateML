# Exact decisions for one-sided uniqueness masks

The [mask table](exp-atlas.csv) covers the 134 rows in 42 families with
`uniqueness_direction == "one-sided"` in the [existence atlas](../existence-atlas/atlas.csv).
For **40 masks**, a first-order decision procedure can determine whether a
given sample has a maximum and how many labeled parameter vectors attain it.
One reduction needs only real closed fields. Six further masks
have separate integer procedures, five unconditional and one using real Schanuel.

| Route | Masks | Scope |
|---|---:|---|
| `rcf` | 1 | Unconditional real closed field decision |
| `exp` | 39 | Ordered real exponential field decision under real Schanuel |
| `discrete` | 5 | Unconditional integer procedures for urns and beta-binomial with alpha held |
| `discrete_sc` | 1 | All-free beta-binomial, with real Schanuel for the fitted NB comparison |
| `unresolved` | 88 | No general reduction for both questions supplied here |

A mask denotes **all admissible values** of the stated holds, with observations
and real holds given exactly as real algebraic numbers. Integers are encoded
exactly. The test is per finite nonempty sample, with repetitions retained.
A reduction does not prove that every attained maximum is unique. Neither does
an unresolved entry imply undecidability or supersede any existence theorem,
special case or exact comparison in the atlas. These counts record sufficient
routes without claiming minimal assumptions.

See the [cardinality audit](../evaluations/2026-12-13-cardinality-audit.md) for the distinction between these procedures and structural classifications.

## Why the decision terminates

Use the [real Schanuel assumption](README.md) and the conditional decision
theorem of Macintyre and Wilkie for the first-order theory of
$(\mathbb R,0,1,+,-,\times,<,\exp)$.
See A. Macintyre and A. J. Wilkie, *On the decidability of the real exponential
field* (1996), [Wilkie's account](https://doi.org/10.1007/978-94-015-8923-9_11)
and the [Tukey lambda application](../evaluations/2026-11-25-tlambda2-math-report.md#L96).
Each algebraic input is uniquely specified by an integer polynomial and a
rational isolating interval. Quantify its value with these constraints to
obtain a sentence. Other constants require effective definitions in the same
language. An arbitrary computable real is insufficient.

Let $D(t)$ express the fitted parameter restrictions and sample compatibility.
Use a predicate $P(t)$ for membership in $D$ with **finite, strictly positive**
likelihood. Reject invalid data or holds separately. Build the comparison
$C(t,s)$ for $L(t)\ge L(s)$ on $P$ by multiplying finitely many positive
kernels or summing log kernels. A common positive factor independent of the
free parameters drops out. Then use
$$
W(t) \iff P(t)\land \forall s\,(P(s)\Rightarrow C(t,s)).
$$
Zero mass or density cannot beat a positive fit. If no positive fit is possible,
report infeasibility for the positive-likelihood problem, even when every
parameter would tie under an all-zero product convention. A divergent
boundary sequence gives no finite winner unless a finite point actually
dominates the domain. Singular contacts with infinite density are treated
by the atlas's unboundedness rules, never as finite maximizers. No escaped
limit model has to be adjoined or compared numerically.

Existence asks $\exists t\,W(t)$. Uniqueness additionally excludes distinct
winners. For the full cardinality, ask whether some coordinate projection of
$W$ contains a nonempty open interval, by quantifying the two endpoints and
requiring a winner over every intermediate value. By
[Wilkie's o-minimality theorem](https://doi.org/10.1090/S0894-0347-96-00216-0),
an infinite definable subset of the line contains an interval. An infinite
set in fixed finite dimension must have some infinite coordinate projection.
Thus a yes gives continuum many winners. Otherwise the set is finite and
asking for at least $j$ pairwise distinct winners for $j=1,2,\ldots$ stops
at the first no, giving $j-1$. Real closed fields admit the same argument by
semialgebraicity. This yields neither a practical cost bound nor a separation
margin, and need not return fitted coefficients.

## How to read the masks

The CSV copies `family`, `held` and `free` verbatim and gives the repository
path of each [family dossier](../../../univariateML-cpp/include/cppunivariate/distributions/).
Use its `params`, `fit_domain`, `support`, `log_density` and existence text
together with the atlas criterion for that mask. The mathematical domain can
be wider than the fitted one. A held shape uses its stated natural domain.
An optimizer's finite search budget adds no mathematical bound.

Use $\exp(y)=x$ for $y=\log x$ on $x>0$, and $\exp(a\log x)$ for a positive
base to a real power. Use ordered branches for absolute values, zero powers
with strictly positive exponent, and positive square roots. Keep endpoints
separate from interior formulas.

### Finite designs and algebraic reductions

The [fixed-size beta-binomial theorem](../evaluations/2026-12-13-bbinom-uniqueness.md)
settles that mask directly, so it has left this audit.

- For `hyper` with $N$ held,
  enumerate $0\le k,m\le N$ and use the exact support and rational masses.
- For [CMB](../../../univariateML-cpp/include/cppunivariate/distributions/cmb/README.md)
  the atlas uses the implemented integer range $0\le m\le10^7$.
  Encode a finite disjunction over feasible sizes and normalize
  $\binom m j^\nu p^j(1-p)^{m-j}$ by the full finite sum at each size.
  At $p=0,1$ use point masses at $0,m$ respectively. At size zero the mass
  is one at zero for every $p,\nu$. Both masks permit this reduction even
  when dispersion is free or held algebraic irrational. It says nothing
  about an uncapped CMP limit.
- For `lst` with df held and scale free, drop the common Student normalizer,
  retain the inverse scale factor and use the exponential field. With scale
  held too, the [location count](../evaluations/2026-12-16-location-multiplicity.md)
  now covers this family, standardized Student and Cauchy directly.

### Positive and moving supports

- `burr`, `invburr`, `paralogis`, `invparalogis`, `lomax`, `invpareto`,
  `expweibull` and `pgw` use positive observations in the atlas fitting
  problems. Reciprocal transformations contribute data-only Jacobians.
  In particular the CDF factor $1-\exp(-u)$ in `expweibull` is positive for
  $u>0$. The positive-data scope matters even where distribution support
  includes zero.
- For `pareto2` use the shifted Lomax formula including density
  $\mathrm{shape}/\mathrm{scale}$ at threshold. For `pareto4` with threshold
  held use strictly positive excesses. With threshold free and scale and
  lower power $b$ held, $b<1$ gives an unbounded spike as the threshold
  rises to the minimum. For $b>1$ contact gives zero, and for $b=1$ it
  gives $\mathrm{shape1}/\mathrm{scale}$. For `frechet` require positive
  excesses because contact gives zero. Both Fréchet masks fit $\lambda\ge1$.
- For `gev` fit $-1\le\xi\le1$ and for `gpd` fit $\xi\ge-1$ above or at
  the held threshold. Use the Gumbel or exponential formula at zero shape.
  Otherwise require $1+\xi(x-\mu)/\sigma>0$ in the interior. At equality
  only $\xi=-1$ gives positive density, $1/\sigma$. A GPD threshold
  observation has density $1/\sigma$.
- For `foldnorm` sum the two Gaussian kernels, allowing $x=0$ and $\mu=0$.
  For `slash` the kernel $(1-\exp(-z^2/2))/z^2$ at standardized residual
  zero is $1/2$. Both drop the same Gaussian constant across all branches.
  For `sgomp` allow zero observations and the ordinary exponential member
  $\eta=0$ in the same positive formula.
- For [Tukey lambda](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md)
  fit $-1\le\lambda\le1$ when location is free and $\lambda\le1$ when
  location is held. Held $\lambda$ may be any real. Quantify $0<u<1$
  with standardized residual $(u^\lambda-(1-u)^\lambda)/\lambda$ or
  $\log(u/(1-u))$ at zero. Strict increase gives the unique interior
  probability. The density is $1/[\sigma(u^{\lambda-1}+(1-u)^{\lambda-1})]$.
  For positive shape, absolute standardized residual $1/\lambda$ gives
  density zero below shape one, $1/(2\sigma)$ at one and $1/\sigma$ above
  one. Larger absolute residuals are outside support.

### Fixed shape in the two-piece families

For [SGED](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md)
held `nu`, and [SSTD](../../../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md)
held `nu` or `nu+xi`, both mean and standard deviation are free.
Use a raw join $a\in\mathbb R$, width $b>0$ and skew $q=\xi>0$. Write
$z=(x-a)/b$ and take $v=z/q$ for $z>0$ and $v=qz$ otherwise. The kernel is
$$
\frac{1}{b(q+1/q)}
\begin{cases}
 \exp(-|v|^\nu) & \text{SGED},\\
 (1+v^2)^{-(\nu+1)/2} & \text{SSTD}.
\end{cases}
$$
The join uses value one in the braces. The dropped normalizing factor
depends only on the fixed shape, by integrating separately on each side.
For each $q$, the unit raw law has a finite mean $m_q$ and strictly positive
finite standard deviation $s_q$ at the admissible shape ($\nu>0$ or
$\nu>2$ respectively). Standardizing as in the dossiers gives the bijection
$(a,b)\mapsto(a+b m_q,b s_q)$ onto the free mean and sd domain. The decision
runs entirely in raw coordinates. It preserves cardinality without having
to define either moment. It does not promise isolators for the public
coefficients.

## Separate integer procedures

An unbounded integer coordinate cannot be specified as the set of natural
numbers in this o-minimal field. There are six separate integer procedures.

- [Beta-binomial with alpha held](../evaluations/2026-12-13-bbinom-tails.md#held-alpha)
  uses a rational size chart for integer holds. For other algebraic holds,
  a first nonzero tail coefficient exists and finite comparisons with the
  fitted NB use algebraic arithmetic or Gelfond–Schneider.
- [All-free beta-binomial](../evaluations/2026-12-13-bbinom-tails.md#all-shapes-and-size-free)
  has a finite reduction even when the optimized Poisson expansion vanishes
  through fourth order. Real Schanuel excludes equality of an algebraic
  finite height with the fitted positive finite-shape NB height. Count every
  winning size with a finite pair and handle the zero and binary ridges separately.

- [Hypergeometric with k held](../evaluations/2026-11-27-uniq-atlas-math-report.md#hyper-held-k)
  or m held by symmetry uses finite prefixes and exact polynomial tests on
  population residue classes. [Both free with N free](../evaluations/2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free)
  adds a growing-design bound and a finite grid. Retain all winning labeled
  designs, counting the symmetry seam only once.
- [Negative hypergeometric](../evaluations/2026-11-27-uniq-atlas-math-report.md#nhyper-held-all-free)
  has explicit constant-data rays, including all feasible urns at stopping
  count zero for all zeros. Mixed zeros and positives are infeasible.
  Positive nonconstant data bound the stopping count by the minimum.
  Restore each slice's combinatorial factors before comparing finite
  winners and face heights.

Any winning infinite integer ray gives countably many winners. Otherwise
count the distinct winning points from the finite tests. The interval test
above applies only to the field reductions.

## What blocks the remaining 88 masks

| Obstacle | Masks | Families |
|---|---:|---|
| Beta or Gamma factors, including standardization constants | 63 | betapr, bnbinom, fpareto, gb2, ged, genbeta, gengamma, ht, invtrgamma, lst, sged, sstd, std, trgamma |
| Normal integrals or variable error functions | 12 | bhatt, emg, huber, sn |
| Incomplete beta | 9 | st |
| Modified Bessel functions | 4 | nig, skellam |

The [discretized gamma theorem](../evaluations/2026-12-13-dgamma-uniqueness.md)
settles the free gamma cell model by the sample range and stationary curvature,
so that mask has left this audit. Likewise the [held-shape](../evaluations/2026-12-16-fatigue-shape.md)
and [held-scale](../evaluations/2026-12-16-fatigue-beta.md) proofs settle
the remaining Birnbaum–Saunders cases. The [width classification](../evaluations/2026-12-16-bhatt-width.md)
covers both Bhattacharjee cases with Gaussian scale fixed. The [EMG rate classification](../evaluations/2026-12-16-emg-rate.md)
does the same for the exponentially modified Gaussian with fixed normal
scale. Both determine multiplicity along a path without providing a
general arithmetic tie test.

The CSV identifies the obstacle per mask. Some useful distinctions follow.

- In `bnbinom`, size $r$ is **real**. Integer shifts by the observation leave
  the zero-count factor
  $\Gamma(\alpha+r)\Gamma(\alpha+\beta)/
  [\Gamma(\alpha)\Gamma(\alpha+r+\beta)]$.
  Holding $r$ or $\beta$ at a positive integer permits finite products
  by recurrence. The [finite stationary list](../evaluations/2026-12-13-bnbinom-uniqueness.md)
  covers all positive holds. Effective exact comparison for noninteger holds
  remains open. The all-free and alpha-held masks retain the Gamma ratio.
  Similarly, a positive integer held beta shape can eliminate a variable
  beta normalizer such as $B(p,k)=(k-1)!/(p)_k$.
- In `fpareto` with free threshold the lower exponent is shape2 times
  shape3. Below one the endpoint spike diverges, above one contact has
  zero density, and at one the finite density still contains the beta
  normalizer. Held thresholds require strictly positive excesses.
  For `genbeta` a held scale lies strictly above the data. At a free
  scale the upper contact depends on shape2, with a spike below one,
  zero above one and the power submodel at one.
- Free shape in `ged`, `sged` and `st` has floor one. In `ht` and
  `lst` the free-shape floor one applies with free location and drops
  away at held location. These bounds leave a varying Gamma ratio.
  In `gengamma`, $Q=0$ uses the lognormal formula. A Gaussian constant
  cannot simply be dropped from that branch alone.
- With standardized mean or sd held, the raw two-piece coordinates generally
  retain constraints involving moments. For example SSTD uses
  $\Gamma((\nu-1)/2)\sqrt{(\nu-2)/\pi}/\Gamma(\nu/2)$.
  An algebraic hold does not by itself give an effective field definition
  of this number. Neither $\pi$ nor arbitrary Gamma values are assumed
  available. In `st`, even a held df generally leaves an incomplete beta
  skew factor. Held zero slant removes it.
- The Gaussian member at zero width in `bhatt`, and the one-sided Poisson
  axes and zero atom in `skellam`, leave comparisons with the full interior
  unresolved. In `huber` the clipping parameter is free in every listed
  mask, so its error-function normalizer varies.

## Coverage check

From the repository root, this read-only check reproduces the keys and counts.

```python
import csv
from collections import Counter
from pathlib import Path

root = Path("dev/research")
with (root / "existence-atlas/atlas.csv").open() as source:
    masks = [r for r in csv.DictReader(source)
             if r["uniqueness_direction"] == "one-sided"]
with (root / "transcendence/exp-atlas.csv").open() as audit:
    table = list(csv.DictReader(audit))

def key(row):
    return row["family"], row["held"], row["free"], row["dossier"].split(":")[0]

assert list(map(key, masks)) == list(map(key, table))
assert len({(r["family"], r["held"]) for r in table}) == len(table) == 134
assert len({r["family"] for r in table}) == 42
assert all(Path(r["dossier"]).is_file() for r in table)
assert Counter(r["route"] for r in table) == dict(rcf=1, exp=39, discrete=5, discrete_sc=1, unresolved=88)
```
