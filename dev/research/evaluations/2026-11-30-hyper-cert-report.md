# TASK-606 — Certified hypergeometric fits

The fitter now certifies finite estimates, complete ties and named binomial or
Poisson escapes across the supported hold configurations. It uses outward
enclosures for strict comparisons and exact integer cross-products when
rational heights overlap. Mixed binary data return both count-ratio families.
A certificate that exceeds the available work or representation leaves the
exploratory fit explicitly uncertified when that search supplies a finite result.
The worktree is based on `52a699bf`. The frozen default fit and golden data
replayed unchanged.
[Fitter](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/mle.hpp) ·
[Certificate arithmetic](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/certificate.hpp)

## Candidate sets and height comparisons

Write $h$ for the sample size, $A=\sum_i x_i$, $M=\max_i x_i$,
$l=\min_i x_i$, $\mu=A/h$, and $V$ for the empirical variance with
divisor $h$. Write $s$ for the smaller design in an all-free or held
population fit and for the held design in a held-$k$ or held-$m$ fit.
The exact comparison procedure for the unrestricted integer model is
`HX1Hyper.all_free_comparison`. The fitter uses its face and support
decomposition with the bounds below.
[Lean procedure](../../lean/UnivariateML/Family/HX1Hyper.lean) ·
[Written procedure](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free)

- With $N$ held, scan $M\le s\le\lfloor(N+l)/2\rfloor$ and maximize
  over the other design in $[s,N-s+l]$. Restore the labels by symmetry.
  With one design held and $N$ free, the other design ranges over
  $[M,N-s+l]$ and populations start at $s+M-l$. The corresponding
  all-free slice starts at $2s-l$. These limits are the common-support
  inequalities $x_i\le\min(k,m)$ and $k+m-N\le x_i$.
- At each held population, the composition ratio is strictly decreasing
  on the feasible adjacent steps when the design is positive. Bisection
  finds the first nonpositive step. Equality keeps its two endpoints.
  With both designs held and positive total count, the population ratio
  has a single crossing from above. Doubling brackets the same integer
  search. The endpoint at $2^{53}-1$ is checked against the internal
  integer sentinel $2^{53}$. The existing support and point-mass
  branches cover zero designs and the all-zero escape with both designs
  positive.
  [Held composition and finite grid](../../lean/UnivariateML/Family/J3Hypergeometric.lean) ·
  [Population ratios and maximizers](../../lean/UnivariateML/Family/Hypergeometric.lean#L333)
- The certificate compares log heights after adding the same
  $\sum_i\log(x_i!)$ to every model. For an urn the normalized cell
  product uses $(s)_{x_i}(m)_{x_i}(N-m)_{s-x_i}/(N)_s$, where
  $(a)_b$ denotes a falling factorial and $m$ here is the other
  design. The shorter complementary draw, when used, replaces the
  observed count by $m-x_i$ and restores the original factorial
  normalization. The fitted binomial at size $s$ has rational height
  with $p=A/(hs)$. Its normalized factors are $(s)_{x_i}$,
  $p^{x_i}$ and $(1-p)^{s-x_i}$. An overlap in a finite/finite,
  finite/binomial, binomial/binomial or adjacent-ratio comparison
  produces a signed table of integer powers. Cancelling coincident
  factors and dividing by the common positive exponent preserves the
  sign. Exact base-$2^{32}$ products then determine the order,
  including equality.
- The fitted Poisson log height on this scale is
  $A\log(A/h)-A$. Integer $A>0$ makes the unlogged height a
  positive rational times $\exp(-A)$. A Poisson overlap calls for
  strictly separated enclosures. Equality with a positive rational
  height is excluded by the existing theorem.
  [Poisson tie exclusion](../../lean/UnivariateML/Family/D6HyperPoisson.lean#L29)

### Rounding enclosures

Each elementary interval operation uses the next binary64 value outward
from the rounded endpoint. A logarithm is reduced using `frexp` and a
rounded $\log 2$, or computed directly from the integer difference and
sum for two close factors. In both cases the series uses
$2\sum_{j=0}^{23}y^{2j+1}/(2j+1)$, with $0\le y\le1/3$ and the
sign restored for a ratio below one. The omitted absolute tail is at
most $2y^{49}/[49(1-y^2)]$. Relative to the leading term $2y$,
it is below $2^{-75}$.

For binary64 round-to-nearest with unit roundoff $u$, the fraction
subtraction in range reduction is exact and the initial ratio contributes
at most $3u$ relative error. The relative error in its square is at most
$7u$. In the positive Horner sum a monomial uses at most 23 powers of
that square, at most 46 multiply/add roundings, and its rounded reciprocal
integer coefficient. Including the final multiplication, this costs less
than $220u$ relative error. The exponent term and addition in the
range-reduced calculation are bounded by the sum of the magnitudes of
the two terms. The code uses $128\epsilon_{\rm mach}=256u$ on those
magnitudes and $2^{-77}$ for the absolute series tail. The direct
close-factor path uses the relative series remainder. The arithmetic
takes its sign only from disjoint enclosures or the exact products.
The reported point log likelihood continues to use the family evaluator.

## Fixed-design population tail

Let $B_s$ be the fitted binomial **log** likelihood, $p=A/(hs)$,
$q=1-p$, and $b=m-pN$. Divide the urn likelihood by the fitted
binomial likelihood. The factors for an observation $x$ are
$1+(b-j)/(pN)$ for $0\le j<x$ and $1+(-b-j)/(qN)$ for
$0\le j<s-x$, divided by the factors $1-j/N$ for $0\le j<s$.
All numerator factors are positive on compatible urns. Applying
$\log(1+t)\le t$ cancels the linear terms in $b$ over the sample,
because $A/p=(hs-A)/q$. For the denominator,
$-\log(1-y)\le y+y^2/[2(1-y)]$ follows by summing the positive
log series and using $1/j\le1/2$ for $j\ge2$. Consequently, for
$N>s$,
$$
\begin{aligned}
\log L &\le B_s+\frac{C_s}{N}+\frac{D_s}{N(N-s+1)},\\
C_s &= \frac{hs(s-1)}{2}
-\sum_i\left[\frac{x_i(x_i-1)}{2p}
+\frac{(s-x_i)(s-x_i-1)}{2q}\right],\\
D_s &= \frac h2\sum_{j=0}^{s-1}j^2 .
\end{aligned}
$$
The upper bound for every population $N'\ge N$ is
$B_s+\max(0,C_s+D_s/(N-s+1))/N$. A strict separation from the
best available urn or reachable face closes that tail. If the target
equals $B_s$, a negative $C_s+D_s/(N-s+1)$ excludes every finite
population in the tail individually. Thus the search can certify both
attainment and nonattainment without imposing a tolerance on an equality.
The decomposition before the log bound is the standard falling-factorial
comparison with the held-design binomial face.
[Original denominator bound](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/README.md#growing-population-bound-2026-11-01)

The all-free scan keeps the highest compared face and all co-winning
finite profiles. If the current attainable height or face gives a strict
witness above the Poisson height $Q$, it can exclude every smaller
design $s\ge S>M$ once
$$
Q-3A\log(1-M/S)
$$
falls strictly below that target. The old envelope applies with $N\ge s\ge S$. Its binomial version uses only one of the three corrections,
so the same threshold excludes the remaining binomial sizes. Each
retained size uses the population tail above.
[Uniform Poisson and binomial bounds](2026-11-01-hyper-free-report.md#uniform-poisson-envelope)

## Poisson corner

At or above Poisson dispersion, every finite binomial face is strictly
below $Q$. Write $r=km/N$, $w=1/k+1/m$ and
$\delta=V-\mu$. For $s\ge8M$, the same per-cell Poisson envelope
bounds $(\log L-Q)/A$ above by
$$
\log(r/\mu)+\log(8/7)+1-\tfrac{49}{64}(r/\mu).
$$
At $r/\mu=4$ this is negative since $\log(32/7)<2$, and its
derivative is negative above four. Thus a contender at or above $Q$
has $r\le U=\max(1,4\mu)$. Taking $s>4U$ gives $rw\le1/2$, the
hypothesis of `MC2HyperExpansion.log_likelihood_upper`.
[Binomial face deficit and growing-corner argument](../../lean/UnivariateML/Family/HX1Hyper.lean#L1188) ·
[Signed expansion](../../lean/UnivariateML/Family/MC2HyperExpansion.lean#L333)

The first-order term in the expansion relative to the Poisson log
likelihood at $r$, per observation, is
$-w((r-\mu)^2+\delta)/2$. For $\delta>0$, retain only the positive
quadratic terms and bound their sum by $(1/8+\mu/2)r^2w^2$, using
$(1/k)(1/m)\le w^2/4$. The cubic upper remainder is
$(1/2+\mu)r^3w^3$, so the combined upper bound on both corrections
is $(3/8+\mu)r^2w^2$. Cauchy–Schwarz gives
$r^2\le(1+\mu^2/\delta)((r-\mu)^2+\delta)$. The upper bound is
strictly negative if
$$
s>4(3/8+\mu)(1+\mu^2/\delta).
$$
The code rounds all cutoff inputs outward. At exact equidispersion it
uses the quadratic neighborhood and remainder thresholds from
`HX1Hyper.cornerThreshold` with the smaller valid rate bound $U$.
The identity $h\sum_i x_i(x_i-1)=A^2$ tests equidispersion when the
integer products fit. With the corner excluded, the fixed-design slice
bounds compare each remaining size to $Q$ or to a stronger finite
witness. If the finite winner is strictly below $Q$, the fitter returns
a certified Poisson escape.
[Equidispersion thresholds](2026-11-30-lean-hyper-eff-report.md#at-or-above-poisson-dispersion)

## Saturation, face equality and representations

For constants, likelihood one gives the existing point-mass design
sets. For nonconstant data, attaining the saturated multinomial height
requires the urn to have exactly the empirical support and masses.
With two consecutive positive cells $c,c+1$, this forces the smaller
design to $c+1$ and the larger design to $N-1$. The probability of
the lower count is $(c+1)/N$, the chance of drawing the lone failure.
The fit checks the population by integer divisibility and restores all
compatible label orientations. If the empirical histogram is exactly a
nondegenerate binomial of size $s\ge2$, the adjacent empirical cell
ratios identify that face by exact products. A finite urn matching its
support and mean would have the same smaller size and mark fraction,
but its variance has the extra depletion factor $(N-s)/(N-1)<1$.
The saturated face therefore gives a strict escape in the corresponding
held-size or all-free problem.
[Written saturation and support characterization](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free)

For mixed binary observations with reduced positive empirical fraction
$a/d$, the full unrestricted all-free set is
$(m,N,k)=(1,jd,ja)$ and $(ja,jd,1)$ for positive integers $j$.
The size-one binomial face shares this height. The fitter returns
$(1,d,a)$ and a typed union of two `CountRatio` relations on the
representable domain. The relation for one held design equal to one
keeps its existing sample-size representative. The samples $(0,1)$
and $(0,1,1,1)$ exercise symmetric and different first points on the
two orientations.
[Lean binary maximizing set](../../lean/UnivariateML/Family/Base7bHyperBinary.lean#L157)

The affine-table procedure in Lean can express a general offset tied
to a slice face. For this model the only nonconstant identically tied
offsets are the binary rays. Indeed, for an affine relation $m=pN+b$
equal to its binomial face on infinitely many populations, normalize the
linear factors to be monic. The multisets of roots of numerator and
denominator must coincide. The denominator has the roots $0,\ldots,s-1$
for every observation. Success factors contribute $-b/p$ at $j=0$
and failure factors contribute $b/q$ at $j=0$. Both occur for a
nonconstant sample, so nonnegative roots require $b=0$. Each
observation in the interior of $0,\ldots,s$ then contributes two zero
roots where the denominator contributes one. Equality of multiplicities
forces every observation to be 0 or $s$. If $s\ge2$, a numerator
root $(s-1)/p$ or $(s-1)/q$ is greater than $s-1$, a contradiction.
Combined with the Lean residue decomposition, this leaves no additional
nonconstant infinite face-tied set for an affine-offset type to encode.
The written procedure remains valid with this restriction on which tied
rows can occur.
[Affine factors and residues](2026-11-30-lean-hyper-eff-report.md#slice-computation-and-assembly)

Finite co-winners, including any exact finite equality with a winning
binomial face, produce a typed point set. A face is outside the finite
urn parameter set. A completed comparison with exactly one winning urn
proves uniqueness. The existing outcome and set types suffice for the
tested cases and for the two binary relations.

## Work and measured cost

Tabulation costs $O(h\log h)$ time and $O(h)$ space. Let $d$ be the
number of observed cells. A face evaluation uses $O(\sum_{x\ {\rm distinct}} x)$ factors, bounded by $A$. A population profile at size
$s$ uses $O(d\log N)$ adjacent-ratio work and $O(ds)$ height
work. A complete joint scan adds these costs across its retained
$(s,N)$ pairs. If $G>0$ is the log gap of a strict witness above
Poisson, $S>M+3AM/G$ suffices for the large-design envelope by
$-\log(1-t)\le t/(1-t)$. At a fixed $s$ with a positive gap $G_s$
above its face, a population at least $2s$ and strictly above both
$2\max(0,C_s)/G_s$ and $\sqrt{4D_s/G_s}$ suffices in the population
bound. The strict overdispersion corner instead uses the sample moments
as above. In exact comparisons, multiplying a total of $T$ remaining
integer factors of at most $b$ bits produces at most $Tb$ bits.
Repeated limb multiplication costs $O(T^2b)$ machine operations
with fixed word size. The work ledger bounds this fallback too.

The certificate has sample-derived exclusions and spans the
representable count domain. Its separate $10^7$-unit ceiling counts
factors, profile and adjacent evaluations, and exact limb multiplication.
Hyper has no `iterlim` input, so its fixed work ceiling follows the
exception for integer fitters without that control. The legacy fallback
retains its original search and caps. The analytic routes certify beyond
the former $100{,}000$ guard, including observations $(100000,100001)$
and held $k=100001$ with $(0,1)$.
[Work-budget policy](../../design/work-budgets.md)

The following are mean elapsed fits through the compiled R adapter on
the workstation, measured in batches of 10 for large samples and 30 for
shorter samples. The script recorded each fit's histogram, hold values,
result and timing.

| Case | Mean elapsed per fit |
|---|---:|
| Twelve nonsaturated all-free samples | 0.20–1.33 ms |
| All-free Poisson escape on $(0,0,0,5,5,5)$ | 20.27 ms |
| Mixed binary, 100,001 observations | 2.10 ms |
| Held-design near-face case, 41,116 observations | 8.80 ms |
| All-free exploratory fallback on $(0,100001)$ | 1.32 s |

[Replay data](2026-11-30-hyper-cert-data/replay.json) ·
[Probe](2026-11-30-hyper-cert-data/probe.R) ·
[Independent checker](2026-11-30-hyper-cert-data/check.py)

## Verification and expectation changes

The independent replay checked 50 fits. It enumerated all urns on 24
held-$N$ grids and all populations up to a strictly decreasing tail
for three fits holding both designs. For 12 nonsaturated all-free
histograms, it used Python integer combinations and rational likelihoods.
A rational Poisson upper bound from the partial exponential series closed
smaller designs at 14–18. The original rational denominator correction
then closed each population slice. The checker evaluated 13,545 exact
profiles in those independently bounded regions and matched the complete
winning sets. The remaining fixtures exercise the analytic routes,
reported limit heights, fallback and both near ties. Replay took 48.56 s
with peak RSS 138,256 KiB.

For the held-$k=2$ near-face case the frequencies at $0,1,2$ are
$10259,20598,10259$. At the original exploratory winner
$(m,N,k)=(129,258,2)$, the strict log gain over the face is
$2.9495281\times10^{-5}$, inside the former $4.2722433\times10^{-5}$
margin. The certified maximizer is $(257,514,2)$. Independently, odd
populations are dominated by the next even population, which keeps the
probability of one and increases the product of the endpoint masses.
At even populations symmetry fixes $m=N/2$. The continuous likelihood
in $y=1/(N-1)$ is maximized at $20/10279$, leaving the two
bracketing even populations 514 and 516. Their heights compare exactly.
A separate adjacent-ratio case at $N=2\times10^{12}-1$ uses the
integer cross-product difference $3-2\times10^{12}<0$ to resolve a
tie reported by the old local tolerance.
[Regression tests](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/test.cpp)

The existing assertions changed where the outcome strengthened:

- All-free $(0,1)$ now certifies both rays. Held $N=10000$ or
  $k=100001$ on that sample now certifies by saturation.
- $(8,8,9,9)$ now certifies directly with zero grid work.
  The old budget case and the large spread control $(0,100001)$
  both remain in the tests.
- $(0,0,0,5,5,5)$ now proves a binomial escape with either design
  held at 5 and a Poisson escape with all counts free. The held
  $(0,0,0,0,0,5)$ test now checks a finite supremum enclosure
  and still checks the retained finite witness. The JavaScript
  regression checks the named binomial face and keeps a separate
  assertion on the uncertified fallback.
- The saturated $(2,2,2,3,3,3)$ fit and the held population cases
  with several winning design orbits now check typed co-winners,
  including the change from unknown uniqueness to known multiplicity
  in the R output and its print and summary methods.

All runs were on the workstation. The targeted recipe selected hyper and
its header dependant nhyper.

| Check | Result |
|---|---|
| `just test-changed master --no-long-double`, under `run4` | Native C++ 4/4 in 2.81 s, double-only C++ 4/4 in 2.85 s. R 1,691 passed, 5 skipped, 0 failures or warnings. |
| `just js-build` and `just js-test` in the targeted recipe | WebAssembly build passed. JavaScript 244/244 passed. |
| `just quality hyper`, under `run` | Golden and symbolic log likelihood both $-863.3717882446401$. The continuous score and multistart checks were inapplicable. |
| Independent replay and singleton proof inventory, under `run` | Passed. |
| `just site-check` | Generated data for 87 families and built the WebAssembly binding. The site build exited 127 at `astro: not found`. |

## Open

- The bounded fitter can leave a finite profile uncertified when a
  population slice needs the higher-order residue proof or when the
  sample-derived design or population prefix exceeds the work ledger.
  Zero first-order coefficients away from the exact binomial histogram
  case need a sharper signed expansion or explicit coefficient checks.
  The equidispersion cutoff can already exceed the work preflight on
  $(0,2)$. The Lean theorem supplies a terminating unrestricted
  procedure, but its worst-case cutoffs and polynomial arithmetic
  are too large for this fitter's default work budget.
- A Poisson overlap needs more precision in the log enclosure.
  Large rational products can exhaust the exact arithmetic ledger.
  The face path also requires exact binary64 integer representation of
  $A$ and $hs$, and an exported urn must lie in the package's
  representable count range. These cases use the flagged fallback
  where it supplies a finite point.
- The generic typed set has room for twelve isolated points. A certified
  finite tie larger than that requires a larger or dynamically sized
  point representation at the binding boundary. The current path
  returns the fallback if the full finite set cannot be exported.
- The rendered site check requires the Astro dependencies absent from
  this worktree's `site/node_modules`.

## Round 2 (2026-12-01)

### Fallback and count-limit fixes

A population slice now retains its certified comparisons when a later slice
exhausts the ledger. A strict face comparison can cover the profiled prefix,
the unscanned population tail, or the growing-design corner. A finite witness
proved strictly better can replace an exploratory choice. When the retained
comparison refutes the exploratory urn and there is no replacement, the
budget condition carries the reachable face, the rejected urn and an
infinite global upper bound.

| All-free sample | Rejected urn \((m,N,k)\) | Fitted Poisson rate | Lower bound on Poisson's log-likelihood lead | First unfinished slice |
|---|---:|---:|---:|---:|
| \((0,16)\) | \((31,174,47)\) | \(8\) | \(4.56461252\) | \(124\) |
| \((0,0,0,0,1,2,2)\) | \((10,139,10)\) | \(5/7\) | \(0.07804952\) | \(38\) |

Both replays consumed the \(10^7\)-unit certificate ledger. The exact
reference proves Poisson wins the seven-observation sample. The fitter
reports the strict disqualification and leaves the global comparison open
for both rows. On the existing large-observation regression \((0,100001)\),
the initial seed \((100064,200144,100016)\) belongs to a refuted slice.
The bounded exploratory profile resumes at the first unvisited design.
It returns the compatible urn \((100110,200311,100092)\), flagged
uncertified. [Independent reference and probe](2026-12-01-hyper-cert-review-data/)

Let \(C=2^{53}-1\), \(l=\min x\) and \(M=\max x\). The smallest feasible
population is \(m+k-l\) for two held designs, \(s+M-l\) for one held design
\(s\), and \(2M-l\) when all counts are free. The certificate and fallback
calculate these bounds as integers. For \(x=(1)\) and held design counts
\(2^{52}\) and \(2^{52}+1\), the lower bound is \(2^{53}\). For \((0,1)\)
with either design held at \(C\), it is \(C+1\). For all-free \((0,C)\), it
is \(2C\). All four return `TooLarge` with zero search work. Successful fits
require compatible support and a finite likelihood. A known atom retains
certification by its singleton support.

The held-\(N\) grid compares ordinary likelihoods. Design symmetry and
counting successes in the omitted draws reduce the products to the shortest
draw count. If the draw is complemented, the observation becomes \(m-x\)
in the transformed urn. A short product can then evaluate the binomial
coefficient and falling factors directly. Ordinary draws retain the
saddle-point likelihood evaluation. The grid certificate and its exact
cross-products skip the common observation-factorial shift, which would
otherwise charge work proportional to the original observations even when
the omitted draw is short.

| Held population and sample | First maximizing urn \((m,N,k)\) | Log likelihood |
|---|---:|---:|
| \(N=C\), \((N-3,N-2)\) | \((N-2,N,N-1)\) | \(\log(2(N-2)/N^2)\) |
| \(N=C-1\), \((N-2,N-1)\) | \((N-1,N,N-1)\) | \(\log((N-1)/N^2)\) |
| \(N=C-1\), \((N-8,N-8,N-7)\) | \((N-4,N,N-4)\) | \(3\sum_{i=0}^3\log(1-4/(N-i))+\log(16/(N-7))\) |

The first row also attains at its reflected urn. In the third row,
complementing gives observations \(4,4,3\) on four draws, with
\(P_3/P_4=16/(N-7)\). Both the certificate and the exploratory grid
select the listed urns and agree with the ordinary heights.

The binding exports a Poisson witness as `pois` with `lambda` and a
binomial witness as `binom` with `size` and `prob`. R and JavaScript
regressions check the all-free \((0,2)\) Poisson witness. The held-design
fixture with frequencies \((1,9,3,3)\) checks `Ok`, finite likelihood,
the false certification flag and the held count in both orientations.
Its slope enclosure contains zero, so the fitter uses the exploratory
face comparison to decide whether to start the population scan. The
held-\(N\) and strict-refutation checks also run in WebAssembly.
All existing assertions passed as written.

### Sharper equidispersion cutoff

Let \(\mu\) be the empirical mean, \(r=mk/N\), \(u=1/k\), \(v=1/m\),
\(w=u+v\), and \(t=uv/w^2\in[0,1/4]\). Write \(s=\min(m,k)\),
\(U=\max(1,4\mu)\), and \(a=1/2+\mu\). For \(s\ge 8M\), the rate
envelope excludes \(r\ge4\mu\) against fitted Poisson. If also \(s>4U\),
the remaining rates satisfy \(rw<1/2\), so the signed expansion bounds
the per-observation log likelihood difference from Poisson at rate \(r\)
by
\[
-\frac w2(r-\mu)^2+w^2q(r)+ar^3w^3.
\]
Here and below \(V=\mu>0\), so \(E[X(X-1)]=\mu^2\). Dividing the
quadratic correction by \(w^2\) gives the cubic polynomial
\[
q(r)=q(0)-t(\mu^2/2+\mu)r+\frac{t+\mu}{2}r^2
       -\left(\frac13-\frac t6\right)r^3 .
\]
In particular \(q'(\mu)=0\), and
\[
q(r)-q(\mu)
=(r-\mu)^2\left[\frac{t+\mu}{2}
             -\left(\frac13-\frac t6\right)(r+2\mu)\right]
\le \frac{(r-\mu)^2}{8}.
\]
The last bound follows from \(r\ge0\), \(t\le1/4\), and the bracket
bound \(1/8-\mu/12\). The existing equidispersion lemma gives
\(q(\mu)\le-\mu^2/12\).
[Signed expansion](../../lean/UnivariateML/Family/MC2HyperExpansion.lean) ·
[Quadratic bound](../../lean/UnivariateML/Family/D6HyperPoisson.lean)

Since \(r^3\le 2U[(r-\mu)^2+\mu^2]\) and \(w\le 2/s\), taking
\(s>48Ua\) gives \(2Uaw<1/12\). The remainder then cancels less than
\(\mu^2 w^2/12\) at the fitted rate. In general the log difference is
strictly below
\[
 \left(-\frac w2+\frac{5w^2}{24}\right)(r-\mu)^2\le0 .
\]
Poisson at its fitted rate is at least as high as Poisson at \(r\). Thus
the integer cutoff strictly above \(\max(8M,4U,48Ua)\) excludes the
whole growing-design urn corner. The finite binomial comparison from
round 1 still applies. The implementation uses the checked integer
dispersion identity and rounds the cutoff upward. It gives \(S=289\) for
\((0,2)\) and \(S=961\) for \((0,3,3)\).
[Rate envelope and finite binomial comparison](2026-12-01-hyper-cert-review-report.md#jointly-growing-designs)

The fitter preflights the population work at the last retained design
\(s=S-1\). Compatibility gives \(m\le N-s+l\), so even complementing the
larger design uses at least \(s-l\) draws. Each evaluated profile height
charges at least \(4(s-l)\) units per distinct observation. The preflight
allows that last slice the remaining ledger and omits the profiles through
\(N=2s\) from the cost estimate. If the population bound still cannot
close the slice against Poisson, the fitter takes the flagged exploratory
route immediately. Both equidispersed fixtures take this route. The
\((0,2)\) preflight charges two factor work units and starts no population
scan.

### Verification

All runs used the workstation.

| Check | Result |
|---|---|
| `UMVL_TEST_NO_LONG_DOUBLE=1 /tmp/umvl-cpu/run4 just test-changed master` | Selected 87 families. Native C++ 137/137, double-only C++ 183/183, R development 38,659 passes, 157 skips, zero failures and warnings. WebAssembly build passed and JavaScript passed 612/612. |
| Reviewer's C++ probe with UBSan, native and `-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS` | Each replay evaluated 6,629 fits and matched all 5,356 certified outcomes to the exact references, including 5,223 estimates and 133 limits. The 512 single-urn and 630 narrow-grid held-\(N\) fixtures near the count cap now certify in both modes. Zero replay findings. |
| Reviewer's `wasm-probe.mjs` | All five cases passed the assertions on support stops, the near-cap maximizer, the named Poisson fallback witness and the retained budget refutation. |
| `just site-check` | Generated the 87-family catalogue data and built WebAssembly. The Astro build stopped with `astro: not found` and exit 127. The worktree lacks `site/node_modules`. |

The C++ runs used the unchanged reviewer probe and command stream. A
scratch copy of the verifier checked nonzero equidispersion cutoffs against
the rational formula above and read rejected urns from the raw count fields
of the budget records. It checked the named Poisson model, the rejected
candidate count and the strict rational gap. The exact reference
calculations were unchanged. The original golden coefficients and log
likelihood passed their existing tolerance in both precision modes.
[Reviewer replay sources](2026-12-01-hyper-cert-review-data/)

### Open

- The two reported Poisson budget stops need sharper retained-slice
  population bounds to close within the current ledger. For \((0,16)\),
  the independent replay also leaves the global winner open.
- The smaller equidispersion cutoff settles the growing-design corner.
  A practical general certificate for the remaining finite-design slices
  still needs a tighter population remainder or a separate exact
  comparison. This also applies to the two equidispersed fixtures that
  use the fast fallback.
