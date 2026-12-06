# TASK-665 — assorted and discrete regular asymptotics

2026-12-04 · `codex/asymp-misc` · working-copy report (no commit)

## Current disposition (end of continuation)

Seven requested Gaussian families are complete: folded normal, negative
binomial, Poisson-inverse Gaussian, Skellam, Yule–Simon, EMG and ordered
beta-negative-binomial. Fatigue has the structural unbounded-likelihood
obstruction; the remaining NIG regular Gaussian theorem is open at the
uniform block-Wald bridge. The detailed initial-pass findings below are
retained as history; the continuation sections supersede their open-status
statements. No commit, board edit or coverage CSV change was made.

## Initial-pass status and scope

The requested sweep is **not complete**. Two requested unrestricted-model claims
have structural obstructions rather than merely missing regularity proofs:
fatigue (unbounded likelihood) and beta-negative-binomial (exact label exchange).
The new modules record those obstructions. The discrete finite-prefix argument
is a shared confinement result, not a claim that all the individual discrete
models have been discharged.

The existing `MaximizesInProbability` definition is for exact maximization on
events of probability tending to one. A general near-maximizer theorem needs
a specified tolerance: a vanishing error in the *mean* log likelihood suffices
for consistency under uniform separation, but not for root-N efficiency.
An $o_P(1)$ error in the **summed** log likelihood is the usual stronger
near-maximizer hypothesis for the quadratic local route. No sweep row has been
upgraded on the basis of a conditional theorem or an unspecified tolerance.

## Family-by-family findings, in requested order

### 1. Folded normal

**Open**, not a mathematical counterexample. The physical domain is
$\mu\ge0,\sigma>0$, with regular truths $\mu>0$. The existence density
`UnivariateML.FoldedNormal.density` uses variance $t=\sigma^2$, so information
must either be computed in sigma or transported with the derivative of
$t\mapsto\sqrt t$.

For nonnegative observations, the two Gaussian components are ordered, giving
the proposed all-domain upper bound
$$
\log f_{\mu,\sigma}(x)\le \log(2/\sqrt{2\pi})-\log\sigma
 -(x-\mu)^2/(2\sigma^2).
$$
After averaging, the quadratic term is the empirical variance plus the square
of the displacement of the mean. On LLN events with variance bounded below and
mean bounded, this excludes collapse $\sigma\downarrow0$, scale divergence
$\sigma\to\infty$, and location divergence (uniformly over scale).
It is not a pointwise integrable upper bound for scale collapse, which is why
the empirical variance / block comparison is needed. The compact box must
include the half-normal edge $\mu=0$; it must then be separated by population
KL and compact Wald, not silently removed from the fit domain.

In reported coordinates, writing $T=\tanh(x\mu/\sigma^2)$, the score is
$$
s_\mu=(xT-\mu)/\sigma^2,\qquad
s_\sigma=-1/\sigma+(x^2+\mu^2-2\mu xT)/\sigma^3 .
$$
The first score has linear and the second quadratic growth at infinity, proving
independence modulo constants mathematically for positive mu. On a compact
interior ball the Hessian has a polynomial-in-x envelope because tanh and
sech squared are bounded. The formal work still needed is the folded law
normalization and Gaussian moment transfer, uniform LLN confinement and
compact KL separation, the differentiation-under-integral information
identity, and the local witness. The fitted-domain edge additionally requires
a bridge from the full domain to the open interior used by `InteriorPoint`.
The two held interior rows are not closed.

### 2. Birnbaum–Saunders (fatigue)

**Obstructed** in the requested all-free domain. The dossier explicitly
requires the threshold supplied; moreover
`UnivariateML.Shape2Fatigue.all_free_unbounded` proves unboundedness
for **every** nonempty real sample (stronger than the dossier's unique-minimum
description). Its path, with $m=\min_i x_i$, is
$$
 \alpha=\sqrt r,\qquad \beta=r^{-1},\qquad \mu=m-r^{-2},\quad r\to\infty.
$$
The log density at every minimum diverges to positive infinity, while at
each other observation it tends to a finite real value. No positive
exclusion margin can hold for the unrestricted fit; a finite additive
near-maximization slack does not cure this.

New file: `Asymptotics/Families/FatigueObstruction.lean`. It imports the
existing unboundedness result rather than reproving or changing the
existence library. It proves the following statements (namespace
`Asymptotics.FatigueObstruction`):

```lean
theorem no_finite_slack {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (p : ℝ × ℝ × ℝ) (slack : ℝ) :
    ∃ q : ℝ × ℝ × ℝ, 0 < q.1 ∧ 0 < q.2.1 ∧ (∀ i, q.2.2 < x i) ∧
      UnivariateML.Fatigue.logLik (fun i ↦ x i - p.2.2) p.1 p.2.1 + slack <
      UnivariateML.Fatigue.logLik (fun i ↦ x i - q.2.2) q.1 q.2.1

theorem success_probability_zero {Ω : Type*} [MeasurableSpace Ω]
    (P : Measure Ω) {n : ℕ} (hn : 0 < n) (x : Ω → Fin n → ℝ)
    (p : Ω → ℝ × ℝ × ℝ) (slack : Ω → ℝ) :
    P {ω | ∀ q : ℝ × ℝ × ℝ, 0 < q.1 → 0 < q.2.1 →
      (∀ i, q.2.2 < x ω i) →
      UnivariateML.Fatigue.logLik (fun i ↦ x ω i - q.2.2) q.1 q.2.1 ≤
        UnivariateML.Fatigue.logLik (fun i ↦ x ω i - (p ω).2.2)
          (p ω).1 (p ω).2.1 + slack ω} = 0
```

This is a probability-zero event without any measurability assumption on
candidate or sample, because the set is empty. In particular, it is not an
assumption about the population distribution, and information at an interior
distributional truth cannot justify a global MLE limit. The local
positive-information question is distinct: the free threshold changes support
and no fixed ball supports pointwise real-valued derivatives for every
observation in the truth support. Tiny leakage probability does not make
the existing `LocalLikelihood` or `C1LocalLikelihood` derivatives valid across
the endpoint. A genuine local theorem would need an appropriate support-event
localization mechanism and a different estimator criterion.

The held-mu rows may be independently regular (the existence library has
fixed-threshold results). They cannot be obtained by restriction of
a nonexistent all-free confinement witness. The other held masks with
threshold free are not fitted by the package. No held row is upgraded.

### 3. EMG

**Open**. Reuse `FinishEMG.compactification` and
`FinishEMG.all_free_criterion`, which are finite-sample profile results.
The two nondegenerate limit faces are normal (rate to infinity) and translated
exponential (normal scale to zero). A finite-sample profile limit is not a
uniform-in-sample likelihood envelope. In particular the translated exponential
has a moving support edge; the real upper log-density truncations around it
must separate population criteria at the interior truth while allowing
observations close to the edge. Scale/rate/location divergence and joint
collapse must also be controlled uniformly, not just along the single
fixed-coefficient paths.

The local route should use the erfc log-density in $(\mu,\sigma,\lambda)$
and bounded-on-parameter-balls estimates for the inverse Mills ratio and its
derivative. No third log-density derivative is needed. A potential independent
rank check uses the mgf on $t<\lambda$:
$M(t)=e^{\mu t+\sigma^2t^2/2}\lambda/(\lambda-t)$.
A vanishing score projection would force the directional derivative of
the log mgf
$v_\mu t+\sigma v_\sigma t^2+v_\lambda(1/\lambda-1/(\lambda-t))$
to vanish on an interval, forcing all components to vanish. This argument
itself requires justified interchange of score and integration.
The information in physical coordinates is the covariance of the derivative
of the dossier log density. No normalized local witness, uniform face
envelopes, or slice theorem was completed.

### 4. Negative binomial

**Open** all free; both held interior rows are already Lean in master
(`Asymptotics.NbinomHeldProb.heldProb_mle_limit` and
`Asymptotics.ExpFamily.Nbinom.mle_limit`). Neither held result implies the
joint limit; the varying-size model is not a fixed-statistic exponential
family.

There is a simpler approach to full-domain escapes than reproducing each
Poisson and zero face envelope from their pointwise limits. If $q_k$ is the
NB mass, define $u=q_1/q_0, v=2q_2/q_1$. Then
$$
 u=r(1-p),\qquad v=(r+1)(1-p),\qquad
 p=1+u-v,\quad r=u/(v-u).
$$
This is continuous at the interior true mass vector. Thus sufficiently close
masses at 0,1,2 confine both coefficients in a compact interior box, excluding
joint paths (including $r\to\infty,p\to1$) simultaneously. The same recovery
excludes every positive distance from truth. The normalizations and
count-square integrability in `NbinomHeldProb` and
`Face/NBinomUnconditional` are reusable. The shared finite-prefix separation
below is designed for this argument. The family recovery identities,
log-likelihood integrability and the application of that result are not
yet formalized here.

For ($r,p$) the score and Hessian entries are
$$
 s_r=\log p+\sum_{j<k}(r+j)^{-1},\quad s_p=r/p-k/(1-p),
quad
 H_{rr}=-\sum_{j<k}(r+j)^{-2},\quad H_{rp}=1/p,
\quad H_{pp}=-r/p^2-k/(1-p)^2.
$$
On compact interior balls the Hessian is bounded by (C(1+k)), and
the score by (C(1+k)). Score increments as k increases are
$((r+k)^{-1},-(1-p)^{-1})$, so evaluating successive increments at
k=0 and k=1 suffices for independence modulo constants. Information is
the covariance in the displayed coordinate order. The held-size
and held-probability modules have the individual diagonal moment identities;
the mixed identity, joint local derivative witness and inverse information
CLT have not been assembled.

### 5. Beta-negative-binomial

**Obstructed** on the full labelled domain, even away from $r=\beta$.
The size and beta coefficients are interchangeable:
`UnivariateML.Discrete3BNBinom.logLikelihood_swap` proves
this for every finite sample. Thus local information may be positive
definite off the diagonal, but the distribution does not identify the
reported parameter triple. If a measurable maximizing sequence is
consistent at $(r,\alpha,\beta)$, exchanging its two symmetric
coordinates gives another equally maximizing sequence converging to
$(\beta,\alpha,r)$. The quantifier over **every** maximizing sequence
in the requested theorem cannot hold. An ordered parameter space
or identified quotient is a different model for this purpose.

The atlas faces are NB, Poisson, and the zero law, but excluding them
cannot fix a zero mean-gap competitor already at a finite interior point.
The held-alpha slice retains the exact symmetry. Single-coordinate
slices removing either exchanged coordinate and the other regular held
rows must be proved independently, rather than inferred from all-free
consistency. No information matrix is asserted in labelled coordinates.

New file: `Asymptotics/Families/BNBinomObstruction.lean`
(namespace `Asymptotics.BNBinomObstruction`).

```lean
theorem no_strict_separation {n : ℕ} (x : Fin n → ℕ)
    {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (hne : r ≠ b) :
    ¬ (∀ q : ℝ × ℝ × ℝ, 0 < q.1 → 0 < q.2.1 → 0 < q.2.2 →
      q ≠ (r,a,b) →
      UnivariateML.Discrete3BNBinom.logLikelihood x q.1 q.2.1 q.2.2 <
        UnivariateML.Discrete3BNBinom.logLikelihood x r a b)
```

The same result is stated directly in the required confinement language:

```lean
theorem no_excludes_swapped {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ}
    (sample : IIDSample P ν) (r a b : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ¬ Excludes P (meanGap sample logDensity (r,a,b)) {(b,a,r)} δ
```

Here `logDensity` is the existing one-count beta-negative-binomial
log likelihood. Every proposed good event for the singleton would be
empty: the contrast vanishes identically, independently of the sample.
Consequently its complement has probability one, not tending to zero.

### 6. Poisson–inverse Gaussian

**Open**. Besides the Poisson face at shape infinity, the mean- or
shape-zero boundary corresponds to a zero-count law; mean divergence
needs attention even when the concentration remains finite (the
mixing law can have a heavy-tailed limit).

For interior PIG mean $\mu$ and shape $\lambda$, there is a
finite-mass recovery argument. In the chart
$t=\lambda/\mu, z=\sqrt{t^2+2\lambda}$ put
$d=-\log q_0=z-t$ and $u=q_1/q_0=\lambda/z$.
Then $z=d^2/[2(d-u)], t=z-d,\lambda=uz,\mu=\lambda/t$.
All denominators are nonzero at an interior truth. Proving the first-two-mass
identities and recovery would give full-domain uniform exclusions with the
finite-prefix argument, without enumerating each escaping sequence.
`Discrete3PIG.fixedArgument_strict` uses the same chart for profiling.
This is an analytic route, not a completed Lean instance.

The local proof needs the normalized mass recurrence or mixture and its first
two parameter derivatives, with summable bounds uniformly on an interior
ball. The information is the covariance of the mean and shape score;
a rank proof can use independence of the derivatives of the first two
mass probabilities implied by smooth local recovery. The required
normalization, derivative envelopes and covariance identities are not
assembled. Neither held interior row is closed.

### 7. Skellam

**Open**. Use `Discrete3Skellam.mass` (difference of independent Poissons).
The zero-rate faces are the corresponding one-sided Poisson laws and
rate divergence is a non-tight or spreading escape. The support is integers,
so the shared finite-prefix argument must be applied after an explicit
enumeration of the integers, or generalized to an arbitrary countable type.

A convenient recovery proposal from the mass recurrence
$k q_k=\mu_1 q_{k-1}-\mu_2 q_{k+1}$ is to take
$a=q_1/q_{-1}=\mu_1/\mu_2$ and solve
$\mu_2=q_1/(a q_0-q_2),\mu_1=a\mu_2$.
The denominators are positive at the interior truth by the recurrence
and positivity. This would exclude all escaping and separated parameters
with finitely many mass discrepancies.
The local derivatives can be obtained by conditioning the independent
Poisson complete-data scores on the difference, but bounds for the
conditional second moments uniformly over a parameter ball are required
to turn this into a Hessian envelope. The information is the covariance
of those observed scores in $(\mu_1,\mu_2)$. No actual local witness
or uniform exclusion for this family has been proved here; both held
interior rows remain open.

### 8. Yule–Simon

**Open**. The one-dimensional likelihood in log shape in
`UnivariateML.Family.Discrete2` has a strictly decreasing score
and a unique root when at least one count exceeds one. The shape-infinity
boundary is the atom at one; shape tending to zero loses mass from each
fixed finite count. Finite-mass recovery is particularly simple:
$q_1=\rho/(1+\rho)$, so $\rho=q_1/(1-q_1)$.
The finite-product likelihood has log-shape score
$$
 1-\sum_{j=1}^k \rho/(\rho+j),\qquad k\ge1,
$$
and log-shape second derivative
$-\sum_{j=1}^k \rho j/(\rho+j)^2$.
Both have logarithmic growth in k uniformly on compact interior
shape intervals. The necessary moment bound must work for every
(
ho>0), not assume finite first or second count moments.
A polynomial tail bound $q_k=O(k^{-1-\epsilon})$ with
$\epsilon>0$ locally uniform suffices for every logarithmic moment.
The scalar log-shape information is the variance of the displayed score,
strictly positive since the score at counts one and two differs.
The variance in physical rho coordinates is $\rho^2/I_{\log\rho}$.
The log-shape concave/reparametrized route looks appropriate;
normalization, the uniform tail-sum differentiation and the information
identity have not been set up in Lean in this job. No held estimable
regular row exists for this family.

### 9. Normal inverse Gaussian

**Open**. `NIG2Escape.all_competitive_escape_subsequence` and
`NIGCollapse` give fixed-sample classifications: normal,
translated/reflected inverse Gaussian, Cauchy and skew-Cauchy/Levy
limits at the shape boundary, and atom-contact failure paths. These
are not substitutes for sample-size-uniform envelopes. The contact
mass tests forbid the high-multiplicity escapes eventually for continuous
samples, but pointwise one-observation bounds are unsafe near a moving
peak. A block envelope on sufficiently many distinct observations is
needed for the collapsing traces; nondegenerate limiting laws must also
be uniformly separated from the interior truth.

The local witness must use the normalized Bessel density in
$(\alpha,\beta,\delta,\mu)$, including its normalizing factor
and two derivatives of the Bessel log term. Compact interior balls
keep $\delta>0,\alpha>|\beta|$; the needed envelope must control
both tails and show the negative expected Hessian equals score covariance.
No information matrix or independence of its score projections has
been established here. The two held masks in the coverage table
cannot yet inherit the all-free witness.

## Shared discrete confinement theorem

The finite-prefix proof already implemented at the NB Poisson face in
`Asymptotics/Face/NBinomUnconditional.lean` does not fundamentally depend on
the truth being Poisson, or on the competitor being NB. The common proof
in `Asymptotics/Families/DiscreteCommon.lean` abstracts the mass and log
moment assumptions, and strengthens the conclusion from consistency of a
particular fitted mass to a uniform `Excludes` result on the parameter set
whose mass differs from truth. The mass is defined as exp of the log
likelihood, so this applies to strictly positive count masses (boundary
models with zero masses need an additional extended-real bridge).

For a truth mass w and a candidate mass q, both normalized, the logarithm
bound

$$
\log t\le t-1-(\sqrt t-1)^2
$$

gives an explicit positive population loss if a designated mass at j
differs by at least epsilon. The finite prefix up to N > j retains
this loss up to the missing truth tail mass:

$$
\sum_{k<N}w_k\log q_k\le\sum_{k<N}w_k\log w_k+
    1-\sum_{k<N}w_k-
    w_j\left(\frac{\epsilon}{w_j(\sqrt{1/w_j}+1)}\right)^2.
$$

The missing truth tail and omitted log moment can be made arbitrarily
small. The frequencies of each retained count converge to its positive
true mass. Since every candidate log mass is nonpositive, multiplicative
lower bounds on empirical frequencies and the finite-prefix inequality
upper-bound the **entire** empirical criterion, even if a candidate
has an arbitrarily remote parameter. The good events have complements
with probability tending to zero by the strong law. This is an
alternative to separate limit-path calculations, and is uniform even
over sequences of parameters depending on the data.

The result belongs in the confinement stage, before the local route.
For physical score covariance and Hessian envelopes the count-tail
arguments still have to be supplied separately. In particular it is
not a substitute for differentiating the normalization of a family.

## Coverage rows

No new interior regular Gaussian cell is closed. The two NB held
interior cells were already closed, not achievements of this job.
The following obstruction cells are classified for the coordinator,
**not** marked Lean Gaussian:

| Family | Regime (held) | Point | Result |
|---|---|---|---|
| fatigue | all free | interior | No global finite or finite-slack maximizing sequence |
| bnbinom | all free | interior (regular stratum) | Labelled-domain separation impossible |
| bnbinom | alpha | interior (regular stratum) | Same label symmetry persists |

All remaining listed regular all-free and held rows are open.
Neither the CSV nor an existence-library file has been changed.

The public family-facing statement (namespace
`Asymptotics.DiscreteCommon`) is copied below. Section variables are
`{Θ : Type*} {domain : Set Θ} {L : ℕ → Θ → ℝ} {truth : Θ}`;
`mass L p k = Real.exp (L k p)`.

```lean
theorem excludes_of_count_law {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν)
    (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1)
    (htruth : truth ∈ domain)
    (hint : Integrable (fun k ↦ L k truth) ν)
    (hw : ∀ k, ν.real {k} = mass L truth k)
    (F : Finset ℕ) {ε : ℝ} (hε : 0 < ε) {S : Set Θ}
    (hcover : ∀ p ∈ S, p ∈ domain ∧ ∃ j ∈ F, ε ≤ |mass L p j - mass L truth j|) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ
```

The hypotheses are the premises of a **generic** theorem, not added
family asymptotics claims. Applications to family laws (including
the boundary cases with zero mass at some counts) are outstanding.

## Checks and resource use

Commands run from `dev/lean/`, with one Lean job sequence, the shared CPU
reservation, `nice -n 10`, and `LEAN_NUM_THREADS=1`. Individual Lean
checks used the prescribed 1200-second timeout. The aggregate commands
also had that timeout. No C++/R/JS builds, dependency updates, Mathlib rebuild,
or git-writing commands were requested or used.

Last individual successful checks (GNU time, maximum RSS in KiB):

| Module | Wall time | Peak RSS (KiB) | Result |
|---|---:|---:|---|
| `Families/FatigueObstruction.lean` | 4.05 s | 1,643,560 | pass |
| `Families/BNBinomObstruction.lean` | 2.50 s | 1,651,264 | pass |
| `Families/DiscreteCommon.lean` | 13.80 s | 1,718,620 | pass |

The initial aggregate attempt populated project-module caches that
were absent in this worktree, including the existing Confine and Held
machinery. It failed only on two errors in DiscreteCommon (a reducibility
mismatch in a tsum bound and an overly dependent induction over the
finite prefix). These were corrected. GNU time reported 6047.90 s and
2,180,764 KiB for that attempt, despite the command being wrapped in
the requested timeout; elapsed tool-observed time was much shorter.
This was the largest observed resource figure.

The **final aggregate build passed** with all three new modules temporarily
publicly imported in `Asymptotics.lean`:

```text
✔ [8832/8834] Built Asymptotics (2.8s)
Build completed successfully (8834 jobs).
15.43 s 1541512 KiB
```

There were style/linter warnings but no errors. The temporary imports
were removed, and `git diff --exit-code dev/lean/Asymptotics.lean`
returned zero. No new file contains `sorry`, `admit`, `axiom`,
or `native_decide`. No partial family limit theorem with an assumed
confinement, score identity or CLT has been left in the tree.

## Remaining proof obligations (appendix)

The open family-specific obligations are listed under the nine families
above. They are not represented as named sorry declarations: the only
new family-specific Lean modules are complete negative results.
The finite-prefix theorem reduces the global discrete problem to
finite recovery and integrability; it does not solve the latter
obligations or the local proofs. In particular, except for the
structural fatigue and labelled beta-negative-binomial obstructions,
the open targets are **unfinished work**, not established
mathematical impossibilities.


## Continuation — regular limits in the reported coordinates

This section supersedes the initial-pass status above. Master was merged for
the Held machinery; master was already an ancestor at the start of the
continuation. The already-checked fatigue obstruction and labelled
beta-negative-binomial symmetry remain valid.

The library's `MaximizesInProbability` hypothesis is an exact global
maximization event with probability tending to one, not an arbitrary
objective-gap approximation. Nothing below asserts a root-n limit for a
sequence with merely an o(1) per-observation optimization gap.

### Folded normal (foldnorm)

Complete: `Families/Foldnorm.lean` and `Families/FoldnormLimit.lean`,
namespace `Asymptotics.Foldnorm`. The fitted physical domain is the
nonnegative location of the parent normal and its strictly positive standard
deviation; the regular truth has strictly positive location. The observation
law is the absolute-value pushforward of the normalized parent Gaussian.
The sign identification is therefore already handled, not assumed.

The theorem (copied statement):

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regularDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

**Global:** empirical mean m and variance v, eventually v bounded strictly
away from zero, provide the pointwise-in-parameter mean log-likelihood bound
log(2) − log(2π)/2 − log σ − (v + (m−μ)²)/(2σ²). A single compact
rectangle and positive separation margin dominate scale to zero/infinity
and location to infinity, including simultaneous escapes. On the rectangle,
the normalized symmetric-parent density and strict KL plus compact Wald
exclude every wrong point, including the half-normal face.

**Local:** twice differentiable log density, explicit score and Hessian
with a local bound 80 A^8 (1+x²); Gaussian envelope for derivatives of the
density through order two. The hyperbolic tangent factor is represented by
1−2/(1+exp(2z)). Score rank follows from the quadratic/linear large-x
behavior, with x(T−1) bounded for positive parent location. Centering,
information identity and score CLT are proved; the information is the
covariance of the two physical score coordinates (μ,σ). Local maximization
extends across negative location by reflection, without allowing a negative
reported estimate. The generic held chart uses the same confinement and
principal information, with a reflection bridge preserving held coordinates.

```lean
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ regularDomain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

Closed coverage: foldnorm / all free / interior; foldnorm / mu / interior;
foldnorm / sigma / interior. The half-normal singular rows are not claimed.

### Negative binomial (nbinom)

Complete: `Families/NbinomRegular.lean`, namespace
`Asymptotics.NbinomRegular`. Coordinates are (size, prob). The first
three positive masses recover size and prob continuously via consecutive
mass ratios. The finite-prefix KL bound in `DiscreteCommon` supplies
a positive margin over the entire complement of each truth neighborhood,
including Poisson, atom, zero/infinite size and joint escapes. Integrability
follows from the existing held-probability law's second count moment.
The compact ball contained in the interior and its closed annuli supply
the Confine/Wald events.

**Local:** explicit finite harmonic sums for the score and Hessian;
uniform linear-in-count envelopes for score and Hessian on a positive
interior box with prob bounded below one. A dominating negative-binomial
reference (2 size, prob/2) has bounded density ratio uniformly on that box.
Two parametric differentiations of normalization give the score identity
and expected Hessian identity. Rank follows from the score increments
between counts 0,1,2, not a determinant. Information is the covariance of
the (size, prob) score. All held charts use the generic Held theorem.

The exact physical-domain statement includes the size=0 and prob=1 atom:

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem full_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass z (sample.obs i ω))
        fullDomain (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_full_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        fullMass (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) (sample.obs i ω))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

The product-likelihood bridge excludes the atom whenever a positive count
occurs; the all-zero event has probability tending to zero. This avoids
taking a real logarithm of zero.

Closed new coverage: nbinom / all free / interior. The nbinom / prob /
interior and nbinom / size / interior rows were already Lean-covered;
the new held theorem additionally covers both as restrictions of the full
free model, including the appropriate atom boundaries in the fit.

### Poisson-inverse Gaussian (pig)

Complete: `Families/PIGRegular.lean`, namespace
`Asymptotics.PIGRegular`. Coordinates are the physical (mean μ, shape λ).
A new proof derives the Bessel-polynomial recurrence from its finite
coefficients and identifies the kth derivative of the inverse-Gaussian
MGF at −1 with the PIG mass times k!. The resulting Poisson mixture
normalizes via a nonnegative dominated series; its second count moment is
finite by the conditional Poisson second raw moment and the IG MGF.
`logDensity_eq_atlas` identifies the log mass with the existing singleton
Bessel-chart likelihood including the data factorial.

**Global:** q0 and q1 suffice. Put t=λ/μ, z=sqrt(t²+2λ), d=−log q0,
u=q1/q0. The recovery formula is z=d²/[2(d−u)], t=z−d,
λ=u z, μ=λ/t, with all denominators positive at an interior truth.
Continuity of the inverse and the finite-prefix KL theorem exclude all
positive-domain escapes uniformly, including λ→∞ (Poisson), λ→0,
μ→0 and μ→∞, and any joint path. The physical λ=0 model is the atom at
zero: a positive count excludes it exactly and the all-zero sample
probability tends exponentially to zero.

**Local:** log mass decomposes as A+kB+G_k(C)−log(k!), where A=t−z,
B=log(λ/z), C=−log z and G_k(c)=log Q_max(k,1)(exp c).
The derivative of G is its polynomial degree mean, bounded between
0 and k; its second derivative is the degree variance. The Bessel ODE
bounds the variance in absolute value by 2k²+(2 exp(−c)+1)k.
The three smooth physical-coordinate maps and their first two derivatives
are bounded on a closed interior ball by compactness. This yields
score O(1+k), Hessian O(1+k²), the latter an integrable count-tail sum.
The reference IG mixing law with mean μ and shape λ/10 dominates every
local mixing law up to a uniform partition-function constant: both
reference natural coefficients are smaller. Integration against the
positive conditional Poisson mass transfers that domination to the
observed law. Differentiating normalization twice under this bound
gives zero score mean and the information identity. Score independence
modulo constants follows by centering, then differentiating the exact
smooth recovery from q0,q1: any invisible direction must vanish.
No determinant is used. Information is the covariance of the gradients
in (μ,λ), with principal slices for the held rows.

The theorem statements:

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem full_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass z (sample.obs i ω))
        fullDomain (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_full_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        fullMass (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) (sample.obs i ω))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

Closed coverage: pig / all free / interior; pig / mean / interior;
pig / shape / interior. Face-truth rows are not claimed.

### Skellam (skellam)

Complete: `Families/SkellamRegular.lean`, namespace
`Asymptotics.SkellamRegular`. The fixed signed-count coding by the
integer/natural equivalence permits reuse of the finite-prefix theorem;
the signed-law theorem maps back to the actual atlas convolution on ℤ
with its original data and parameter coordinates. The probability-law
and second-moment proofs use the bijection between (signed count,
common latent Poisson count) and the pair of independent Poisson counts.

**Global:** write q_j for a signed-count atom. The atlas's radial ODE gives
u=q_1/q_(−1)=μ1/μ2 and q_0−q_2/u>0, so
μ1=q_1/(q_0−q_2/u), μ2=μ1/u. Four atoms give continuous recovery,
uniformly excluding every positive-domain escape (also arbitrarily
large joint rates). The closed-quadrant axes have zero sample likelihood
if both +1 and −1 occur, an event with probability tending to one.
Thus the true full fit domain includes both axes, not just the open
orthant.

**Local:** writing R_m=radial_(m+1)/radial_m at μ1μ2, positivity and the
factorial-ratio identity give 0≤R_m≤1. Its derivative T_m is
radial_(m+2)/radial_m−R_m² and has |T_m|≤1. The physical score entries
are −1+k_+/μ1+μ2 R_|k| and −1+k_−/μ2+μ1 R_|k|; the physical Hessian
entries are linear-in-|k| plus bounded radial derivative terms.
A fixed interior box bounds them by an integrable count-linear envelope.
The doubled-rate reference dominates every local mass term by term,
using the atlas's Poisson rectangular bound. Two differentiations of
normalization give the information identities. In the positive-count
direction the first score grows linearly while the second stays bounded,
and in the negative-count direction the roles reverse; the resulting
score covariance is positive definite. Generic held-coordinate slices
use the corresponding principal information; the closed-fit-domain
and signed-data bridges apply to both.

The actual signed-data statements:

```lean
theorem signed_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (signedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        UnivariateML.Discrete3Skellam.mass (sample.obs i ω) (z 0,z 1))
        fullDomain (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem signed_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (signedLaw p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        UnivariateML.Discrete3Skellam.mass (sample.obs i ω)
          (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z 0,
           Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z 1))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

Closed coverage: skellam / all free / interior; skellam / mu1 / interior;
skellam / mu2 / interior. The axis truth rows remain separate.

### Yule–Simon (yulesimon)

Complete: `Families/YuleSimonRegular.lean`, namespace
`Asymptotics.YuleSimonRegular`. The sole parameter is the reported
positive rho (not log rho). Counts are encoded as x−1 internally,
and the final statement is transported to the positive-count support.

**Global:** the survival product S_n=∏_(j=1)^n j/(rho+j) tends to zero
by harmonic divergence. The mass at x=n+1 is S_n−S_(n+1), which
normalizes by telescoping, and is exactly the exponential of the
atlas's singleton log likelihood. The first atom q_1=rho/(1+rho)
has continuous inverse rho=q_1/(1−q_1); the finite-prefix theorem
excludes every parameter away from the truth uniformly, including
rho→0 and the point-mass limit rho→∞.

**Local:** writing H_x=∑_(j=1)^x 1/j, the score and Hessian in rho
are bounded on an interior interval by constants plus H_x.
The proof does not assume any raw count moment: comparison with the
normalized reference rho/2 gives q_rho(x)/q_(rho/2)(x) ≤
2 exp(−c H_x), c=(rho/2)/(rho+1)>0. The elementary exponential
bound H_x² exp(−c H_x)≤(2/c)² yields the square-integrable harmonic
moment for every positive rho. That also gives a finite log moment.
The same local reference bounds the mass ratios uniformly, supplying
the dominated differentiations of normalization. The finite-sum
score changes by −1/(rho+2) between counts one and two, proving
positive scalar information without a determinant.

The actual positive-count statement:

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem positive_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (positiveLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample
      (fun x q ↦ UnivariateML.YuleSimon.logLik (fun _ : Fin 1 ↦ (x:ℕ)) (q 0)) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Closed coverage: yulesimon / all free / interior. The only held row
fixes the sole coefficient and is evaluation, not estimation; the
point-mass face truth is not claimed.

### Continuation check results (completed families)

Each completed module was checked separately under the requested one-thread
Lean command. GNU time reports elapsed time and maximum resident memory.

| Module | elapsed | peak RSS (KiB) | result |
|---|---:|---:|---|
| Foldnorm (intermediate aggregate) | 45.66 s | 1,778,480 | pass |
| FoldnormLimit | 9.57 s | 1,793,548 | pass |
| NbinomRegular | 9.18 s | 1,859,536 | pass |
| PIGRegular | 13.03 s | 2,140,608 | pass |
| SkellamRegular | 12.63 s | 2,138,676 | pass |
| YuleSimonRegular | 9.18 s | 2,078,148 | pass |
| Aggregate (all completed TASK-665 modules so far) | 52.00 s | 1,938,368 | pass |

The aggregate build reported `Build completed successfully (8862 jobs).`
All of the new completed modules were temporarily imported from
`Asymptotics.lean`; those imports were then removed and
`git diff --exit-code dev/lean/Asymptotics.lean` succeeded.

### Exponentially modified Gaussian (emg)

Complete: `Families/EMGRegular.lean` and `Families/EMGLocal.lean`,
namespace `Asymptotics.EMGRegular`. Coordinates (mu, sigma, lambda)
are physical Gaussian location, Gaussian standard deviation and
positive exponential rate. The density is the atlas's exact
`SkewLSEMG.density`. An explicit CDF antiderivative
Phi((x−mu)/sigma)−f(x)/lambda has derivative f and limits zero and one,
proving normalization. The density is bounded by a two-sided exponential
tail uniformly on positive bounded parameter boxes; all polynomial
moments are finite.

**Global:** compactification by the three extended-real coordinates,
with a two-observation ceiling. If one residual has absolute value d>0,
the atlas's Gaussian-left / joint-collapse bounds imply
f(x0)f(x1) ≤ (8+10 phi(0)+4 phi(0)^2)/d². One of two unequal
observations has d≥|x1−x0|/2. This gives an integrable pair log ceiling,
using integrability of the logarithmic spike near coincidence under
a bounded continuous true density. The following escape limits are
treated separately, with genuine uniform neighborhood envelopes:
- location to either infinity: the d⁻² pair ceiling tends to zero;
- scale to infinity: Gaussian peak bound phi(0)/sigma tends to zero;
- rate to zero: exponential peak lambda tends to zero;
- simultaneous scale-zero and rate-infinity: the sharper pair bound
  384/(lambda² d⁴)+8 phi(0) sigma/d³+16 phi(0)² sigma²/d⁴ tends to zero;
- positive finite scale, infinite rate: Mills' asymptotic gives the
  joint (not merely fixed-coordinate) normal limit. Its expected log
  density is strictly below the true EMG by strict KL; equality is
  impossible since the normal log right tail is quadratic while the
  EMG right tail is affine up to a bounded CDF-log remainder;
- scale-zero, finite positive rate: on the positive-true-probability
  event that the first observation is left of the finite limiting
  location, the log pair tends to minus infinity, while the rate peak
  bounds the remaining points. A sufficiently negative finite floor
  on that event gives the strict expected envelope.
- finite positive parameters: right-tail slope and intercept recover
  rate and then the affine Gaussian CDF argument recovers scale and
  location, establishing identifiability and strict KL.

The neighborhood envelopes and compact finite subcover are combined into
`excludes_away` over the whole fit domain, and yield `confined` and
`compact_separation` for the generic Confine/Held route.

**Local:** write the log density as A+xB+log Phi(xC+D), with
A=log(lambda)+(lambda sigma)^2/2+lambda mu, B=−lambda,
C=1/sigma, D=−mu/sigma−lambda sigma. The Mills ratio R=phi/Phi
has R'=−R(z+R); its left-tail asymptotic and monotonicity give
R(z)=O(1+|z|), R'=O(1+z²). The coefficient functions have bounded
first and second derivatives locally by compactness. The score has
envelope O((1+|x|)^2) and the Hessian O((1+|x|)^4); no third
derivatives are needed. The local exponential-decreasing density bound
dominates both differentiated density expressions, yielding zero score
mean and the information identity by differentiating normalization
twice. Score projection independence uses R(z) and zR(z) tending to zero
in the right tail to force the projected B derivative to zero, followed
by the affine form of the projected CDF argument and the positivity of
R to force both its coefficients to zero. The physical-coordinate
information is their score covariance. All six held subsets use the
generic slice theorem.

The theorem statements:

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

Closed coverage: emg / all free / interior, emg / lambda / interior,
emg / lambda+mu / interior, emg / lambda+sigma / interior,
emg / mu / interior, emg / mu+sigma / interior, emg / sigma / interior.
The normal and translated-exponential face-truth rows are not claimed.
Direct Lean checks: EMGRegular 19.31 s, 2,195,616 KiB; EMGLocal
14.66 s, 1,864,568 KiB. Intermediate aggregate with global base
26.20 s, 1,968,764 KiB (8844 jobs, pass).

### NIG — strict-mass reduction, Gaussian limit still open

New module `Families/NIGDistinctEscape.lean`. Its checked theorem is:

```lean
theorem law_trace {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) {i j : Fin n} (hij : x i < x j)
    {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ L > 0,
      Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧
      (∃ f : ℝ → ℝ,
        (∀ y, Tendsto (fun k ↦ density (u (φ k)).1 (u (φ k)).2.1
          (u (φ k)).2.2.1 (y-(u (φ k)).2.2.2)) atTop (𝓝 (f y))) ∧
        L = ∏ i, f (x i))
```

The proof uses `NIG2Escape.competitive_escape_subsequence`: distinct
observations give multiplicity at most one, so a block of four or more
is mass-safe and cannot satisfy either critical contact equality.
The only remaining positive escape traces are normal, bounded-shape
Cauchy/skew-Cauchy, and translated/reflected IG or Lévy. This is an
escape reduction, not a uniform stochastic confinement assertion.

The block-Wald bridge remains open: the atlas is formulated with a fixed
sample and a positive lower bound on its likelihood; it does not give
an integrable majorant for the supremum of the block log-likelihood over
all parameters, nor a single compactification furnishing a simultaneous
neighborhood envelope for every block. In particular a two-observation
ceiling as in EMG cannot be used verbatim: the atlas has genuine
supercritical contact for small blocks. The existing universal height
bound `NIG2Contact.density_uniform_height` still contains
`(alpha*delta^2)^(-1)` and the rate difference; it does not supply a
parameter-free majorant. A four-distinct-point bound uniform in the
minimum separation (with integrable logarithm under the true law),
and a compactification resolving the moving normal center and curvature
as well as the side faces, are needed for this route. The strict
expected gaps of all faces, and the local twice differentiable density
envelope, differentiated normalization, and score rank in
(alpha,beta,delta,mu) remain unproved here. No Gaussian or held row
is claimed. Direct check 3.08 s, 1,867,084 KiB.

### Beta-negative-binomial — ordered chart and held regular limits

The dossier explicitly selects size <= beta when both are free.
Thus the earlier labelled obstruction does **not** prevent consistency
on this identified chart. New module `Families/BNBinomOrdered.lean`
uses the atlas `Base8bBNBinom.gammaMass` and
`D8BNBinomMixture.count_mass_normalized`. Its domain includes the
diagonal as a candidate fit. Let r=size, a=alpha, b=beta, T=a+r+b,
and let u,v,w be the successive count ratios multiplied by 1,2,3,
respectively. They are evaluations at j=0,1,2 of
`F(j)=(r+j)(b+j)/(T+j)`. Division gives
`F(j)=j-a+(rb+aT)/(T+j)`. The second difference is strictly positive.
The continuous inverse is
`T=-2(v-u-1)/(w-2v+u)-2`,
`a=uT+1-v(T+1)+T`, `S=T-a`,
`D=sqrt(S^2-4uT)`, and r=(S-D)/2, b=(S+D)/2.
This recovers the entire ordered positive domain continuously from
four cells. In particular every escape, including NB, Poisson and
zero-atom faces, is uniformly excluded by finite-prefix mass separation,
without needing separate asymptotic path bounds.

The log-moment is not based on a raw count moment:
using the reference (r,a/2,b), the mass ratio is bounded by
`C exp(-c H_k)` for c=(a/2)/max(1,T)>0. The harmonic square is integrable
by the already checked Yule--Simon exponential-harmonic bound; the
log mass is bounded in absolute value by a constant plus a multiple
of H_k, via each log shift in the finite product. Thus the finite-prefix
KL/LLN theorem applies, with no lower bound on the positive alpha truth.

Checked theorem statements:

```lean
theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
       {q | q ∈ domain ∧ ε ≤ dist q p} δ

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p
```

The local Gaussian theorem is complete in
`Families/BNBinomLocal.lean`. Reported coordinates are (size, alpha,
beta); the strict regular truth set is r<b, with all three coefficients
positive. The zero log mass is the sum/difference of four analytic
log-Gamma functions. The count-dependent part is a finite sum
of log shifts, so C² and continuity of the Hessian follow from
analyticity of the zero term and differentiating these shifts.
For a sufficiently small closed ball, all positive coefficients
are bounded below by m>0, m<=1. The reciprocal factors are bounded
by m^(-1)/(j+1) and their squares by m^(-2)/(j+1).
This gives score and Hessian envelopes C+C' H_k, both square
integrable where needed. A local reference with coefficients
(r+a/16, a/2, b+a/16) has larger two numerator shifts and smaller
total denominator shift than every parameter in a sufficiently small
ball; hence every count ratio is dominated by the reference ratio.
The zero term is bounded by continuity, giving bounded likelihood
ratios to the reference law. Harmonic square integrability under
that reference dominates both differentiation steps, proving
centered scores and the expected Hessian identity.

The score projection independence proof uses successive score
differences: if the projection is constant, then for each j>=0,
v_r/(r+j)+v_b/(b+j)-(v_a+v_r+v_b)/(T+j)=0. Multiply through
the denominators, obtaining a quadratic polynomial in j which
is zero at 0,1,2 and thus identically zero. Evaluating at -r and
-b forces v_r=v_b=0 (r<b), and the quadratic coefficient gives
v_a=0. No determinant argument. The information is the covariance
of the physical-coordinate score (not the log-shape observed Hessian).
The local route is `LocalLikelihood.efficient`, through the
`ScoreMoments.inverse_information_clt` interface.

The generic coordinate slice result handles the alpha-only held
case, in which both symmetric shapes are free and ordering is
retained. `Families/BNBinomHeld.lean` handles the actual dossier
domain when at least one of size or beta is held. It permits every
positive labelled candidate, canonicalizes by swapping if necessary,
and uses the full ordered exclusion event: an incorrectly swapped
candidate with one exchangeable shape held is separated from the
ordered truth by at least b-r in that coordinate. This proves the
labelled slice exclusion margin at min(epsilon,b-r). The generic
slice local theorem then applies. A reversed-label truth r>b is
mapped by the exact coordinate permutation, permuting the embedding
of the free vector but not the free vector itself. The diagonal
r=b is outside the strict all-free regular stratum; the singular
quotient and held-diagonal truth questions are not claimed. The
all-free unrestricted labelled obstruction remains valid and is
retained in `BNBinomObstruction.lean`.

The final limit statements (namespace Asymptotics.BNBinomLocal):

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem labelled_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (e : Fin k ↪ Fin 3) (i : Fin 3) (hi : i = 0 ∨ i = 2) (hi' : i ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' positiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem reversed_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ positiveDomain) (hrev : p 2 < p 0)
    (sample : IIDSample P (law (swap p)))
    (e : Fin k ↪ Fin 3) (i : Fin 3) (hi : i = 0 ∨ i = 2) (hi' : i ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' positiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((information (swap p)).submatrix (swappedEmbedding e) (swappedEmbedding e))
```

Closed coverage: bnbinom / all free / interior (regular stratum);
bnbinom / alpha / interior (regular stratum); bnbinom / alpha+beta /
interior (regular stratum); bnbinom / alpha+size / interior (regular
stratum); bnbinom / beta / interior (regular stratum); bnbinom /
beta+size / interior (regular stratum); bnbinom / size / interior
(regular stratum). The labelled unrestricted theorem is not claimed,
nor any diagonal or face-truth row.

Direct checks (elapsed seconds / peak RSS KiB):
BNBinomOrdered 4.56 / 2,009,336;
BNBinomLocal 18.33 / 1,910,720;
BNBinomHeld 3.93 / 1,706,052. The intermediate aggregate with
BNBinomLocal succeeded in 28.31 s / 1,702,796 KiB (8858 jobs).

## Final coverage disposition

The coverage rows newly closed by this branch, listed by family,
regime and point, total **25**:

| family | regimes | point | newly closed |
|---|---|---|---:|
| foldnorm | all free, mu, sigma | interior | 3 |
| nbinom | all free | interior | 1 |
| pig | all free, mean, shape | interior | 3 |
| skellam | all free, mu1, mu2 | interior | 3 |
| yulesimon | all free | interior | 1 |
| emg | all free, lambda, lambda+mu, lambda+sigma, mu, mu+sigma, sigma | interior | 7 |
| bnbinom | all free, alpha, alpha+beta, alpha+size, beta, beta+size, size | interior (regular stratum), ordered when both exchangeable shapes free | 7 |

The two already-covered NB held rows (size and prob) also have new
generic slice theorems, so 27 distinct regular estimation rows have
checked limit statements from the new modules. At no point is a
singular/face-truth row marked as closed merely because that boundary
is excluded at a regular interior truth. No evaluation-only row is
counted. Fatigue has a negative all-free result; its viable held
regimes are not conclusions of that all-free theorem. NIG remains
open as described above (including its held regular rows).

## Final build and cleanliness

All 15 new Lean modules (10,221 lines total; largest 1,376 lines)
were included directly or transitively by temporary public imports
in `dev/lean/Asymptotics.lean`. The prescribed single-threaded aggregate
command completed successfully:

```text
✔ [8922/8924] Built Asymptotics (2.1s)
Build completed successfully (8924 jobs).
elapsed 8.84 s; peak RSS 1,522,532 KiB
```

The temporary imports were removed. `git diff --exit-code
dev/lean/Asymptotics.lean` exited zero. The new files have no
`sorry`, `admit`, `axiom` or `native_decide` occurrences. No
existing library file was left modified. The only working-copy
changes are the new family/common modules and this report.

---

## Second continuation (TASK-665, after checkpoint d2dc7d8c)

This section records only the additional work; the earlier 25 newly
closed rows remain credited to the merged checkpoint.

### GPD, threshold held

New file `Families/GPDRegularHeld.lean`: the fixed-negative-shape
regular interval (-1/2<\xi<0) (\(\alpha=-1/\xi>2\)) is covered
by the exact existing power-beta likelihood chart, rather than by
ignoring the moving support. `heldShape_regular_limit` applies
`PowerBetaGaussian.powerBeta_regular_mle_limit` to the normalized
endpoint estimate; `heldShape_regular_scale` transfers to the reported
scale `sigma=c/alpha` at true endpoint c. The variance in sigma is
`(c/alpha)^2*(alpha-2)/alpha = sigma^2(1+2 xi)`. This is a genuine
moving-support result, with regular root-n clearance and monotone
score crossings supplied by the power-beta theory. The theorem uses
the existing a.e.-global-maximization hypothesis
`ScaledHeldShapeFits`, not the weaker in-probability one.

The full regular row is not closed: positive shape and the exponential
seam require their own normalized laws, full-domain separation and local
score/Hessian witnesses; the two-free negative-shape case additionally
needs the feasible competitor curvature bound independently of
root-n localization. `MovingSupport.limit_of_shrinking_window` assumes
that bound; the individual inverse-distance CLT in `Edge/General.lean`
does not establish the joint Hessian or localization. The existing
`Confine/GPD.lean` proves compact confinement at bounded-endpoint
truths, not at the whole nonnegative-shape stratum. No entire GPD
coverage row is marked closed by this partial-stratum transfer.
```lean
theorem heldShape_regular_scale {c α : ℝ} (hc : 0 < c) (hα : 2 < α)
    (s : IIDSample P (scaledTruthLaw c α)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    Consistent P (fun n ω ↦ B.estimate n ω / α) (c/α) ∧
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt n * (B.estimate n ω / α - c/α))
      atTop (fun z : ℝ ↦ (c/α)*z) (fun _ ↦ P)
      (gaussianReal 0 ((α-2)/α).toNNReal)
```

Direct check 2.65 s / 1,960,808 KiB.

### Generalized gamma

New file `Families/GenGammaEnvelope.lean`. The deterministic
all-parameter two-observation ceiling proposed in the earlier
GenGamma report is now proved. In the scaled chart
(d=\sigma(1+|Q|)), the shifted peak is bounded by a finite constant
`C` (compactness for |Q|<=1, Gamma recurrence reducing large |Q|
to the continuous function (k\log k-\log\Gamma(k+1)-k) on [0,1]).
The rescaled loss is bounded below by (c(|u|-1)) with
(c=e^{-1}/2>0), using the existing bounded-shape loss result
for |Q|<=1 and the global exponential-defect lower bound for the
other shapes. Consequently the two-point log likelihood is bounded
by (A-2\log|x-y|) at unequal log observations, uniformly over all
three parameters. In addition the same scale-sensitive inequality
excludes scale-zero and infinite scale at distinct blocks and
infinite location at finite positive scale.

The block-Wald bridge is now complete in
`Families/GenGammaBlockWald.lean`. The true normalized density has a
finite peak; the logarithmic singularity is integrated against the
product law using a translated integrable spike
`max 0 (-log (y-x))`. The pair bound holds almost surely (the diagonal
is null). The scaled chart exhausts all compactification points:
zero scale makes distinct-block log likelihood tend to minus infinity,
infinite scale does so by the mode bound, negative scale has an empty
neighborhood of feasible points, and infinite location at positive
finite scale is excluded by the linear loss bound. For infinite signed
shape at finite location and positive scale, a half-line of positive
truth probability is on the wrong side of the limit wall; there the
quadratic lower loss forces the pair log likelihood to minus infinity.
Elsewhere the uniform peak bound applies. An indicator-based clipped
floor gives a strict integral gap, with its clipping constant chosen
from the true half-line probability. At finite competitors the
square-root likelihood ratio gives the integrable strict KL majorant;
no assumption of competitor log-likelihood integrability is used.
The integral-neighborhood envelope theorem and compact finite subcover
give the full-domain result, including normal truths.

```lean
theorem blockWald {p : Parameter} (hp : p ∈ domain) :
    BlockWaldCondition (law p) 2 compactify domain p logDensity

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p) {q | q ∈ domain ∧ ε ≤ dist q p} δ
```

Thus the existing consistency implication is unconditional in the
family-specific Wald hypotheses, and the exclusion is available for
all held slices.

```lean
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p
```

Direct check 15.15 s / 2,064,044 KiB.

`Families/GenGammaSmooth.lean` also proves the local C² extension,
not just pointwise differentiability off zero. The peak is exactly
`-log(2*pi)/2 - Binet.seam(Q^2)`, whose second derivative is continuous
by domination of the Binet kernel derivatives. Its first and second
derivatives at zero are 0 and -1/6. The exponential defect has an
analytic removable extension given by two divided slopes of exp at 0,
with value 1/2 and derivative 1/6. Consequently the log density is
jointly C² in data and parameters on positive scale, the established
score is its gradient at every parameter including zero, and
`hessian` is the actual derivative of the score, continuous in the
parameter and observation. Direct check 6.61 s / 1,775,708 KiB.

The two remaining local obligations are the uniform integrable
Hessian operator-norm bound on a parameter ball and the negative
expected-Hessian identity (e.g. by differentiating normalization with
a Lebesgue-integrable density derivative envelope). C² at each data
point or compactness of the parameter ball alone supplies only
pointwise finite bounds, not integrability. At a nonzero shape truth,
the moment domain is one-sided and a naive bound by
`exp(C*abs(y))` with arbitrary C does not work; a signed-tail estimate
is needed. At the seam, a sufficiently small ball should permit the
Gaussian moment estimate under the truth, but the uniform Lebesgue
density derivative estimate is separate. The existing score covariance,
rank, and CLT are already checked in GenGamma; the seam information
in reported order (mu,sigma,Q) is
`[[1/sigma^2,0,-1/(2*sigma)],[0,2/sigma^2,0],[-1/(2*sigma),0,5/12]]`.
No all-free or held Gaussian row is promoted from conditional on the
strength of consistency and C² alone. Initial deterministic envelope
check 5.18 s / 1,973,888 KiB.

### NIG

`Families/NIGBlockBound.lean`: proves that the likelihood image
of the whole feasible set is bounded above at every block of four
or more pairwise distinct observations, by the strict-mass test
and `NIG2Criterion.nonempty_bounded_iff_massSafe`. This strengthens
the checked escape reduction but does not imply an integrable
uniform random-block majorant. The atlas does not supply uniform
dependence on the distinct observation gap, and does not supply
monotonicity/unimodality of the density usable for a comparison
to a fixed equally spaced block. A pointwise finite supremum is
not in itself an integrability estimate. The uniform block
majorant, stochastic confinement, and local information proof
remain outstanding, so none of the three NIG rows is closed.
```lean
theorem distinct_block_bounded {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) :
    BddAbove (joint x '' feasible)
```

Direct check 3.23 s / 1,569,324 KiB.

### Half Student (held location)

`Families/HalfStudentHeld.lean` is an exact data-transform transfer
from the positive-df Student family. The half law is the pushforward
by reflection about the held location. On the product of the original
sample space with iid fair signs, independently reflecting each half
observation recovers iid Student observations. The estimator is lifted
without depending on the signs. The parameter-dependent log likelihood
is identical on the held slice (the half density contributes only log 2),
so the established full-slice Student consistency and Gaussian limit
transfer, including arbitrarily small positive df. Root-n error laws
map back exactly to the original probability space. Information is the
submatrix of the reported Student information; holding the fold location
removes the moving support issue. All scale/df boundary competitors are
excluded by the Student held theorem. Both requested rows close.

```lean
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ lstPositiveDomain) (s : IIDSample P (halfLaw p))
    (e : Fin k ↪ Fin 3) (hhold : (0 : Fin 3) ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s (fun x z ↦ halfLogDensity x (slice e p z))
      (slice e p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix e e)
```

Direct check 3.41 s / 1,728,932 KiB.

### Double Pareto (held scale)

`Families/DoubleParetoHeld.lean`: transform physical observations to
`log(x/c)` at fixed positive scale c. The two rates form a minimal
exponential family with statistic
`(-max(-y,0), -max(y,0))` and partition
`-log(a*b/(a+b))`. Normalization integrates the two exponential
halves. Minimality follows from evaluating a constant projected
statistic at -1, 0 and 1. The concave global likelihood theorem and
its affine slice form exclude all boundary competitors (zero or
infinite rate, including one-sided limiting laws); no unrestricted
scale assertion is made. The data Jacobian contributes only -log x.
Information is the covariance of the sufficient statistic in the
reported rate coordinates, or its pullback by the affine embedding
for a held rate. The generic affine slice specializes to the coordinate
axis for either held rate. The three rows close.

```lean
theorem physical_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {c : ℝ} (hc : 0 < c)
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (physicalLaw c p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (physicalLogDensity c) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (model.information p)

theorem physical_affine_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {c : ℝ} (hc : 0 < c)
    (b : Parameter) (A : EuclideanSpace ℝ (Fin k) →L[ℝ] Parameter) (hA : Function.Injective A)
    {q : EuclideanSpace ℝ (Fin k)} (hp : b+A q ∈ domain)
    (sample : IIDSample P (physicalLaw c (b+A q)))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ physicalLogDensity c x (b+A z)) (model.affineSlice b A).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q ((model.affineSlice b A).information q)
```

Direct check 4.90 s / 1,730,636 KiB.

### Discrete Laplace (held location)

`Families/DiscreteLaplaceHeld.lean`: shifted count support is Z.
The sufficient statistic is absolute displacement, natural parameter
is log b with 0<b<1, and the log partition is
`log(1+b)-log(1-b)`. The geometric series on the nonnegative and
negative integers verifies the normalized PMF. Positive information
follows from distinct statistic values at 0 and 1, both positive
mass. The concave exponential-family route excludes both b→0
(atom) and b→1 (mass escape); exp reparametrization gives reported
scale b and its pullback information. Integer translation does not
change the likelihood. The single interior row closes.

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law μ p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (physicalLogDensity μ) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Direct check 64.55 s / 3,931,476 KiB.

### Beta-binomial (held size)

`Families/FiniteCommon.lean` proves a finite-support version of the
finite-prefix gap/exclusion lemma; `Families/BetaBinomialHeld.lean`
applies it to the exact atlas cell mass on Fin (N+1), N>=2. All
parameters are recovered continuously from the first three adjusted
cell probabilities: with u and v the two adjacent ratios,
`B=(v+1)/(v-u), alpha=u*B, beta=B-N+1`. Hence every sequence of
competitors away from the truth has a cell-mass gap, uniformly over
the whole positive shape quadrant, covering the binomial and endpoint
mixture faces, shape zero and infinity. Finite-support population
separation gives Excludes and confinement. The log masses are analytic;
there is a finite integrable Hessian envelope on a compact ball
and differentiating the finite normalization sum twice gives the
information identity. Score projection rank follows by differentiating
the successive ratios, not by a determinant. Information in reported
(alpha,beta) is the finite score covariance, with held rows given
by the generic coordinate slice. Three rows close. Size 0 or 1
with both shapes free is outside this rank-two statement; no lattice
size-estimation result is asserted.

```lean
theorem mle_limit {N : ℕ} (hN : 2≤N) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (logDensity N) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information N p)

theorem held_mle_limit {N : ℕ} (hN : 2≤N) {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity N x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information N p).submatrix e e)
```

Direct checks: FiniteCommon 4.37 s / 1,972,324 KiB; BetaBinomialHeld 8.66 s / 1,808,492 KiB.

### Incremental coverage

The following nine rows are newly closed; the 25 checkpoint rows are
unchanged (34 cumulative). No face-truth or partial-stratum row is
counted.

| family | regime | point |
| --- | --- | --- |
| ht | mu | interior |
| ht | mu+sigma | interior |
| dblpareto | scale | interior |
| dblpareto | left_rate+scale | interior |
| dblpareto | right_rate+scale | interior |
| dlaplace | location | interior |
| bbinom | size | interior |
| bbinom | alpha+size | interior |
| bbinom | beta+size | interior |

The GPD three, GenGamma seven, and NIG three requested rows remain
open for the precise obligations identified above. GenGamma is no
longer conditional on any family-specific Wald hypothesis, but the
all-free Gaussian limit remains conditional on the local witness.

### Final build (second continuation)

All ten new modules (2,762 lines, largest 687) were temporarily
imported by the aggregate. The final single-threaded check, after
adding the unconditional GenGamma consistency entry point, passed:

```text
✔ [9234/9236] Built Asymptotics (1.8s)
Build completed successfully (9236 jobs).
Elapsed 15.52 s; peak RSS 1,845,020 KiB.
```

The preceding full pass including the new modules took 40.02 s
and peak RSS 1,835,308 KiB. Both used the prescribed CPU wrapper,
nice level and LEAN_NUM_THREADS=1. Temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The ten new
Lean files contain no sorry, admit, axiom or native_decide. No existing
Lean source file or coverage CSV was edited; no commit or board change
was made.

## Third continuation (TASK-665 / TASK-624)

Eight additional regular rows are closed: all seven GenGamma rows and
GPD with threshold and shape held. GPD joint estimation now has unconditional
full-domain consistency and the Gaussian limit on the strictly positive-shape
stratum. NIG now has a uniform integrable random-block envelope, not just
pointwise boundedness. The remaining joint moving-support and NIG Wald/local
obligations are distinguished below from completed results.

### GenGamma — complete

New modules: `GenGammaDefectBounds`, `GenGammaJets`,
`GenGammaLocalBounds`, `GenGammaLimit`.

The checkpoint's two-distinct-observation block Wald compactification,
boundary exclusions and joint smooth seam extension are used without
additional family-specific assumptions. The local bound is obtained by
writing the exponential defect as the integral
`B(w) = ∫₀¹ (1-t) exp(t*w) dt`. Its first and second derivatives
are the same integral with factors t and t², hence both nonnegative
and at most B. All three are bounded by exp(max(0,w)).
The score and Hessian norms have the common bound
`300*(jetRadius A y)^6*D` when the chart constants are bounded by A
and D is at least one and at least B. A box about a nonzero truth
retains the sign of its shape; the seam permits both signs. Tilted
moments at the truth are used on the sign-appropriate side (both
sides at the normal seam), giving an integrable truth-law Hessian
envelope of polynomial times signed exponential type. In particular
no third derivative is needed.

For the information identity, write the loss as z²B(Qz).
The defect is bounded by a constant times one plus the loss, and
the loss has a uniform linear lower bound in |y| in the local box.
After multiplying the squared score or Hessian by the density,
the resulting bound is C(1+|y|)^12 exp(-b|y|) with b>0, integrable
against Lebesgue measure. Differentiation under the integral of the
already centered weighted score gives the negative expected Hessian
equal to the score covariance, including Q=0. The existing
score-independence/information positivity and score CLT are reused.
The main theorem uses `mle_limit_of_blockWald_local`; the held
theorem uses `Held.coordinate_mle_limit_confined` with the very same
full-domain exclusions. Transforming the observations by log removes
a parameter-independent Jacobian from each log likelihood. Thus the
actual positive-observation model, not just its log-data chart, is covered.

The reported order is (mu,sigma,Q), with sigma>0, Q unrestricted.
Information is the existing `information p` (score second moment);
at Q=0 its matrix is
`[[1/sigma²,0,-1/(2*sigma)],[0,2/sigma²,0],[-1/(2*sigma),0,5/12]]`.
Held information is the free-coordinate principal submatrix. The exact
statements on the physical law are:

```lean
theorem physical_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (physicalLaw p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample physicalLogDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem physical_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (physicalLaw p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ physicalLogDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

The theorem covers measurable exact global maximizers on events whose
probability tends to one, as specified by the existing
`MaximizesInProbability`. It does not assert a Gaussian limit for
arbitrary near-maximizers with an unspecified objective gap.

### GPD — full fit-domain consistency; positive joint stratum and held shape

New modules: `GPDHeldShapeRegular`, `GPDConfinement`,
`GPDPositiveJoint`. The data coordinates are threshold excesses, and
the reported joint parameter order is (sigma,xi).

The fitted law is normalized on the entire positive-scale, xi>=-1
fit domain, including the uniform face at xi=-1 and exponential seam.
The positive-threshold density and its right derivative identify both
coordinates, even for competitors with different endpoints. The
square-root density ratio has a strict mean gap for any finite
competitor unequal to truth. Its uniform upper envelope is
sqrt(1/(x*f_truth(x))) on the positive-density excess support.
Integrability under truth reduces to the volume integral of
sqrt(f_truth(x)/x): it is O(x^-1/2) at zero and
O(x^(-1-1/(2*K))) at infinity with K=max(1,xi_truth) by the
bounded-shape density estimate. The atlas escape bounds suppress
all scale-to-zero, scale-to-infinity and shape-to-infinity paths on
increasing deterministic data bands; dominated convergence gives
the global confinement margin. Compact local upper envelopes and
the strict gap finish the Excludes statement. Product likelihood
dominance over truth implies the required summed square-root ratio
dominance. These results already apply to every held slice containing
truth, without forcing a log-likelihood convention at zero density.

```lean
theorem fitted_excludes_away {p : ℝ × ℝ} (hp : p ∈ fitDomain)
    (s : IIDSample P (fittedLaw p)) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s (sqrtCriterion p) p) {q | q ∈ fitDomain ∧ ε ≤ dist q p} δ

theorem fitted_consistent_slice {p : ℝ × ℝ} (hp : p ∈ fitDomain)
    (s : IIDSample P (fittedLaw p)) {S : Set (ℝ × ℝ)}
    (hS : S ⊆ fitDomain) (hpS : p ∈ S)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : ProductFitsInProbability s S m) :
    Consistent P m.estimate p
```

At strictly positive truth shape, consistency permits restricting the
fitted parameters to the interior Lomax chart on events with
probability tending to one. The exact law and likelihood transfer uses
Lomax shape 1/xi and rate xi/sigma. Its regular joint theorem and the
efficient-map delta theorem give

```lean
theorem positive_joint_mle_limit {p : ℝ × ℝ} (hp : p ∈ positiveDomain)
    (s : IIDSample P (fittedLaw p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    Consistent P m.estimate p ∧
      Efficient P (fun n ω ↦ Lomax.report (m.estimate n ω)) (Lomax.report p) (positiveInformation p)
```

Information in (sigma,xi) is
`[[1/(sigma²*(1+2*xi)),1/(sigma*(1+xi)*(1+2*xi))],
[1/(sigma*(1+xi)*(1+2*xi)),2/((1+xi)*(1+2*xi))]]`
by the inverse-Jacobian transformation of Lomax information.
This closes the positive sub-stratum, not the entire joint interior row.

When shape is held, use the held-Lomax shape theorem for xi>0,
the exponential sample-mean CLT at xi=0, and the checkpoint's
power-beta moving-endpoint theorem for -1/2<xi<0 (endpoint
a=-sigma/xi, power -1/xi>2). These three laws are exactly the
physical excess densities, including the reflected power-beta chart.
The scale information is 1/(sigma²(1+2*xi)). The uniform statement is

```lean
theorem heldShape_scale_limit {σ ξ : ℝ} (hs : 0 < σ) (hreg : -1/2 < ξ)
    (s : IIDSample P (heldShapeLaw σ ξ)) (m : EstimatorSequence Ω ℝ)
    (hm : ScaleFits s ξ m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(1+2*ξ)).toNNReal)
```

Here `ScaleFits` is the endpoint library's exact-AE maximizing
condition for each positive sample size. The stronger maximizes-in-probability
version of this held-endpoint theorem remains to be established.

**Remaining joint and held-scale local gap.** The fixed-ball Hessian
envelope is not a valid hypothesis at negative truth shape: such a ball
contains parameters whose endpoints move inside the truth support;
the inverse-square distance terms cannot be uniformly dominated on that
ball. Even at the zero seam a full-domain ball contains negative-shape
parameters with finite endpoints, whereas truth has unbounded support.
One cannot apply the fixed-support local theorem to those balls.
The shrinking-window theorem in `Local/MovingSupport` still needs
a localization result *before* its root-n expansion. In the negative
shape chart (a,alpha), normalize the endpoint truth to one and put
alpha=-1/xi>2, U(a)=mean_i (a-x_i)^(-1) over feasible fits.
The stationarity identity is U(a)=alpha_fit/((alpha_fit-1)*a).
The exact difference
U(a)-U(1)=-(a-1) mean_i [(a-x_i)(1-x_i)]^(-1)
reduces localization to controlling feasible competitors by truncated
inverse moments. The score covariance at normalized endpoint is
Iaa=alpha/(alpha-2), Ia,alpha=-1/(alpha-1), and
Ialpha,alpha=1/alpha². A joint curvature bound and the resulting
root-n localization/edge clearance (then replacement of the
mixed inverse moment by the true second inverse moment) are not yet
proved. At zero shape analogous feasible localization across the
seam is required; a fixed positive-shape family transfer alone cannot
prove it. Held sigma is a curved slice in the Lomax chart even for
positive shape, and its negative/zero-shape local theorem is also
outstanding. We do not count the joint or held-sigma row on partial
stratum evidence.

### NIG — uniform integrable block envelope established

New module: `NIGQuasiUnimodal`. Use the existing fitted NIG density
with alpha>|beta|, delta>0 and unrestricted mu. With
q=sqrt(delta²+y²) and E the existing exponent, define
S(y)=(1+(pi/2)*alpha*q)*q^(-4)*exp(-2E).
Bessel prefactor bounds imply
(delta²/pi²)*S/4 <= density² <= 2*(delta²/pi²)*S.
The surrogate derivative has sign
D(y)=2*beta*q²-2*alpha*y*q-3*y-y/(1+(pi/2)*alpha*q).
For beta>=0 this is nonnegative on y<=0, and D+3y is
nonincreasing on y>=0 (using q+y²/q>=2y and beta<alpha).
Thus D crosses zero once, giving a surrogate mode; reflection handles
negative beta. Moving any point toward that mode on its own side
reduces the true density by at most a factor three. This is a
comparison theorem, not an assertion of exact NIG unimodality.

For any four observations separated by g>0, center at the surrogate
mode, scale by g, assign each observation to one of the finitely
many fixed grid vectors: outside [-1/2,1/2] use the same-side
signed radius (index+1)/10, inside use zero. At most one point is
inside; the reference vector is injective and each assigned point is
between the original and the mode. Compare each density with factor 3
and transfer scale with factor 1/g. The checkpoint's distinct-block
boundedness gives a finite upper bound over the finitely many
injective grid vectors. Hence

```lean
theorem uniform_block_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ (x : Fin 4 → ℝ) (g : ℝ), 0 < g →
      (∀ i j, i ≠ j → g ≤ |x i-x j|) →
      ∀ p ∈ feasible, joint x p ≤ C/g^4
```

Take g=exp(-sum of pair spikes), where spike(t)=max(0,-log(t))
(Real.log is log(abs(t)) on nonzero reals). The pair singularities
are integrable under any bounded probability density by translation
of the integrable Lebesgue spike, product Fubini, and the bounded
density height. Independence of each distinct pair on the finite
product measure gives integrability of the sum. The density has no
atoms, so four observations are injective almost surely.

The actual NIG truth law is newly normalized in
`observationLaw_probability` using the existing inverse-Gaussian
variance mixture, exact equality to the normal PDF conditional on
variance, and Tonelli. Its measurable density is positive and has
the existing finite height bound at each fixed feasible truth.
Consequently the envelope is unconditional over the whole fitted
domain and the actual NIG law:

```lean
theorem nig_integrable_block_envelope {truth : Param} (ht : truth ∈ feasible) :
    ∃ G : (Fin 4 → ℝ) → ℝ, Measurable G ∧
      Integrable G (Measure.pi fun _ : Fin 4 ↦ observationLaw truth) ∧
      ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw truth), ∀ p ∈ feasible,
        finLogLikelihood (fun y p ↦ log (observationDensity p y)) x p ≤ G x
```

**Remaining NIG gap.** The global integrable ceiling is now proved,
removing the previous obstacle to block dominated-convergence arguments.
It is not itself a strictly separating envelope per escape.
The existing distinct-block trace theorem extracts a subsequence on
a fixed competitive block, with either a normal, bounded-shape
(including Cauchy/boundary-skew) or oriented inverse-Gaussian density
limit. Both contact regimes are impossible on four distinct points.
The trace's choice of subsequence uses the block; it does not supply
a common compactification and uniform neighborhood envelopes for all
random blocks. One possible compactification is a countable product
of extended parameter coordinates and rational-point density values:
continuity of each nonzero law face would identify any competing
subsequence limit by its rational values. The missing proof is
upper-semicontinuity/separation of the block likelihood on this
compactification, including zero-density traces, plus normalization
and strict expected-log gaps against each law face and interior
identifiability. This is a remaining formal obligation, not a
counterexample to consistency. Truth-log integrability, local
Bessel derivative bounds, information identity and score rank in
(alpha,beta,delta,mu) also remain to be assembled. No Gaussian or
held-slice theorem for NIG is asserted.

### Incremental coverage ledger

| family | regime | point | status this continuation |
| --- | --- | --- | --- |
| gengamma | all free | interior | closed |
| gengamma | Q | interior | closed |
| gengamma | Q+mu | interior | closed |
| gengamma | Q+sigma | interior | closed |
| gengamma | mu | interior | closed |
| gengamma | mu+sigma | interior | closed |
| gengamma | sigma | interior | closed |
| gpd | mu+xi | interior | closed (exact-AE endpoint route) |
| gpd | mu | interior | consistency + strictly positive-shape Gaussian limit |
| gpd | mu+sigma | interior | consistency only |
| nig | all free | interior | uniform integrable block envelope |
| nig | beta+mu | interior | envelope inherited, Gaussian limit open |
| nig | mu | interior | envelope inherited, Gaussian limit open |

Eight new closed rows, 42 cumulative with 34 checkpoint rows.
The fatigue unbounded-likelihood finding and bnbinom label-symmetry
finding from preceding checkpoints are unchanged. No coverage CSV edit.

### Checks (third continuation)

Direct Lean checks (wall seconds / peak RSS KiB; last successful
standalone checks, with dependencies built where necessary):

| module | seconds | peak RSS KiB |
| --- | ---: | ---: |
| GenGammaDefectBounds | 3.32 | 1,730,340 |
| GenGammaJets | 4.89 | 1,796,288 |
| GenGammaLocalBounds | 47.84 | 2,044,968 |
| GenGammaLimit | 6.32 | 2,022,476 |
| GPDHeldShapeRegular | 9.02 | 2,039,836 |
| GPDConfinement | 3.69 | 2,055,952 |
| GPDPositiveJoint | 4.23 | 1,773,268 |
| NIGQuasiUnimodal | 7.94 | 2,072,504 |

All eight new modules (3,162 lines, largest 681) were temporarily
imported by the aggregate. The prescribed single-threaded final build
passed:

```text
✔ [9410/9412] Built Asymptotics (1.2s)
Build completed successfully (9412 jobs).
elapsed 14.60 s; peak RSS 1857104 KiB
```

The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
There are no sorry, admit, axiom or native_decide occurrences in
the eight modules; no existing Lean file was changed. No commit,
board edit, or coverage CSV update was made.


## Fourth continuation (2026-12-05; recovered after workstation shutdown)

### GPD: all three threshold-held regular rows

The remaining joint and shape-only regular strata are now proved. The
fit domain includes both signs of shape, the exponential seam, and the
admissible boundary at shape −1. The maximizer condition is
`ProductFitsInProbability`: measurable exact global product maximizers
with probability tending to one. No claim here about arbitrary approximate
maximizers is made.

`GPDJointRegular.lean`:

```lean
theorem joint_regular_mle_limit {σ ξ : ℝ} (hs : 0<σ) (hξ : -1/2<ξ)
    (s : IIDSample P (fittedLaw (σ,ξ))) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    Consistent P m.estimate (σ,ξ) ∧
      Efficient P (fun n w ↦ Lomax.report (m.estimate n w)) (Lomax.report (σ,ξ))
        (reportedInformation σ ξ)
```

`GPDHeldPositive.lean` (the name also contains the seam and negative
dispatch, despite the positive case being the new local proof):

```lean
theorem held_scale_regular_mle_limit {σ ξ : ℝ} (hs : 0<σ) (hξ : -1/2<ξ)
    (s : IIDSample P (fittedLaw (σ,ξ))) (m : EstimatorSequence Ω ℝ)
    (hm : ProductFitsInProbability s (shapeOnlyDomain σ) (shapeOnlyPairEstimator σ m)) :
    Consistent P m.estimate ξ ∧ Efficient P (fun n w ↦ Held.scalar (m.estimate n w))
      (Held.scalar ξ) (heldPositiveInfo ξ)
```

The reported information, ordered (scale, shape), is

```text
[ 1/(σ²(1+2ξ))             1/(σ(1+ξ)(1+2ξ)) ]
[ 1/(σ(1+ξ)(1+2ξ))         2/((1+ξ)(1+2ξ))   ]
```

The shape-only information is its second diagonal entry. Consistency
is inherited from the previous GPD full-domain confinement theorem
(and its slice restriction): no additional escape or compactness
hypotheses are imposed. The positive joint route is the previous
Lomax transfer.

* Negative shape (`GPDLogMajorant.lean`): normalize the true upper
  endpoint to 1 and use endpoint/shape chart (a, α), α = −1/ξ > 2.
  For observation x<1 set h=(1−x)/2. Replace log(a−x) by the exact
  logarithm above h and its quadratic Taylor continuation below h.
  The continuation is a smooth upper bound on the feasible log,
  with continuous second derivative bounded by h⁻². The resulting
  likelihood majorant is log α−α log a+(α−1) upperLogGap(h,a−x).
  On a∈[1/2,3/2], 1≤α≤B, the directional Hessian envelope is
  (8+4B)+(24+4B)(1−x)⁻². Integrability is exactly the power-beta
  inverse-moment condition α>2. The score covariance and negative
  mean Hessian in this chart are
  [[α/(α−2), −1/(α−1)], [−1/(α−1), α⁻²]].
  Rank follows from the nonconstant independent inverse-distance
  and log-distance score terms. The local ULLN and quadratic
  expansion are applied to the majorant; the oracle lies in the
  region of exact agreement with probability tending to one,
  using the regular feasibility/clearance theorem. The actual
  product maximizer can be compared to the oracle without
  assuming its root-n rate. Reparametrization gives the matrix
  above in physical reported coordinates.
* Exponential seam (`GPDSeamMajorant.lean`): use the polynomial
  P(z)=1−z/2+z²/3−z³/4. The remainder log(1+z)−zP(z) has
  derivative z⁴/(1+z), so after dividing by z the remainder is
  nonnegative for all feasible z, including negative z. The
  smooth upper likelihood is −log σ−(1+ξ)(x/σ)P(ξ x/σ).
  Near zero the loss of agreement is bounded by a constant times
  |ξ|⁴(x/σ)⁵. The Hessian envelope is a compact-coefficient
  polynomial in x of degree at most four; exponential moments
  give integrability. The scores are x/σ²−1/σ and
  (x/σ)²/2−x/σ; polynomial independence proves full rank.
  The covariance and negative expected Hessian agree, with
  entries σ⁻², σ⁻¹, 2. Oracle clearance and the empirical fifth
  moment make the total comparison remainder vanish in probability.
* Held scale (`GPDHeldScale.lean`, `GPDHeldPositive.lean`):
  the generic affine majorant slice theorem matches the free
  score and Hessian by restriction. At the seam use the shape
  coordinate line; at the negative truth use the normalized
  endpoint/shape line (a,α')=(α'/α,α'), and transform back by
  the reciprocal scalar map. At positive truth the direct
  one-dimensional local likelihood uses the log and bounded
  ratio moments of Lomax; the Hessian envelope is a constant
  plus a constant multiple of log(1+ξ positiveObs(x)/σ).
  The expected Hessian is −2/((1+ξ)(1+2ξ)); score moments are
  obtained by projecting the Lomax score along the tangent
  (−1/ξ², 1/σ). The full shape-domain consistency argument
  allows crossing the seam in every case. The previously
  closed held-shape row remains unchanged.

### NIG: compactification progress; full Gaussian theorem still open

`NIGContinuousTrace.lean` eliminates the atomic half/third-mass
traces on four distinct observations, proves continuity of the
three remaining trace densities (normal, bounded closed cone,
and shifted/reflected inverse Gaussian, including its zero
endpoint), and establishes Fatou subprobability for pointwise
limits. In particular:

```lean
theorem common_trace_block_upper {u : ℕ→Param} (hu : ∀ᶠ n in atTop,u n∈feasible)
    (hescape : escaping u) {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ y,0≤f y)
    (hRat : ∀ r : ℚ,Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (f r)))
    (x : Fin 4→ℝ) (hx : Function.Injective x) (ε : ℝ) (he : 0<ε) :
    ∀ᶠ n in atTop, joint x (u n)≤(∏ i,f (x i))+ε
```

The essential new uniformity is that a subsequence extracted for a
different block cannot have a different continuous density trace:
it must agree on the rationals. Also proved: a fixed interior
truth has a two-sided exponential density bound, every absolute
integer moment, and integrable log density.

`NIGTraceCompactification.lean` promotes this sequential result
to open neighborhoods in a common countable-product compactification
(four extended-real parameter coordinates and extended-real density
values on the rational observations):

```lean
theorem boundary_dichotomy {z : TraceSpace}
    (hz : ¬ ∃ p ∈ feasible, parameterTrace p=z.1) :
    (∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
      ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
        ∀ p∈feasible, traceEmbed p∈U → joint x p≤ε) ∨
    (∃ f : ℝ→ℝ, Continuous f ∧ (∀ y,0≤f y) ∧
      (∫⁻ y,ENNReal.ofReal (f y))≤1 ∧
      ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
        ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
          ∀ p∈feasible, traceEmbed p∈U → joint x p≤(∏ i,f (x i))+ε)
```

Thus blockwise positive escape sequences have been unified, and the
upper neighborhood inequality is no longer conditioned on a
block-specific convergent subsequence. This is not yet uniform
*strict expected separation*. Remaining proof obligations:
retain the identity of the three continuous faces in the
compactification argument; distinguish each from every interior
NIG truth (normal versus exponential tail, closed cone versus
interior exponential tail, IG versus two-sided positive support);
construct measurable truncated neighborhood log suprema dominated
by the earlier integrable block envelope and obtain strict expected
gaps, then the finite-cover compact Wald conclusion. Even after
that, the local Bessel-ratio derivative/Hessian envelope, expected
Hessian identity and full-rank score proof in reported coordinates
remain open. No unconditional NIG consistency or Gaussian limit
is claimed. The held rows cannot be closed using the generic slice
theorem until these obligations are met. These are unfinished
formal analytic steps, not a counterexample to regular NIG inference.

### Coverage ledger (fourth continuation)

| family | regime | point | status |
| --- | --- | --- | --- |
| gpd | mu | interior (regular stratum) | closed |
| gpd | mu+sigma | interior (regular stratum) | closed |
| gpd | mu+xi | interior (regular stratum) | previously closed |
| nig | all free | interior | open; common trace compactification and block envelope |
| nig | beta+mu | interior | open; full-domain local and Wald steps missing |
| nig | mu | interior | open; same |

Two newly closed rows, 44 cumulative. Earlier fatigue and bnbinom
obstructions remain unchanged. No coverage CSV edits.

### Checks (fourth continuation)

Standalone checks, wall seconds / peak RSS KiB:

| module | seconds | peak RSS KiB |
| --- | ---: | ---: |
| GPDLogMajorant | 33.37 | 2,218,728 |
| GPDSeamMajorant | 32.03 | 1,993,308 |
| GPDJointRegular | 4.59 | 1,697,860 |
| GPDHeldScale | 42.41 | 2,079,528 |
| GPDHeldPositive | 5.33 | 2,096,156 |
| NIGContinuousTrace | 5.17 | 1,964,672 |
| NIGTraceCompactification | 2.20 | 1,674,624 |

Final aggregate check, with all seven new modules temporarily imported:

```text
✔ [9500/9502] Built Asymptotics (1.3s)
Build completed successfully (9502 jobs).
elapsed 12.73 s; peak RSS 1860860 KiB
```

The temporary imports were removed and the root file compared
byte-for-byte with its original copy; `git diff --exit-code
dev/lean/Asymptotics.lean` passed. No prohibited proof placeholders
in the new modules; no commit, board edit or coverage CSV edit.

## Fifth continuation (2026-12-05): NIG completed

All three remaining NIG regular rows are now closed, with no conditional
family-specific proof obligations. This completes the requested regular
NIG scope. The parameter order is precisely the dossier's
(alpha, beta, delta, mu); the full feasible domain is
delta > 0 and |beta| < alpha. The model law is the normalized
density already proved in the previous checkpoint, not an asymptotic
surrogate or a modified fit domain.

### Full theorem and held rows

The following statements are from `Asymptotics/Families/NIGRegular.lean`,
namespace `Asymptotics.NIGDistinctEscape`.

```lean
theorem mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity regularDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem beta_mu_held_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates alphaDelta) p
        (Held.freeTruth alphaDelta p) z))
      (Held.point (Held.includeCoordinates alphaDelta) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth alphaDelta p)).domain m) :
    Consistent P m.estimate (Held.freeTruth alphaDelta p) ∧
      Efficient P m.estimate (Held.freeTruth alphaDelta p)
        ((information p).submatrix alphaDelta alphaDelta)

theorem mu_held_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates alphaBetaDelta) p
        (Held.freeTruth alphaBetaDelta p) z))
      (Held.point (Held.includeCoordinates alphaBetaDelta) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth alphaBetaDelta p)).domain m) :
    Consistent P m.estimate (Held.freeTruth alphaBetaDelta p) ∧
      Efficient P m.estimate (Held.freeTruth alphaBetaDelta p)
        ((information p).submatrix alphaBetaDelta alphaBetaDelta)
```

Here `V = EuclideanSpace ℝ (Fin 4)`.
`alphaDelta` embeds indices (0,2), and `alphaBetaDelta` embeds
indices (0,1,2). The generic `held_mle_limit` holds for any
injective coordinate selection. `Efficient` asserts positive definite
information and the root-n limit with inverse-information covariance.

The exact-maximizer results are also strengthened to actual
near-maximizer theorems in `NIGNear.lean`:

```lean
theorem near_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : NearLocal.NearMaximizes sample logDensity regularDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem held_near_mle_limit {k : ℕ} {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : NearLocal.NearMaximizes sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

The named specializations are `beta_mu_held_near_mle_limit` and
`mu_held_near_mle_limit`. The near-maximizer assumption is
feasibility and total log-likelihood loss o_P(1) in the fixed
positive tolerance-event sense. It is not merely consistency
of the objective per observation.

### Uniform strict separation, confinement, and compact Wald

`NIGFaceSeparation.lean` finishes the fourth continuation's
compactification. The following reductions are unconditional.

* A competitive escaping sequence on a distinct four-observation block
  has a continuous trace which is different from the interior truth:
  `separated_law_trace`. The normal face has a strictly negative
  quadratic log-tail rate, whereas the NIG truth has finite linear
  log-tail rate. A positive-shape closed-cone face has |beta|=alpha,
  contradicting the interior truth's two strictly positive linear
  tail rates. This reuses the tail identity of
  `UnivariateML.Family.NIG3Identification`. The zero-shape closed
  cone is Cauchy, with zero linear log-tail rate; it too is distinct.
  The translated/reflected inverse-Gaussian face vanishes at its
  endpoint, while every interior truth is strictly positive there.
  The half/third-mass traces are impossible for four distinct
  observations by the existing multiplicity argument.
* Every compactified point other than the embedded truth has a
  continuous different subprobability upper trace
  (`competitor_upper_trace`). The inaccessible/vanishing case is
  represented by the zero function. At finite feasible coordinates,
  continuity gives the actual density and the existing two-tail/center
  identification theorem excludes equality with the truth. At
  escaping coordinates, the rational trace uniqueness from the
  preceding checkpoint supplies pointwise neighborhood upper control
  simultaneously in the same compactification.
* Strict expected separation holds even if the trace density f has
  zeros or missing mass. For true density d, put r = sqrt(f/d).
  The integral of d(r−1)^2 is strictly positive by continuity,
  nonnegativity and f ≠ d; mass(f) ≤ 1 and mass(d)=1 give
  E_d r < 1. Thus the integrable function
  g = log d + 2r − 2 satisfies f ≤ exp(g) everywhere and
  E_d g < E_d log d. This is a Hellinger/Gibbs upper-bound argument,
  avoiding taking a finite real logarithm of zero
  (`subprobability_log_floor`).
* Sum g over the four positions. The product-trace upper bound gives
  the required pointwise upper limit for the block log likelihood
  (using an exponential tolerance); its expectation is four times
  the strict scalar gap. The previous checkpoint's
  `nig_integrable_block_envelope` dominates the neighborhood log
  suprema. The generic `exists_integrable_neighborhood_envelope`
  supplies a measurable integrable strict-gap envelope using the
  floor and shrinking neighborhoods. Distinctness of the random
  four-block is proved almost surely.
* The full `nig_blockWald` and `nig_consistent` theorems follow.
  The complement of a truth neighborhood in the compact product
  of extended-real parameter and rational-density coordinates has
  a finite subcover. Applying `excludes_of_block_envelope_block_truth`
  and `excludes_finite` gives uniform strict mean-likelihood
  separation away from every truth ball. The same construction is
  transferred to the reported Euclidean coordinates in
  `NIGRegular.lean`.

The reported-coordinate confinement theorem is:

```lean
theorem excludes_away {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) {q | q∈regularDomain ∧ ε≤dist q p} δ
```

In particular this is full-domain exclusion, not a restriction
to an arbitrary compact parameter box. The held theorem uses
the generic isometric affine slice result with K equal to the
whole domain and this uniform exclusion for its separation
condition. Near-fit consistency uses the same margin and only
requires the normalized gap to be at most 1/n with probability
tending to one.

### Local proof and information

`NIGBesselLocal.lean` differentiates the existing Laplace
representation S(z)=z exp(z) K1(z):

```text
S(z) = integral_{u>0} exp(-u) sqrt(u(u+2z)) du
S'(z) = integral_{u>0} exp(-u) u/sqrt(u(u+2z)) du
S''(z) = -integral_{u>0} exp(-u) u²/(sqrt(u(u+2z)))³ du
```

The second differentiation is justified on a neighborhood
bounded away from zero by a multiple of exp(-u).
For z>0, S≥1, 0<S'/S≤1/(2z), and |S''|≤1/(2z).
Consequently for R=S'/S,

```text
R' = S''/S - R²,   |R'| ≤ 1/(2z) + (1/(2z))².
```

`NIGScore.lean` proves the exact log derivative in reported
coordinates. Let y=x−mu, Q=sqrt(delta²+y²),
G=sqrt(alpha²−beta²), and K=alpha*(R(alpha Q)−1)−2/Q.
The score is

```text
s_alpha = Q*(R(alpha Q)−1) + delta*alpha/G
s_beta  = y − delta*beta/G
s_delta = 1/delta + (delta/Q)*K + G
s_mu    = −(y/Q)*K − beta.
```

The joint log density is C² on the feasible chart, by reuse of the
existence library's analytic log-kernel lemma. The Hessian is the
actual derivative of the reported score (joint derivative
restricted to the parameter directions). A first-order jet bound
on each score coordinate proves that on every compact subset of
the feasible chart, both score and Hessian norms are bounded by
C(1+|x|)^N for finite C and natural N. This combines compact
coefficient bounds with Q≥delta, |y|≤Q≤delta+|y|, the norm bound
on its derivative, and the Bessel ratio and derivative bounds
above. No third derivative or numerical Bessel approximation is
used. The previous checkpoint's exponential truth bound implies
integrability of all the required powers.

For differentiation of the normalizer, `NIGRegular.lean` supplies
a common dominating reference density for each small parameter
ball. A compact feasible set has uniformly positive
c=min(alpha−|beta|) and a uniform density upper bound
C exp(−c|x|). The reference is NIG(c/2,0,1,0); its density is
bounded below by exp(−c|x|/2)/(pi(1+x²)). Their ratio is uniformly
bounded since (1+x²) exp(−c|x|/2) is bounded. The
`LocalDensity.RegularDensity` structure is therefore fully
instantiated: dominated differentiation of the normalization
gives the centered score and negative expected Hessian equal
to the score covariance.

Rank is proved without a determinant. Suppose a linear
combination of the four scores is constant. The odd difference
about mu, at mu±t, gives v_beta = (K/Q)v_mu. As t→infinity,
Q→infinity and K→−alpha, hence v_beta=0. The strict bound K<0
then gives v_mu=0. Divide the remaining even identity by Q and
take the right-tail limit: R(alpha Q)→0, so v_alpha=0.
The delta score tends to 1/delta+G but differs from this at
the center because K<0 and delta/Q>0. Hence v_delta=0.
This proves score independence modulo constants
(`reportedScore_independent`).

The information matrix is the actual reported-coordinate
covariance I_ij=Cov_p(s_i(X),s_j(X)). It is positive definite
by the preceding argument; `scoreMoments` and `mean_hessian`
are unconditional. The local likelihood theorem applies the
inverse-information score CLT and uniform Hessian LLN to
consistent maximizers. The near-fit route uses the same
Hessian LLN and `NearLocal.efficient_near`, with normalized
fitted score o_P(1) from total likelihood loss o_P(1).
Information for held rows is the corresponding principal
submatrix, not a submatrix of the inverse. No closed form
for the Bessel covariance integrals or numerical covariance
implementation is asserted.

### Coverage ledger (fifth continuation)

| family | regime | point | status |
| --- | --- | --- | --- |
| nig | all free | interior | closed (exact and near) |
| nig | beta+mu | interior | closed (exact and near) |
| nig | mu | interior | closed (exact and near) |

Three new closed rows, **47 cumulative** on TASK-665.
The preceding fatigue and bnbinom obstruction findings remain
unchanged. No change to the coverage CSV, existence library,
or existing Lean modules.

### Checks (fifth continuation)

Standalone checks, wall seconds / peak RSS KiB (last successful):

| module | seconds | peak RSS KiB |
| --- | ---: | ---: |
| NIGFaceSeparation | 5.00 | 1,994,924 |
| NIGBesselLocal | 4.45 | 1,953,948 |
| NIGScore | 5.94 | 1,838,316 |
| NIGRegular | 4.59 | 2,023,244 |
| NIGNear | 3.36 | 1,702,852 |

Final aggregate check with all five new modules temporarily imported:

```text
✔ [9710/9712] Built Asymptotics (1.6s)
Build completed successfully (9712 jobs).
elapsed 10.82 s; peak RSS 1549976 KiB
```

All temporary imports removed. The aggregate source was compared
byte-for-byte with its original and `git diff --exit-code
dev/lean/Asymptotics.lean` passed. All checks used the prescribed
CPU wrapper, nice value and LEAN_NUM_THREADS=1, with one Lean
process at a time. No prohibited proof placeholders in the new
modules. No commit or board edit.

A transitive proof-axiom audit (temporary `#print axioms` file,
9.25 s / 3,993,600 KiB) checked all six exact/near limit
specializations and `excludes_away`. Every declaration depends
only on `propext`, `Classical.choice` and `Quot.sound`; none
depends on `sorryAx`. The aggregate emitted pre-existing
placeholder warnings in unrelated RelativeScoreLLN and
TwoPieceStudent modules; those are not dependencies of the
new NIG theorem proofs and were not edited.
