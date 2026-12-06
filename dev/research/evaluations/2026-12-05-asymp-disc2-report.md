# TASK-683 — discrete large-population faces and leftover boundary layers

2026-12-05 · `codex/asymp-disc2` · working-copy report (no commit)

## Outcome

This pass gives full limit results for the four held beta-binomial binary
strata and the two hypergeometric binomial-face rows. **It does not close the
whole card.** The remaining ten requested face/singularity rows have
specific partial results and missing proof obligations below. Two retain the
previously established rate grade. Eight further rows remain open. No coverage
CSV or dossier edits were made; the corrections to the prediction are given
here for the coordinator.

The all-free hypergeometric result is on the **actual weak closure**, not
on an assumed fixed-design model. The proof recovers the smaller margin,
not a labelled draw count. At a held marked count, the binomial proportion
is the draw fraction. At binary beta-binomial truth the free shape is
identifiable when the other shape is held; the earlier generic shape-alias
wording is incorrect for these four holds.

New modules (all under `dev/lean/Asymptotics/Families/`):

| Module | Established contribution |
|---|---|
| Disc2BBinomBinary | Bernoulli saturation, both held-slice covers, exact size recovery, scalar CLT and delta transfer to actual free shape |
| Disc2HyperMargins | exact unordered margin recovery for competitive finite urns; swap of held models |
| Disc2HyperClosure | wrong-margin exclusion in weak closure, actual fixed-margin closure, full all-free irrational/rational projection limits, binary limit and marked-hold transfer |
| Disc2TrGammaWidth | exact width contrast, drift, scalar and joint finite-width Laplace transforms |
| Disc2WidthPaths | deterministic Lipschitz majorant, compact-window process tightness, uniform normalizer drift, exact width maximization |
| Disc2WidthUnique | a.e. uniqueness on a compact width window conditional on the tail shot-noise and a continuous first-arrival coordinate |
| Disc2BNBinomSquared | Euler-product identity for the squared-label gamma normalizer; one-coordinate differentiability through the seam; fourth-root transfer |
| Disc2PoissonScores | first-ratio coordinate score centering/rank information; exact second-order discrepancy for both reciprocal-margin models |
| Disc2NegHyperShift | uniform leakage from wrong stopping count; normalized completion and exact wrong-count exclusion under shifted NB truth |
| Disc2NegHyperChart | exact inverse-total-population chart from adjacent ratios and recovered-chart consistency at NB truth |
| Disc2BBinomPoissonExpansion | deterministic effective log-ratio expansion, uniform geometric actual finite-cell tail bound |
| Disc2BurrParetoWidth | deterministic two-statistic width exclusion in the Pareto collar; softplus shot-noise Laplace transform |

The family-specific theorem statements at the end are copied from the Lean
sources, without proof bodies. All reported proofs have standard Lean
foundational axioms only (`propext`, `Classical.choice`, `Quot.sound`).
No conditional local limit theorem is graded as a completed optimizer
theorem.

## 1. Beta-binomial size one — four held rows

Write $a=\alpha>0,b=\beta>0,p=a/(a+b)$. The size-one law is exactly
Bernoulli($p$). The two positive held-shape slices cover every interior
Bernoulli probability: with $a$ held, $b=a(1-p)/p$; with $b$ held,
$a=bp/(1-p)$.

The probability that both cells are occupied tends to one. On this event
the saturated binary empirical law is strictly better than any law with
leakage outside $\{0,1\}$; every finite beta-binomial of size greater than
one has positive mass at two, and size zero gives zero likelihood.
Consequently the free integer size is **exactly one** with probability
tending to one, even when the optimizer considers arbitrary additional
closure laws. The shape limit theorems apply to every positive finite
coefficient estimator sequence maximizing with probability tending to one;
the family of competing laws need only include the held-shape binary
slice (proved surjective). A fixed-size fit is the special case of a
constant size sequence.

Local route: exact saturation and Bernoulli CLT followed by the generic
delta method; no simultaneous two-shape Fisher inverse is used. In the
probability coordinate the information is $1/[p(1-p)]$. With alpha
held the free beta variance per root-$n$ limit is
$a^2(1-p)/p^3$; with beta held the free alpha variance is
$b^2p/(1-p)^3$. Equivalently both are inverse scalar information
in the reported shape coordinate. Both variances are strictly positive.
The formal theorem reports a linear image of the scalar Gaussian rather
than algebraically rescaling the Gaussian measure. No non-identifiability
correction is needed in these holds. For two free shapes the old
probability quotient result remains the right statement.

The escapes to atoms and larger designs cannot improve on the saturated
binary law. The proof explicitly needs positive shape estimates (a
standard finite parameter constraint), not a shape consistency assumption.
The four coverage rows are closed.

## 2. Hypergeometric binomial face — all free and marked count held

Let finite margins be $K,D$ and population $N$. The mass is invariant
under $K\leftrightarrow D$. The target binomial size is $d>0$.
A labelled draw count is **not an identifiable estimand** in the full
model. The proper finite recovery is $min(K,D)=d$, with fraction
$max(K,D)/N$ and inverse population $1/N$. This is an exact
symmetry correction, not merely a choice of a starting point.

The prior finite-cell wrong-margin gap extends to the weak closure:
singleton real masses are continuous in the weak topology on discrete
laws, and the finite union of closed gap sets is closed. Uniform
finite-support likelihood separation then rules out the entire closure
of the wrong-margin set eventually almost surely. The weak closure of
the full urn model is covered by that closure and the correct
fixed-margin closure. Thus the argument includes competing Poisson and
other binomial escapes rather than assuming they have been discarded.
The correct fixed-margin closure is proved equal to the finite
fixed-margin plus binomial-face model of TASK-680. The forward inclusion
uses a bounded-population finite grid or a diverging population and a
compact fraction subsequence; the reverse inclusion uses the existing
`Discrete4Hyper.held_draw_reaches_binomial_face` rounding path and
weak convergence from the finite support integrals. The definition of
the model includes boundary binomial probabilities.

On the event of a competitive maximum and full occupancy the limiting
chart is actual (not invented by an arbitrary measurable choice). Its
three-cell recovery equals the corresponding finite unordered-margin
fraction and inverse-population labels. A measurable trim to the truth
on the failure event is permitted; `valid_in_probability` proves that
the trim changes the fitted law/chart only on a set of probability
tending to zero. Theorems require a Borel-measurable law selection in the
weak topology and maximization in probability in the full closure.
No assumption of consistency, correct smaller margin, or tightness is
added.

Local route: TASK-680's `RateupHyperMLE` mesh transfer, uniform LAN and
Gaussian score CLT. For $d\ge2$, in coordinates
$(p,\theta=1/N)$ the information is
$\operatorname{diag}(d/[p(1-p)],d(d-1)/2)$. For irrational $p$
the mesh limit is the half-plane with Gaussian projection
$(Z_p,\max(0,Z_\theta))$. For rational $p=r/q$ in lowest terms
it is the information projection on the closed integer-slope fan
`HyperRationalMesh.raySet q`, a.s. unique by the prior proof. The
result does not assert convergence of the probability of selecting the
infinite population label exactly (as opposed to the limiting atom on
the inverse-population coordinate). For $d=1$ the binary law saturates;
only the probability coordinate is estimable, with Bernoulli variance.

**Marked count held:** finite models are exactly equal after swapping
the fixed marked margin and draw margin. Their weak closures are also
equal to `RateupHyperMLE.model d`; the actual finite representation is
$(D/N,1/N)$, not $(K/N,1/N)$. Hence the same irrational and rational
limit theorems apply verbatim to the held-marked model after this exact
set and coordinate transfer, and the binary result is explicit. The
marked count held is the binomial size, so the original face prediction
is compatible after correcting the proportion. Both requested rows close.

## 3. Fixed-scale transformed and inverse transformed gamma

Write the logged distance from the held physical endpoint as $d_i>0$,
with exponential truth of rate $a>0$. Let $A=kb$ (bulk tail exponent),
width $w=n/b=nk/A$, and $\gamma$ be Euler's constant. Relative to
the sharp law at the same $A$, the contrast at width $w>0$ is exactly

\[
 n[-\log\Gamma$1+Aw/n$]-\sum_i e^{-nd_i/w}.
\]

Sharp width zero has contrast zero. Prior TASK-681 proved both the
physical width tightness $n/b=O_p(1)$ and the scalar bulk limit
$\sqrt n(\widehat A-a)\Rightarrow N(0,a^2)$. These transfer for
both signs of the data reflection. Bulk information is $1/a^2$;
there is no ordinary Fisher information for the width.

This pass proves uniform deterministic normalizer drift convergence over
bounded $A,w$ rectangles, including zero, and exact maximization of the
width contrast (including width zero) at the fitted bulk rate. The
finite-width exponential mark has derivative bounded by
$16e^{-z/(2R)}/\delta$ for $0\le w\le R,z\ge\delta>0$, with
right derivative zero at the sharp width. The actual finite-sample
contact paths on $[0,R]$ have tight laws in the uniform topology,
not only finite-dimensional transform estimates. In detail, the
minimum-edge failure is bounded by $a\delta$; the sum of the larger
width marks has mean at most $2aR$, variance at most $2aR$, and
tail probability at $L>2aR$ at most $2aR/(L-2aR)^2$. An anchored
Lipschitz ball is compact by Arzelà–Ascoli. The new joint Laplace
formula for every finite collection of widths and positive transform
arguments gives the shot-noise transform.

The candidate argmax law is that of the process
$\gamma a w-\sum_{j\ge1}e^{-T_j/w}$ for $T_j$ the arrival times
of a rate-$a$ Poisson process. At small width a strictly positive
value is available; the large-width mean loss is
$-(1-\gamma)aw$. A useful uniqueness step is proved independently:
condition on all interarrivals after the first; then the criterion has
form $c w-e^{-x/w}S(w)$. Its value envelope is monotone in the
first arrival $x$, hence differentiable Lebesgue-a.e. At positive
equal maxima $u,v$, equality of the envelope derivatives implies
$V(x)(u-v)=0$, so $u=v$. The theorem assumes a nonnegative bounded
tail shot-noise function on each compact window, and is a deterministic
a.e. uniqueness theorem, not yet the canonical PPP uniqueness theorem.

**Remaining proof obligation:** identify the tight path limits via
joint Laplace transforms with an actual Poisson arrival path (or use
finite Poisson grid counts plus uniform tail approximation), establish
the conditional tail path measurability and boundedness for the
independent first-arrival construction, then apply the compact-window
approximate argmax theorem with the random bulk rate replaced by $a$
using uniform drift and its consistency. The prior width bound handles
the outer windows. No global width distribution or joint bulk-width
independence theorem is claimed yet. Both physical rows retain rate.

## 4. Beta-negative-binomial singular diagonal and Poisson corner

### Size = beta

Write the labels $r,b$ (size, beta), $m=(r+b)/2$,
$t=((b-r)/2)^2\ge0$, and positive alpha $a$. On the ordered
positive labels the exact inverse is $r=m-\sqrt t,b=m+\sqrt t$,
$t<m^2$. The adjacent normalized ratio is the existing
`BNBinomSingularChart.step_squared_chart`:
$((m+j)^2-t)/(a+2m+j)$. Its three-direction rank was already
established in `BNBinomSingularRank.quotient_direction_injective`.
The new Euler-Gamma product calculation supplies a tractable
normalized zero-cell seam:
\[
 \log\Gamma$A-\sqrt t$+\log\Gamma$A+\sqrt t$-2\log\Gamma$A$
 =\sum_{j\ge0}-\log$1-t/(A+j)^2$,\quad A=a+m.
\]
The series is summable and differentiable for $|t|<A^2/2$, with
$t$-derivative $\sum_j[(A+j)^2-t]^{-1}$. This is an actual
extension to negative $t$, with derivative dominated by the
summable $2/(A+j)^2$; it is not a differentiation through the
square root at zero. The count-specific log likelihood increments in
this chart are smooth rational-log factors. The ordered-label
global consistency route already uses normalized mass recovery
(`BNBinomOrdered.excludes_away`, `consistent`); it includes diagonal
truth and excludes arbitrary finite escapes, as far as parameter
consistency of the ordered finite fit is concerned.

Candidate Fisher information is the covariance of the three regular
quotient score coordinates $(m,a,t)$, with $t$ score given by
the series above at $A=a+m$ minus
$\sum_{j<k}(m+j)^{-2}$. The alpha-held fit uses the two-coordinate
principal block $(m,t)$, not a singular two-label Hessian. The
$n^{1/4}$-rate magnitude limit is the square root of the nonnegative
root-$n$ $t$ limit; `fourth_root_transfer` proves precisely this
continuous mapping for any valid quotient limit. A signed un-ordered
label contrast cannot have a universal signed law without a label
selection.

**Remaining proof obligation:** prove the joint quotient C2 expansion
(including mixed $(m,a,t)$ derivatives of the series and a local
integrable Hessian envelope), differentiating normalized mass to get
the score mean and information identity on the feasible halfspace;
then use the quotient cone argmax and held slice transfer. No such
expansion or information identity was supplied as a premise to a
claimed final MLE limit. Both diagonal rows remain open.

### Positive Poisson corner

Here the zero-cell adjacent step $m=rb/(a+r+b)$, $u=1/r$,
$v=1/b$ is the first-ratio coordinate; it is not the finite
distribution mean. Ratios are
$m(1+ju)(1+jv)/(1+j m u v)$.
Leading dispersion $c=u+v\ge0$ has neither cancellation nor
separate leading label identification. The pre-existing
`PoissonCornerCellConsistency.bnbinom_finite_consistent` establishes
consistency at the corner for competitive finite fits. The new exact
algebraic discrepancy from $m(1+jc)$ is second order in $uv$;
the normalized centered score, if the differentiation of mass is
justified, has dispersion component
$D_m(k)=[k(k-1)-m^2]/2$. Its adjacent differences are $k$; the
centering and uniqueness modulo the normalization have been proved.
Using the established Poisson moments the candidate score covariance
in $(m,c)$ is
\[
 \begin{pmatrix}1/m&m\\m&m^3+m^2/2\end{pmatrix};
\]
the orthogonal mean displacement is $\delta m+m^2\delta c$.
In that chart the candidate nonnegative dispersion information is
$m^2/2$. The zero-mean subcase is an atom by the prior leakage
theory, not evidence for the positive Poisson limit.

**Remaining proof obligation:** normalized likelihood expansion with
a uniform count-tail majorant at the jointly diverging sizes,
root-$n$ localization of the combined coordinate, and cone limit;
the ratio rank alone does not justify any of these. This positive
Poisson row remains open.

## 5. Other large-population discrete faces

### Hypergeometric positive Poisson joint growth

With two growing margins $K,D$, set
$m=KD/(N-K-D+1)$, $u=1/K,v=1/D,c=u+v$. The sign in the
ratio is now negative:
$m(1-ju)(1-jv)/(1+j m u v)$. The joint-growth escape is exactly
the existing `Base7bHyper.joint_poisson_limit`; the prior
`PoissonCornerCellConsistency.hyper_chart_consistent` controls the
combined inverse margins from the first ratios. On compatible
support the step is at most $m$, giving a factorial-type tail
envelope (algebraic observation; no uniform normalized LAN proof).
The new `hyper_step_difference` records the exact second-order
discrepancy from $m(1-jc)$. Centered dispersion score is $-D_m$,
with candidate cross-information $-m$, variance $m^3+m^2/2$,
and orthogonal mean displacement $\delta m-m^2\delta c$. The
candidate cone points toward underdispersion, not overdispersion.
The individual inverse margins and their product are not all
identified on the first-order scale.

**Remaining proof obligation:** uniform normalization and
root-$n$ localization, finite-support log likelihood expansion at
the corner, and the actual integer mesh convergence (round both
margins and population simultaneously). It is not justified to reuse
the binomial single-margin fan for this two-margin corner. Open.

### Negative hypergeometric shifted NB

The observation is total draw count $R+Y$; $R=r\ge1$ is
the stopping count, $Y$ has NB($R,p$) at the face. It is not
the same as an unshifted NB with an unknown real location. A smaller
wrong finite stop count leaks into cell $R-1$ with
$Q(R)\le RQ(R-1)$, uniformly in both population margins; a larger
stop count has zero mass at $R$. At infinite-support truth finite
support likelihood separation cannot simply be invoked. The new
proof completes the shifted candidate by placing below-threshold
leakage into a fixed far offset cell with small true mass. The
completion dominates the old likelihood, is normalized, and has a
strict gap at either zero or that far cell. Generic infinite-count
product confinement then excludes every wrong finite stop-count
candidate against the shifted NB truth with probability tending to
one. The theorem is instantiated using the existing NB law and
proved integrable log-mass; no shifted-stop recovery hypothesis.

In the held correct-stop chart take $p=m/(m+n)$, $s=1/(m+n)$,
so the user's inverse-marked-population coordinate is $s/p$.
The first two combinatorially adjusted adjacent ratios are
$x=(1-p)/(1-Rs)$, $y=(1-p-s)/(1-(R+1)s)$. The new recovery is
$s=(y-x)/(y(R+1)-Rx-1)$, $p=1-x+Rx s$, continuous at the
NB ratios $(1-p,1-p)$. The actual finite identity is valid when
$m>R,n\ge2$; when $m=R$, the two ratios saturate at one,
which is not the interior NB ratio. The new recovered-chart
consistency theorem allows every normalized competitive count
law, including finitely supported candidates, and uses three
positive NB cells. In reported $(p,1/m)$ coordinates the existing
stopped-odds direction rank proves two independent derivatives.
The full score-covariance identity for this chart is not yet
formalized. Direct finite-factorial log expansion suggests
$I_{pp}=R/[p^2(1-p)]$, $I_{p,1/m}=R/p$, efficient transverse
information $R(R+1)/2$ (written calculation, not a Lean result).
Using inverse total population $s=p/m$ gives the same physical
mesh as fraction/inverse-population; a rational boundary fraction
can therefore require a fan rather than a smooth half-plane.

**Remaining proof obligation:** assemble the consistency of actual
labels from three-cell recovery (including low-population aliases and
other closure branches); prove normalized tail-controlled LAN and
root-$n$ rate, and compare the exact feasible mesh under held stopping
count. The wrong-stop result formally excludes finite wrong counts
but not every limiting wrong-count closure branch. Two rows remain
open, although the main discrete recovery obstruction for finite
fits is removed.

## 6. Written beta-binomial and Burr corners

### Beta-binomial Poisson growing size

Retain the prior effective chart $m,d,s$, with $s=u k\ge0$
(product of inverse lower beta shape and inverse integer size),
$d=u-k-(m+1)s$. The existing effective-ratio and positive-product
lattice recovery prove that the rate scale to investigate is root
$n$ for $d,s$, fourth-root for the cancelling inverse sizes.
The Poisson-Charlier first three score directions and moment
identities are in TASK-677; the covariance in coordinates
$(m,d,s)$ predicted by the normalized score is
$\operatorname{diag}(1/m,m^2/2,2m^3/3)$. The prior normalizer
obstruction is not silently assumed.

New deterministic log-step expansion uses
$X=(d+(m+1)s)j-sj^2$, $Y=m(d+(m+1)s)-ms(j+1)$ and the
exact rational ratio $m(1+X)/(1+Y)$.
On $|X|,|Y|\le1/2$ its centered second-order expansion has error
bounded by $2|X|^3+2|Y|^3$. In the original finite model,
the new whole-support tail bound gives adjacent mass ratio at
most $1/2$ past a fixed $J$ in a sufficiently small
positive reciprocal collar, and thus $q_{J+h}\le2^{-h}$
uniformly in the actual integer size. This addresses tail control
along cancelling paths, not only fixed counts, and provides a
mechanism for a growing truncation in the missing zero-cell
normalizer expansion.

**Remaining proof obligation:** turn deterministic step and tail
bounds into a normalized likelihood expansion uniformly to
$o(\|(m-m_0,d,s)\|^2)$, prove optimizer rate and handle the
boundary binomial/NB/Poisson axes. Then apply the actual mesh
transfer and LR. The prior written half-plane and chi-bar-square
claim stays open; no LR theorem claimed.

### Burr Pareto

The prior `BurrParetoEdge` exact transformed likelihood has bulk
tail exponent $A$, log endpoint $b$ and reciprocal power
$w$. Its excess over the sharp law of the same bulk exponent
and zero shifted endpoint is
(n A b-(1+A w)\sum_i\operatorname{softplus}((b-d_i)/w)).
Bulk rate information at the Pareto truth is $1/a^2$ in
log-tail exponent; endpoint and width are not finite-information
Gaussian directions.

New softplus inequality:
(e^{-z}\operatorname{softplus}(t)\le\operatorname{softplus}(t-z))
for $z\ge0$ follows from logarithm concavity. A two-statistic
deterministic exclusion applies when the near-edge count within
$2w$ exceeds (3nAw/2) and the contact sum
(\sum e^{-d_i/w}\ge\rho nAw) with
(0<\rho\le1, \rho(6+\operatorname{softplus}(-6))>6).
For a competitive fit, the count first gives $b/w\le6$;
the exponential contact bound and a strict positive softplus
excess then give a contradiction. This is a uniform deterministic
bound within the stated collar, not an unconditional probabilistic
localization bound. At fixed scaled endpoint/width the softplus
shot-noise Laplace limit is proved by the exponential tail envelope.

**Remaining proof obligation:** establish stochastic collar entry
and the two uniform lower contact bounds at arbitrary accuracy
(the previous 5/6 contact-sum bound is not enough for the new
deterministic criterion). Then global endpoint/width tightness,
joint Poisson edge and bulk-score convergence, uniform contrast
control across the sharp boundary, and argmax distribution.
The regular-family likelihood envelopes do not automatically
supply any of these mixed-rate steps. Open.

## Copied Lean statements

All statements below are copied with their original binder assumptions.
Ambient section variables are the same as in the corresponding file.
Namespaces, not just the short theorem names, identify the declarations.

### `Asymptotics.Disc2BBinomBinary`

```lean
theorem held_alpha_limit {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ b' (hb' : 0<b'), BetaBinomialAtoms.law 1 a b' ha hb'∈C)
    (N : ℕ→Ω→ℕ) (m : EstimatorSequence Ω ℝ)
    (hmpos : ∀ n w,0<m.estimate n w)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) a (m.estimate n w) ha (hmpos n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | N n w≠1}) atTop (𝓝 0) ∧
    Consistent P m.estimate b ∧
    TendstoInDistribution (rootNError m.estimate b) atTop
      (fun z : ℝ ↦ (-a/(a/(a+b))^2)*z) (fun _ ↦ P)
      (gaussianReal 0 ((a/(a+b))*(1-a/(a+b))).toNNReal)
```

```lean
theorem held_beta_limit {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ a' (ha' : 0<a'), BetaBinomialAtoms.law 1 a' b ha' hb∈C)
    (N : ℕ→Ω→ℕ) (m : EstimatorSequence Ω ℝ)
    (hmpos : ∀ n w,0<m.estimate n w)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) (m.estimate n w) b (hmpos n w) hb)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | N n w≠1}) atTop (𝓝 0) ∧
    Consistent P m.estimate a ∧
    TendstoInDistribution (rootNError m.estimate a) atTop
      (fun z : ℝ ↦ b/(1-a/(a+b))^2*z) (fun _ ↦ P)
      (gaussianReal 0 ((a/(a+b))*(1-a/(a+b))).toNNReal)
```

### `Asymptotics.Disc2HyperMargins`

```lean
theorem eventual_finite_reduction {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ)∈C) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ N (K D : Fin (N+1)),
      IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C (law N K D) →
      ∃ K' D' : Fin (N+1), D'.val=d ∧ K'.val=max K.val D.val ∧ law N K D=law N K' D'
```

### `Asymptotics.Disc2HyperClosure`

```lean
theorem allfree_closure_reduction {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ q∈closure urns,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
        (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ) ≤
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) q →
      q∈closure (held d)
```

```lean
theorem closure_held_eq_model {d : ℕ} (hd : 0<d) :
    closure (held d) = RateupHyperMLE.model d
```

```lean
theorem allfree_irrational_limit {d : ℕ} (hd : 2≤d) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (hirr : Irrational (p:ℝ))
    (s : IIDSample P (binomial d p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hf : ∀ n,Measurable (fit n))
    (hmem : ∀ n w,fit n w∈closure urns)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (trimmedChart d p (fit n w)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,max 0 z.2)) (fun _ ↦ P)
      ((gaussianReal 0 (1/RateupHyperLAN.infoP d p).toNNReal).prod
        (gaussianReal 0 (1/RateupHyperLAN.infoT d).toNNReal))
```

```lean
theorem allfree_rational_limit {d : ℕ} (hd : 2≤d) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (r q : ℕ) (hr : 0<r) (hrq : r<q)
    (hc : Nat.Coprime r q) (hpq : (p:ℝ)=(r:ℝ)/q)
    (s : IIDSample P (binomial d p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hf : ∀ n,Measurable (fit n))
    (hmem : ∀ n w,fit n w∈closure urns)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w)}) atTop (𝓝 0)) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ z,b z∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,
          RateupHyperProjection.loss (RateupHyperLAN.infoP d p) (RateupHyperLAN.infoT d) z (b z)≤
          RateupHyperProjection.loss (RateupHyperLAN.infoP d p) (RateupHyperLAN.infoT d) z h) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (trimmedChart d p (fit n w)))
        atTop b (fun _ ↦ P)
        ((gaussianReal 0 (1/RateupHyperLAN.infoP d p).toNNReal).prod
          (gaussianReal 0 (1/RateupHyperLAN.infoT d).toNNReal))
```

```lean
theorem held_marked_closure_eq {d : ℕ} (hd : 0<d) :
    closure (heldMarked d) = model d
```

```lean
theorem held_marked_represented {d N : ℕ} (hN : 0<N) (K D : Fin (N+1))
    (hd : K.val=d) :
    Represents d ((D.val:ℝ)/N,(N:ℝ)⁻¹) (law N K D)
```

```lean
theorem binary_limit (p : I) (s : IIDSample P (binomial 1 p))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : C=closure urns ∨ C=closure (held 1) ∨ C=closure (heldMarked 1))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (hf : ∀ n,Measurable (fit n))
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      C (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ (fit n w:Measure ℕ).real {1}) (p:ℝ) ∧
    TendstoInDistribution (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {1}) (p:ℝ))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal)
```

### `Asymptotics.Disc2TrGammaWidth`

```lean
theorem joint_shot_noise_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a)
    {J : Type*} [Fintype J] (w t : J→ℝ) (hw : ∀ j,0<w j) (ht : ∀ j,0≤t j)
    (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,∑ j,t j*exp (-((n:ℝ)*s.obs i ω)/w j))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator
        (fun z ↦ 1-exp (-(∑ j,t j*exp (-z/w j)))) z))))
```

### `Asymptotics.Disc2WidthPaths`

```lean
theorem sample_paths_tight {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) :
    IsTightMeasureSet (Set.range (fun n : ℕ ↦ P.map (samplePath R s n)))
```

```lean
theorem uniform_drift {B R : ℝ} (hB : 0<B) (hR : 0<R) :
    ∀ ε>0, ∀ᶠ n : ℕ in atTop, ∀ A∈Icc 0 B, ∀ w∈Icc 0 R,
      |(n:ℝ)*GammaPowerLayer.normalizer (A*w/n)-A*w*eulerMascheroniConstant|≤ε
```

```lean
theorem width_maximizes {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (hd : ∀ i,0<d i)
    {A k : ℝ} (hA : 0<A) (hk : 0<k)
    (hm : IsMaxOn (fun p ↦ ∑ i,TrGammaHeldLayerTight.criterion (d i) p)
      TrGammaHeldLayerTight.domain (A,k)) :
    IsMaxOn (widthCriterion d A) (Ici 0) ((n:ℝ)*k/A)
```

### `Asymptotics.Disc2WidthUnique`

```lean
theorem ae_unique {c R B : ℝ} (hc : 0<c) (hR : 0<R) (_hB : 0<B)
    {S : ℝ→ℝ} (hS : ∀ w∈Icc 0 R, 0≤S w ∧ S w≤B) :
    ∀ᵐ x : ℝ ∂volume, 0<x → ∀ u v : ℝ, u∈Icc 0 R → v∈Icc 0 R →
      IsMaxOn (contrast c S x) (Icc 0 R) u →
      IsMaxOn (contrast c S x) (Icc 0 R) v → u=v
```

### `Asymptotics.Disc2BNBinomSquared`

```lean
theorem pairNormalizer_eq {A t : ℝ} (hA : 0<A) (ht : 0≤t) (ht' : t∈collar A) :
    pairNormalizer A t=log (Gamma (A-sqrt t))+log (Gamma (A+sqrt t))-2*log (Gamma A)
```

```lean
theorem pairNormalizer_deriv {A t : ℝ} (hA : 0<A) (ht : t∈collar A) :
    HasDerivAt (pairNormalizer A) (∑' j : ℕ,1/((A+(j:ℝ))^2-t)) t
```

```lean
theorem fourth_root_transfer {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    (r b : ℕ→Ω→ℝ) (Z : Ω'→ℝ)
    (h : TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*((b n w-r n w)/2)^2)
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*|(b n w-r n w)/2|)
      atTop (sqrt ∘ Z) (fun _ ↦ P) Q
```

### `Asymptotics.Disc2PoissonScores`

```lean
theorem information_projection {m : ℝ} (hm : 0<m) (sign z c : ℝ) :
    Var[fun k : ℕ ↦ z*C1 m k/m+sign*c*dispersionScore m k;
      poissonMeasure (Real.toNNReal m)] =
      m⁻¹*(z+sign*m^2*c)^2+(m^2/2)*(sign*c)^2
```

```lean
theorem hyper_step_difference {m u v j : ℝ} (h : 1+j*m*u*v≠0) :
    m*(1-j*u)*(1-j*v)/(1+j*m*u*v)-m*(1-j*(u+v)) =
      m*u*v*(j^2-j*m*(1-j*(u+v)))/(1+j*m*u*v)
```

```lean
theorem bnbinom_step_difference {m u v j : ℝ} (h : 1+j*m*u*v≠0) :
    m*(1+j*u)*(1+j*v)/(1+j*m*u*v)-m*(1+j*(u+v)) =
      m*u*v*(j^2-j*m*(1+j*(u+v)))/(1+j*m*u*v)
```

### `Asymptotics.Disc2NegHyperShift`

```lean
theorem nb_wrong_stopping_excluded {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (R : ℕ) (hR : 0<R) (p : ℝ) (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law !₂[(R:ℝ),p])) :
    ∃ E : ℕ→Set Ω, Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) ∧
      ∀ l ω, ω∈E l → ∀ r m n (hr : 0<r) (hm : r≤m), r≠R →
      (∏ i∈Finset.range l,(law r m n hr hm:Measure ℕ).real {R+s.obs i ω}) <
        ∏ i∈Finset.range l,(NbinomRegular.law !₂[(R:ℝ),p]).real {s.obs i ω}
```

### `Asymptotics.Disc2NegHyperChart`

```lean
theorem actual_cell_recovery {r m n : ℕ} (hr : 0<r) (hm : r<m) (hn : 2≤n) :
    let M := UnivariateML.NegHypergeometric.mass r m n
    let z := oddsFromMass r (M 0,M 1,M 2)
    recover r z.1 z.2 = ((m:ℝ)/(m+n),((m:ℝ)+n)⁻¹)
```

```lean
theorem recovered_chart_consistent {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law !₂[(r:ℝ),p])) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w,(∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(NbinomRegular.law !₂[(r:ℝ),p]).real {s.obs i w}}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦
      let z := oddsFromMass r (fit n w 0,fit n w 1,fit n w 2)
      recover r z.1 z.2) (p,0)
```

### `Asymptotics.Disc2BBinomPoissonExpansion`

```lean
theorem ratio_log_expansion {m d s j : ℝ} (hm : 0<m)
    (hx : |X m d s j|≤1/2) (hy : |Y m d s j|≤1/2) :
    |log (chartRatio m d s j)-log m-
      (d*quadraticScoreDifference m j+s*cubicScoreDifference m j)
      +(X m d s j)^2/2-(Y m d s j)^2/2| ≤
      2*|X m d s j|^3+2*|Y m d s j|^3
```

```lean
theorem physical_tail {N J h : ℕ} {a b M : ℝ} (ha : 0<a) (hb : 0<b) (hN : 0<N)
    (hmM : (N:ℝ)*a/(a+b)≤M)
    (hsmall : ((N:ℝ)*a/(a+b))*(N:ℝ)⁻¹*(1+a⁻¹)≤1/2)
    (huM : 8*M*a⁻¹≤1) (hJM : 8*M≤(J:ℝ)+1) (hj : J+h≤N) :
    UnivariateML.Discrete4BBinom.mass N (J+h) a b≤(1/2:ℝ)^h
```

### `Asymptotics.Disc2BurrParetoWidth`

```lean
theorem width_excluded {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    (hd : ∀ i,0≤d i) {A w b ρ : ℝ} (hA : 0<A) (hw : 0<w)
    (hρ : 0<ρ) (hρ1 : ρ≤1) (hρgap : 6<ρ*(6+sp (-6)))
    (hcount : (3/2)*(n:ℝ)*A*w≤((Finset.univ.filter (fun i ↦ d i≤2*w)).card:ℝ))
    (hmark : ρ*(n:ℝ)*A*w≤∑ i, exp (-d i/w)) :
    (n:ℝ)*A*b-(1+A*w)*(∑ i,sp ((b-d i)/w))<0
```

```lean
theorem softplus_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a v t l : ℝ} (ha : 0<a) (hv : 0<v) (hl : 0≤l)
    (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,l*sp ((t-(n:ℝ)*s.obs i ω)/v))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator
        (fun z ↦ 1-exp (-(l*sp ((t-z)/v)))) z))))
```

## Verification and timings

All direct checks used the requested command, serially with one
blocking reservation at a time and Lean threads pinned to one:

```sh
/usr/bin/time -v timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>
```

Last successful direct checks (wall-clock seconds; peak RSS in KiB):

| Module | Seconds | Peak RSS | Exit |
|---|---:|---:|---:|
| Disc2BBinomBinary | 3.37 | 1890868 | 0 |
| Disc2BBinomPoissonExpansion | 3.18 | 2150520 | 0 |
| Disc2BNBinomSquared | 5.02 | 2138044 | 0 |
| Disc2BurrParetoWidth | 4.30 | 2130680 | 0 |
| Disc2HyperClosure | 3.17 | 2189748 | 0 |
| Disc2HyperMargins | 2.68 | 1804296 | 0 |
| Disc2NegHyperChart | 3.36 | 2166756 | 0 |
| Disc2NegHyperShift | 4.12 | 2170796 | 0 |
| Disc2PoissonScores | 2.88 | 2156180 | 0 |
| Disc2TrGammaWidth | 2.39 | 1860204 | 0 |
| Disc2WidthPaths | 3.93 | 2180728 | 0 |
| Disc2WidthUnique | 2.57 | 2105220 | 0 |

The initial aggregate check, necessary also to bring the prior
TASK-680 modules into this worktree's object-cache state, passed
11340 jobs in 304.98 s with peak RSS 1925732 KiB. The final command
with all twelve new modules temporarily imported was:

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed: 11360 jobs, exit code 0, linter warnings only.** Wall time
42.67 s, peak RSS 1814940 KiB. The umbrella file was restored
immediately after the build; `git diff --exit-code dev/lean/Asymptotics.lean`
passed. No Mathlib rebuild, non-Lean build, cache update, git write or
board edit was performed. All new files are below 1500 lines. Source
search and explicit `#print axioms` on the principal results found no
prohibited proof escapes in the final files.

## Coverage ledger

Point strings below are the literal coverage CSV points. Grade is for the
**whole requested row**, not for an isolated supporting lemma.

| Family | Regime | Point | Status | Theorem / precise remaining obligation |
|---|---|---|---|---|
| bbinom | alpha | size=1 (design stratum) | lean | Disc2BBinomBinary.held_alpha_limit (size recovers exactly, beta Gaussian) |
| bbinom | alpha+size | size=1 (design stratum) | lean | Disc2BBinomBinary.held_alpha_limit with constant size |
| bbinom | beta | size=1 (design stratum) | lean | Disc2BBinomBinary.held_beta_limit (size recovers exactly, alpha Gaussian) |
| bbinom | beta+size | size=1 (design stratum) | lean | Disc2BBinomBinary.held_beta_limit with constant size |
| hyper | all free | binomial large population face | lean | Disc2HyperClosure.allfree_irrational_limit, allfree_rational_limit, binary_limit; actual unordered labels |
| hyper | m | binomial large population face | lean | Disc2HyperClosure.held_marked_closure_eq, held_marked_represented + RateupHyperMLE.irrational_mle_limit, rational_mle_limit; binary_limit |
| trgamma | scale | fixed-endpoint power face [atlas limit 1] | rate | Disc2WidthPaths.sample_paths_tight, width_maximizes, uniform_drift; Disc2TrGammaWidth.joint_shot_noise_laplace; Disc2WidthUnique.ae_unique. Canonical path identification and argmax assembly open |
| invtrgamma | scale | fixed-endpoint Pareto face [atlas limit 1] | rate | Same width chart via TrGammaHeldLayerTight.physical_rate_and_bulk_limit (inverse=true); argmax law open |
| bnbinom | all free | size=beta | open | Disc2BNBinomSquared.pairNormalizer_deriv, fourth_root_transfer; joint quotient expansion and information identity open |
| bnbinom | alpha | size=beta | open | Same squared chart, held slice; joint normalized expansion open |
| bnbinom | all free | pois [atlas limit 2] | open | Disc2PoissonScores.bnbinom_step_difference, information_projection; normalized LAN and root-n cone localization open |
| hyper | all free | Poisson jointly growing designs | open | Disc2PoissonScores.hyper_step_difference, information_projection; normalized LAN and two-margin mesh open |
| nhyper | all free | shifted negative-binomial large population face | open | Disc2NegHyperShift.nb_wrong_stopping_excluded (finite wrong-count exclusion); Disc2NegHyperChart.recovered_chart_consistent; LAN, closure and mesh open |
| nhyper | r | shifted negative-binomial large population face | open | Disc2NegHyperChart.actual_cell_recovery, recovered_chart_consistent; LAN, root-n rate and mesh open |
| bbinom | all free | Poisson growing-size corner | open | Disc2BBinomPoissonExpansion.ratio_log_expansion, physical_tail; zero-cell normalization, global root-n localization and LR open |
| burr | all free | pareto [atlas limit 4] | open | Disc2BurrParetoWidth.width_excluded, softplus_laplace; stochastic collar localization and joint PPP/bulk argmax open |

**Totals: 6 lean; 2 rate; 0 incompatible; 8 open; 16 target rows.**
The worktree is build-green, but TASK-683 as a whole is not complete.

## Continuation (TASK-683, after fbab348d)

This continuation retains the six rows closed above and uses the merged
TASK-680 optimizer machinery. No coverage or board changes are made.

### Held-scale trgamma and invtrgamma: canonical width limit

**Both rows are now lean for the marginal width law.** Write $A=k b$
for the bulk shape/rate, $w=1/b$, and $a>0$ for the limiting exponential
rate on the log-distance axis (inverse transform for invtrgamma).
The canonical process on $u\geq0$ is
$$
  H_a(u)=a\gamma u-\sum_{j\geq0}\exp(-T_j/u), \qquad H_a(0)=0,
$$
where $T_j$ are the ordered arrivals of a rate-(a) Poisson process.
The extension to negative (u) is the strictly negative linear drift.
The width estimate $n/b$ converges to the unique global maximizer of
this process; $\sqrt n(kb-a)$ has the previously proved marginal
$N(0,a^2)$ law. This does not assert asymptotic independence of the
two coordinates.

- `Disc2WidthArgmax`: `uniform_replace`, `approximate_max`,
  `actual_window_error`, and `width_limit_of_paths`. The last invokes
  `RateupApproxArgmax.window_approx_argmax_limit`; the two process-law
  hypotheses are discharged below. The normalizer replacement is
  uniform on each bounded width window, and the stochastic proof
  uses actual global likelihood maximization and consistency of (A).
- `Disc2WidthPoisson`: strong law for the canonical exponential
  interarrivals, uniform-norm summability and measurability, and
  `canonical_unique`. On a compact width interval, split off the first
  exponential arrival from its independent tail. The tail has a bounded
  positive shot-noise factor by linear growth. The conditional uniqueness
  lemma from `Disc2WidthUnique` applies under the first exponential
  law using absolute continuity and Fubini.
- `Disc2WidthGrid`: `discrete_limit` proves weak convergence from
  pointwise normalized cell probabilities on countable discrete spaces;
  `grid_distribution` uses the existing
  `Twopiece2PoissonWindows.grid_counts` to obtain the full joint law of
  the finite grid counts.
- `Disc2WidthRounding`: right-endpoint rounding on (k^2) bins of
  width (1/k), exactly matched to the finite-grid process counts.
  The mark-location error is uniformly bounded by ((v-z)/z) for
  (0<z\leq v), and by the integrable tail envelope
  (\exp(-z/R)) on a width window ([0,R]). The rounded sample path
  error is uniformly bounded in (n) in L1 by the intensity (a)
  times the integral of the error kernel, which tends to zero.
  The rounded canonical paths converge a.s. by dominated summation.
  This proves `path_limit` in the full uniform topology, not merely
  a collection of Laplace transforms. `windowLaw_unique` and
  `windowLaw_limit` discharge the optimizer hypotheses. The
  `RateupGlobalWindows.global_argmax` theorem then supplies the
  global argmax from compatible window laws and actual width tightness;
  `nestedLaw_actual` identifies the projective law with the
  canonical exponential arrival space, and `actual_argmax_law`
  identifies the unique nonnegative maximizer on that space.

The final physical and canonical statements (module
`Asymptotics.Families.Disc2WidthRounding`) are:

```lean
theorem physical_global_limit {a s₀ : ℝ} (ha : 0<a) (hs : 0<s₀)
    (inverse : Bool) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (TrGammaHeldLayerTight.physicalLog inverse s₀)
      (TrGammaHeldLayerTight.physicalDomain s₀) m) :
    ∃ L : ProbabilityMeasure ℝ,WidthArgmaxLaw a ha L ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(m.estimate n ω 1)⁻¹) atTop id
        (fun _ ↦ P) (L : Measure ℝ) ∧
      TendstoInDistribution (rootNError (fun n ω ↦ m.estimate n ω 0*m.estimate n ω 1) a)
        atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)

theorem actual_argmax_law {a : ℝ} (ha : 0<a) {L : ProbabilityMeasure ℝ}
    (h : WidthArgmaxLaw a ha L) :
    ∃ A : (ℕ→ℝ)→ℝ,AEMeasurable A stdExpSpace ∧ stdExpSpace.map A=L ∧
      ∀ᵐ ω ∂stdExpSpace, Continuous (shotCriterion a ω) ∧
        IsMaxOn (shotCriterion a ω) (Ici 0) (A ω) ∧ 0≤A ω ∧
        ∀ x : ℝ,0≤x → IsMaxOn (shotCriterion a ω) (Ici 0) x → x=A ω
```

The escapes and bulk localization are those proved in
`TrGammaHeldLayerRate` and `TrGammaHeldLayerTight`: the sharp fixed
endpoint face is the only surviving one, and the strict finite-width
gain makes the finite fit relevant. The support-change criterion uses
the canonical endpoint point process, rather than an interior Gaussian
information matrix in the width coordinate. The bulk information is
$1/a^2$. No new proof hypotheses have been inserted for either width
limit. A joint Gaussian/Poisson independence theorem was not required
for this marginal width row and is not claimed.

### Stopped-urn nhyper: normalized Taylor, information, curvature, mesh

The finite-population model stops at the r-th marked ball, reporting the
number y of unmarked balls before the stop. Set p=m/(m+n) and t=1/(m+n).
The surviving face is NB(r,p), with the same shift as in the first pass.
Wrong stopping counts, finite-support collapse and escape toward a
degenerate cell law must be excluded before using the local chart.
The first-pass cell consistency and finite-count exclusion results
remain in force. The normalizing binomial coefficient is independent
of p,t and cancels exactly in the log contrast.

New unconditional analytic and probabilistic lemmas:
- `Disc2NegHyperExpansion.actual` identifies the normalized finite
  likelihood exactly. `jointTaylor` gives a two-sided cubic error
  bounded by a constant times (r+y+1)^4 times the cube of the direction
  norm. More importantly `jointUpper` proves a global one-sided
  expansion throughout the positive-support collar: the paired
  denominator/numerator remainders eventually have the favorable sign.
  The resulting envelope grows only linearly in the stopping length.
  `sample_rate_bound` converts sample curvature, score, sample mean,
  consistency and optimality into a deterministic root-n bound.
- `Disc2NegHyperMoments.factorial_moment` proves all NB factorial
  moments by a size-shift recursion, supplying finite polynomial
  envelopes; `orth_score_moments` verifies the normalized score
  covariance and zero mean (hence the existing Gaussian CLT route).
  In orthogonal coordinates (u+(1-p)v,v) the information is diagonal,
  r/(p²(1-p)), r(r+1)/(2p²). In physical chart (u,v) the cross
  information is r/p². The following exact identity is kernel checked:

```lean
theorem hessian_identity (r : ℕ) (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) (u v : ℝ) :
    (∫ y : ℕ,RateupHyperFaceScore.cellQuad (r+y) p r (u,v) ∂NbinomRegular.law (par r p)) =
      r/(p^2*(1-p))*(u+(1-p)*v)^2+r*(r+1)/(2*p^2)*v^2
```

- `Disc2NegHyperRate.curvature_event` establishes uniform stochastic
  coercivity, using only three scalar SLLNs and the quadratic identity:

```lean
theorem curvature_event {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) :
    ∃ ell : ℝ,0<ell ∧ ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ h : ℝ×ℝ,
        (n:ℝ)*ell*‖h‖^2≤∑ i : Fin n,cellQuad (r+s.obs i ω) p r h
```

- `Disc2NegHyperMesh.irrational_mesh` and `rational_mesh` reuse
  TASK-680's exact halfplane and rational fan recovery, with the
  additional marked and unmarked support-margin inequalities for every
  fixed failure cutoff L. The orthogonal information does not change
  the lattice itself: the mesh must be transported with the chart.

Both rows remain open. The actual root-n localization still needs to
assemble the deterministic bound with score tightness, the stopping
length SLLN and cell-based chart consistency; for all-free one must
also prove recovery of r uniformly over wrong stopping counts.
The two-sided sample LAN needs a growing cutoff for the observed max
and uniform root-n-window error via the fourth moment. The fixed-L
mesh theorem alone is not the moving-support mesh required by the
actual likelihood. A growing-cutoff transfer, uniqueness and the
actual stochastic argmax assembly remain. The score covariance and
curvature identity are not contingent on those claims.

### bnbinom: label-swap quotient

The existing ordered chart has size=m−sqrt(t), beta=m+sqrt(t),
alpha=a, where t is the squared difference from the discriminant.
The interior chart t>0 identifies unordered labels; the face t=0 is
a halfspace boundary of the quotient. The proposed n^(1/4) scaling
of the label difference is conditional on root-n localization in t.
The all-free escape exclusion and held-alpha slice must still be
established jointly. The new signed extension uses the exact
Euler-product normalizer at zero and finite cell-ratio sums for all k.

```lean
theorem actual {m a t : ℝ} (hm : 0<m) (ha : 0<a) (ht : 0≤t)
    (htm : t<m^2) (htc : t∈collar (a+m)) (k : ℕ) :
    logCell m a t k=BNBinomOrdered.logDensity k (m-sqrt t,a,m+sqrt t)

theorem second_deriv {A t : ℝ} (hA : 0<A) (ht : t∈collar A) :
    HasDerivAt (fun w ↦ ∑' j : ℕ,1/((A+(j:ℝ))^2-w))
      (∑' j : ℕ,1/((A+(j:ℝ))^2-t)^2) t
```

Both statements are from `Disc2BNBinomQuotient`. The second derivative
has a summable fourth-power envelope on the collar. This removes the
need to differentiate a square root at zero. Joint smoothness in
(m,a,t), a normalized square-integrable score and information identity
(including positive definiteness), log-likelihood escape control and
root-n cone argmax remain unproved, so both discriminant rows stay open.
No numerical information matrix is asserted.

### bnbinom and hyper: jointly growing Poisson corners

The first-pass effective cell-ratio calculations identify the
Poisson mean coordinate and one second-order dispersion coordinate.
The Poisson scores after projection give the mean and orthogonal
quadratic score; the existing `Disc2PoissonScores.information_projection`
identifies the information in those coordinates. New recovery
theorems show that positive dispersion directions really occur,
rather than merely satisfying a formal tangent inequality.

```lean
theorem bnbinom_recovery {m c : ℝ} (hm : 0<m) (hc : 0<c) (z : ℝ) :
    ∀ᶠ s : ℝ in atTop, ∃ r a b : ℝ, 0<r ∧ 0<a ∧ 0<b ∧
      s*(r*b/(a+r+b)-m)=z ∧ s*(r⁻¹+b⁻¹)=c

theorem hyper_recovery {m c : ℝ} (hm : 0<m) (hc : 0<c) (z : ℝ) :
    ∃ K N : ℝ→ℕ,
      (∀ᶠ s : ℝ in atTop, 0<K s ∧ K s+K s≤N s) ∧
      Tendsto (fun s : ℝ ↦ s*(2/(K s:ℝ))) atTop (𝓝 c) ∧
      Tendsto (fun s : ℝ ↦ s*((K s:ℝ)^2/((N s:ℝ)-2*K s+1)-m)) atTop (𝓝 z)
```

These are `Disc2PoissonMesh` results. For bnbinom the path has equal
size and beta; for hyper the integer draw and marked margins are
equal and population rounding perturbs the mean by o(1/s).
The boundary axis is the named Poisson closure. Neither path assumes
that a physical MLE follows equal margins. Competing finite or
one-margin escapes must be controlled via actual normalized cell
consistency, not just ratio slopes. Uniform normalized likelihood LAN
and root-n localization over *all* margin ratios still remain; the
recovery paths and score information cannot discharge those tasks.
Neither row is closed.

### bbinom Poisson growing-size corner

The effective chart includes both signed quadratic dispersion and the
nonnegative residual cubic coordinate, with cancellation of the two
inverse-size scales. The new exact finite partition identity removes
the previous missing zero-cell formula:

```lean
theorem normalized {N : ℕ} {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    let m := (N:ℝ)*a/(a+b)
    let q := effectiveChart m a⁻¹ (N:ℝ)⁻¹
    let W := weight q.1 q.2.1 q.2.2
    (∀ k≤N, UnivariateML.Discrete4BBinom.mass N k a b =
      UnivariateML.Discrete4BBinom.mass N 0 a b * W k) ∧
      UnivariateML.Discrete4BBinom.mass N 0 a b =
        (∑ k∈Finset.range (N+1), W k)⁻¹
```

`Disc2BBinomPartition.logWeight_expansion` sums the exact
adjacent-cell quadratic expansion with cubic remainder; its bounds
apply when both elementary increments are at most 1/2 in absolute
value. This is not yet a normalized LAN theorem: the finite partition
must be expanded uniformly with a summable tail bound even when the
effective quadratic coordinate cancels. Competing binomial and
negative-binomial escapes and the sample likelihood localization
must be controlled, and the actual cone argmax and LR require the
normalized information identity. These are the remaining obstacles
to the written row; the prior score/mesh information is unchanged.

### Burr Pareto corner

The sharp Pareto support face has a bulk tail exponent and endpoint,
and a transition width. Earlier fixed 5/6 contact bounds did not give
a collar inequality of arbitrary accuracy. The new geometric grid
argument gives an arbitrary positive constant b below the limiting
mean, with exceptional probability of order 1/M in a width collar:

```lean
theorem contact_uniform {a M b c q δ : ℝ} (ha : 0<a) (hM : 0<M)
    (hq : 1<q) (hb : 0<b) (hbc : b*q≤c) (hc : c<1-δ)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧
      PowerLayerWidthBounds.layerSum s n w ω<b*(n:ℝ)*a*w} ≤
      ENNReal.ofReal ((1/(1-δ-c)^2)/(a*M)*(1-q⁻¹)⁻¹)
```

`Disc2BurrCollar.count_uniform` gives the companion count bound
with limiting mean 2 on the width scale; both use the already
normalized exponential log-distance representation, pointwise
variance bounds and monotonicity. The joint location-width criterion
cannot be replaced by the fixed-endpoint trgamma criterion: the
endpoint moves with the sample extreme and changes the shot-noise
marks. Exclusion of other Burr escapes, actual stochastic collar entry,
joint optimizer tightness and the two-dimensional Poisson argmax
and bulk/PPP dependence remain unproved. This row stays open.

### Updated ledger

| family | regime | point (coverage CSV literal) | status | theorem / remaining claim |
|---|---|---|---|---|
| bbinom | alpha | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | alpha+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| hyper | all free | binomial large population face | lean | first-pass Disc2 hyper recovery and argmax |
| hyper | m | binomial large population face | lean | first-pass Disc2 hyper marked margin correction |
| trgamma | scale | fixed-endpoint power face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=false) |
| invtrgamma | scale | fixed-endpoint Pareto face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=true) |
| bnbinom | all free | size=beta | open | Disc2BNBinomQuotient.actual, second_deriv; joint LAN and information |
| bnbinom | alpha | size=beta | open | same signed quotient, held slice |
| bnbinom | all free | pois [atlas limit 2] | open | Disc2PoissonMesh.bnbinom_recovery; normalized LAN/localization |
| hyper | all free | Poisson jointly growing designs | open | Disc2PoissonMesh.hyper_recovery; normalized LAN/localization |
| nhyper | all free | shifted negative-binomial large population face | open | Disc2NegHyperRate.curvature_event; stopping count recovery, rate/LAN/argmax |
| nhyper | r | shifted negative-binomial large population face | open | Disc2NegHyperMoments.hessian_identity, Disc2NegHyperExpansion.sample_rate_bound, Disc2NegHyperMesh; rate/LAN/argmax |
| bbinom | all free | Poisson growing-size corner | open | Disc2BBinomPartition.normalized, logWeight_expansion; uniform partition expansion/localization |
| burr | all free | pareto [atlas limit 4] | open | Disc2BurrCollar.contact_uniform, count_uniform; global mixed-rate/joint argmax |

**Totals after continuation: 8 lean, 0 rate, 0 incompatible, 8 open.**
Two additional rows close; the other eight have additional verified
lemmas but must not be marked closed. This is not completion of TASK-683.

### Lean checks

Final successful standalone checks (wall seconds / peak RSS KiB):

| module | wall s | peak KiB |
|---|---:|---:|
| Disc2WidthArgmax | 4.31 | 2142568 |
| Disc2WidthPoisson | 3.47 | 2222284 |
| Disc2WidthGrid | 3.14 | 2130680 |
| Disc2WidthRounding | 4.73 | 2285924 |
| Disc2NegHyperMesh | 3.35 | 2137212 |
| Disc2NegHyperExpansion | 11.51 | 2327784 |
| Disc2NegHyperMoments | 7.53 | 2278560 |
| Disc2NegHyperRate | 4.10 | 2194508 |
| Disc2BNBinomQuotient | 3.51 | 2120812 |
| Disc2PoissonMesh | 3.92 | 2138076 |
| Disc2BBinomPartition | 3.09 | 2126760 |
| Disc2BurrCollar | 4.91 | 2165084 |

Final aggregate build, with all twelve new modules temporarily imported
before the umbrella's public section: **success, 11460 jobs**, exit
status 0, wall 12.64 s, peak RSS 1818776 KiB. The temporary imports
were removed and `git diff --exit-code dev/lean/Asymptotics.lean`
passed. Printed axioms for the new principal results are the standard
propext, Classical.choice and Quot.sound, with no sorryAx. No commits,
board changes, coverage edits, vendor edits, or existence-library
edits were made.


## Continuation 2 (TASK-683, after 57f5f309)

### Negative hypergeometric large-population face

The held stopping-count fit uses the actual finite urn offset model plus the
positive negative-binomial face. Cell separation excludes the degenerate
labels and confines the chart to the generating marked fraction and inverse
population zero. The sample rate argument uses the one-sided cubic bound,
curvature event and score tightness; a fourth-moment envelope controls the
sample maximum on the root-n window. The uniform Taylor expansion then
applies to all supported observations and all bounded mesh competitors.
Information in the sheared coordinates (u+(1-p)v,v), for
p=m/(m+n), t=1/(m+n), is diagonal with entries
r/(p²(1-p)) and r(r+1)/(2p²). Rational p gives the integer-ray fan
(the shear changes the ray index by an integer); irrational p gives the
half-plane projection. The mesh comparison uses actual finite/face
competitors, not a hypothesis of approximate optimality in the limiting cone.

For free r, the observed lower support endpoint and two adjacent cells
uniformly exclude incorrect stopping counts, including positive shifted
negative-binomial face competitors with smaller r. Trimming on the event
of exact recovery transfers the held-r result to reported total counts.
The results are for the specified finite urn and shifted NB model, not a
separate characterization of every possible weak limit.

Principal checked statements:

```lean
theorem irrational_mle_limit {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (hirr : Irrational p) (s : IIDSample P (NbinomRegular.law (par r p)))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω (ℝ×ℝ))
    (hz : ∀ n w,Represents r (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model r) (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError z.estimate (p,0)) atTop
      (fun g : ℝ×ℝ ↦ unshear p (g.1,max 0 g.2)) (fun _ ↦ P) (gaussian r p)
```

```lean
theorem rational_mle_limit {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) (hpq : p=(a:ℝ)/q)
    (s : IIDSample P (NbinomRegular.law (par r p)))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω (ℝ×ℝ))
    (hz : ∀ n w,Represents r (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model r) (fit n w)}) atTop (𝓝 0)) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ g,b g∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,chartLoss r p g (b g)≤chartLoss r p g h) ∧
      TendstoInDistribution (rootNError z.estimate (p,0)) atTop b (fun _ ↦ P) (gaussian r p)
```

```lean
theorem count_recovery {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : ℕ→Ω→ℕ) (z : ℕ→Ω→ℝ×ℝ) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r n w) (hz : ∀ n w,Represents (r n w) (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel (shifted (r n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | r n w≠R}) atTop (𝓝 0)
```

```lean
theorem allfree_irrational_limit {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (hirr : Irrational p) (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : EstimatorSequence Ω ℕ) (z : EstimatorSequence Ω (ℝ×ℝ)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r.estimate n w)
    (hz : ∀ n w,Represents (r.estimate n w) (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel
        (shifted (r.estimate n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | r.estimate n w≠R}) atTop (𝓝 0) ∧
    TendstoInDistribution (rootNError z.estimate (p,0)) atTop
      (fun g : ℝ×ℝ ↦ unshear p (g.1,max 0 g.2)) (fun _ ↦ P) (gaussian R p)
```

```lean
theorem allfree_rational_limit {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) (hpq : p=(a:ℝ)/q)
    (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : EstimatorSequence Ω ℕ) (z : EstimatorSequence Ω (ℝ×ℝ)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r.estimate n w)
    (hz : ∀ n w,Represents (r.estimate n w) (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel
        (shifted (r.estimate n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | r.estimate n w≠R}) atTop (𝓝 0) ∧
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ g,b g∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,chartLoss R p g (b g)≤chartLoss R p g h) ∧
      TendstoInDistribution (rootNError z.estimate (p,0)) atTop b (fun _ ↦ P) (gaussian R p)
```

### Beta-negative-binomial discriminant (alpha held and all free)

Use the symmetric affine chart (size+beta, alpha+size+beta, size*beta).
Adjacent ratios give a signed smooth normalized likelihood through the
discriminant. The reference with heavier tail on a local window dominates
log-step derivatives by harmonic envelopes and their products; differentiation
of the normalization gives centered scores and the negative covariance
identity for expected Hessian. Three adjacent ratios have independent
directional derivatives, giving positive definite information. Ordered
cell consistency from the first four masses excludes escapes. The tangent
cone imposes h2≤m h0, with h1=h0 additionally when alpha is held. Bounded
cone competitors are feasible near the true discriminant; the reverse
curvature correction is O(R²/√n). Actual MLE root-n localization, the uniform
joint likelihood expansion and mesh argmax transfer give the cone projection.
The reported coordinates are mean of the two labels, alpha, squared
half-contrast, with derivative (h0/2,h1-h0,m h0-h2); the nonnegative square
root gives the fourth-root absolute half-contrast. Label signs are not
identified. Information is the covariance of the centered raw log-step
score in the affine chart, transported by this derivative.


```lean
theorem scoreMoments {m a : ℝ} (hm : 0<m) (ha : 0<a)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered (m,a,m)∈window ref κ) :
    ScoreMoments (BNBinomOrdered.law (m,a,m)) (fun k ↦ score ref k (fromOrdered (m,a,m)))
      (information ref (m,a,m))
```

```lean
theorem mean_hessian {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) :
    (∫ k,hessian ref k (fromOrdered p) ∂BNBinomOrdered.law p)= -op (information ref p)
```

```lean
theorem quotient_limit {m a : ℝ} (hm : 0<m) (ha : 0<a) (held : Bool)
    (s : IIDSample P (BNBinomOrdered.law (m,a,m))) (z : EstimatorSequence Ω BNBinomOrdered.Parameter)
    (hz : ∀ n w,z.estimate n w∈orderedDomain held a)
    (hfit : MaximizesInProbability s BNBinomOrdered.logDensity (orderedDomain held a) z) :
    ∃ b : E→E,Continuous b ∧
      (∀ g,b g∈cone held m ∧ IsMinOn (criterion (op (Jmat m a)) (op (Jmat m a) g)) (cone held m) (b g)) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ) •
        (((z.estimate n w).1+(z.estimate n w).2.2)/2-m,(z.estimate n w).2.1-a,
          (((z.estimate n w).2.2-(z.estimate n w).1)/2)^2))
        atTop (reportD m ∘ b) (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦
        (sqrt (n:ℝ)*(((z.estimate n w).1+(z.estimate n w).2.2)/2-m),
          sqrt (n:ℝ)*((z.estimate n w).2.1-a),
          sqrt (sqrt (n:ℝ))*|((z.estimate n w).2.2-(z.estimate n w).1)/2|))
        atTop (fun g ↦ ((reportD m (b g)).1,(reportD m (b g)).2.1,sqrt (reportD m (b g)).2.2))
        (fun _ ↦ P) (multivariateGaussian 0 (Jmat m a)⁻¹)
```

### Beta-negative-binomial positive Poisson corner

Use theta=rb/alpha and ordered inverse shapes u=1/r≥v=1/b≥0.
The named extended family includes NB on v=0 and Poisson at u=v=0.
Poisson cell consistency confines these labels. The Binet mixed difference
retains the product of inverse shape increments even for highly asymmetric
approaches: the normalized zero-cell second-order polynomial and the exact
adjacent ratios give a uniform cubic remainder with a polynomial count
envelope. Comparing to NB in (theta,c=u+v), the additional quadratic
product coefficient has exactly zero Poisson expectation. This permits
root-n tightness and uniform LAN using the NB information, diagonal
(1/μ,μ²/2), by actual global MLE comparison. Every bounded effective
half-plane competitor is represented by the NB closure. The root-n law
is the half-plane Gaussian projection; the first-ratio coordinate
M=theta/(1+theta c) uses its derivative. The individual inverse labels
are root-n tight but not separately identified by the first-order LAN.


```lean
theorem zero_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ r a b : ℝ,0<r → 0<a → 0<b →
      let M := r*b/(a+r+b)
      let c := r⁻¹+b⁻¹
      M≤B → c≤1 → M*c≤1/2 →
      |BNBinomOrdered.logDensity 0 (r,a,b)-zeroPoly M c (r⁻¹*b⁻¹)|≤D*c^3
```

```lean
theorem cell_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ r a b : ℝ,0<r → 0<a → r≤b →
      let M := r*b/(a+r+b)
      let c := r⁻¹+b⁻¹
      M≤B → c≤1 → M*c≤1/2 → ∀ k : ℕ,
      |BNBinomOrdered.logDensity k (r,a,b)-cellPoly M c (r⁻¹*b⁻¹) k|≤
        (D+((k:ℝ)^4*(2+B^3)/3+(k:ℝ)^3*B^2/2))*c^3
```

```lean
theorem mle_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    TendstoInDistribution (rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ))
      atTop (Face.NBinom.coneProjection μ) (fun _ ↦ P)
      (multivariateGaussian 0 (Face.NBinom.scoreCovariance μ))
```

```lean
theorem first_ratio_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    TendstoInDistribution (fun (n : ℕ) w ↦
      (sqrt (n:ℝ)*(M (z.estimate n w)-μ),sqrt (n:ℝ)*((z.estimate n w).2.1+(z.estimate n w).2.2)))
      atTop (firstRatioD μ ∘ Face.NBinom.coneProjection μ) (fun _ ↦ P)
      (multivariateGaussian 0 (Face.NBinom.scoreCovariance μ))
```

### Hypergeometric joint Poisson corner

At a positive Poisson mean, write A=N-K-d+1, M=Kd/A,
c=1/K+1/d, w=1/(Kd). Mixed differences of the positive-argument
Binet expression give the normalized zero-cell polynomial
−M+M²c/2−M³c²/3+(M³/6−M²/2)w with remainder O(c³), uniformly
even when either margin grows much faster. The adjacent step is
log M−log(j+1)+log(1−j/K)+log(1−j/d)−log(1+jMw).
The same cancellation as for the beta-negative-binomial works with
signed c. The physical mean is M/(1+M(c−w)); in mean and combined
inverse margin coordinates the candidate information is diagonal
(1/μ,μ²/2), with a sign reversal in the dispersion score relative to
the NB corner. This information and an actual MLE limit have not
yet been assembled for hyper. In particular, the actual finite
support and binomial closure must be covered by the same comparison
inequality; recovery from positive first cells cannot be imposed as
a global hypothesis, since infeasible cells and endpoint degeneracies
are possible before localization. The previously proved
Disc2PoissonMesh.hyper_recovery supplies feasible local trials.


```lean
theorem zero_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ K N d : ℕ,0<K → 0<d → K+d≤N →
      let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
      let c := (K:ℝ)⁻¹+(d:ℝ)⁻¹
      M≤B → c≤1 → 
      |log (mass K N d 0)-Disc2BNBinomPoissonZero.zeroPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹)|≤D*c^3
```

```lean
theorem cell_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ K N d : ℕ,0<K → 0<d → K+d≤N →
      let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
      let c := (K:ℝ)⁻¹+(d:ℝ)⁻¹
      M≤B → c≤1 → ∀ k : ℕ,k≤K → k≤d → (k:ℝ)*c≤1/2 →
      |log (mass K N d k)-Disc2BNBinomPoissonZero.cellPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) k|≤
        (D+((k:ℝ)^4*(12+B^3)/3+(k:ℝ)^3*B^2/2))*c^3
```

```lean
theorem cell_upper {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ K N d : ℕ,0<K → 0<d → K+d≤N →
      let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
      let c := (K:ℝ)⁻¹+(d:ℝ)⁻¹
      M≤B → c≤1 → ∀ k : ℕ,k≤K → k≤d →
      log (mass K N d k)-Disc2BNBinomPoissonZero.cellPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) k≤
        (D+((k:ℝ)^3*B^2/2))*c^3
```

### Beta-binomial growing-size Poisson and Burr Pareto

No new MLE theorem for either written row in this continuation.
For beta-binomial, the cancellation of the two reciprocal labels
means that expanding the log partition with an error cubic in the
individual inverses does not give a uniform relative error in the
effective coordinates when the dispersion vanishes. The previous
Disc2BBinomPartition.normalized and logWeight_expansion establish
the exact partition and bounded-count expansion. A tail-dominated,
normalized expansion in the effective cone is still missing, hence
the information-based optimizer localization and argmax are not
established. For Burr, Disc2BurrCollar.contact_uniform and count_uniform
control a fixed collar with arbitrary accuracy. They do not give
tightness of the *joint* MLE in the mixed rate coordinates, or the
convergence of the likelihood process and its optimizer on that
localized domain to the marked Poisson point-process law. No extra
assumption of either missing localization or limiting process
convergence has been substituted for a proof.

### Updated ledger

| family | regime | point | status | theorem |
|---|---|---|---|---|
| bbinom | alpha | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | alpha+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| hyper | all free | binomial large population face | lean | first-pass Disc2 hyper recovery and argmax |
| hyper | m | binomial large population face | lean | first-pass Disc2 hyper marked margin correction |
| trgamma | scale | fixed-endpoint power face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=false) |
| invtrgamma | scale | fixed-endpoint Pareto face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=true) |
| bnbinom | all free | size=beta | lean | Disc2BNBinomLimit.quotient_limit (held=false) |
| bnbinom | alpha | size=beta | lean | Disc2BNBinomLimit.quotient_limit (held=true) |
| bnbinom | all free | pois [atlas limit 2] | lean | Disc2BNBinomPoissonFit.mle_limit, first_ratio_limit |
| hyper | all free | Poisson jointly growing designs | open | Disc2HyperPoissonZero.cell_expansion, cell_upper; actual MLE confinement, localization and argmax remain |
| nhyper | all free | shifted negative-binomial large population face | lean | Disc2NegHyperFree.allfree_irrational_limit, allfree_rational_limit |
| nhyper | r | shifted negative-binomial large population face | lean | Disc2NegHyperFit.irrational_mle_limit, rational_mle_limit |
| bbinom | all free | Poisson growing-size corner | open | Disc2BBinomPartition.normalized, logWeight_expansion; uniform effective normalized LAN and localization |
| burr | all free | pareto [atlas limit 4] | open | Disc2BurrCollar.contact_uniform, count_uniform; mixed-rate/joint argmax |

Five additional rows close in this continuation, giving thirteen lean
rows and three open rows in the TASK-683 ledger. The latter must not be
marked lean or rate.

### Lean checks

Final successful standalone checks, seconds / peak RSS KiB:

| module | wall s | peak KiB |
|---|---:|---:|
| Disc2NegHyperFit | 11.82 | 2362048 |
| Disc2NegHyperFree | 3.48 | 2227996 |
| Disc2BNBinomAffine | 10.56 | 2283772 |
| Disc2BNBinomLimit | 5.37 | 2269088 |
| Disc2BNBinomPoissonZero | 31.43 | 2350772 |
| Disc2BNBinomPoissonFit | 10.13 | 2340512 |
| Disc2HyperPoissonZero | 23.86 | 2391172 |

Final aggregate build, with all seven modules temporarily imported before
the public section: **success, 11624 jobs**, exit status 0, wall 46.85 s,
peak RSS 2017440 KiB. The umbrella was restored and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
All printed principal theorem axioms are contained in
`[propext, Classical.choice, Quot.sound]`; no `sorryAx` was reported.
The seven modules contain no sorry, admit, axiom or native_decide.
No commits, board, coverage, vendor or existence-library changes were made.


## Continuation 3 (TASK-683, after b6555c0c)

### Hypergeometric jointly growing designs

The predicted combined-inverse margin is correct. Use
(M=Kd/(N-K-d+1)), (u=1/K), (v=1/d) and the effective chart
((M-μ²(u+v),-(u+v))) about ((μ,0)). Its first coordinate differs
from the actual mean (Kd/N=M/(1+M(u+v-uv))) by second-order terms
in the local collar. The leading experiment does not identify the
two inverse margins separately. The information is diagonal,
(1/μ, μ²/2); for the Gaussian score (G), the limit is
((μG_0,\min(0,2G_1/μ²))).

New modules Disc2HyperPoissonModel, Poly, Bounds, Rate and Limit (with
the common prefix Disc2HyperPoisson). The model includes finite
hypergeometric laws and the binomial and Poisson completion. Three-cell
consistency excludes degenerate endpoint laws and recovers the first
ratio and combined inverse; the true Poisson law is a candidate for
global comparison. The finite normalized expansion and upper bound
from the preceding pass transfer to the binomial face via
UnivariateML.Discrete4Hyper.held_draw_reaches_binomial_face, and the
Poisson face is exact. Disc2HyperPoissonPoly separates the centered
second-order terms; the remaining error has a uniform cubic polynomial
envelope. The sample collar uses integrable Poisson powers, and
the upper bound is support-wide, not restricted to bounded counts.
Disc2HyperPoissonRate.rootN_tight establishes optimizer localization
using comparison to truth and strict negative information curvature.
The bounded-count two-sided expansion supplies LAN. The recovered
mesh uses rounded binomial sizes in the closure to approximate every
negative dispersion direction, and the Poisson family for zero.
RateupMeshTransfer and the unique quadratic projection give the
actual global-MLE theorem:

```lean
theorem mle_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω Label)
    (hz : ∀ n w,Represents (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ effective μ (z.estimate n w)) (truth μ))
      atTop (projection μ) (fun _ ↦ P) (multivariateGaussian 0 (Face.NBinom.scoreCovariance μ))
```

### Beta-binomial growing-size Poisson corner

Use physical labels ((m,u,t)) with (m) the first ratio, (u) the
shape-side inverse and (t=1/N). The effective chart is
((m,d,s)=(m,u-t-(m+1)ut,ut)), with cone (s≥0). In particular,
the two nearly cancelling inverse labels cannot be treated as
separate root-n coordinates. The score components are the Poisson–
Charlier polynomials (C_1/μ,C_2/2,-C_3/3); the orthogonal
information is diag ( (1/μ,μ²/2,2μ³/3) ).
The limit is the inverse-information Gaussian with its third
coordinate clipped at zero. The reported squared inverse size
(t²) and dispersion (u-t-(m+1)t²) have the same limit, by a
checked Slutsky transfer; the bound on (t) also explains the
fourth-root individual inverse-label scale.

Disc2BBinomWeightTaylor solves the earlier normalization obstruction:
expand the clipped factors in effective coordinates before multiplying,
use exact quadratic product coefficients and a cubic absolute
remainder, and dominate the resulting tail geometrically (after a
fixed finite index). Disc2BBinomNormalizer sums that envelope and
expands the log partition uniformly. Disc2BBinomCellLAN proves the
support-wide upper and count-collar two-sided log cell expansions.
Disc2BBinomInfo evaluates the centered polynomial moments and proves
the information/score CLT. Disc2BBinomPoissonModel represents the
finite law, negative-binomial, binomial and Poisson escapes by the
exact adjacent-cell recurrence and normalization rather than assuming
a candidate law is close. Degenerate endpoints have a vanishing
good-event complement; on the good event the first four cell masses
recover the effective coordinates. Disc2BBinomRate proves the physical
collar bounds, centered sample remainders and root-n localization.
Disc2BBinomPoissonLimit recovers the integer-size mesh by rounding at
the fourth-root scale for positive (s), with dense recovery of the
boundary, and transfers the unique cone projection by the generic
mesh argmax theorem. The result applies to measurable global MLE
selections in the completed model with failure probability tending to
zero.

```lean
theorem mle_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω Label)
    (hz : ∀ n w,Represents (z.estimate n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ effective (z.estimate n w)) (truth μ))
      atTop projection (fun _ ↦ P) (multivariateGaussian 0 (Jmat μ)⁻¹)
```

```lean
theorem reported_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω Label)
    (hz : ∀ n w,Represents (z.estimate n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ reported (z.estimate n w)) (truth μ))
      atTop projection (fun _ ↦ P) (multivariateGaussian 0 (Jmat μ)⁻¹)
```

The Gaussian quadratic experiment predicts the stated half–chi-square
mixture for testing the Poisson submodel (one unconstrained dispersion
coordinate and one nonnegative coordinate). The numerical likelihood-
ratio statistic's convergence is not separately formalized here;
the checked result is the MLE limit and information, not an additional
LR theorem.

### Burr Pareto corner

The remaining row is not closed. Disc2BurrMixedRate makes the
previous collar exclusion uniform over varying tail shape and endpoint.
In the log-data chart ((A,b,w)=(kc,\log(s/s_0),1/c)) the exact
edge increment over the same-shape sharp Pareto is
(nAb-(1+Aw)\sum_i\operatorname{sp}((b-d_i)/w)).
A competitive positive-width fit has nonnegative edge increment.
The new width collar theorem combines the arbitrary-accuracy softplus
contact and near-edge count bounds, uniformly over shape (0<A≤B)
and all endpoints, with explicit (O(1/M)) failure. The rescaled
endpoint is nonnegative and the bounded-width endpoint collar has
an explicit (O(1/R)) failure bound. The ordinary shape profile
satisfies the exact derivative identity, and its denominator correction
is between zero and the rescaled endpoint. These establish the
conditional mixed-rate mechanism, rather than assuming a joint
root-n expansion at the support change.

```lean
theorem width_collar {a M B ρ b c q δ b₂ c₂ : ℝ}
    (ha : 0<a) (hM : 0<M) (hB : 0<B)
    (hρ : 0<ρ) (hρ1 : ρ≤1) (hρgap : 6<ρ*(6+sp (-6)))
    (hq : 1<q) (hb : 0<b) (hbc : b*q≤c) (hc : c<1-δ)
    (hb₂ : 0<b₂) (hbc₂ : b₂*q≤c₂) (hc₂ : c₂<2/(1+2*δ))
    (hBmark : ρ*B≤b*a) (hBcount : (3/2)*B≤b₂*a)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ A x w : ℝ, 0<A ∧ A≤B ∧ 0<w ∧ M/(n:ℝ)≤w ∧ a*w≤δ ∧
      0≤edge (fun i : Fin n ↦ s.obs i ω) A x w} ≤
    ENNReal.ofReal ((1/(1-δ-c)^2)/(a*M)*(1-q⁻¹)⁻¹) +
    ENNReal.ofReal ((2/(2/(1+2*δ)-c₂)^2)/(a*M)*(1-q⁻¹)⁻¹)
```

```lean
theorem endpoint_collar {a M B R : ℝ} (ha : 0<a) (hB : 0<B)
    (hM : 0<M) (hR : 0<R) (hRM : 3*B*M≤a*R/4)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n)
    (hnR : a*R≤(n:ℝ)) :
    P {ω | ∃ A b w : ℝ,0<A ∧ A≤B ∧ 0<w ∧ (n:ℝ)*w≤M ∧
      0≤edge (fun i : Fin n ↦ s.obs i ω) A b w ∧ 2*R<(n:ℝ)*b} ≤
      ENNReal.ofReal (16/(a*R))
```

```lean
theorem profile_rate {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    {A b w : ℝ} (hA : 0<A) (hw : 0<w)
    (hmax : IsMaxOn (fun x : ℝ ↦ (n:ℝ)*log x-x*(∑ i,d i)+edge d x b w)
      (Ioi 0) A)
    (hedge : 0≤edge d A b w) :
    A*(∑ i,d i)=n+A*((n:ℝ)*b-w*∑ i,sp ((b-d i)/w)) ∧
    0≤A*(∑ i,d i)-(n:ℝ) ∧
    A*(∑ i,d i)-(n:ℝ)≤A*((n:ℝ)*b)
```

The bulk information in log-tail shape (A) is (1/A²), equivalently
one in log (A). The Poisson contact law at scale (n) has intensity
(A\,dz) on nonnegative marks. Disc2BurrParetoWidth.softplus_laplace
gives the fixed-width Laplace functional from the earlier pass.

**Unfinished obligations:** ordinary global collar entry for the
all-free completed Burr optimizer (including the competing Weibull
escape, narrow support and unbounded location/shape), the sharp-width
boundary and joint bulk/edge process convergence on the localized
domain, and existence/uniqueness or a justified set-valued selection
of the limiting two-coordinate PPP optimizer. In particular,
pointwise Laplace convergence does not imply the uniform/canonical
path convergence needed by RateupWindowArgmax. The positive-width
edge criterion is not jointly concave in endpoint and width, so
RateupArgmaxUnique cannot be applied merely from the strict concavity
of the fixed-width endpoint profile. No theorem assuming those
unproved global obligations is counted as a row closure.

### Updated ledger

| family | regime | point | status | theorem |
|---|---|---|---|---|
| bbinom | alpha | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | alpha+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| hyper | all free | binomial large population face | lean | first-pass Disc2 hyper recovery and argmax |
| hyper | m | binomial large population face | lean | first-pass Disc2 hyper marked margin correction |
| trgamma | scale | fixed-endpoint power face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=false) |
| invtrgamma | scale | fixed-endpoint Pareto face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=true) |
| bnbinom | all free | size=beta | lean | Disc2BNBinomLimit.quotient_limit (held=false) |
| bnbinom | alpha | size=beta | lean | Disc2BNBinomLimit.quotient_limit (held=true) |
| bnbinom | all free | pois [atlas limit 2] | lean | Disc2BNBinomPoissonFit.mle_limit, first_ratio_limit |
| hyper | all free | Poisson jointly growing designs | lean | Disc2HyperPoissonLimit.mle_limit |
| nhyper | all free | shifted negative-binomial large population face | lean | Disc2NegHyperFree.allfree_irrational_limit, allfree_rational_limit |
| nhyper | r | shifted negative-binomial large population face | lean | Disc2NegHyperFit.irrational_mle_limit, rational_mle_limit |
| bbinom | all free | Poisson growing-size corner | lean | Disc2BBinomPoissonLimit.mle_limit, reported_limit (MLE law; LR pending) |
| burr | all free | pareto [atlas limit 4] | open | Disc2BurrMixedRate.width_collar, endpoint_collar, profile_rate; global collar and PPP argmax outstanding |

Two additional MLE rows close in this continuation: fifteen lean and
one open. No coverage edit is made here.

### Lean checks

Successful standalone checks of the final principal modules:

| module | wall s | peak RSS KiB |
|---|---:|---:|
| Disc2HyperPoissonLimit | 5.73 | 2259524 |
| Disc2BBinomPoissonLimit (including reported_limit) | 5.91 | 2345516 |
| Disc2BurrMixedRate | 3.78 | 2160116 |

All thirteen new modules were checked during development and imported
for the final aggregate build. Final `lake build Asymptotics`:
**success (11760 jobs)**, exit 0, wall 16.76 s, peak RSS 1957068 KiB.
The umbrella was restored and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The final
axiom prints have only propext, Classical.choice and Quot.sound;
no sorryAx. No forbidden declarations in any new module. No commits,
board, coverage, vendor or existence-library edits were made.


## Continuation 4 (TASK-683, after 017a5a2a)

### Burr all-free Pareto corner — completed MLE law

The last coverage row is closed by
`Disc2BurrGlobalLimit.mle_limit`, with the actual global limiting
optimizer identified by `actual_ppp_argmax` and the original
finite-family likelihood supremum by `Disc2BurrClosureFit.fit_isLUB`.

Coordinates: for true Pareto endpoint (s_0) and tail power (a>0),
the observations are (d=log(X/s_0)), exponential of rate (a).
For Burr ((k,c,s)) use (A=kc), (b=log(s/s_0)), (w=1/c).
The completed sample parameter consists of finite (A>0,w>0)
Burr and the exact sharp Pareto (w=0) with (b) at most the
sample minimum. The latter has the correct supported sharp
log likelihood, not the value obtained by fixing the endpoint at
a contact while taking width to zero.

The predicted rates are correct: (na,w) and (na,b) have
a joint non-Gaussian marked Poisson limit, and
(sqrt n(A-a)) is independent of it in the limit with variance
(a^2) (bulk information (1/a^2), or one in (log A)).
The log endpoint chart is legitimate by the data-only Jacobian.

### Global collar and actual rates

Disc2BurrGlobalBounds adapts the two-window coercion in BurrSeamConfine
to windows with positive mass under the one-sided exponential truth.
For (k≤2), the absolute-deviation penalty bounds the product (kc)
away from zero and infinity, bounds (b) and bounds (c) below.
For (k≥2), the shifted envelope
(log c+2log2-c|d-(b-log k/c)|) confines the stable power and
shifted location. Disc2BurrGlobalSeparation gives strict root-ratio
population separation from the one-sided truth for every positive
normalized candidate law, since positive mass falls outside its
support. The integrable upper envelope is a constant times
(exp(ad/2)). Disc2BurrHighExclusion compactifies inverse (k)
continuously through zero (Weibull escape) and separates that whole
bounded shifted chart. Disc2BurrGlobalCollar separates the remaining
finite-width compact sets; a near-edge count rejects positive
endpoint shifts at diverging power, and strict bulk likelihood
curvature rejects wrong tail shape or negative endpoint shifts.
The resulting unconditional finite-competitor collar entry is:

```lean
theorem finite_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {ε : ℝ} (hε : 0<ε) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ q∈domain,
        (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,logDensity (s.obs i ω) q →
        |q.1*q.2.1-a|<ε ∧ |q.2.2|<ε ∧ q.2.1⁻¹<ε
```

Disc2BurrGlobalRate combines this event with the previous
Disc2BurrMixedRate uniform collar estimates. The contact lower bound
can be taken arbitrarily close to its expectation, so varying tail
shape causes no loss of the deterministic width exclusion margin.
The endpoint argument uses a sufficiently populous fixed rescaled
contact window, with probability error of order the inverse window
radius, and includes the sharp branch. The actual closed optimizer
therefore has bounded-in-probability (nw,nb).

```lean
theorem width_tight {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω).2.2)
```

```lean
theorem endpoint_tight {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω).2.1)
```

Disc2BurrBulk proves the exact first-contact gap for positive-width
optimizers: (nAw>1); a positive-width optimum also lies above
the minimum. The exact rate score implies
(|n(A^{-1}-ar d)|≤nb) on either branch. Thus the bulk
score is the ordinary mean score up to a negligible correction, and
the bulk rate Gaussian law is proved rather than an assumed LAN.

```lean
theorem inverse_correction {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (hd : ∀ i,0≤d i)
    {p : Burr.Chart} (hp : admissible d p)
    (hf : IsMaxOn (value d) {p | admissible d p} p) :
    |(n:ℝ)*(p.1⁻¹-(∑ i,d i)/(n:ℝ))|≤(n:ℝ)*p.2.1
```

```lean
theorem bulk_rate_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ (m.estimate n w).1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

### Joint Poisson process and argmax

Use the exact unit-intensity exponential race for the marks (na,d_i).
The limit first mark is (X_0) and the succeeding relative gaps are
(X_1+sum_{j=2}^{i+1}X_j), where the (X_j) are independent
unit exponentials. In relative endpoint and normalized width
coordinates ((t,v)), the limiting criterion relative to the
sharp optimal endpoint is
[
t-operatorname{sp}(t/v)-
sum_{ige0}operatorname{sp}((t-X_1-mathrm{offset}_i)/v)
quad(v>0),
]
with the separate sharp point ((0,0)) of value zero.
The function (operatorname{sp}(x)=log(1+exp x)).
No maximizer has negative relative endpoint or (0<v<1/2);
the actual positive-width maximizers are separated from the hard branch.

Disc2BurrPoissonPath proves uniform softplus-sum convergence on every
bounded positive-width rectangle, dominated termwise by a summable
geometric heat tail from the actual race. Disc2BurrJointRace uses
LeftGammaJointRace's independent prefix/bulk splice to obtain the
process, earliest mark and normal score jointly. The compactified
endpoint coordinate (t/(1+t)) is used in Disc2BurrCompact,
Disc2BurrCriterion, Disc2BurrCompactRace and Disc2BurrCompactJoint.
The criterion is exponentiated (without changing its optimizer);
infinite endpoint has value zero and the sharp point value one.
A fixed finite contact count bounds the whole remaining endpoint
tail by (exp(3D-t)), uniformly over bounded width. This proves
continuous paths at the compactified infinity, not an assumed
continuous extension.

The key nonconcave width uniqueness obstacle is resolved by
Disc2BurrUnique. Conditional on all offsets except the first gap,
the optimal value is monotone in that gap and differentiable almost
everywhere. At a differentiability point all global optimizers
must have equal gap derivative. Endpoint stationarity then gives
equal first-point derivative share (p). For each subsequent
positive gap (g), its derivative share is
[
p/[1+(1-vp)(exp(g/v)-1)].
]
At fixed (p) this is strictly increasing in (v) on the admissible
positive domain. Hence equality of the summed tail scores implies
equal width and then equal endpoint; the sharp point has zero
gap score, whereas every smooth optimizer has positive gap score.
The derivative of the infinite sum is justified by a summable
local exponential majorant. Disc2BurrArgmaxUnique transfers conditional
atomlessness to the actual Poisson law by the independent gap/tail
factorization and measurable nonunique-max event.

```lean
theorem conditional_unique (g : ℕ→ℝ) (hg : ∀ i,0≤g i)
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) (R : ℝ) :
    ∀ᵐ x ∂expMeasure 1,0<x → ∀ p∈domain R,∀ q∈domain R,
      IsMaxOn (criterion g x) (domain R) p → IsMaxOn (criterion g x) (domain R) q → p=q
```

```lean
theorem poisson_unique (R : ℝ) (hR : 0<R) :
    ∀ᵐ x ∂stdExpSpace,∀ p q : K R,
      IsMaxOn (Disc2BurrCriterion.poissonPath R hR x) univ p →
      IsMaxOn (Disc2BurrCriterion.poissonPath R hR x) univ q → p=q
```

Disc2BurrWindowFit and Disc2BurrWindowLimit compare the actual global
fit at its fitted bulk rate to the compactified true-rate path.
The exponential criterion bound is uniform even if the number
of observed contacts increases: (Lexp(-L)≤1) controls the
normalization correction, and the large endpoint tail is controlled
by the same contact count. RateupApproxArgmax.compact_approx_argmax_limit
with the marked augmentation in Disc2BurrMarkedFit gives the joint
window optimizer/first-mark/bulk law. SupportCompactSelector is reused
for measurable window choices. Disc2BurrFitLimit then transfers
finite optimizer tightness to the limiting window widths by
Portmanteau. Compatibility and uniqueness force a.s. eventual
stabilization of the Poisson windows (increasing bad-window events
have arbitrarily small probability). This proves global PPP
attainment and uniqueness, rather than postulating it. The final
global transfer uses RateupMarkedArgmax.window_transfer; the
reciprocal bulk profile correction transfers the joint Gaussian
score to the reported tail shape. The three principal statements are:

```lean
theorem actual_ppp_argmax (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ᵐ x ∂stdExpSpace,
      let D : Set (ℝ×ℝ) := {(0,0)}∪(univ×ˢ Ioi 0)
      globalRel x∈D ∧
      IsMaxOn (criterion (offset (headTail x).1) (x 1)) D (globalRel x) ∧
      ∀ p∈D,IsMaxOn (criterion (offset (headTail x).1) (x 1)) D p→p=globalRel x
```

```lean
theorem mle_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦
      (((n:ℝ)*a*(m.estimate n w).2.2,(n:ℝ)*a*(m.estimate n w).2.1),
       rootNError (fun n w ↦ (m.estimate n w).1) a n w))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (((globalRel z.1).2,(globalRel z.1).1+z.1 0),-a*z.2))
      (fun _ ↦ P) jointLaw
```

```lean
theorem fit_isLUB {n : ℕ} (d : Fin n→ℝ) {p : Burr.Chart}
    (hp : admissible d p) (hf : IsMaxOn (value d) {p | admissible d p} p) :
    IsLUB ((fun q : Burr.Chart ↦ ∑ i : Fin n,Burr.logDensity (d i) q) '' Burr.domain)
      (value d p)
```

As for the other actual MLE results in this job, the statement is
for a measurable closed global-fit selection whose failure
probability tends to zero (`hf`). It does not hypothesize
consistency, rate, path convergence or uniqueness of the limiting
optimizer. The finite supremum comparison is exact whenever the
closed selection is maximizing. No separate existence of a measurable
finite-sample selector over the entire noncompact completed family
is asserted; the conditional fit-success premise is explicit.
The sharp trace approximation approaches a contacting endpoint
from below by more than the shrinking width.

The optional beta-binomial Poisson likelihood-ratio statistic
convergence remains unformalized; its effective-coordinate MLE
and information results are already complete. The remaining time
in this pass was allocated to the Burr joint limit and validation.

### Updated ledger

| family | regime | point | status | theorem |
|---|---|---|---|---|
| bbinom | alpha | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | alpha+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| bbinom | beta+size | size=1 (design stratum) | lean | first-pass Disc2 Bernoulli held theorem |
| hyper | all free | binomial large population face | lean | first-pass Disc2 hyper recovery and argmax |
| hyper | m | binomial large population face | lean | first-pass Disc2 hyper marked margin correction |
| trgamma | scale | fixed-endpoint power face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=false) |
| invtrgamma | scale | fixed-endpoint Pareto face [atlas limit 1] | lean | Disc2WidthRounding.physical_global_limit, actual_argmax_law (inverse=true) |
| bnbinom | all free | size=beta | lean | Disc2BNBinomLimit.quotient_limit (held=false) |
| bnbinom | alpha | size=beta | lean | Disc2BNBinomLimit.quotient_limit (held=true) |
| bnbinom | all free | pois [atlas limit 2] | lean | Disc2BNBinomPoissonFit.mle_limit, first_ratio_limit |
| hyper | all free | Poisson jointly growing designs | lean | Disc2HyperPoissonLimit.mle_limit |
| nhyper | all free | shifted negative-binomial large population face | lean | Disc2NegHyperFree.allfree_irrational_limit, allfree_rational_limit |
| nhyper | r | shifted negative-binomial large population face | lean | Disc2NegHyperFit.irrational_mle_limit, rational_mle_limit |
| bbinom | all free | Poisson growing-size corner | lean | Disc2BBinomPoissonLimit.mle_limit, reported_limit (MLE law; optional LR pending) |
| burr | all free | pareto [atlas limit 4] | lean | Disc2BurrGlobalLimit.mle_limit, actual_ppp_argmax; Disc2BurrClosureFit.fit_isLUB |

All sixteen TASK-683 MLE rows are now lean under their fit-success
premises. No coverage edit is made in this worktree.

### Lean checks

All twenty new modules passed their standalone checks. The timed final
`Disc2BurrGlobalLimit.lean` standalone check (including the full
positive-width PPP domain theorem) succeeded in 3.47 s, peak RSS
2244740 KiB.

Final aggregate `lake build Asymptotics`, with all twenty new modules
temporarily imported before the public section: **success (11898
jobs)**, exit 0, wall 81.16 s, peak RSS 1868868 KiB. The umbrella was
restored and `git diff --exit-code dev/lean/Asymptotics.lean` passed.
All printed principal theorem axioms are contained in
`[propext, Classical.choice, Quot.sound]`; no `sorryAx` was reported.
No forbidden declarations, commits, board edits, coverage edits,
vendor edits or existence-library edits were made.
