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
