# TASK-682 — two-piece boundary asymptotics, continued

## Scope and result

The coverage snapshot contains **47** target rows: 4 GED, 20 SGED, 14
SSTD, 5 ST, 2 SN and 2 SNORM. All-coefficients-held and TASK-680 held
cusp slices were excluded. No coverage, board, existence library or
fitter changes were made.

The first closure is the uniform GED face with **both mean and SD held**.
The correct scale is logarithmically faster than the naive soft-edge
inverse-shape scale:

\[
 \frac{n\log n}{\widehat\nu_n}\ \Rightarrow\ \operatorname{Exp}(1).
\]

The finite-sample maximizer statement assumes only a measurable estimator
sequence maximizing the exact fitted likelihood with probability tending
to one. No stochastic localization or unique finite-sample maximizer
is assumed. The continuation also closes the uniform GED face with **SD held and location free**, with a joint endpoint-driven limit stated below. The other 45 target rows remain open as estimator-limit problems.
Additional checked progress concerns ST at SN confinement,
marked process transforms, window tightness and conditional endpoint
profile uniqueness. These are not full unconstrained estimator theorems.

## GED

### Held mean and SD: complete limit

Put \(\rho=\sqrt3\sigma\), \(r_i=|X_i-\mu|/\rho\), \(v=\nu\),
\(t=1/v\), \(D_n=-\log(\max_i r_i)\), and
\(S_n(v)=\sum_i r_i^v\). The exact held contrast, using the existing
TwoPiece2GED existence chart identity in GedUniformHeldMoments, is

\[
 L_n(v)-L_n(\infty)=n g(1/v)-c(v) S_n(v),
 \quad
 g(t)=\tfrac12[\log\Gamma(1+3t)-3\log\Gamma(1+t)],
 \quad
 c(v)=\exp[-v\,\mathrm{widthLog}(1/v)].
\]

The normalizer has \(g(0)=g'(0)=0\),
\(g(t)/t^2\to K=\tfrac32\psi_1(1)>0\).
The factor \(c(v)\) converges to \(e^{-\gamma}\). In contrast to
the fixed-width uniform experiment, the first-order gain cancels.
The earlier finite-shape witness beats the uniform trace almost surely.

The proof of actual estimator localization and limit proceeds as follows.

* **Finite shapes:** a compact shape interval in \([1,\infty)\) has a
  strictly negative population log-likelihood contrast at uniform truth:
  the normalized GED density gives positive mass outside the true
  interval. Apply \(\log r\le r-1\) to its density ratio there. The
  compact natural-width minimum and Gamma-normalizer lower bound supply
  a constant upper log envelope. Integrability of continuous
  likelihoods on the bounded true support and compact Wald give
  finite_shape_exclusion, and its competitive-fit version excludes
  every finite shape interval with probability tending to one. The
  reported fitter restricts free shape to \(\nu\ge1\), excluding the
  small-shape escape.
* **Too large inverse-shape windows:** exact radial power moments are
  \(E S_n(v)=n/(v+1)\), \(\operatorname{Var}S_n(v)\le n/(v+1)\).
  Chebyshev on the grid \(v_k=n/(B2^k)\), followed by monotonicity of
  \(S_n(v)\), gives
  \(P(\exists v\in[1,n/B]: S_n(v)<n/(6v))\le16/B\).
  Since \(g(t)=o(t)\) and \(c(v)\) stays away from zero, this excludes
  every competitive shape between a sufficiently large constant and
  \(n/B\), with failure probability at most \(16/B\).
* **Positive compact inverse-shape window:** for any \(0<a\le b\),
  uniformly over \(v\in[n/b,n/a]\), normalization gain is
  \(o(1)\), whereas a near-edge observation has a power loss bounded
  away from zero. The old uniform endpoint limit supplies a tight
  edge-distance bound; competitive-window probability tends to zero.
  Combining the three exclusions gives \(n/\widehat v=o_P(1)\).
* **Exact minimum log-depth:** for every positive sample size,
  \(P(nD_n>x)=e^{-x}\) for \(x\ge0\). This is verified using the
  original uniform law and the iid all-observations event, not
  an asserted independent endpoint approximation.
* **Sharp global profile:** the identity
  \(S_n(v)\le e^{-(v-w)D_n} S_n(w)\) for \(v\ge w>0\)
  controls the further-shape likelihood using the reference
  \(S_n(n)=O_P(1)\). On fixed high-probability windows
  \(0<r_0\le nD_n\le R\), \(S_n(n)\le M\), and \(v\ge n\),
  the actual maximizer satisfies
  \((1-\epsilon)\log n<vD_n<(1+\epsilon)\log n\).
  For the lower exclusion the maximum radius alone contributes at
  least \(n^{-(1-\epsilon)}\), whereas gain is at most order \(1/n\).
  For the upper exclusion the candidate
  \(v_0=(1+\epsilon/2)\log n/D_n\) has negligible loss relative to
  its quadratic gain, because \((\log n)^2/n^{\epsilon/2}\to0\).
  Its gain uniformly exceeds the gain at all shapes
  \(vD_n\ge(1+\epsilon)\log n\); choose two constants about
  \(K\) so the comparison is strict.
* **Transfer:** the tight windows hold with probability arbitrarily
  close to one uniformly for positive sample sizes. The probability
  of failing actual maximization tends to zero by hypothesis.
  Consequently \(n\log n/\widehat v-nD_n\to0\) in probability.
  Slutsky gives the stated exponential limit.

No finite Fisher information matrix is asserted in the support-changing
inverse-shape coordinate. The reported shape coordinate is handled
as its scaled reciprocal. The held coefficients have zero estimation
error. This closes precisely ged / mean+sd / unif [atlas limit 2],
not the other GED rows by itself. The theorem's maximization event is for
exact real likelihood over all finite feasible shapes, not a fixed
numerical tolerance comparison or a fit forced onto the uniform face.

### Held SD, location free: complete joint limit (continuation)


Keep \(\rho=\sqrt3\sigma\) fixed, and let \(L_n=X_{(1)}\),
\(H_n=X_{(n)}\), \(c_n=(L_n+H_n)/2\),
\(r_n=(H_n-L_n)/(2\rho)\), and \(u_n=-\log r_n\).
The constrained quadratic normalizer gain is unchanged from the
held-mean/SD proof, but the best location is now asymptotically
the sample midpoint, not the true mean. Let \(U,V\) be independent
exponentials of rate \(1/(2\rho)\). Then
\[
  \left(n(\widehat\mu-\mu),\frac{n\log n}{\widehat\nu}\right)
  \Rightarrow
  \left(\frac{U-V}{2},\frac{U+V}{2\rho}\right).
\]
The second marginal is Gamma(shape 2, rate 1), rather than the
unit exponential from the held-mean case. The first marginal is
a centred Laplace law with scale \(\rho\), and the two coordinates
are not independent. The theorem specifies the joint law as the
linear pushforward of the independent exponential product, so
neither marginal identification is needed as an auxiliary
hypothesis. SD is held; no ordinary joint information matrix
applies at the hard support boundary.

The additional escape and rate proofs are:

* For any finite shape and any location, strict population
  contrast follows by positive density leakage outside truth.
  The finite-shape comparison uses a compact location interval
  \([\mu-\rho,\mu+\rho]\) because clipping any trial location into
  that interval only decreases every radial loss on the true
  support. Continuous likelihoods and a constant upper log
  envelope give compact Wald exclusion.
* The exact one-sided radial moments are
  \(E S_n^\pm(v)=n/[2(v+1)]\) and
  \(\operatorname{Var} S_n^\pm(v)\le n/[2(v+1)]\).
  For any fitted centre, one of these true-centre one-sided sums
  is dominated by the fitted-centre sum (choose the side opposite
  the displacement). Dyadic Chebyshev peeling bounds the union of
  both low-sum events by \(64/B\), excluding competitive fits
  with finite large shape at most \(n/B\). Compact positive
  inverse-shape windows are excluded by the two endpoint witnesses
  and the old uniform endpoint limit, uniformly in the trial centre.
  Together these prove \(n/\widehat\nu\to0\) in probability without
  a location localization assumption.
* On fixed endpoint-gap windows the sample midpoint differs from
  truth by at most \(C\rho/n\). If the true-centre shape-\(n\) power
  sum is at most \(M\), the midpoint sum is bounded by
  \(e^{2C}(M+1)\): dominate each shifted radius by
  \(\max(r_i,1/2)(1+2C/n)\), use \(n2^{-n}\le1\).
  Also the half-range radius is at most the true-centre maximum,
  giving the lower log-depth window from the exact old exponential
  depth law. The joint endpoint limit and
  \(1-r\le-\log r\le(1-r)/r\) supply the upper window.
* At every trial centre an extremal observation has radius at least
  \(r_n+|m-c_n|/\rho\). The deterministic sharp comparison uses
  the candidate centred at \(c_n\), and shows
  \(\widehat\nu u_n/\log n\to1\) in probability exactly as before.
  Additionally, at a fixed globally maximizing shape \(v\ge n\),
  minimization of the radial power sum against the midpoint and
  Bernoulli's inequality give
  \[
    |\widehat\mu-c_n|\le \rho M'e^{n u_n}/v
  \]
  where \(M'\) bounds the midpoint sum at shape \(n\).
  Since \(n/v=o_P(1)\), the location error relative to midpoint
  is \(o_P(n^{-1})\).
* On bounded endpoint windows, the logarithmic depth differs from
  \(1-r_n\) by \(O(n^{-2})\). The deterministic joint approximation
  and probability union bound prove
  \[
    (n(\widehat\mu-c_n),\,n\log n/\widehat\nu-n(1-r_n))
    \to_P(0,0).
  \]
  The exact endpoint identities transfer the joint extreme-value
  law by the continuous mapping and Slutsky theorems.

The full checked declarations are in the nine
`Twopiece2MovingUniform*.lean` modules. The estimator theorem
has no additional localization, shape rate, endpoint approximation,
or uniqueness premise. Its only fitting hypothesis is a measurable
sequence attaining the joint global maximum on the reported
mean-free, SD-held, shape-at-least-one domain with probability
tending to one.

Copied theorem and coordinate definition:

```lean
def fitEvent (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : Prop :=
  1≤(m.estimate n w).2 ∧ ∀ c : ℝ, ∀ z≥(1:ℝ),
    UnivariateML.Ged.logLik z (fun i : Fin n ↦ s.obs i w) (c,σ)≤
      UnivariateML.Ged.logLik (m.estimate n w).2 (fun i : Fin n ↦ s.obs i w) ((m.estimate n w).1,σ)

noncomputable def scaledFit (m : EstimatorSequence Ω (ℝ×ℝ)) (μ : ℝ) (n : ℕ) (w : Ω) :=
  ((n:ℝ)*((m.estimate n w).1-μ),(n:ℝ)*log n/(m.estimate n w).2)

theorem mle_limit (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    let ρ := sqrt 3*σ
    let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*ρ by positivity))
    TendstoInDistribution (scaledFit m μ) atTop
      (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,(z.1+z.2)/(2*ρ))) (fun _ ↦ P)
      ((expMeasure (1/(2*ρ))).prod (expMeasure (1/(2*ρ))))
```


The axiom audit for this theorem is `[propext, Classical.choice,
Quot.sound]`. This closes precisely ged / sd / unif [atlas limit 2].
It does not transfer to mean-held with SD free, or to the fully
free GED/SGED uniform rows: the normalization gain cancellation
depends on holding SD.

### Other GED and SGED uniform faces

The escape is \(1/\nu\to0\) with positive limiting widths. For a fixed
join and a finite grid of shapes \(\tau_j=n/\nu_j>0\), and left/right
local relative width displacements \(d_j,e_j\), the joint transform
of soft losses is additive over the two edge marks. The proof uses
\[
 (1+d_j/n)^{-n/\tau_j}\to e^{-d_j/\tau_j},
 \qquad (1-u/n)^{n/\tau_j}\to e^{-u/\tau_j}.
\]
The uniform envelope for the rescaled Laplace loss is a finite sum
of \(l_j e^{-u/\tau_j}\) with bounded, possibly n-dependent
coefficients. The iid product gives the joint finite-grid transform
with additive left and right exponents.

At each fixed positive \(\tau\) and fixed join, the limiting endpoint
contrast has unique endpoint displacements:
\[
 -c d-Ae^{-d/(w\tau)},\qquad
 d^*=w\tau\log(A/(cw\tau)),\quad c=1/(a+b),\quad A>0.
\]
The deterministic gap is the strict exponential convexity gap. This
profiles the two endpoint coordinates at a fixed shape, not the
remaining shape or unidentified SGED join.

**Unclosed:** local weak convergence including \(\tau=0\) and moving
join, global likelihood exclusion of competing escapes, uniform
localization of fitted endpoints/shape, and uniqueness of the
profiled Poisson argmax over shape and (SGED) join remain to be proved.
A compact path theorem for continuous functions cannot be applied
across the hard-edge zero-width seam without checking topology.
Held mean, SD and skew induce different restrictions; the
both-moments-held GED cancellation cannot be transferred to a
slice where width is fitted.

## SGED half-GED faces

With narrow width \(a/n\), join \(d/n\), surviving width \(b\) and
shape \(v\), the crossing cost is \(((d-nx)_+/a)^v\). For a finite
grid of positive widths and moving joins, the joint Laplace transform
is proved at the actual half-GED truth. The half-density peak
\(c=1/[b\Gamma(1+1/v)]\) bounds the rescaled integrand on the
crossing band. The exponent is
\(c\int_0^D[1-\exp(-\sum_j l_j((d_j-u)_+/a_j)^v)]du\).
Reflection changes the inward coordinate, so the same experiment
describes the opposite oriented face.

The earlier held-chart derivatives identify restrictions in
mean/SD/shape coordinates. The vanishing width fraction is
\(w=1/(1+\xi^2)\) at the right face and \(1-w\) at the left face.
Width fraction order \(n^{-1}\), if established for an estimator,
would correspond to reciprocal skew of order \(n^{-1/2}\) on the
right (and skew of that order on the left). This is not yet an
estimator rate. The held mean/SD/shape drift can cancel at Laplace
shape; it cannot be assumed nonzero in all strata. The singular
edge has no ordinary finite joint information matrix; surviving
nuisance coordinates can have regular information after the
constrained chart and their joint mixed-rate experiment are proved.

**Unclosed:** the positive-width crossing process is now closer
to a compact local limit (shared Poisson machinery below), but the
joint surviving-side nuisance process, constrained population drift,
width-zero seam, global localization, and uniqueness of the full
Poisson maximizer remain. Each of the sixteen held/all-free oriented
half-family rows requires that transfer. No work was done on
separate held cusp slices at or below shape 1/2.

## SNORM and SSTD half-family faces

The exact mass fraction in the two-piece charts is known from
TwoPieceSupportMass. This work constructs a normalized half Student
law (including inverse df zero, the half normal) and proves
continuity, its peak envelope, and the joint crossing transform
of the actual two-piece penalty
\[
 \ell_t(z)=\begin{cases}z^2/2&t=0\\
 (1+t)\log(1+t z^2)/(2t)&t>0,
 \end{cases}\qquad t=1/\nu.
\]
No Gaussian-kernel substitution is made for a finite Student shape.
The compact spatial band gives a peak-dominated integrable envelope.
Held SD and mean must be implemented by restriction in the ordinary
one-sided width chart. SSTD at the half-normal corner additionally
varies inverse df; finite Student half truths can compete with
df-two and other closure escapes. Global exclusion at these truths
is not established here. At the normal seam the one-sided shape
information is a finite-information candidate in the bulk; the
moving endpoint and leakage coordinates are not jointly root-n Gaussian.

**Unclosed:** for SNORM and every SSTD half row, joint bulk and
crossing local likelihood process with free surviving width/df,
held moment constraint tangent, data-dependent join localization
and global escape control, and argmax uniqueness. The finite-grid
transform does not imply these. No previously closed SSTD normal
or df-two row is counted again.

## SN and ST half-law faces

For Azzalini selection kernels a reciprocal slant layer is not a
literal left mass fraction. At normal truth, with physical transition
width \(a/n\) and join displacement \(d/n\), the actual factor
is \(\Phi((nx-d)/a)\). Its defect is integrable over the whole
positive half-line: for argument above one,
\(\Phi(-y)\le\phi(y)/y\le\phi(y)\), using the existing Gaussian
Mills bound \(\phi(-y)-y\Phi(-y)>0\); on the remaining bounded
interval the defect is at most one. The normalized half-normal law
satisfies the peak envelope, and the selection factor transform
is proved with that law. This is not a compact-band two-piece
penalty. Reflected selection uses the reflected inward coordinate.

**Unclosed:** the SN and ST half-normal selection transform is
not yet coupled with the bulk normal score and moving join, the full
parameter process including reciprocal slant zero, or global escape
localization. At finite ST df, the selection argument includes
\(\sqrt{(\nu+1)/(\nu+z^2)}\) and the Student CDF of df \(\nu+1\).
The new Student *two-piece* crossing theorem is not an ST
selection theorem. A separate two-region selection-tail envelope
(including x of order one rather than just the scaled band), local
drift, and joint bulk/edge mixed-rate experiment remain for both
ST half-t rows. The ST half-normal corner additionally varies
inverse df. No finite joint information matrix is claimed.

## ST at SN (finite information away from symmetry)

The existing direct-coordinate shape score at \(t=1/\nu=0\) is
\[
 (z^4-2z^2-1)/4 + (\phi(\alpha z)/\Phi(\alpha z))
      \alpha z[1-(2+\alpha^2)z^2]/4 ,
 \quad z=(x-m)/s .
\]
The previous SkewStudentNormalInformation.scoreMoments proves
covariance information in (location, ordinary scale, slant,
inverse df), positive definite for nonzero slant. At symmetry it
loses rank. The new standardized extension is jointly C1 on an
open neighborhood of every finite observation at inverse df zero.
Compactness gives uniform gradient convergence on every compact
slant/data rectangle. It is identified with the actual chart log
density on \(0\le t\le1\), not just at the seam.

Confinement is now proved under *skew-normal truth* on every closed
finite inverse-df range \([0,T]\), \(T\ge1\), including the zero
face. The reported fit with free df has \(\nu\ge1\), hence \(T=1\).
Location/scale escapes are excluded by the existing Student closed
chart normalizer and tail penalty, and a small-interval mass bound
from the Gaussian density envelope. Slant escape to either half
law is excluded by fixed wrong-tail blocks of positive probability,
with a uniform CDF upper bound tending to zero in the wrong tail
for all df (including infinity). On the resulting compact chart,
every density distinct from truth has a strict square-root likelihood
ratio gap: Student tails distinguish finite df, and direct SN
identifiability distinguishes points on the normal seam. The
existing Student compact density envelope dominates the ratio square.
This proves uniform exclusion of the complement of every seam chart
ball and actual consistency for competitive sequences with vanishing
mean-likelihood slack.

**Unclosed:** compact gradient convergence does not provide a
uniform integrable off-seam score envelope on the negative CDF tail.
Without it, relative remainder, expected second-order criterion and
root-n tightness/one-sided quadratic comparison are not proved.
At symmetry, location and slant remain collinear and a singular
joint chart with inverse df is required. Thus this row is open despite
completed confinement and the earlier nonzero-slant information.

## Shared Poisson window machinery

The unit-index Smith edge is proved for a positive continuous
half-line density by its CDF derivative at zero. On fixed disjoint
rescaled boxes the sample count probabilities tend to the actual
independent increments of the vendored PaperLib canonical unit-rate
Poisson process. The count on a fixed window is uniformly bounded
in probability: its expectation is precisely n times the one-point
mass and the latter converges after scaling. Compact sets of mark
paths have compact finite Minkowski sums (adjoin zero to allow at
most a bounded number of marks). Thus continuous compactly supported
mark contributions form tight path laws on each compact parameter
window. This is not a Gaussian increment bound.

To apply the generic compact/window argmax theorem still requires
identification of the full weak limit of the criterion, control of
omitted bulk and tails, and a unique argmax (or justified set-valued
selection limit). Gaussian uniqueness theorems by themselves do
not apply to this compound-Poisson likelihood.


## Checked theorem statements

Statements copied from the new modules (proof bodies omitted). Namespace is Asymptotics.<module>. Lemmas quantifying window or mark assumptions are intermediate results only.

### Complete GED estimator limit

`Twopiece2HeldUniformLimit.lean`

```lean
theorem mle_limit (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*log n/(m.estimate n w))
      atTop id (fun _ ↦ P) (expMeasure 1)

theorem inverse_shape_error (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (n:ℝ)*log n/(m.estimate n w)-(n:ℝ)*depth s n w)
      atTop (fun _ ↦ 0)

```

### GED fixed finite shape exclusion

`Twopiece2HeldUniformConfine.lean`

```lean
theorem competitive_finite_shape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ) (M : ℝ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v∈Icc (1:ℝ) M,
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0)

```

### GED uniform relative peeling

`Twopiece2HeldUniformPeel.lean`

```lean
theorem uniform_relative_lower {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/B ∧
      powerSum sample n v w < (n:ℝ)/(6*v)}≤ENNReal.ofReal (16/B)

theorem large_window_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ V≥1, ∀ B>0, ∀ n : ℕ, 0<n →
      P {w | ∃ v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
        0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
          (n:ℝ)*log (2*(sqrt 3*σ))}≤ENNReal.ofReal (16/B)

```

### GED uniform window comparison

`Twopiece2HeldUniformWindow.lean`

```lean
theorem competitive_window_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b μ σ : ℝ} (ha : 0<a) (hab : a≤b) (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v : ℝ, (n:ℝ)/b≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0)

```

### GED uniform sharp profile

`Twopiece2HeldUniformSharp.lean`

```lean
theorem sharp_profile {r0 R M ε σ : ℝ} (hr0 : 0<r0) (hR : r0≤R)
    (hM : 0<M) (hε : 0<ε) (hε1 : ε<1) (hσ : 0<σ) (μ : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ (x : Fin n → ℝ) (u v : ℝ),
      r0≤(n:ℝ)*u → (n:ℝ)*u≤R →
      (∀ i, |x i-μ|/(sqrt 3*σ)≤exp (-u)) →
      (∃ i, |x i-μ|/(sqrt 3*σ)=exp (-u)) →
      (∑ i,(|x i-μ|/(sqrt 3*σ))^(n:ℝ))≤M →
      (n:ℝ)≤v →
      (∀ z≥1, UnivariateML.Ged.logLik z x (μ,σ)≤UnivariateML.Ged.logLik v x (μ,σ)) →
      (1-ε)*log n < v*u ∧ v*u < (1+ε)*log n

```

### GED/SGED uniform grid

`Twopiece2UniformJoint.lean`

```lean
theorem displaced_width_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b : ℝ} {τ l r d e : Fin k → ℝ}
    (ha : 0<a) (hb : 0<b) (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) (hr : ∀ j, 0≤r j)
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w, exp (-∑ i : Fin n,
      markedLoss m a b n τ
        (fun j ↦ l j*(1+d j/(n:ℝ))^(-(n:ℝ)/τ j))
        (fun j ↦ r j*(1+e j/(n:ℝ))^(-(n:ℝ)/τ j)) (sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(a/(a+b)*edgeExponent τ (fun j ↦ l j*exp (-d j/τ j))+
        b/(a+b)*edgeExponent τ (fun j ↦ r j*exp (-e j/τ j))))))

```

### GED/SGED endpoint profile

`Twopiece2UniformProfile.lean`

```lean
theorem unique_endpoint_profile {c a b τ A B : ℝ} (hc : 0<c)
    (ha : 0<a) (hb : 0<b) (hτ : 0<τ) (hA : 0<A) (hB : 0<B) :
    ∃ q : ℝ×ℝ, IsMaxOn (fun p : ℝ×ℝ ↦
      side c a τ A p.1+side c b τ B p.2) univ q ∧
      ∀ p : ℝ×ℝ, IsMaxOn (fun r : ℝ×ℝ ↦
        side c a τ A r.1+side c b τ B r.2) univ p → p=q

```

### SGED, SSTD/SNORM crossing and SN/ST normal selection

`Twopiece2HalfJoint.lean`

```lean
theorem ged_crossing_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b D : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D)
    (sample : IIDSample P (SgedHalfFaceExperiment.halfLaw v b))
    {k : ℕ} {a d l : Fin k → ℝ} (ha : ∀ j, 0<a j) (hd : ∀ j, d j≤D) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,cost v a d l ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(SgedHalfFaceExperiment.peak v b*(∫ u in Ioo (0:ℝ) D,
        1-exp (-cost v a d l u))))))

theorem student_crossing_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {t b D : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b)
    (sample : IIDSample P (halfStudentLaw t b))
    {k : ℕ} {a d l : Fin k → ℝ} (hd : ∀ j, d j≤D) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,studentCost t a d l ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(halfStudentDensity t b 0*(∫ u in Ioo (0:ℝ) D,
        1-exp (-studentCost t a d l u))))))

theorem half_normal_selection {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b a : ℝ} (hb : 0<b) (ha : 0<a) (d : ℝ)
    (sample : IIDSample P (halfStudentLaw 0 b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (∑ i : Fin n,log (Φ (((n:ℝ)*sample.obs i w-d)/a))) ∂P)
      atTop (𝓝 (exp (-(halfStudentDensity 0 b 0*(∫ u in Ioi (0:ℝ),1-Φ ((u-d)/a))))))

```

### ST at SN local seam

`Twopiece2NormalSeam.lean`

```lean
theorem compact_gradient {K : Set (ℝ × ℝ)} (hK : IsCompact K) (ε : ℝ) (hε : 0<ε) :
    ∀ᶠ t : ℝ in 𝓝 0, ∀ y∈K, (t,y)∈domain ∧
      ‖fderiv ℝ extension (t,y)-fderiv ℝ extension (0,y)‖<ε

theorem log_chart_eq (m η a x t : ℝ) (ht : t∈Icc (0:ℝ) 1)
    (hq : (t,(a,(x-m)*exp (-η)))∈domain) :
    SkewStudentCDF.chartLog x (shapeChart m η a t) =
      -η+extension (t,(a,(x-m)*exp (-η)))

```

### ST at SN confinement

`Twopiece2NormalConfine.lean`

```lean
theorem competitive_consistent (T : ℝ) (hT : 1≤T) {p : N} (hp : p∈directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) (m : EstimatorSequence Ω Chart)
    (slack : ℕ→Ω→ℝ) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈chartDomain T ∧
      meanGap sample chartLog (truth p) n w (m.estimate n w)≤slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth p)

theorem excludes_outside_ball (T : ℝ) (hT : 1≤T) {p : N} (hp : p∈directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (truth p))
      (chartDomain T \ Metric.ball (truth p) r) δ

```

### Shared Poisson windows

`Twopiece2PoissonWindows.lean`

```lean
theorem grid_counts {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c : ℝ} (h : Edge.EdgeLaw ν c 1) (sample : IIDSample P ν)
    {r : ℕ} (t : Fin (r+1) → ℝ≥0) (ht : Monotone t) (k : Fin r → ℕ) :
    Tendsto (fun n ↦ P.real {w | ∀ j : Fin r, ((Finset.range n).filter
      (fun i ↦ sample.obs i w∈Ioc ((t j.castSucc:ℝ)/(c*n)) ((t j.succ:ℝ)/(c*n)))).card=k j})
      atTop (𝓝 (stdExpSpace.real {w | ∀ j : Fin r,
        stdPoissonProcess (t j.succ) w-stdPoissonProcess (t j.castSucc) w=k j}))

theorem edge_mark_path_tight {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ}
    (h : Edge.EdgeLaw ν c 1) (sample : IIDSample P ν) {D : ℝ} (hD : 0≤D)
    (mark : ℝ → C(T,ℝ)) (hm : Measurable mark) (hc : ContinuousOn mark (Icc 0 D))
    (hz : ∀ u>D, mark u=0) :
    IsTightMeasureSet (range (fun n : ℕ ↦ P.map (fun w ↦
      ∑ i∈Finset.range n,mark (Edge.scale c 1 n*sample.obs i w))))

```

## Validation

Iterating Lean checks were run serially through the required CPU wrapper, nice -n 10, LEAN_NUM_THREADS=1 and 1200-second timeout. For the newly created dependency chain, temporary concatenated source checks under /tmp avoided an early umbrella build. The final integrated build checks actual separate modules.

| Check | Wall s | Peak RSS KiB | Exit |
|---|---:|---:|---:|
| Twopiece2NormalSeam | 3.39 | 1862296 | 0 |
| Twopiece2NormalConfine | 12.96 | 2233192 | 0 |
| Twopiece2UniformJoint | 3.11 | 1879348 | 0 |
| Twopiece2UniformProfile | 2.35 | 1834836 | 0 |
| Twopiece2HalfJoint | 3.43 | 1941048 | 0 |
| Twopiece2PoissonWindows | 3.3 | 1925148 | 0 |
| Twopiece2HeldUniformConfine (population/exclusion) | 2.55 | 2109796 | 0 |
| Twopiece2HeldUniformWindow | 7.06 | 2121284 | 0 |
| Twopiece2HeldUniformPeel | 4.02 | 2152052 | 0 |
| Twopiece2HeldUniformQuadratic | 2.57 | 1846352 | 0 |
| HeldUniformRate dependency chain (temporary) | 5.52 | 2203360 | 0 |
| HeldUniformDepth dependency chain (temporary) | 3.85 | 2183752 | 0 |
| HeldUniformLimit complete dependency chain (temporary) | 16.09 | 2342920 | 0 |

The vendored hasLaw_sub_stdPoissonProcess and indepFun_stdPoissonProcess_increments, the new grid_counts, and the complete held GED mle_limit report only propext, Classical.choice and Quot.sound on successful direct checks.

Final integrated build: **Build completed successfully (11,180 jobs)**,
exit 0, wall 380.45 s, peak RSS 1,970,392 KiB (GNU time on lake
and its children). The initial cache did not contain the newly merged
upstream Rateup/SupportEdge modules, so the integration also built
missing library modules. All 14 new modules were built individually
as part of the aggregate, including the held-GED dependency chain.
The aggregate reported the same axiom audits for grid_counts and
mle_limit. No Mathlib rebuild, cache update, or package build was
requested.

The umbrella was restored by a shell exit trap. The explicit
git diff --exit-code dev/lean/Asymptotics.lean returned zero.
At the first-pass validation, only the 14 new Lean files and this report remained untracked; these were subsequently integrated by the coordinator before the continuation.
All new modules are smaller than 1500 lines (total 3165 lines).
The final sources contain no sorry, admit, axiom or native_decide
declarations. No commit or board edits were made.

Integrated per-module build timings (from Lake; these do not
individually report memory): HalfJoint 3.3 s; HeldUniformConfine
2.0 s; HeldUniformPeel 3.8 s; HeldUniformQuadratic 2.5 s;
HeldUniformWindow 6.4 s; NormalConfine 18 s; NormalSeam 2.8 s;
HeldUniformDepth 2.8 s; HeldUniformRate 1.7 s; HeldUniformSharp
12 s; HeldUniformLimit 2.1 s; UniformJoint 2.5 s; UniformProfile
1.7 s; PoissonWindows 2.2 s.

### Continuation validation (fixed-SD, free-location GED)

All nine additional modules were checked in dependency order, using
`/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1` and
the prescribed Lean executable. The independent geometry and bound
checks, the deterministic joint-window comparison, and the final
estimator theorem all exited zero. The dependency builds completed
successfully (8,209 and 8,205 jobs respectively). The final individual
check of Twopiece2MovingUniformLimit exited zero and printed its
axiom audit without sorryAx.

**Final integrated build: Build completed successfully (11,254 jobs).**
Exit status 0, wall time 147.83 s, maximum resident set size
2,056,404 KiB (GNU time for the lake command). The command used
run4, nice 10, LEAN_NUM_THREADS=1 and a 1,200-second timeout.
All 23 TASK-682 modules (14 first-pass and nine continuation)
were temporarily imported in the Asymptotics umbrella. The final
build reported 2.3 s for MovingUniformRate, 2.5 s for
MovingUniformLimit and 1.9 s for the umbrella; additional modules
whose dependency builds were already up-to-date were replayed.
The theorem audit again printed only propext, Classical.choice
and Quot.sound for both complete GED limits. No axioms or
placeholder declarations were added. Continuation sources are
1,445 lines in total, the largest module 302 lines.
The umbrella was restored byte-for-byte by the exit trap;
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
There were no git-writing commands or board changes in this
continuation.

The remaining 45 rows are not closed by the two held-SD results.
In particular, the free-width uniform chart does not have the
quadratic gain used above, the half-family constraints do not
reduce to the midpoint geometry, and the ST normal-seam
compact C1 bound still lacks an integrable observation-tail
bound. The precise per-family missing arguments are recorded
above; they are mathematical proof obligations rather than
failed build tests. A green build must not be interpreted as
completing those estimator-limit rows.

## Final coverage ledger

The status column distinguishes complete results from intermediate proofs. Open means the estimator-limit obligation is not established, not incompatible.

| Family | Regime | Point | Status | Theorem or outstanding route |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | open | displaced_width_laplace; endpoint profile only |
| ged | mean | unif [atlas limit 2] | open | displaced_width_laplace; endpoint profile only |
| ged | mean+sd | unif [atlas limit 2] | lean | Twopiece2HeldUniformLimit.mle_limit |
| ged | sd | unif [atlas limit 2] | lean | Twopiece2MovingUniformLimit.mle_limit |
| sged | all free | unif [atlas limit 25] | open | displaced_width_laplace; endpoint profile only |
| sged | all free | right translated half-GED [atlas limit 26] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | all free | left translated half-GED [atlas limit 27] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean | unif [atlas limit 1] | open | displaced_width_laplace; endpoint profile only |
| sged | mean | right translated half-family [atlas limit 2] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean | left translated half-family [atlas limit 3] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+xi | unif [atlas limit 17] | open | displaced_width_laplace; endpoint profile only |
| sged | nu | right translated half-family [atlas limit 7] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu | left translated half-family [atlas limit 8] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | sd | right translated half-family [atlas limit 5] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | sd | left translated half-family [atlas limit 6] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | xi | unif [atlas limit 10] | open | displaced_width_laplace; endpoint profile only |
| sn | all free | hnorm [atlas limit 1] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| sn | all free | reflected translated half-normal [atlas limit 2] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| snorm | all free | hnorm [atlas limit 2] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| snorm | all free | reflected translated half-normal [atlas limit 3] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | hnorm [atlas limit 56] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | reflected translated half-normal [atlas limit 57] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | translated half-t [atlas limit 58] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean | hnorm [atlas limit 1] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean | ht [atlas limit 11] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+nu | ht [atlas limit 33] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+sd | hnorm [atlas limit 5] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+sd | ht [atlas limit 29] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | nu | ht [atlas limit 20] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | nu+sd | ht [atlas limit 39] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | sd | hnorm [atlas limit 3] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | sd | ht [atlas limit 16] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| st | all free | sn [atlas limit 1] | open | competitive_consistent; compact_gradient; joint remainder and symmetry |
| st | all free | ht [atlas limit 2] | open | ST selection tail and joint argmax outstanding |
| st | all free | reflected half-t [atlas limit 3] | open | ST selection tail and joint argmax outstanding |
| st | all free | hnorm [atlas limit 4] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| st | all free | reflected half-normal [atlas limit 5] | open | half_normal_selection; bulk/edge joint argmax outstanding |

**Total: 2 lean, 45 open, 0 rate-only, 0 incompatible.** No previously closed or parallel-task coverage credited.


## Continuation — 2026-12-05, free-width uniform and normal seam

Starting on master-containing branch c4c931ee, the earlier held-SD GED
limits were already imported and credited. This continuation adds 24
modules (3,736 lines) in new, distinct namespaces `Asymptotics.Twopiece3*`.
It establishes six additional **rate** rows, not six distributional
limits. No additional row is claimed lean. The distinction matters because
a maximum over finite coefficients need not exist, and a width-shape
limiting experiment on its closure cannot be replaced by a rate alone.

### GED: free SD, with mean free or held

Use natural half-width b, centre m, shape v, true centre μ and true
half-width ρ. The profile over positive width gives, with
S = Σ |(xᵢ−m)/ρ|ᵛ and τ=n/v,

    L_profile + n log(2ρ) = −n log Γ(1+1/v) + τ log(τ/S) − τ.

`Twopiece3FreeUniformProfile.profile_eq` checks this at actual
finite-shape likelihood; its competitive bound forces S < .75τ.
This is not the fixed-SD profile, and the fixed-SD logarithmic
scaling should not be used here. Comparison with the attainable
hard sample-range closure gives a finite-shape cutoff (for the
held centre the comparison uses the maximum absolute radius).
Compact finite-v exclusion uses the strict population gap for
every centre/scale, simultaneous side counts forcing a compact
profiled scale, and Wald. Large v is treated by geometric peeling,
separately for the left and right edge, using relative thresholds
.42 and grid ratio 20/19. Central powers ≤ .9ᵛ are negligible;
convexity forces the two location displacement factors to sum to
at least 1.9. Hence the sum of both side contributions exceeds
.75n/v uniformly in location, except on a probability O(1/B)
event for n/v≥B. These are actual sample inequalities, not
pointwise expansions.

At a competitive width maximum the power penalty is exactly n/v;
the sample endpoint limit and Gamma tangent then bound both location
and log-width at n-rate. This excludes large reciprocal-shape,
location, width and finite-shape escapes for such fits. The checked
rate is joint in (n(m−μ), n log(b/ρ), n/v).
In physical SD coordinates, b times the GED second-moment factor is
the SD; its Gamma tangent introduces a finite linear correction
on the n-scale, rather than a separate root-n component. A formal
reported-SD transfer and full joint limit are still outstanding.
There is no finite Gaussian information matrix for this experiment.

For the remaining local argmax, profiling the location balances
the left and right Poisson sums in the all-free case. Conditional
on all marks other than the lowest one, the resulting τ-profile
has the form C(τ) − cτ log(exp(−t/τ)+Σ exp(−uᵢ/τ)), where c=1
for fixed centre and c=1/2 for free centre after profiling. At
zero it is C(0)+ct. Its first-mark derivative is strictly decreasing
in τ, including the zero face, whenever t is below all other
marks. `first_mark_countable_ties` proves that at most countably
many t can give two distinct maximizing shapes. Remaining:
construct the Poisson conditional mark law, prove joint process
convergence including τ=0 and the moving support seam, establish
the closure/maximizer selection transfer, and apply window argmax.
These are necessary even after the newly proved tightness.

### SGED: all four uniform slices

Write total width W, join c, left fraction w=1/(1+ξ²).
The uniform support coordinates are c−wW and c+(1−w)W. The uniform
truth does not identify w. In particular, do not impose an
unjustified bound keeping w away from 0 or 1. The new shape
confinement holds simultaneously over **all** positive ratios.
The common uniform count bound for both tails, every u∈[0,1],
is N±(u)≥δ²nu−B, with failure ≤1/((1−δ)^3 B).
Layer cake gives, uniformly in c,w,
Σ distance(w,(xᵢ−c)/(b−a))ᵛ≥δ²n/(v+1)−2B.
On the other hand, comparison of any competitive width with its
profile gives an upper bound R(v)n/(v+1), with

    R(v) = (1+1/v) exp(−1−v log Γ(1+1/v)) ≤ r < 1.

Strict population leakage and compactness plus the Gamma tangent
prove the uniform gap. Choose δ²>r. This excludes n/v large
without optimizing W (thus it applies under held reported mean).
Endpoint geometry and a Gamma tangent then bound both support
endpoints at n-rate without a width-stationarity hypothesis.
Together the results cover all four slices at the rate level,
conditional on competitive likelihood against the true uniform.

The reported half-moment extension has derivative −γ/2, the second
moment −2γ/3, and the uniform variance extension is 1/12 with
derivative −γ/6, independent of w. The log SD correction has
derivative −γ. The support midpoint minus reported mean is
(1/2−h(v))(1−2w)W, with inverse-shape derivative
γ(1−2w)W/2. These derivatives are checked in
`Twopiece3SgedUniformChart`. Consequently held mean is a moving
constraint, not a fixed support midpoint unless w=1/2.
Free join/ratio also admits the exact GED rescaling of the
sample and the hard range witness. No information for unidentified
skew is asserted. Remaining: a process indexed by both endpoint
displacements and τ and (if free) w, including the w=0/1 corners;
the held-mean constraint limit; stochastic equicontinuity at
zero shape, conditional argmax uniqueness when w is free, and
the closure fit transfer. Fixed-ratio rows also still need the
limit. No held cusp slice at or below shape 1/2 was touched.

### ST at skew-normal

The preceding consistency and nonzero-slant information remain
valid; this continuation resolves the previously stated off-seam
observation-tail bound. The Student Mills ratio is uniformly
bounded by exp(3)(1+|z|) for inverse df∈[0,1]. The shape derivative
of the kernel is bounded by a common polynomial times the kernel.
For t≤1/16 the relative tail ratio has a polynomial factor in
the starting observation and inverse eighth power in displacement.
The integrated shape derivative is justified by an integrable
envelope; its negative-tail integral divided by the CDF is bounded
by C(1+z²)^12. This bound is for the actual Student CDF rather than
only its Gaussian seam, and is combined with the moving selection
argument and the observation derivative. It yields the explicit
joint Lipschitz theorem below. Arbitrarily high uniform polynomial
density decay also holds on shrinking inverse-shape neighborhoods
t≤1/(2N). These are the two ingredients needed to control the
population remainder and normalized density-ratio envelope.

`Twopiece3NormalDirect` constructs a globally measurable criterion
equal to the true log likelihood throughout the feasible direct
chart (m,σ,α,t), and C1 in an open local extension at each seam
observation. The new measurable extension therefore does not
silently replace negative inverse-shape observations by actual
densities. The checked existing information is that of
SkewStudentNormalInformation, in direct coordinates and positive
definite only for α≠0.

Remaining away from symmetry: identify the full direct derivative
with the four-coordinate score, turn the standardized Lipschitz
bound into a single physical-coordinate B∈L⁶ and the high-tail
bound into the integrable population likelihood-ratio envelope,
transfer the already checked consistency and normalization, and
instantiate `Chaining.nonsmooth_face_mle_limit`. This is a specific
remaining Lean proof obligation, not a missing external theorem.
At symmetry the information is singular and that regular-face route
does not apply. No root-n estimator theorem is claimed yet.

### Half-family faces

The earlier checked half-GED, two-piece half-Student and selection
half-normal crossing transforms remain available; none was
superseded in this continuation. The earlier half-family sections
above give the escape and peak envelopes and the chart restrictions.
For SGED all sixteen oriented half-family rows the surviving-side
nuisance experiment, constraint tangents, seam control, joint
localization and uniqueness are still unproved. This is especially
important when held constraints cancel first-order drift at the
Laplace shape. For SSTD and SNORM, the Student crossing transform
still requires coupling to the surviving width/shape likelihood
and its constraint drift (including normal corners and the df-two
escape). For SN/ST half-normal, the Gaussian selection transform
still requires global slant/join confinement and a simultaneous
mixed-rate argument. For ST half-t the Student CDF selection
transition is not the two-piece crossing penalty; even the
finite-df moving argument requires a separate two-region tail
estimate with the density of the surviving side at observations
of order one. The new near-normal Student CDF derivative envelope
does not establish that finite-df half-t result. Reflected cases
need the reflected chart transfer. Thus all these rows remain open.
No finite joint Gaussian information is asserted for a moving
support edge.

### Principal new checked statements

The following statements are copied from the new source files
(with proof bodies omitted). Names qualify through the module's
unique namespace.

**Twopiece3FreeUniformTight.competitive_coordinates_tight**

```lean
theorem competitive_coordinates_tight (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    ∀ η : ℝ≥0∞, 0<η → ∃ K>0, ∀ᶠ n : ℕ in atTop,
      P {w | ∃ m b v : ℝ, 0<b ∧ 1≤v ∧
        0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ) ∧
        (∀ a>0,kernelLogLik v (fun i : Fin n ↦ s.obs i w) m a≤
          kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b) ∧
        K<‖coordinates n μ ρ m b v‖}<η
```

**Twopiece3FreeUniformTight.finite_fit_rate**

```lean
theorem finite_fit_rate (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (0<(m.estimate n w).2.1 ∧ 1≤(m.estimate n w).2.2 ∧
      0≤kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 (m.estimate n w).2.1+
        (n:ℝ)*log (2*ρ) ∧
      ∀ a>0,kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 a≤
        kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 (m.estimate n w).2.1)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ coordinates n μ ρ (m.estimate n w).1 (m.estimate n w).2.1
      (m.estimate n w).2.2)
```

**Twopiece3SgedUniformTight.competitive_coordinates_tight**

```lean
theorem competitive_coordinates_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ K>0, ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ c W v w : ℝ, 0<W ∧ 1≤v ∧ w∈Ioo (0:ℝ) 1 ∧
        0≤freeShapeLogLik (fun i : Fin n ↦ s.obs i ω) w v c W+(n:ℝ)*log (b-a) ∧
        K<‖coordinates n a b c W v w‖}<η
```

**Twopiece3PoissonProfileUnique.first_mark_countable_ties**

```lean
theorem first_mark_countable_ties (u : ℕ→ℝ) {d c : ℝ}
    (hc : 0<c) (hu : ∀ i,d≤u i) (C : ℝ→ℝ) (K : Set ℝ)
    (hK : K⊆Ici 0)
    (hs : ∀ τ∈K, τ≠0 → Summable (fun i ↦ exp (-u i/τ))) :
    {t | t<d ∧ ∃ s∈K, ∃ τ∈K, s<τ ∧
      IsMaxOn (profile u c C t) K s ∧ IsMaxOn (profile u c C t) K τ}.Countable
```

**Twopiece3SgedUniformLayer.all_ratio_power_lower**

```lean
theorem all_ratio_power_lower {n : ℕ} (x : Fin n → ℝ) {a b B c w v k : ℝ}
    (hab : a<b) (hw : w∈Ioo (0:ℝ) 1) (hv : 1≤v) (hk : 0≤k)
    (hcount : ∀ r : Bool,∀ u∈Icc (0:ℝ) 1,
      k*(n:ℝ)*u-B≤finiteCount x (edge r a b u)) :
    (k*(n:ℝ))/(v+1)-2*B≤∑ i,(distance w (x i-c)/(b-a))^v
```

**Twopiece3UniformPopulation.uniform_relative_gap**

```lean
theorem uniform_relative_gap :
    ∃ r∈Ioo (0:ℝ) 1,∀ v≥1,relativeThreshold v≤r
```

**Twopiece3StudentCDFTail.logCDF_shape_score_bound**

```lean
theorem logCDF_shape_score_bound :
    ∃ C≥0,∀ s∈Ioo (0:ℝ) (1/16),∀ z : ℝ,
      |deriv (fun t ↦ log (ordinaryCDFExt t z)) s|≤C*(1+z^2)^12
```

**Twopiece3StudentHighTail.kernel_high_tail**

```lean
theorem kernel_high_tail {N : ℕ} (hN : 0<N) {s : ℝ}
    (hs : s∈Icc (0:ℝ) (1/(2*(N:ℝ)))) (x : ℝ) :
    kernelExt s x≤kernelExt s 0*(2*(N:ℝ))^N/(1+x^2)^N
```

**Twopiece3NormalStandardLip.extension_lipschitz**

```lean
theorem extension_lipschitz {A : ℝ} (hA : 1≤A) :
    ∃ C≥0,∀ Z≥1,∀ t∈Icc (0:ℝ) (1/32),∀ s∈Icc (0:ℝ) (1/32),
      ∀ a b x y : ℝ, |a|≤A → |b|≤A → |x|≤Z → |y|≤Z →
      |extension (t,(a,x))-extension (s,(b,y))|≤
        C*(1+Z^2)^12*(|t-s|+|a-b|+|x-y|)
```

**Twopiece3NormalDirect.ell_C1**

```lean
theorem ell_C1 {p : N} (hp : p∈directDomain) (x : ℝ) :
    ContDiffAt ℝ 1 (ell x) (truth p)
```

### Continuation validation

Every new module was checked through the Lean CPU wrapper with
`nice -n 10` and `LEAN_NUM_THREADS=1`; audited main declarations
report only propext, Classical.choice, Quot.sound. No sorry,
admit, axiom or native_decide declarations in the new files.
The first temporary umbrella attempt misplaced imports after the
public section and failed; corrected placement before the public
section, retaining the existing Twopiece2 imports unchanged.
The corrected aggregate run completed successfully (11,304 jobs),
11.91 seconds wall time (umbrella 1.8 seconds), peak RSS
1,674,512 KiB as reported by GNU time. Dependencies already built
during iteration were replayed. The umbrella was restored and
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
No git-writing, board, coverage or protected source modifications.

A final independent wrapper invocation through /tmp/umvl-cpu/run4
(with the same single-thread setting) also completed successfully
(11,304 jobs), 6.78 seconds wall, peak RSS 915,888 KiB, exit 0.
Temporary imports were again removed.

### Updated coverage ledger (this supersedes the prior ledger)

| Family | Regime | Point | Status | Theorem or outstanding route |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | rate | Twopiece3FreeUniformTight.finite_fit_rate; local argmax outstanding |
| ged | mean | unif [atlas limit 2] | rate | Twopiece3FreeUniformTight.finite_fit_rate; local argmax outstanding |
| ged | mean+sd | unif [atlas limit 2] | lean | Twopiece2HeldUniformLimit.mle_limit |
| ged | sd | unif [atlas limit 2] | lean | Twopiece2MovingUniformLimit.mle_limit |
| sged | all free | unif [atlas limit 25] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; local argmax outstanding |
| sged | all free | right translated half-GED [atlas limit 26] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | all free | left translated half-GED [atlas limit 27] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean | unif [atlas limit 1] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; local argmax outstanding |
| sged | mean | right translated half-family [atlas limit 2] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean | left translated half-family [atlas limit 3] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+xi | unif [atlas limit 17] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; local argmax outstanding |
| sged | nu | right translated half-family [atlas limit 7] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu | left translated half-family [atlas limit 8] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | sd | right translated half-family [atlas limit 5] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | sd | left translated half-family [atlas limit 6] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | xi | unif [atlas limit 10] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; local argmax outstanding |
| sn | all free | hnorm [atlas limit 1] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| sn | all free | reflected translated half-normal [atlas limit 2] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| snorm | all free | hnorm [atlas limit 2] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| snorm | all free | reflected translated half-normal [atlas limit 3] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | hnorm [atlas limit 56] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | reflected translated half-normal [atlas limit 57] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | translated half-t [atlas limit 58] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean | hnorm [atlas limit 1] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean | ht [atlas limit 11] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+nu | ht [atlas limit 33] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+sd | hnorm [atlas limit 5] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+sd | ht [atlas limit 29] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | nu | ht [atlas limit 20] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | nu+sd | ht [atlas limit 39] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | sd | hnorm [atlas limit 3] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | sd | ht [atlas limit 16] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| st | all free | sn [atlas limit 1] | open | Twopiece3NormalDirect.ell_C1; Twopiece3NormalStandardLip.extension_lipschitz; direct-chart envelope transfer and limit outstanding |
| st | all free | ht [atlas limit 2] | open | ST selection tail and joint argmax outstanding |
| st | all free | reflected half-t [atlas limit 3] | open | ST selection tail and joint argmax outstanding |
| st | all free | hnorm [atlas limit 4] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| st | all free | reflected half-normal [atlas limit 5] | open | half_normal_selection; bulk/edge joint argmax outstanding |


**Total: 2 lean, 6 rate, 39 open, 0 incompatible (47 targeted rows).** The six new rate rows are not complete estimator limits.

## Continuation (2026-12-05, after c11071de)

This continuation closes the GED uniform row with mean held and SD free, including the hard uniform escape. The five other rate rows remain rate results.

### GED, mean held: complete estimator limit

At true uniform support [μ−ρ, μ+ρ], the sample marks −n log(|X−μ|/ρ) are exactly independent exponentials of rate 1/n. The finite width profile is exact, including at inverse shape zero. The ordered marks have decreasing-rate exponential race gaps n/(n−i) times independent unit exponentials. Under this coupling the finite profile converges uniformly on compact shape windows, including the hard seam, via a summable geometric tail majorant. The limiting profile is F(τ)=u₀+(γ−1)τ+τ log τ−τ log(1+Σᵢ≥1 exp(−(uᵢ−u₀)/τ)), F(0)=u₀, with unit-rate Poisson arrival times uᵢ. Compact uniqueness uses a countable exceptional set for the second mark and an absolutely continuous shear of the first two gaps; coercivity uses the SLLN shot-noise lower bound. Previous n-rate tightness controls large inverse shape; exact width profiling eliminates escaping widths. The hard uniform is an admissible competitor, not a positive-shape approximation. The reported SD is b times the existing GED sdFactor at positive shape and b/√3 at zero. Its log-scale correction is −γτ; the resulting reported log-SD mark is −τ*−F(τ*). This is a nonregular face, not Fisher-information asymptotics.

The existing compact argmax and marked-window transfer theorems give the estimator limit; the attained value is included by a bounded continuous encoding in the compact product. The only fit assumption is that failure of exact extended competitive maximization has probability tending to zero. No unproved path convergence, uniqueness or localization hypothesis remains.

**Twopiece4GedHeldMLE.mle_physical_limit**

```lean
theorem mle_physical_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (physicalTuple ρ m) atTop
      (fun z ↦ (globalShape z,(ρ/sqrt 3)*(-globalShape z-globalProfile z (globalShape z)))) (fun _ ↦ P) law
```

**Twopiece4GedHeldMLE.mle_reported_limit**

```lean
theorem mle_reported_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (reportedTuple ρ m) atTop
      (fun z ↦ (globalShape z,-globalShape z-globalProfile z (globalShape z))) (fun _ ↦ P) law
```

**Twopiece4GedGlobalPoisson.global_unique_ae**

```lean
theorem global_unique_ae : ∀ᵐ z ∂law,∃ t≥0,IsMaxOn (globalProfile z) (Ici 0) t ∧
    ∀ u≥0,IsMaxOn (globalProfile z) (Ici 0) u→u=t
```

**Twopiece4GedPathLaw.sample_path_limit**

```lean
theorem sample_path_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (samplePath R s) atTop (poissonPath R hR) (fun _ ↦ P) law
```

The exact fit event uses the predicate below, evaluated at the sample and estimator.

```lean
def closedFit {n : ℕ} (x : Fin n→ℝ) (μ b t : ℝ) : Prop :=
  0<b ∧ t∈Icc (0:ℝ) 1 ∧
  (t=0 → ∀ i,|x i-μ|≤b) ∧
  (∀ a>0,∀ v≥1,kernelLogLik v x μ a≤value x μ b t) ∧
  (∀ a>0,(∀ i,|x i-μ|≤a)→ -(n:ℝ)*log (2*a)≤value x μ b t)
```

### GED all free and SGED uniform

In total-width units, effective shape coordinates are p=wτ and q=(1−w)τ for ratio w. The limiting free-join profile separates into two edge profiles, with q=kp for fixed ratio. Independent-edge scalar global existence and uniqueness are proved; in the free ratio problem the effective optimizers separate. Raw skew is unidentified at p=q=0. Competitive positive-shape fits satisfy τ≥1, leaving an isolated hard component. Exact sample side labels are independent Bernoulli marks and conditional log-radii have the same exponential law on either side. The finite marked race representation preserves the iid sign law for symmetric measurable tests.

**Twopiece4TwoEdgeProfile.fixedRatioGlobal_unique**

```lean
theorem fixedRatioGlobal_unique (k : ℝ) (hk : 0<k) :
    ∀ᵐ z ∂law.prod law,∃ p≥0,IsMaxOn (fixedRatioGlobal k z) (Ici 0) p ∧
      ∀ q≥0,IsMaxOn (fixedRatioGlobal k z) (Ici 0) q→q=p
```

**Twopiece4MarkedRace.marked_arrivals_lintegral**

```lean
theorem marked_arrivals_lintegral (n : ℕ) {r w : ℝ} (hr : 0<r) (hw : w∈Icc (0:ℝ) 1)
    (F : ((Fin n→Bool)×(Fin n→ℝ))→ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin n)) z,F (z.1 ∘ e,z.2 ∘ e)=F z) :
    (∫⁻ x,∫⁻ s,F (s,arrivals n r x) ∂signProduct n w ∂product n 1)=
      ∫⁻ x,∫⁻ s,F (s,x) ∂signProduct n w ∂product n r
```

**Twopiece4MovingPower.localLog_uniform**

```lean
theorem localLog_uniform {u : ℕ→ℝ} {v : ℝ} (hu : Tendsto u atTop (𝓝 v))
    {D a R : ℝ} (hD : 0≤D) (ha : 0<a) :
    TendstoUniformlyOn (localLog u) (fun q ↦ (q.1-v)/q.2) atTop
      (Icc (-D) D ×ˢ Icc a R)
```

Remaining for GED all free and SGED fixed xi: uniform summable tail bound for displaced marks including central observations crossing the join, and identification of two thinned radial races with independent unit-rate physical edge processes. The per-mark uniform positive-shape convergence is proved, but not convergence of the complete sample likelihood path. Joint hard extrema must also be transferred. SGED all free adds escape control near width ratios 0 and 1 and hard-face nonidentification. Mean-held SGED adds the limiting reported mean constraint coupling edge displacement and shape; unconstrained uniqueness does not solve it. The existing window argmax tools can only transfer the estimator once these claims are proved. No new closure is claimed for these five rows.

### ST and half-family faces

No new ST or half-family theorem in this continuation. Direct-chart C¹ and standard polynomial-Lipschitz bounds from Twopiece3 remain checked; the integrable envelope transfer and finite-information limit remain open. Prior crossing expansions and selection tails do not yet give the joint bulk/constraint argmax. No held cusp slices were touched.

### Validation

Fourteen new modules: Twopiece4UniformGap, UniformSoftmin, GedMarkProfile, ExponentialRace, GedRaceConvergence, GedProfilePath, GedPathLaw, GedGlobalPoisson, GedHeldArgmax, GedHeldMLE, TwoEdgeProfile, SgedMarkedUniform, MarkedRace, MovingPower (all Twopiece4-prefixed). All main axiom audits report only propext, Classical.choice, Quot.sound. The aggregate single-thread /tmp/umvl-cpu/run build completed successfully (11440 jobs), 15.36 s wall, peak RSS 1,677,096 KiB, exit 0, with iterative dependencies replayed. Temporary imports removed; git diff --exit-code dev/lean/Asymptotics.lean returned zero. No commits, board, coverage, vendor or existence-library edits.

### Updated coverage ledger (this supersedes the prior ledger)

| Family | Regime | Point | Status | Theorem or outstanding route |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | rate | Twopiece3FreeUniformTight.finite_fit_rate; moving-join/constraint path convergence and estimator argmax outstanding |
| ged | mean | unif [atlas limit 2] | lean | Twopiece4GedHeldMLE.mle_physical_limit |
| ged | mean+sd | unif [atlas limit 2] | lean | Twopiece2HeldUniformLimit.mle_limit |
| ged | sd | unif [atlas limit 2] | lean | Twopiece2MovingUniformLimit.mle_limit |
| sged | all free | unif [atlas limit 25] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; moving-join/constraint path convergence and estimator argmax outstanding |
| sged | all free | right translated half-GED [atlas limit 26] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | all free | left translated half-GED [atlas limit 27] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean | unif [atlas limit 1] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; moving-join/constraint path convergence and estimator argmax outstanding |
| sged | mean | right translated half-family [atlas limit 2] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean | left translated half-family [atlas limit 3] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | mean+xi | unif [atlas limit 17] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; moving-join/constraint path convergence and estimator argmax outstanding |
| sged | nu | right translated half-family [atlas limit 7] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu | left translated half-family [atlas limit 8] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | sd | right translated half-family [atlas limit 5] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | sd | left translated half-family [atlas limit 6] | open | ged_crossing_joint; bulk/constraint argmax outstanding |
| sged | xi | unif [atlas limit 10] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; moving-join/constraint path convergence and estimator argmax outstanding |
| sn | all free | hnorm [atlas limit 1] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| sn | all free | reflected translated half-normal [atlas limit 2] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| snorm | all free | hnorm [atlas limit 2] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| snorm | all free | reflected translated half-normal [atlas limit 3] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | hnorm [atlas limit 56] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | reflected translated half-normal [atlas limit 57] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | translated half-t [atlas limit 58] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean | hnorm [atlas limit 1] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean | ht [atlas limit 11] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+nu | ht [atlas limit 33] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+sd | hnorm [atlas limit 5] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | mean+sd | ht [atlas limit 29] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | nu | ht [atlas limit 20] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | nu+sd | ht [atlas limit 39] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | sd | hnorm [atlas limit 3] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| sstd | sd | ht [atlas limit 16] | open | student_crossing_joint; bulk/constraint argmax outstanding |
| st | all free | sn [atlas limit 1] | open | Twopiece3NormalDirect.ell_C1; Twopiece3NormalStandardLip.extension_lipschitz; direct-chart envelope transfer and limit outstanding |
| st | all free | ht [atlas limit 2] | open | ST selection tail and joint argmax outstanding |
| st | all free | reflected half-t [atlas limit 3] | open | ST selection tail and joint argmax outstanding |
| st | all free | hnorm [atlas limit 4] | open | half_normal_selection; bulk/edge joint argmax outstanding |
| st | all free | reflected half-normal [atlas limit 5] | open | half_normal_selection; bulk/edge joint argmax outstanding |


**Total: 3 lean, 5 rate, 39 open, 0 incompatible (47 targeted rows).** The five remaining rate rows are not complete estimator limits.
