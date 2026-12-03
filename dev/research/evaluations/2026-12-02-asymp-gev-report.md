# GEV negative-shape Poisson regime — TASK-653

2026-12-02 · completed continuation (2026-12-03)

**Result: the full global-maximizer joint limit is proved.** Both prior
open obligations (local strict concavity and mixed-rate oracle difference)
are discharged, with the latter obtained via a feasible hybrid-oracle
comparison. The source has been split into independently checkable
modules. No admitted declarations or unproved model-specific
probabilistic hypotheses remain. The exact translated result
global_joint_limit_at allows arbitrary true upper endpoint and positive
physical distance scale.

## 1. Result and normalization

Let the original coordinates be \((\mu,\sigma,\xi)\), with \(\sigma>0\)
and \(-1\leq\xi\leq1\). At negative shape the chart and its inverse are
\[
(e,a,\alpha)=(\mu-\sigma/\xi,-\sigma/\xi,-1/\xi),\qquad
(\mu,\sigma,\xi)=(e-a,a/\alpha,-1/\alpha).
\]

At truth \(e_0\), the distances \(d=e_0-X\) have CDF
\(1-\exp[-(d/a_0)^{\alpha_0}]\) for \(d\geq0\). Their density on \(d>0\)
is \(\alpha_0 a_0^{-\alpha_0}d^{\alpha_0-1}\exp[-(d/a_0)^{\alpha_0}]\).

For \(1<\alpha_0<2\) (equivalently \(-1<\xi_0<-1/2\)), for every
measurable sequence of exact global selections on the full original fit
domain, the proved limit is
\[
\left(\frac{n^{1/\alpha_0}}{a_0}(\hat e-e_0),
 \sqrt n(\hat a-a_0,\hat\alpha-\alpha_0)\right)
\Rightarrow U\otimes N(0,I^{-1}).
\]

Here \(I\) is the positive-definite information of the actual
two-dimensional known-endpoint physical-scale and shape score. \(U\) is
the canonical Poisson root from PowerBeta/Edge, of intensity
\(\alpha_0y^{\alpha_0-1}\,dy\).
**The Edge coefficient is the CDF coefficient \(c=a_0^{-\alpha_0}\),
not the density coefficient \(\alpha_0a_0^{-\alpha_0}\).**
The checked equality is Edge.scale c α n = n^(1/α)/a; no additional
factor of \(\alpha_0^{1/\alpha_0}\) is appropriate.

The fit domain includes the Gumbel seam and the closed shape contact at
\(\xi=-1\); the compactification/consistency proof does not restrict
the original fitted domain to negative shapes. The result assumes
exact global maximizers and a measurable sequence, as requested.
It does not assert numerical fitter certification, or the existence
of an all-free sequence beyond the GlobalFitsAt premise. Both exact
oracle selectors are constructed measurably.

The optional reported-coordinate inference is now also proved, including
exact chart maps and arbitrary location shift. The ordinary root-n
limit is the Gaussian image with covariance \(J I^{-1}J^T\), where
\[
J=\begin{pmatrix}-1 & 0\\
 1/\alpha_0 & -a_0/\alpha_0^2\\
 0 & 1/\alpha_0^2\end{pmatrix},
\]
because the endpoint error is of smaller order than \(n^{-1/2}\).
The theorem reported_joint_limit_at states this ordinary-scale law as
the explicit linear image of the two-dimensional Gaussian, with no
additional assumptions.

## 2. Evidence across the Smith-write steps

### 2.1 Edge law and normalization — closed

The Weibull extreme law from Threshold is identified with the actual
distance density by equality on half-lines and FTC. Edge.gev_tail_ratio
and Edge.gev_density_ratio provide the proper power edge and density
ratios. Edge.fractional_crossing and inverse-moment integrability
are used directly. Exact Gamma integration gives distance moments for
powers greater than minus the truth shape: in particular the inverse
first moment, the square-integrable smooth endpoint score, and the
negative power needed for the score perturbation. Gamma recurrence
identifies the exact centering of the smooth score.

### 2.2 Full-domain global consistency — closed

The full GEV density is bounded by \(2/\sigma\), and satisfies an
inverse-square tail envelope uniform across the library shape range
and its Gumbel seam. The sharper tail bound is obtained through a
hyperbolic-sine inequality, not pointwise continuity in shape alone.
Three separated fixed probability bands exclude small-scale escape
uniformly over location; the scale bound excludes large scale; the
tail envelope excludes diverging location with scale confined.
The extended log-gap contrast treats zeros of candidate densities
correctly.

The full model is normalized and identifiable through its inverse
exponential transform (including the zero-shape member). The actual
density is jointly upper semicontinuous on the domain. Compact
projection makes local density suprema measurable; strict square-root
affinity yields an integrable compact neighborhood envelope with a
strict expected contrast gap. Finite-cover separation and Confine's
consistent_of_positive_excludes assemble consistency for every exact
global selection. No compact restriction on the fit is used as a
hypothesis.

### 2.3 Local concavity — closed

Concavity is in the chart \((e,w,\beta)=(e,\log a,\alpha)\), not in
physical scale. Write \(D_i=e+d_i\), \(A_i=\log D_i-w\), and
\(T_i=\exp(\beta A_i)\). The checked negative second directional
derivative for direction \((x,y,z)\) is
\[
\sum_i \left[
 \frac{z^2}{\beta^2}
 +\{(\beta-1)+\beta(\beta-1)T_i\}\frac{x^2}{D_i^2}
 +T_i(-\beta y+zA_i)^2
 +2\frac{x}{D_i}\{T_i\beta(-\beta y+zA_i)-(1-T_i)z\}
 +2(1-T_i)zy
\right].
\]

Uniform inverse-square divergence on small feasible boxes follows
from fixed distance bands and the strong law. The squared reciprocal
sum divided by \(n\sum D_i^{-2}\) can be made arbitrarily small
uniformly there (split observations into a rare near band and its
complement). The smooth cross terms \(T_i/D_i\) and \(T_i|A_i|/D_i\)
have an integrable polynomial envelope when \(\beta\geq 1+\gamma\)
for fixed \(\gamma>0\). The empirical \(T_i\) mean stays close to one
on a small box by the uniform strong law. An interior probability-one-half
band supplies nuisance coercivity. The quantitative Schur-complement
inequality leaves a fixed margin: on a sufficiently small deterministic
feasible box, almost surely eventually, the negative directional
curvature dominates
\[
c_*\left[(\sum_iD_i^{-2})x^2+n(y^2+z^2)\right]
\]
for \(c_*>0\); it also dominates \(c_*n(x^2+y^2+z^2)\).
These are actual sample inequalities, not assumed bounds.

Strict concavity follows by restricting to affine lines and applying
the second derivative criterion. For probability, strict failure of the
quantitative ordinary curvature bound is open in the finite observation
vector, and measurable versions of that finite sample provide the
required good events. This proves the precise high-probability
strict-concavity statement.

### 2.4 Oracle limits and global transfer — closed

For the endpoint oracle the actual score is the compensated
inverse-distance edge score plus the centered smooth power term.
The shifted remainder is controlled by an integrable negative power
and \(n/r_n^2\to0\); the centered unshifted term by variance and
Chebyshev. Monotone.root_tail, Monotone.limit_of_crossings, the
generic fractional edge crossing theorem, and the non-atomic Poisson
root give the endpoint oracle limit. Exact finite oracle attainment
and a measurable crossing-based selection are proved.

At held endpoint, log distance is a regular Gumbel location-scale
law. The relevant source parameter set is convex, with the true
shape in its interior. Restricted regular likelihood theory and
explicit score/information maps give the physical two-dimensional
nuisance oracle linearization. All score moments and information
positivity are checked from the actual law. The profiled likelihood
on nonconstant samples attains its maximum; a least maximizing
shape selector is measurable. This constructs an exact nuisance
oracle on the requisite restricted domain.

The remaining problem from the prior continuation was transfer from the
two ideal oracles to the all-free fit. The completed proof uses a
**feasible hybrid oracle**, rather than the scalar two-score absorption
of the GPD proof. Let \(b\) be the endpoint oracle and
\(v=(v_a,v_\alpha)\) the nuisance oracle. The hybrid point is
\((b,\log v_a,v_\alpha)\). Its scores need not vanish, but the
held-coordinate oracle scores vanish exactly. The mixed derivative is
\[
C_i(y,z)=\{z(1-T_i)-\beta T_i(-\beta y+zA_i)\}/D_i.
\]
At the stationary endpoint oracle,
\((\alpha_0-1)\sum D_i^{-1}=\alpha_0\sum T_i/D_i\);
the smooth envelope therefore bounds the reciprocal sum there by
a deterministic multiple of \(n\) almost surely eventually.
At the true endpoint the reciprocal first moment is finite, and
the strong law gives the analogous bound. On the segment between
them the reciprocal sum is bounded by the larger endpoint sum;
no uniform inverse-moment bound at arbitrary near-support gaps is
assumed. Mean-value comparison of each held score along its
changing coordinates bounds the hybrid residual by a constant times
\[
 n\{|x|(|\log v_a-\log a_0|+|v_\alpha-\alpha_0|)
       +|b|(|y|+|z|)\}.
\]

For \(r_n=\operatorname{Edge.scale}(c,\alpha_0,n)\), the paired oracle
law and the generic lower-endpoint minimum limit give tightness of
\(r_nb\), the ordinary nuisance oracle errors, and \(r_n\min d_i\).
Since \(\sqrt n/r_n\to0\), the scaled hybrid directional score
is negligible on a fixed mixed-rate sphere. The quantitative curvature
has order one there: a smallest-distance observation satisfies
\(r_n(b+d_j)=O_p(1)\), and the shortened segment moves its endpoint
by at most a fixed multiple of \(1/r_n\).

If a consistent global fit were outside the mixed-rate sphere of
radius \(\epsilon\) about the hybrid, shorten its feasible segment to
that sphere. The second-derivative margin and the vanishing initial
score force a strict likelihood drop there, by the checked line-drop
lemma. Concavity and global exact maximality force the reverse
inequality. This deterministic localization, oracle tightness, and
almost-sure eventual empirical bounds yield the logscale oracle
difference in probability. In particular, no full-fit root-n rate
or endpoint-rate localization is assumed before establishing it.

The GPD proof's measurable-good-event lemma
GPDJoint.failure_tendsto_of_ae_eventually is reused for the measurable
intersection of the error, tightness and consistency events, avoiding
an assumption of measurability of arbitrary uniform-in-parameter
empirical events. The physical-scale conversion is Lipschitz on the
local logscale region and gives oracle_transfer exactly as requested.
A separate checked cross-gap/absorption module records direct GPD-style
algebra, although the hybrid localization is the route used in the
final theorem.

### 2.5 Joint independence and equivariance — closed

The actual endpoint oracle is coupled to the actual inverse-information
nuisance score through the Edge finite-window mixed characteristic
identity. Bounded-window crossings approximate the compensated edge
crossing; the smooth score remainder vanishes and the root has no
atoms. Mixed tails and characteristic functions determine the full
product weak limit, including zero-mass tails. Slutsky replaces the
regular score by the actual nuisance oracle, and a second Slutsky
step uses the proved global oracle-difference transfer. Translation
of original location, with exact invariance of the full fitted
density and domain, gives the theorem for arbitrary true endpoint.
No marginal-only inference of independence is made.

### 2.6 Reported coordinates — closed

The ordinary-scale chart limit follows by continuous mapping of the
mixed-rate law and Slutsky: tightness of the endpoint coordinate and
the proved ratio of the ordinary to edge scales make its root-n
component vanish in probability. The inverse chart has a checked
Fréchet derivative, represented by reportedDerivative, and
Reparam.delta_method maps the chart limit to the explicit three-dimensional
Gaussian image above. Since nonzero fitted shape holds with probability
tending to one (from chart consistency), the inverse chart agrees with
the original exact fit at the needed asymptotic scale. No extra
assumption of a negative fitted shape is introduced.

## 3. Source organization

All files are new Lean modules under dev/lean/Asymptotics/Endpoint/.
They retain the Asymptotics.Endpoint.GEV namespace.

| Module | Responsibility |
|---|---|
| GEVEdge | Distance law, edge normalization, generic window and fractional limits |
| GEVModel | Full density/domain, chart, normalization and identifiability |
| GEVScore | Endpoint score, Gamma moments, nuisance law and score CLT |
| GEVConfine | Escape envelopes, compact separation, full consistency |
| GEVLocal | Exact derivatives, reciprocal/smooth cross envelopes, block algebra |
| GEVLocalUniform | Uniform quantitative mixed Hessian margin |
| GEVConcavity | Deterministic directional second-derivative criterion |
| GEVLocalProb | Measurable finite-data curvature events, high-probability strict concavity |
| GEVOracle | Endpoint oracle selection, crossing and edge/bulk mixed limit |
| GEVNuisance | Exact known-endpoint nuisance oracle and linearization |
| GEVLimit | Measurable existence of both oracles and paired independent limit |
| GEVCross | Exact cross score and uniform empirical cross envelopes |
| GEVCompare | Score comparisons, line drop and hybrid residual estimates |
| GEVLocalization | Deterministic mixed-rate localization, scaled residual algebra |
| GEVStationary | Log chart, finite fit feasibility and oracle stationarity |
| GEVRates | Minimum tightness, rate comparison, chart consistency and log Lipschitz bound |
| GEVGlobal | Full fit/oracle logscale difference |
| GEVGlobalLimit | Physical difference, final joint law and arbitrary-endpoint shift |
| GEVTransfer | Auxiliary direct cross-gap and absorption inequalities |
| GEVReported | Ordinary-scale chart limit, inverse-chart differential, reported-coordinate law |

## 4. Main checked statements (verbatim Lean signatures)

The selected signatures below are copied from the new modules. Model
definitions and remaining auxiliary lemmas are in the cited modules.

### GEVEdge

```lean
theorem edgeLaw {a α : ℝ} (ha : 0 < a) (hα : 0 < α) :
    Edge.EdgeLaw (distanceLaw a α) (coefficient a α) α
```

```lean
theorem edgeDensity {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    Edge.EdgeDensity (distanceLaw a α) (coefficient a α) α (distanceDensity a α)
```

```lean
theorem scale_eq {a α : ℝ} (ha : 0 < a) (hα : 0 < α) (n : ℕ) :
    Edge.scale (coefficient a α) α n = (n:ℝ)^α⁻¹ / a
```

### GEVModel

```lean
theorem density_integral {p : Param} (hp : p ∈ fitDomain) :
    (∫ d,density d p)=1
```

```lean
theorem density_identifiable {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
    (h : volume.withDensity (fun d ↦ ENNReal.ofReal (density d p)) =
      volume.withDensity (fun d ↦ ENNReal.ofReal (density d q))) : p = q
```

### GEVScore

```lean
theorem distance_moment {a α β : ℝ} (ha : 0 < a) (h1 : 1 < α) (hβ : -α < β) :
    (∫ d, d^β ∂distanceLaw a α) =
      (coefficient a α)^(-β / α) * Real.Gamma ((β+α)/α)
```

```lean
theorem endpoint_mean {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    (∫ d, powerScore a α d ∂distanceLaw a α) =
      (α-1)*(∫ d, d⁻¹ ∂distanceLaw a α)
```

```lean
theorem power_remainder {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n, powerScore a α
        (s.obs i ω+v/Edge.scale (coefficient a α) α n))-
        (n:ℝ)*(∫ d, powerScore a α d ∂distanceLaw a α)) /
        Edge.scale (coefficient a α) α n) atTop (fun _ ↦ 0)
```

```lean
theorem nuisance_moments {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    MemLp (nuisanceScore a α) 2 (distanceLaw a α) ∧
    (∫ d, nuisanceScore a α d ∂distanceLaw a α) = 0 ∧
    (information a α).PosDef
```

```lean
theorem nuisance_score_clt {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    TendstoInDistribution
      (fun n ω ↦ Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information a α)⁻¹)
```

### GEVConfine

```lean
theorem confinement {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ fitDomain ∧
      ∃ δ > 0, Excludes P (gap s) (fitDomain \ K) δ
```

```lean
theorem compact_separation {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (K : Set Param)
    (hK : IsCompact K) (hdom : K ⊆ fitDomain) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (gap s)
      (K ∩ {p | ε ≤ dist p (unchart (0,a,α))}) δ
```

```lean
theorem consistency {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart (0,a,α))
```

### GEVLocal

```lean
theorem uniform_inverse_square {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (B : ℝ) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2
```

```lean
theorem uniform_inverse_cross {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∑ i ∈ Finset.range n,(e+s.obs i ω)⁻¹)^2 ≤
        η*(n:ℝ)*(∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2)
```

```lean
theorem smooth_cross_envelope {D β w γ W L : ℝ}
    (hD : 0 < D) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 2)
    (hw : |w| ≤ W) (hL : 1 ≤ L) (hDL : D ≤ L) :
    let T := Real.exp (β*(Real.log D-w))
    T/D ≤ Real.exp (2*W)*L ∧
    T/D*|Real.log D-w| ≤ Real.exp (2*W)*(1/γ+L^2+W*L)
```

```lean
theorem band_nuisance_bound {β : ℝ} (hβ : 1 ≤ β) (hβ2 : β ≤ 2)
    {n : ℕ} (T A : ℕ → ℝ) (S : Finset ℕ) (hS : S ⊆ Finset.range n)
    {k M : ℝ} (hk : 0 < k) (hM : 0 ≤ M) (hT : ∀ i < n, 0 ≤ T i)
    (hband : ∀ i ∈ S, k ≤ T i ∧ |A i| ≤ M)
    (hcount : (n:ℝ)/4 ≤ S.card) (y z : ℝ) :
    let lam0 := min (k/8) (1/(8*M^2+4))
    lam0*(n:ℝ)*(y^2+z^2) ≤
      (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2
```

```lean
theorem curvature_of_blocks {n : ℕ} (D T A : ℕ → ℝ) {β γ lam C : ℝ}
    (hn : 0 < n) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 2)
    (hlam : 0 < lam) (hC : 0 ≤ C)
    (hD : ∀ i < n, 0 < D i) (hT : ∀ i < n, 0 ≤ T i)
    (hblock : ∀ y z : ℝ, lam*(n:ℝ)*(y^2+z^2) ≤
        (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2)
    (hmean : |(n:ℝ)-∑ i ∈ Finset.range n,T i| ≤ lam*(n:ℝ)/2)
    (hS : ∑ i ∈ Finset.range n,T i/D i ≤ C*(n:ℝ))
    (hSA : ∑ i ∈ Finset.range n,T i/D i*|A i| ≤ C*(n:ℝ))
    (hQ : (68*C^2+1)*(n:ℝ) ≤ γ*lam/16*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (hV : (∑ i ∈ Finset.range n,(D i)⁻¹)^2 ≤
        γ*lam/32*(n:ℝ)*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (x y z : ℝ) (hnz : x ≠ 0 ∨ y ≠ 0 ∨ z ≠ 0) :
    (γ*(∑ i ∈ Finset.range n,(D i)⁻¹^2)/2)*x^2+lam*(n:ℝ)/4*(y^2+z^2) <
      ∑ i ∈ Finset.range n,
      (z^2/β^2+((β-1)+β*(β-1)*T i)*(x/D i)^2+
       T i*(-β*y+z*A i)^2+
       2*(x/D i)*(T i*β*(-β*y+z*A i)-(1-T i)*z)+2*(1-T i)*z*y)
```

### GEVLocalUniform

```lean
theorem uniform_lineCurvature_mixed {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, δ < (α-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧
      ∀ q p : Param, dist q (0,Real.log a,α) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      (c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) ∧
      (c*((∑ i ∈ Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p)
```

### GEVLocalProb

```lean
theorem local_concavity {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, Tendsto (fun n ↦ P {ω |
      ¬ StrictConcaveOn ℝ
        (Metric.ball (0,Real.log a,α) δ ∩ {q : Param | ∀ i < n, 0 < q.1+s.obs i ω})
        (sampleLogLikelihood s localLog n ω)}) atTop (𝓝 0)
```

### GEVOracle

```lean
theorem endpointOracle_exists {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ b, EndpointOracle s b
```

```lean
theorem endpoint_oracle_limit {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ Edge.scale (coefficient a α) α n * b.estimate n ω)
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α)
```

```lean
theorem endpoint_score_joint {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ (Edge.scale (coefficient a α) α n*b.estimate n ω,
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω)))
      atTop id (fun _ ↦ P) ((poissonLaw α).map (poissonRoot α) |>.prod
        (multivariateGaussian 0 (information a α)⁻¹))
```

### GEVNuisance

```lean
theorem nuisance_oracle_linearization {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (v : EstimatorSequence Ω (ℝ × ℝ))
    (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) •
      (nuisance (0,v.estimate n ω)-nuisance (0,a,α)) -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω)) atTop (fun _ ↦ 0)
```

```lean
theorem nuisanceOracle_exists {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ v, NuisanceOracle s v
```

### GEVLimit

```lean
theorem oracle_exists {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ b v, EndpointOracle s b ∧ NuisanceOracle s v
```

```lean
theorem oracle_joint {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    let := poissonLaw_probability α
    TendstoInDistribution (oracleError (a := a) (α := α) b v)
      atTop (fun z : PoissonSpace × Nuisance ↦ (poissonRoot α z.1,z.2))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹))
```

### GEVCross

```lean
theorem uniform_smooth_cross {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,α) ≤ δ → (∀ i < n, 0 < q.1+s.obs i ω) →
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1|) ≤ C*(n:ℝ)
```

```lean
theorem reciprocal_sum_at_stationary {n : ℕ} (d : ℕ → ℝ) (q : Param)
    {γ C : ℝ} (hγ : 0 < γ) (hb : 1+γ ≤ q.2.2) (hb2 : q.2.2 ≤ 2) (hC : 0 ≤ C)
    (hf : ∀ i < n, 0 < q.1+d i)
    (hS : (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ))
    (hzero : ∑ i ∈ Finset.range n,endpointScoreLog (d i) q = 0) :
    (∑ i ∈ Finset.range n,(q.1+d i)⁻¹) ≤ (2*C/γ)*(n:ℝ)
```

### GEVCompare

```lean
theorem hybrid_residual_bound {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) {γ C C0 : ℝ} (hγ : 0 < γ) (hC : 0 ≤ C) (hC0 : 0 ≤ C0)
    (hfeas : ∀ q ∈ K, (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 2) ∧ ∀ i < n, 0 < q.1+d i)
    (hS : ∀ q ∈ K,
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
        |Real.log (q.1+d i)-q.2.1|) ≤ C*(n:ℝ))
    (b w0 β0 wv βv : ℝ) (hb : (b,w0,β0) ∈ K) (hv : (0,wv,βv) ∈ K)
    (hh : (b,wv,βv) ∈ K)
    (hV0 : ∑ i ∈ Finset.range n,(d i)⁻¹ ≤ C0*(n:ℝ))
    (hE : ∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,w0,β0) = 0)
    (hN : ∀ y z : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) y z = 0)
    (p : Param) :
    |∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0| ≤
      (C0+2*C/γ+7*C)*(n:ℝ)*
      (|p.1| *(|wv-w0|+|βv-β0|)+|b| *(|p.2.1|+|p.2.2|))
```

### GEVLocalization

```lean
theorem hybrid_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hmin : ∃ j < n, r*(h.1+d j) ≤ R)
    (hscore : ∀ p : Param, |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*max 1 ((R+ε)^2))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε
```

### GEVRates

```lean
theorem minimum_scaled_tight {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    BoundedInProbability P (fun n ω ↦ Edge.scale (coefficient a α) α n*Threshold.sampleMin s n ω)
```

```lean
theorem sqrt_div_edge_scale {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2) :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/Edge.scale (coefficient a α) α n) atTop (𝓝 0)
```

### GEVGlobal

```lean
theorem log_oracle_transfer {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (Edge.scale (coefficient a α) α n) (Real.sqrt n)
      (logChart (m.estimate n ω)-hybridChart b v n ω)) atTop (fun _ ↦ 0)
```

### GEVGlobalLimit

```lean
theorem oracle_transfer {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ mixedError (a := a) (α := α) m n ω -
      oracleError (a := a) (α := α) b v n ω) atTop (fun _ ↦ 0)
```

```lean
theorem global_joint_limit {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (mixedError (a := a) (α := α) m)
      atTop (fun z : PoissonSpace × Nuisance ↦ (poissonRoot α z.1,z.2))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹))
```

```lean
theorem global_joint_limit_at {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (mixedErrorAt (a:=a) (α:=α) e0 m)
      atTop (fun z : PoissonSpace × Nuisance ↦ (poissonRoot α z.1,z.2))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹))
```

### GEVReported

```lean
theorem rootN_chart_limit_at {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,α))
      atTop (fun z : PoissonSpace × Nuisance ↦ (0,z.2 0,z.2 1))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹))
```

```lean
theorem reportedDerivative_apply (a α : ℝ) (p : Param) :
    reportedDerivative a α p = (p.1-p.2.1,α⁻¹*p.2.1-(a/α^2)*p.2.2,(α^2)⁻¹*p.2.2)
```

```lean
theorem unchart_derivative {e a α : ℝ} (hα : α ≠ 0) :
    HasFDerivAt unchart (reportedDerivative a α) (e,a,α)
```

```lean
theorem reported_joint_limit_at {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (rootNError m.estimate (unchart (e0,a,α)))
      atTop (fun z : PoissonSpace × Nuisance ↦
        (-z.2 0,α⁻¹*z.2 0-(a/α^2)*z.2 1,(α^2)⁻¹*z.2 1))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹))
```

## 5. Open items and kernel audit

No mathematical step remains open, including the optional
reported-coordinate delta-method result. Exact chart, log-to-physical
transfer, full-domain consistency, joint law in endpoint coordinates,
arbitrary endpoint translation, and reported-coordinate law are checked. There are no model-specific moment, remainder,
curvature or oracle-transfer hypotheses left in the final theorem
beyond the sample, truth and exact global fit premises.

Diagnostic Lean checks of the main statements returned:

    'Asymptotics.Endpoint.GEV.global_joint_limit_at' depends on axioms: [propext, Classical.choice, Quot.sound]
    'Asymptotics.Endpoint.GEV.local_concavity' depends on axioms: [propext, Classical.choice, Quot.sound]
    'Asymptotics.Endpoint.GEV.reported_joint_limit_at' depends on axioms: [propext, Classical.choice, Quot.sound]

In particular none depends on sorryAx. The diagnostic commands
were removed from the source before final checks.

## 6. Checks, timings and memory

The original single-file run was broken at the continuation checkpoint
(the reported 7,972 s wall run was not accepted as a valid check).
The lt_min application was repaired, and the former uniform curvature
declaration was isolated in a separately checkable module. It initially
hit the default 200,000-heartbeat limit because broad dsimp [γ] at *
and unrestricted nlinarith expanded the whole context. Replacing these
with explicit equalities and linarith only / nlinarith only on the
small relevant sets of inequalities fixed the typing and performance
problems. A scoped profiler run of the subsequent quantitative proof
measured about 2.81 s of tactic execution; the final module checks below
all take less than 13 seconds. No declaration required a 60-second
allowance.

The final runs used the coordinator's one-slot wrapper, per-command
1,200-second timeout, nice -n 10, LEAN_NUM_THREADS=1, and
/usr/bin/time -f '%e s %M KB' from dev/lean. All invocations were serial
and blocking, with one Lean process at a time.

| Check | Wall time | Peak RSS | Exit |
|---|---:|---:|---:|
| GEVCompare.lean | 3.33 s | 2022896 KB | 0 |
| GEVConcavity.lean | 2.78 s | 1972544 KB | 0 |
| GEVConfine.lean | 5.48 s | 2112912 KB | 0 |
| GEVCross.lean | 3.89 s | 2037784 KB | 0 |
| GEVEdge.lean | 2.96 s | 2000732 KB | 0 |
| GEVGlobal.lean | 5.61 s | 2035364 KB | 0 |
| GEVGlobalLimit.lean | 3.22 s | 2016380 KB | 0 |
| GEVLimit.lean | 2.76 s | 1980488 KB | 0 |
| GEVLocal.lean | 12.65 s | 2229536 KB | 0 |
| GEVLocalProb.lean | 3.90 s | 1996772 KB | 0 |
| GEVLocalUniform.lean | 8.21 s | 2079264 KB | 0 |
| GEVLocalization.lean | 4.34 s | 2017284 KB | 0 |
| GEVModel.lean | 4.86 s | 2083372 KB | 0 |
| GEVNuisance.lean | 7.11 s | 2157132 KB | 0 |
| GEVOracle.lean | 5.57 s | 2096456 KB | 0 |
| GEVRates.lean | 3.63 s | 2004900 KB | 0 |
| GEVScore.lean | 5.18 s | 2087204 KB | 0 |
| GEVStationary.lean | 2.91 s | 2001592 KB | 0 |
| GEVTransfer.lean | 2.71 s | 1983224 KB | 0 |
| lake build Asymptotics | 15.10 s | 1845976 KB | 0 |

The slowest final individual check was GEVLocal (12.65 s), followed
by GEVLocalUniform (8.21 s) and GEVNuisance (7.11 s).
The highest final peak RSS was 2,229,536 KB (GEVLocal).
The final aggregate build, with all 19 new modules temporarily imported,
ended with **Build completed successfully (8720 jobs).** The import
lines were removed and git diff --exit-code dev/lean/Asymptotics.lean
returned zero. The final source scan found no sorry, admit, axiom
declarations or native_decide. Standard linter warnings remain and
are not proof failures. No commits, Git writes, board edits, dependency
updates or Mathlib rebuilds were made. No non-Lean build/check suites
were run.

### Final repeat validation through run4

At the user’s request, the complete final validation was repeated with
the four-slot wrapper, still using a single Lean process at a
time. Every command ran serially and blocking from dev/lean,
under timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env
LEAN_NUM_THREADS=1, timed using /usr/bin/time -f '%e s %M KB'.

| Check | Wall time | Peak RSS | Exit |
|---|---:|---:|---:|
| GEVCompare.lean | 3.43 s | 2018508 KB | 0 |
| GEVConcavity.lean | 2.76 s | 1974428 KB | 0 |
| GEVConfine.lean | 6.18 s | 2118308 KB | 0 |
| GEVCross.lean | 3.68 s | 2038960 KB | 0 |
| GEVEdge.lean | 3.08 s | 1998764 KB | 0 |
| GEVGlobal.lean | 5.88 s | 2042292 KB | 0 |
| GEVGlobalLimit.lean | 3.51 s | 2021236 KB | 0 |
| GEVLimit.lean | 3.15 s | 1981220 KB | 0 |
| GEVLocal.lean | 13.11 s | 2231884 KB | 0 |
| GEVLocalProb.lean | 3.63 s | 1999100 KB | 0 |
| GEVLocalUniform.lean | 8.54 s | 2078356 KB | 0 |
| GEVLocalization.lean | 4.73 s | 2022940 KB | 0 |
| GEVModel.lean | 4.18 s | 2080576 KB | 0 |
| GEVNuisance.lean | 6.08 s | 2139128 KB | 0 |
| GEVOracle.lean | 4.84 s | 2093804 KB | 0 |
| GEVRates.lean | 3.12 s | 2008232 KB | 0 |
| GEVScore.lean | 4.44 s | 2088648 KB | 0 |
| GEVStationary.lean | 3.36 s | 1994592 KB | 0 |
| GEVTransfer.lean | 3.04 s | 1980556 KB | 0 |
| lake build Asymptotics | 4.93 s | 896784 KB | 0 |

All 19 standalone checks passed. The slowest was GEVLocal
(13.11 s) and it also had the highest peak RSS (2,231,884 KB).
The aggregate build had all 19 new modules temporarily imported
and completed successfully (8,720 jobs). The aggregate file
was restored and git diff --exit-code dev/lean/Asymptotics.lean
returned zero. No new mathematical or code changes were needed
for this repeat validation.

### Subsequent completion recheck

A further serial run4 validation of the unchanged source also passed
all 19 modules and the aggregate build (8,720 jobs).

| Module | Seconds | Peak RSS (KB) | Exit |
|---|---:|---:|---:|
| GEVCompare | 4.01 | 2024052 | 0 |
| GEVConcavity | 3.29 | 1975060 | 0 |
| GEVConfine | 8.30 | 2115124 | 0 |
| GEVCross | 3.97 | 2034268 | 0 |
| GEVEdge | 3.04 | 2003048 | 0 |
| GEVGlobal | 6.43 | 2048488 | 0 |
| GEVGlobalLimit | 3.37 | 2023312 | 0 |
| GEVLimit | 2.73 | 1978836 | 0 |
| GEVLocal | 12.75 | 2201724 | 0 |
| GEVLocalProb | 4.10 | 1996244 | 0 |
| GEVLocalUniform | 8.49 | 2075516 | 0 |
| GEVLocalization | 4.22 | 2022952 | 0 |
| GEVModel | 4.01 | 2081448 | 0 |
| GEVNuisance | 7.75 | 2151108 | 0 |
| GEVOracle | 7.51 | 2098176 | 0 |
| GEVRates | 4.69 | 2002592 | 0 |
| GEVScore | 6.83 | 2099944 | 0 |
| GEVStationary | 2.90 | 2003692 | 0 |
| GEVTransfer | 3.02 | 1982868 | 0 |
| Aggregate | 5.29 | 897452 | 0 |

The slowest and memory-heaviest module was GEVLocal (12.75 s,
2,201,724 KB). The aggregate import restoration and diff check
both succeeded. The mathematical completion status is unchanged.

### Final validation including the reported-coordinate theorem

The optional reported-coordinate mapping was implemented after the
earlier 19-module completion checks. The final source has 20 modules.
All were checked serially using timeout 1200 /tmp/umvl-cpu/run4,
nice -n 10, LEAN_NUM_THREADS=1, with per-command time and RSS.

| Module | Seconds | Peak RSS (KB) | Exit |
|---|---:|---:|---:|
| GEVCompare | 3.25 | 2024564 | 0 |
| GEVConcavity | 2.64 | 1972648 | 0 |
| GEVConfine | 5.64 | 2112408 | 0 |
| GEVCross | 3.61 | 2034764 | 0 |
| GEVEdge | 2.78 | 2000700 | 0 |
| GEVGlobal | 5.57 | 2038536 | 0 |
| GEVGlobalLimit | 3.06 | 2026356 | 0 |
| GEVLimit | 2.71 | 1980856 | 0 |
| GEVLocal | 12.51 | 2217044 | 0 |
| GEVLocalProb | 3.30 | 1999128 | 0 |
| GEVLocalUniform | 9.58 | 2085084 | 0 |
| GEVLocalization | 4.74 | 2021996 | 0 |
| GEVModel | 4.88 | 2081848 | 0 |
| GEVNuisance | 6.75 | 2149524 | 0 |
| GEVOracle | 5.17 | 2087852 | 0 |
| GEVRates | 3.07 | 2004732 | 0 |
| GEVReported | 2.57 | 1729468 | 0 |
| GEVScore | 4.54 | 2087512 | 0 |
| GEVStationary | 2.82 | 1997408 | 0 |
| GEVTransfer | 2.68 | 1981272 | 0 |
| Aggregate | 7.86 | 1539912 | 0 |

All 20 standalone checks passed. GEVLocal was slowest and had
the highest RSS (12.51 s, 2,217,044 KB). The final aggregate
build with temporary imports completed successfully (8,722 jobs),
and git diff --exit-code dev/lean/Asymptotics.lean returned zero
after restoration. The source scan contains no admissions.
Both the required and optional mathematical results are complete.
