# TASK-667 — held extreme-value endpoint regimes

## Inventory and scope

The checkout's actual open rows were enumerated with:

```python
import csv
for r in csv.DictReader(open("dev/research/asymptotics-coverage/coverage.csv")):
    if (r["family"] in ("gev", "gpd")
        and r["local_type"] == "support-change"
        and r["point"] in ("xi=-1/2", "xi<-1/2")
        and r["status"] == "none"):
        print(r["family"], r["regime"], r["free"], r["point"])
```

This gives **16**, not 19, open target rows. There are 20 rows at the
two named points (four already graded Lean). Three further open
support-change rows say "interior (regular stratum)" (GPD all free,
sigma held, xi held); those are not at either requested point. The
all-free GPD row at the critical point already graded Lean also needs
correction if the grade purports to describe a *global* fit with free
threshold. The existing critical theorem is for held threshold.

All endpoint limit predictions below refer to the interior negative shape
range $-1<\xi\le-1/2$, with $\alpha=-1/\xi$. The row label
xi<-1/2 also covers the uniform face at xi=-1 if interpreted literally.
The face is a different experiment (contact densities and possibly a
one-sided shape constraint); below the floor, fitted and generating
domains differ. Neither is covered by the interior theorems here.

## GEV

Use coordinates (e,a,alpha), where e=mu+a, a=-sigma/xi,
alpha=-1/xi, and (mu,sigma,xi)=(e-a,a/alpha,-1/alpha). The
distance from the upper endpoint has Weibull law with scale a and
shape alpha. Write I for the fixed-endpoint Fisher matrix
`GEV.information a alpha` on the two nuisance coordinates (a,alpha).

At the Poisson point the endpoint normalization is n^(1/alpha)/a
and the limiting variable is the compensated Poisson root
`poissonRoot alpha`; at the critical point the normalization is
sqrt(n log n), with limiting variance a^2. Those are oracle limits.
The predicted restricted nuisance limit for any column vector v below
is independent of the endpoint and is a scalar Gaussian of variance
1/(v^T I v), mapped back by v. This is inverse **restricted**
information, not the submatrix of I inverse.

| Regime (held) | Point | Local experiment and disposition |
|---|---|---|
| mu | xi=-1/2 | e fast Gaussian; a-a0=e-e0 exactly; alpha free root-n (v=(0,1)). Slice consistency and exact constraint proved; local comparison open. |
| mu | xi<-1/2 | Same directions, Poisson endpoint. Same obstruction. |
| sigma | xi=-1/2 | e fast Gaussian; a-a0=sigma0(alpha-alpha0); v=(sigma0,1). Slice consistency and exact constraint proved; restricted nuisance optimization open. |
| sigma | xi<-1/2 | Same directions, Poisson endpoint. Same obstruction. |
| xi | xi=-1/2 | e fast Gaussian; a root-n, v=(1,0), alpha fixed. Slice consistency and exact constraint proved; local comparison open. |
| xi | xi<-1/2 | Same directions, Poisson endpoint. Same obstruction. |

In the reported coordinates the fast endpoint error is ehat-e0;
at root-n rate the nuisance error maps through
(-da, da/alpha-a*dalpha/alpha^2, dalpha/alpha^2).
In particular holding mu leaves root-n variation in both sigma and xi,
and holding sigma leaves root-n variation in both mu and xi.

`Endpoint/GEVHeld.lean` establishes truth-competitiveness for arbitrary
subsets of the fitted domain containing truth, then reuses the
above-one confinement and compact separation. No closedness of the
slice is needed for this consistency statement: the enclosing compact
set and the strict gaps exclude all competitors regardless of whether
the slice is closed. The theorem is expressed in the distance coordinates
with the true endpoint zero.

The existing full-fit comparison (`GEVGlobalLimit.oracle_transfer`,
`GEVCriticalGlobal.critical_oracle_transfer`) uses a full nuisance
oracle and unrestricted joint stationarity. Those cannot be instantiated
with a held estimator. For held sigma and xi the nuisance oracle must be
replaced by the optimizer along the indicated line; for held mu the hybrid
point itself must be changed to enforce a-a0=e-e0. In log-scale coordinates
this last slice is curved. The mixed coercivity estimates in the old
modules do not imply the required restricted stationary comparison
without a feasible replacement hybrid and control of the slice derivative.
These six rows are not claimed closed; the scalar projected-score CLT
alone would not prove them.

## GPD, threshold held

Use c=-sigma/xi for the endpoint distance and alpha=-1/xi.
The normalized excess has density alpha*(1-x)^(alpha-1) on (0,1).
At the Poisson point n^(1/alpha)(chat-c) tends to c times the
canonical Poisson root; at the critical point sqrt(n log n)(chat-c)
tends to N(0,c^2). When both sigma and xi are free there is also
root-n shape with variance alpha^2 independent of the endpoint.
With one of them held there is no root-n nuisance.

| Regime (held) | Point | Local experiment and disposition |
|---|---|---|
| mu | xi=-1/2 | Endpoint Gaussian and independent shape N(0,4). Existing `GPDCritical.critical_global_joint_product` already proves this (held threshold), no new premises. Close by correcting evidence. |
| mu+sigma | xi=-1/2 | Only xi moves c; critical Gaussian for c, xi differential sigma/c^2. Consistency proved via competitive containment; score crossing open. |
| mu+sigma | xi<-1/2 | Same with Poisson endpoint; consistency proved, crossing open. |
| mu+xi | xi=-1/2 | Only sigma moves c; critical Gaussian endpoint; sigma=chat/alpha. **Proved**, in physical units. |
| mu+xi | xi<-1/2 | Same with Poisson endpoint. **Proved** for -1<xi<-1/2. |

The held-shape proof uses the actual product likelihood (zero at
infeasible endpoints including contact) and shows its equality with
the existing power-beta likelihood times exp(n log alpha).
Thus it transfers *global* maximization, not just an estimating
equation. The scaled theorem uses the exact data normalization and
likelihood scale equivariance; the physical endpoint estimator uniquely
determines sigma by division by the known alpha. No unproved
probabilistic hypotheses are introduced.

For the held-scale slice, c=sigma0*alpha so that the derivative of
the restricted log likelihood is the endpoint derivative plus
1/sigma0 times the shape derivative. Existing joint comparison
requires both scores to vanish. To apply monotone crossings instead,
one needs control of that extra shape term at the fast scale and
a local monotonicity/uniqueness or tight localization result for the
restricted root; in particular the domain includes xi=0 and positive
shapes, so a local root without the confinement theorem is insufficient.
The new GPD competitive containment and compact Wald proof handles
this global step using only membership in the fitted domain and
comparison to truth; it does not assert the score or curvature step.

## GPD, threshold free

The density at the lower endpoint is 1/sigma. For a finite nonuniform
maximum with xi>-1 the location is exactly the sample minimum, so
n(muhat-mu) tends to an exponential with mean sigma. In the interior
negative-shape regime its n-rate is faster than either upper-edge
rate. For fixed sigma or fixed xi, the predicted joint law has this
independent exponential and the same scalar upper-edge limit as
in the corresponding held-threshold one-free-direction model.
The sample-minimum shift is small on the upper-edge scale but
has to be controlled in the score, particularly near contact.

| Regime (held) | Point | Local experiment and disposition |
|---|---|---|
| all free | xi<-1/2 | Global likelihood unbounded, **proved nonexistence** on fitted domain by positive-shape collapse at sample min. No global MLE law. A local negative-shape root could have three independent components (jump exponential, Poisson endpoint, root-n shape); not proved. |
| sigma | xi=-1/2 | Jump exponential, Gaussian upper edge; xi determined by upper endpoint and mu. Bounded likelihood proved, location improvement from existing lemma; joint law open. |
| sigma | xi<-1/2 | Jump exponential, Poisson upper edge; same obstruction. |
| xi | xi=-1/2 | Jump exponential, Gaussian upper edge; sigma determined by endpoint difference. Existing finite criterion for nonconstant sample; joint law open. |
| xi | xi<-1/2 | Jump exponential, Poisson upper edge; same obstruction. |

The all-free critical row has exactly the same unboundedness obstruction as
the all-free Poisson row. This is not fixed by imposing xi>=-1:
choose xi=2n and scale=exp(-t) at the sample minimum. The theorem
`freeThreshold_no_max` reuses the existence library's
`held_threshold_tie_path` to obtain a contradiction for any proposed
global maximizer. No asymptotic hypotheses are needed.

For fixed sigma, pointwise density <=1/sigma proves the uniform finite
product bound. The old `LocScaleGPD.held_scale_attains` proves attainment,
and `nonuniform_location_strict` proves strict advantage of the sample
minimum when the shape is not -1. The uniform branch needs separate
handling: a fitted uniform member cannot cover a sample whose range
exceeds sigma, an event tending to one at -1<xi<0 since the true range
length is alpha*sigma>sigma. For fixed xi in (-1,0), the old
`held_shape_finite_criterion` gives unique finite maximization for
nonconstant data. The new `threshold_min_dominates` provides the
product-likelihood comparison including the uniform branch.
`GPDHeldJump.nonuniform_threshold_eq_min` proves equality to the
observed minimum for any finite nonuniform maximizing location.
`GPDHeldJump.sample_min_limit` proves the marginal exponential
limit in unit endpoint-distance units, by the exact lower CDF
1-(1-t)^alpha and the generic jump theorem. Multiplying the excess
by c converts the exponential mean 1/alpha to sigma=c/alpha.

The outstanding stochastic work in both held regimes is the comparison
between the estimator on the random shifted excesses X_i-min X and
the estimator on the original iid excesses. Neither the iid containment
proof nor the iid crossing theorem accepts these shifted data directly.
The two-edge rare-window independence (lower-edge jump and upper-edge
Poisson, or critical Gaussian) also needs a joint proof. A fixed-threshold
marginal limit and a separate sample-minimum limit cannot establish the
joint law.

## Coverage disposition

- New closed asymptotic rows: GPD mu+xi at xi=-1/2, and xi<-1/2
  restricted to the interior fitted negative-shape regime.
- Existing theorem closes GPD mu at xi=-1/2; evidence needs correcting.
- GPD all free xi<-1/2: proved nonexistence, not an MLE limit; revise
  the row's prediction. The same applies to all-free critical point
  currently marked Lean.
- Remaining twelve open rows: six GEV (consistency now proved), two
  GPD mu+sigma (consistency now proved), and four GPD free-threshold
  held-scale/held-shape rows (finite sample comparison and normalized
  minimum marginal limit, no joint law).
  This is twelve open limit rows after reclassifying the nonexistence row.

No coverage.csv edits were made. No global fitting limit at xi=-1 or
at generating parameters below the fitted floor is claimed.

## Checked theorem statements

### `GEVHeld.lean`

```lean
theorem held_competitive {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (S : Set Param) (hS : S ⊆ fitDomain) (htruth : unchart (0,a,α) ∈ S)
    (hm : ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω)) :
    Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fitDomain ∧
      gap s n ω (m.estimate n ω) ≤ 0)}) atTop (𝓝 0)
```

```lean
theorem held_consistency {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (S : Set Param) (hS : S ⊆ fitDomain) (htruth : unchart (0,a,α) ∈ S)
    (hm : ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω)) :
    Consistent P m.estimate (unchart (0,a,α))
```

```lean
theorem heldLocation_relation {e a α e₀ a₀ α₀ : ℝ}
    (h : (unchart (e,a,α)).1 = (unchart (e₀,a₀,α₀)).1) :
    a-a₀ = e-e₀
```

```lean
theorem heldScale_relation {e a α e₀ a₀ α₀ : ℝ}
    (hα : α ≠ 0) (hα₀ : α₀ ≠ 0)
    (h : (unchart (e,a,α)).2.1 = (unchart (e₀,a₀,α₀)).2.1) :
    a-a₀ = (a₀/α₀)*(α-α₀)
```

```lean
theorem heldShape_relation {e a α e₀ a₀ α₀ : ℝ}
    (hα : α ≠ 0) (hα₀ : α₀ ≠ 0)
    (h : (unchart (e,a,α)).2.2 = (unchart (e₀,a₀,α₀)).2.2) :
    α = α₀
```

### `GPDHeld.lean`

```lean
theorem heldShape_likelihood {n : ℕ} {α b : ℝ} (hα : 1 < α)
    (hb : 0 < b) (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i) :
    fitLikelihood x (unchart b α) = Real.exp ((n:ℝ)*Real.log α) * likelihood α x b
```

```lean
def HeldShapeFits {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, 0 < B.estimate n ω ∧
    ∀ t > 0, fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart t α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart (B.estimate n ω) α)
```

```lean
def ScaledHeldShapeFits {c α : ℝ} (s : IIDSample P (scaledTruthLaw c α))
    (B : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, 0 < B.estimate n ω ∧
    ∀ t > 0, fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart t α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart (B.estimate n ω) α)
```

```lean
theorem heldShape_poisson_limit {α : ℝ} (hα : 1 < α) (h2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ) (hm : HeldShapeFits s B) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α)
```

```lean
theorem heldShape_critical_limit
    (s : IIDSample P (powerBetaLaw 2)) (B : EstimatorSequence Ω ℝ) (hm : HeldShapeFits s B) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1)
```

```lean
theorem heldShape_poisson_scaled {c α : ℝ} (hc : 0 < c) (hα : 1 < α) (h2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω-c))
      atTop (fun z ↦ c*poissonRoot α z) (fun _ ↦ P) (poissonLaw α)
```

```lean
theorem heldShape_critical_scaled {c : ℝ} (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c 2)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * (B.estimate n ω-c))
      atTop (fun z : ℝ ↦ c*z) (fun _ ↦ P) (gaussianReal 0 1)
```

```lean
theorem held_consistency {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)) : Consistent P m.estimate (unchart 1 α)
```

### `GPDHeldThreshold.lean`

```lean
theorem freeThreshold_no_max {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ¬ ∃ m σ ξ, σ ∈ UnivariateML.GPD.scaleDomain (fun i ↦ x i-m) ξ ∧ -1 ≤ ξ ∧
      ∀ q t κ, t ∈ UnivariateML.GPD.scaleDomain (fun i ↦ x i-q) κ → -1 ≤ κ →
        UnivariateML.GPD.logLik (fun i ↦ x i-q) t κ ≤
          UnivariateML.GPD.logLik (fun i ↦ x i-m) σ ξ
```

```lean
theorem heldScale_likelihood_bound {n : ℕ} (x : Fin n → ℝ)
    {σ : ℝ} (hs : 0 < σ) (μ ξ : ℝ) :
    (∏ i, density (x i-μ) σ ξ) ≤ (σ⁻¹)^n
```

```lean
theorem threshold_min_dominates {n : ℕ} (x : Fin n → ℝ) {μ M σ ξ : ℝ}
    (hs : 0 < σ) (hξ : -1 ≤ ξ) (hm : μ ≤ M) (hM : ∀ i, M ≤ x i) :
    (∏ i, density (x i-μ) σ ξ) ≤ ∏ i, density (x i-M) σ ξ
```

### `GPDCritical.lean`

```lean
theorem critical_global_joint_product {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-c),rootNError (shapeEstimate m) 2 n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (c^2).toNNReal).prod (gaussianReal 0 4))
```

### `GPDHeldJump.lean`

```lean
theorem lower_tail_cdf {α t : ℝ} (hα : 1 < α) (ht : 0 < t) (ht1 : t < 1) :
    cdf (powerBetaLaw α) t = 1-(1-t)^α
```

```lean
theorem sample_min_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    let := isProbabilityMeasure_expMeasure (show 0 < α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*Threshold.sampleMin s n ω)
      atTop id (fun _ ↦ P) (expMeasure α)
```

```lean
theorem nonuniform_threshold_eq_min {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ ξ μ M : ℝ} (hξ : ξ ≠ -1)
    (hfit : ξ ∈ UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-μ) σ)
    (hM : ∀ i, M ≤ x i) (hobs : ∃ i, M = x i)
    (hm : ∀ q, ξ ∈ UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-q) σ →
      UnivariateML.GPD.logLik (fun i ↦ x i-q) σ ξ ≤
        UnivariateML.GPD.logLik (fun i ↦ x i-μ) σ ξ) :
    μ = M
```

## Checks and resources

Standalone checks were run sequentially from dev/lean with
`/usr/bin/time -f '%e s %M KB' timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>`.

| Module | Last successful standalone wall s | Maximum RSS (KB) |
|---|---:|---:|
| GEVHeld | 3.53 | 1,985,412 |
| GPDHeld | 3.41 | 2,008,772 |
| GPDHeldThreshold | 2.39 | 1,684,868 |
| GPDHeldJump | 2.85 | 1,687,064 |

The first aggregate build populated missing caches for existing project
modules. It failed at the root because the temporary imports were
appended after its closing section instead of inserted in its import
block (430.49 s, peak RSS 2,114,928 KB). The root was restored. The final
aggregate build inserts temporary imports before the public section.

Final aggregate build: **exit 0, Build completed successfully (9028
jobs)**. Wall time 27.59 s, peak RSS 1,772,204 KB. All four new modules
were built (GEVHeld 2.9 s, GPDHeld 8.2 s, GPDHeldThreshold 3.3 s,
GPDHeldJump 3.6 s). The new-module warnings are formatting/lint
warnings, not proof failures. The slowest observed command was the
first aggregate build; its reported RSS was the largest observed.

All temporary root imports were removed. The checks below verified
the restoration and absence of prohibited proof placeholders.
No existing source changes, coverage edits, git writes or board edits
were made.

