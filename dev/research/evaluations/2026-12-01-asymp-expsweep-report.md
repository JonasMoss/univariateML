# TASK-619 · Exponential-family asymptotics instances

The 17 family modules prove consistency and the centered root-sample-size
Gaussian limit with inverse Fisher information. Each `mle_limit` applies to
every measurable estimator sequence that attains the maximum on the stated
domain with probability tending to one. The domain in that hypothesis is
the interior model in the table, with any held coefficients fixed.

## Regimes and information

| Dossier | Free coefficients and holds | Status | Information per observation | Lean lines |
| --- | --- | --- | --- | ---: |
| `exp` | Rate r > 0 | Verified | [1/r²] | [127](../../lean/Asymptotics/ExpFamily/Families/Exp.lean) |
| `geom` | Success probability p ∈ (0,1) | Verified | [1/(p²(1−p))] | [239](../../lean/Asymptotics/ExpFamily/Families/Geom.lean) |
| `rayleigh` | Scale σ > 0 | Verified | [4/σ²] | [236](../../lean/Asymptotics/ExpFamily/Families/Rayleigh.lean) |
| `hnorm` | Scale σ > 0, location μ held. The package can estimate μ. | Verified | [2/σ²] | [258](../../lean/Asymptotics/ExpFamily/Families/Hnorm.lean) |
| `binom` | Success probability p ∈ (0,1), integer size n > 0 held. The package can estimate n. | Verified | [n/(p(1−p))] | [257](../../lean/Asymptotics/ExpFamily/Families/Binom.lean) |
| `nbinom` | Success probability p ∈ (0,1), real size r > 0 held. The package can estimate r. | Verified | [r/(p²(1−p))] | [281](../../lean/Asymptotics/ExpFamily/Families/Nbinom.lean) |
| `pareto` | Shape a > 0, threshold b > 0 held. The package can estimate b. | Verified | [1/a²] | [125](../../lean/Asymptotics/ExpFamily/Families/Pareto.lean) |
| `power` | Shape β > 0, endpoint α > 0 held. The package can estimate α. | Verified | [1/β²] | [129](../../lean/Asymptotics/ExpFamily/Families/Power.lean) |
| `lgser` | θ ∈ (0,1) | Verified | [(L−θ)/(θ(1−θ)²L²)] | [259](../../lean/Asymptotics/ExpFamily/Families/Lgser.lean) |
| `zeta` | Exponent s > 1 | Verified | [(log Z)″(s)] | [158](../../lean/Asymptotics/ExpFamily/Families/Zeta.lean) |
| `cmp` | Rate λ > 0 and dispersion ν > 0 | Verified | Q(X, −log(X!), λ) | [274](../../lean/Asymptotics/ExpFamily/Families/Cmp.lean) |
| `cmb` | Probability p ∈ (0,1) and finite real dispersion ν, integer size n ≥ 2 held. The package can estimate n. | Verified | Q(X, log choose(n,X), p(1−p)) | [313](../../lean/Asymptotics/ExpFamily/Families/Cmb.lean) |
| `invgamma` | Shape α > 0 and scale β > 0 | Verified | G(α, β) | [72](../../lean/Asymptotics/ExpFamily/Families/Invgamma.lean) |
| `invexp` | Scale β > 0 (dossier name `scale`) | Verified | [1/β²] | [70](../../lean/Asymptotics/ExpFamily/Families/Invexp.lean) |
| `naka` | Shape m > 0 and mean-square scale Ω > 0 | Verified | diag(ψ₁(m)−1/m, m/Ω²) | [202](../../lean/Asymptotics/ExpFamily/Families/Naka.lean) |
| `lgamma` | Shape of log X > 0 and rate of log X > 0 | Verified | G(shapelog, ratelog) | [70](../../lean/Asymptotics/ExpFamily/Families/Lgamma.lean) |
| `logitnorm` | Logit-scale mean μ and standard deviation σ > 0 | Verified | diag(1/σ², 2/σ²) | [248](../../lean/Asymptotics/ExpFamily/Families/Logitnorm.lean) |

For the logarithmic series, L = −log(1−θ). For zeta, Z(s) is the real
series ∑ₖ₌₁∞ k⁻ˢ. Write ψ₁ for the derivative of digamma. The matrices
shorthanded in the table are

```text
G(a, b) = [ ψ₁(a)   −1/b  ]
          [ −1/b     a/b² ]

Q(X,Y,j) = [ Var(X)/j²    Cov(X,Y)/j ]
           [ Cov(X,Y)/j   Var(Y)     ]
```

The variance and covariance in Q use the indicated normalized CMP or CMB
law at the true dossier coefficients. The CMP normalizer sums the existing
weights exp(k log λ − ν log(k!)) over nonnegative integers. The CMB
normalizer sums the existing weights exp(k log(p/(1−p)) + ν log choose(n,k))
over the finite count support. Cancelling the common factor (1−p)ⁿ gives
that CMB expression from the dossier mass. The logarithmic series and zeta
encode count k ≥ 1 by observation index k − 1.

## Regularity and scope

- The exponential, geometric, Rayleigh, and fixed-location half-normal
  statistics are respectively −x, the zero-based count, −x²/2, and
  −(x−μ)²/2. The exponential and geometric laws agree with Mathlib's
  distributions. The two quadratic carriers use the maps from the
  exponential and shape-one-half gamma integrals. Scale is obtained from
  precision by inverse square root.
- Binomial uses Mathlib's binomial law at held integer size. Negative binomial
  uses generalized binomial coefficients and Mathlib's real binomial series,
  so its result covers noninteger held size as well. Both estimate success
  probability. For Pareto at threshold b, log(x/b) has an exponential law
  with rate a. For power at endpoint α, log(α/x) has an exponential law with
  rate β. Their direct models use the corresponding parameter-independent
  carriers in the observation coordinates.
- The logarithmic-series normalization follows from the log power series.
  Zeta normalization uses the summable real p-series. In both cases Lean
  proves the information formula from the partition or its derivative.
  For zeta, counts one and two have positive mass and distinct log counts.
- CMP reuses the summability theorem from `UnivariateML.Family.CMP`.
  Counts zero, one, and two have positive mass, and their sufficient
  statistics span the two affine directions. CMB reuses the weight and
  log-binomial coefficient from `UnivariateML.Family.Discrete3CMB`. Counts
  zero, one, and n give the affine span at held n ≥ 2. Both covariance
  identities follow by expanding the directional variance and transporting
  it through the parameter Jacobian.
- The observation maps for inverse gamma, inverse exponential, Nakagami,
  log-gamma, and logit-normal are respectively reciprocal, reciprocal,
  square root, exponential, and logistic. The files define these observation
  laws by pushforward, with log likelihoods given by the transformed
  log density and its parameter-independent Jacobian term. Nakagami also
  maps gamma shape and rate to shape and mean-square scale. Logit-normal
  maps underlying normal variance to standard deviation.

All 17 requested families qualify in the stated regimes. Free support
endpoints in half-normal, Pareto, and power move the support and are outside
these results. Free binomial and CMB size is discrete and changes the support.
Free negative-binomial size is outside the held-size theorem, whose carrier
depends on size. Free dispersion at CMB size one has zero information, and at
size zero the entire family is a point mass. Binomial size zero is also a point
mass. CMP at ν = 0, including the geometric member when λ < 1, lies on the
boundary of the two-parameter model. A sequence of maximizers over a larger
space meets the theorem's hypothesis if it belongs to the stated domain with
probability tending to one.

The checked interface specifies the continuous transformed laws by their
source distributions and observation maps.

## Public limit statements

Each excerpt uses its module's local `V = EuclideanSpace ℝ (Fin d)`.
`Efficient` includes positive definiteness and the centered Gaussian limit
with inverse-information covariance. The block gives each `mle_limit`
signature. The source links in the table also lead to the corresponding
information identities and law definitions.

```lean
-- Asymptotics.ExpFamily.Exp
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ domain) (sample : IIDSample P (expMeasure (p 0)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Matrix.diagonal (fun _ ↦ ((p 0)^2)⁻¹))

-- Asymptotics.ExpFamily.Geom
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r hr))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ ((1 - r 0) * (r 0)^2)⁻¹))

-- Asymptotics.ExpFamily.Rayleigh
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 4 / (r 0)^2))

-- Asymptotics.ExpFamily.Hnorm
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (mu : ℝ) {r : V} (hr : r ∈ domain) (sample : IIDSample P (law mu r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample (logDensity mu) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 2 / (r 0)^2))

-- Asymptotics.ExpFamily.Binom
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {size : ℕ} (hsize : 0 < size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size r hr)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity size) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ size / (r 0 * (1 - r 0))))

-- Asymptotics.ExpFamily.Nbinom
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (size : ℝ) (hsize : 0 < size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size hsize r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample (logDensity size) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ size / ((1 - r 0) * (r 0)^2)))

-- Asymptotics.ExpFamily.Pareto
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (b : ℝ) (hb : 0 < b) {r : V} (hr : r ∈ Exp.domain) (sample : IIDSample P (law b hb r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity b) Exp.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ ((r 0)^2)⁻¹))

-- Asymptotics.ExpFamily.Power
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (alpha : ℝ) (hAlpha : 0 < alpha) {r : V} (hr : r ∈ Exp.domain)
    (sample : IIDSample P (law alpha hAlpha r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity alpha) Exp.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ ((r 0)^2)⁻¹))

-- Asymptotics.ExpFamily.Lgser
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)

-- Asymptotics.ExpFamily.Zeta
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : V} (hs : s ∈ domain) (sample : IIDSample P (model.law s))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate s ∧ Efficient P m.estimate s (information s)

-- Asymptotics.ExpFamily.Cmp
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)

-- Asymptotics.ExpFamily.Cmb
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {size : ℕ} (hsize : 2 ≤ size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information size r)

-- Asymptotics.ExpFamily.Invgamma
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)

-- Asymptotics.ExpFamily.Invexp
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)

-- Asymptotics.ExpFamily.Naka
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)

-- Asymptotics.ExpFamily.Lgamma
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)

-- Asymptotics.ExpFamily.Logitnorm
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)
```

## Proposed shared changes

- Factor the one-coordinate Fréchet derivative construction into a lemma
  taking a scalar `HasDerivAt`. Several families repeat the projection,
  lift, and one-by-one matrix calculation.
- Add a criterion-transfer lemma to `Coordinates` that accepts the
  observationwise equality with a parameter-free offset and constructs
  the almost-everywhere sample-sum equality.
- Export a general positive-definiteness lemma for an exponential-family
  statistic whose projections cannot be almost surely constant. The
  count-family arguments could then supply only the spanning support points.
- Export a few narrow identities for the exponential carrier and for the
  gamma and normal charts. This would eliminate the family-to-family
  `import all` uses.

## Verification

Individual wall time and peak resident memory were measured with
`/usr/bin/time -f '%e s %M KB'`, using the requested CPU wrapper and one
Lean process at a time with `LEAN_NUM_THREADS=1`.

| Module | Seconds | Peak RSS (KB) |
| --- | ---: | ---: |
| `Exp` | 2.42 | 1,800,712 |
| `Geom` | 2.84 | 1,826,612 |
| `Rayleigh` | 2.46 | 1,836,972 |
| `Hnorm` | 2.98 | 1,852,932 |
| `Binom` | 2.12 | 1,855,836 |
| `Nbinom` | 2.45 | 1,856,968 |
| `Pareto` | 1.75 | 1,799,032 |
| `Power` | 1.88 | 1,801,620 |
| `Lgser` | 2.69 | 1,838,140 |
| `Zeta` | 2.56 | 1,814,012 |
| `Cmp` | 2.99 | 1,853,756 |
| `Cmb` | 34.59 | 2,105,264 |
| `Invgamma` | 1.89 | 1,780,876 |
| `Invexp` | 1.95 | 1,777,352 |
| `Naka` | 2.75 | 1,859,840 |
| `Lgamma` | 1.79 | 1,779,948 |
| `Logitnorm` | 2.62 | 1,853,136 |

The slowest individual checks were `Cmb` (34.59 s) and `Cmp` (2.99 s).
`Cmb` had the highest peak RSS at 2,105,264 KB.

The final `lake build Asymptotics` with all 17 modules temporarily imported
completed successfully (8,158 jobs, 3.84 s, 1,520,384 KB peak RSS).
The build replayed linter warnings in the pre-existing discrete-family modules.
The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
