# TASK-671 — moving-kink and cusp asymptotics (2026-12-05)

## Disposition

**All 24 target rows have completed family-level limit theorems at their feasible points.** Fifteen have Gaussian limits; nine with shape free have the one-sided cone limit at shape one. Below one is infeasible when shape is fitted, but is covered throughout the specified interval when shape is held. The target table has 14 SGED rows (seven shape-held and seven shape-free); the original narrative listed 15, but the total of 24 agrees with the actual table. The starting branch contains the 19 initial-pass modules; the continuation adds 48 new modules. No board or coverage CSV edits, and no commits. The existence library is unchanged.

The theorem convention is a measurable selected MLE maximizing with probability tending to one. These family-level theorems do not assume consistency, rank, score moments, population curvature, or empirical equicontinuity as unproved model-specific claims. They are statements about such selected maximizers, not a claim of finite-sample existence or verified numerical stopping for every sample.

## Generic local results

Three complementary routes are checked.

- Quantile crossing and absolute loss: the empirical left and right counts bracket the selected maximizer; a relative empirical CDF bound and local increment bound give the scalar limit. QuantileCrossing serves triangle and the held-rate double Pareto; the existing nonsmooth location-scale theorem serves Laplace.
- Scalar L² paths: L2PathShell, L2PathContinuity, L2NormalizedMean, ScalarPathLimit, SecondChaining (since merged into `Chaining/Moments` and `Chaining/Equicontinuity`) and SecondShell (since merged into `Chaining/Shell`) prove the scalar result. Jensen and Fubini turn the actual line integral of a one-sided score into an L² increment modulus. In the continuation, ScalarPathTail, ScalarShellTail, EmpiricalLinear, TailShell and PeelingLocal (since merged into `Chaining/Shell`) separate the empirical-process estimate from the quadratic comparison. For joint GED/SGED at fixed shape, the actual residual splits exactly into two scalar half-loss residuals multiplied by the relative rates, products of rate increments and scalar loss increments, a deterministic normalizer, and finitely many centered score sums. TailShellPullback.pullback_peeling transfers the uniform relative bound through a differentiable full-rank local chart, including nonlinear reported held-coordinate slices.
- One-sided boundary: PowerLipschitz bounds base and exponent increments of nonnegative powers on [1,2]. ResidualEnvelope constructs a measurable shrinking modulus using countable dense pairs, without assuming a pointwise derivative at the join. HalfspaceClamp clamps the shape coordinate and adds the missing linear term; the residual is precisely the actual residual at the clamped parameters. NonsmoothShell supplies the L6 shell fields, FaceShellFields (since merged into `Chaining/Shell` as `ShellFields`) proves the sixth-moment shell tail and dyadic peeling, NormalizedFaceMean proves the feasible population quadratic from density normalization with a.e. differentiability only at truth. FaceShellLimit relates the local bounds to Face.RelativePeeling, and FacePeeling proves root-n tightness and uniform compact expansion from the relative bound ε(1+‖h‖²), not an unjustified pure-square bound for arbitrarily small displacements. NonsmoothFaceLimit combines those pieces with the existing Face comparison.

The scalar L² theorem is not claimed to prove an arbitrary multidimensional DQM-to-MLE theorem. The joint fixed-shape family structure is the additional ingredient. GedSubunitMoments.no_cusp_lipschitz proves the failure of a finite pointwise Lipschitz envelope for subunit shape; sixth score moments also diverge at ν≤5/6. Those invalid assumptions are not used for subunit shapes. The boundary route instead uses feasible fitted shapes at least one.

`Chaining/ScalarPathLimit.lean`

```lean
theorem scalar_path_mle_limit (ℓ S : X → ℝ → ℝ) (c I : ℝ) (hI : 0<I)
    (hℓ : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hcont : ∀ x, Continuous (ℓ x))
    (hS : Measurable (fun z : X × ℝ ↦ S z.1 z.2))
    (hLp : ∀ t, MemLp (fun x ↦ S x t) 2 ν)
    (hMean : (∫ x,S x c ∂ν)=0)
    (hVar : Var[fun x ↦ S x c;ν]=I)
    (hL2 : Tendsto (fun t ↦ ∫ x,(S x t-S x c)^2 ∂ν) (𝓝 c) (𝓝 0))
    (hpath : ∀ x s t, t≠s →
      (∫ u,S x (s+u*(t-s))-S x c ∂unitPath) =
        (ℓ x t-ℓ x s)/(t-s)-S x c)
    (hInt : ∀ h, Integrable (fun x ↦ ℓ x (c+h)-ℓ x c) ν)
    (hquad : Tendsto (fun h : ℝ ↦ (∫ x,ℓ x (c+h)-ℓ x c ∂ν)/h^2)
      (𝓝[≠] 0) (𝓝 (-I/2)))
    (sample : IIDSample P ν) (m : EstimatorSequence Ω U)
    (hc : Consistent P m.estimate (Held.scalar c))
    (hm : MaximizesInProbability sample (fun x u ↦ ℓ x (u 0)) univ m) :
    Consistent P m.estimate (Held.scalar c) ∧ Efficient P m.estimate (Held.scalar c) (!![I])
```

`Chaining/NonsmoothFaceLimit.lean`

```lean
theorem nonsmooth_face_mle_limit
    (θ : V) (D : Set V) (i : Fin d) (hd : Convex ℝ D) (hθ : θ∈D)
    (hhalf : ∀ q∈D, θ i≤q i)
    (ℓ : X → V → ℝ) (score : X → V) (I : Matrix (Fin d) (Fin d) ℝ)
    (moments : ScoreMoments ν score I)
    {ρ : ℝ} (hρ : 0<ρ)
    (hball : ∀ q∈Metric.closedBall θ ρ, θ i≤q i → q∈D)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hC1 : ∀ᵐ x ∂ν, ContDiffAt ℝ 1 (ℓ x) θ ∧ HasFDerivAt (ℓ x) (innerSL ℝ (score x)) θ)
    (B E : X → ℝ) (hB : ∀ x, 0≤B x) (hBLp : MemLp B 6 ν)
    (hE : Integrable E ν) (hS : ∀ x, ‖score x‖≤B x)
    (hlip : ∀ x q q', q∈Metric.closedBall θ ρ → q'∈Metric.closedBall θ ρ →
      q∈D → q'∈D → |ℓ x q-ℓ x q'|≤B x*‖q-q'‖)
    (hEnv : ∀ q∈D, ‖q-θ‖≤ρ → ∀ x,
      ((1+Real.exp (ℓ x q-ℓ x θ))/2)*(B x)^2+(B x)^2/2≤E x)
    (hNorm : ∀ q∈D, ‖q-θ‖≤ρ → (∫ x,Real.exp (ℓ x q-ℓ x θ) ∂ν)=1)
    (hd0 : 0<d) (hd6 : d<6)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hcons : Consistent P m.estimate θ)
    (hmax : MaximizesInProbability sample ℓ D m)
    (hℓm : ∀ n, AEMeasurable (fun w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      sampleLogLikelihood sample ℓ n w θ) P) :
    let b := Face.argmax (C := Face.tangent D θ) isClosed_closure (Face.zero_mem_tangent D θ hθ)
      (faceInformation moments.posDef)
    TendstoInDistribution (rootNError m.estimate θ) atTop (fun z : V ↦ b (op I z)) (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹)
```

## Family results

Statements below are copied from the checked source; ambient variables and local notation are declared there.

### Laplace, held sigma — closed

`Families/LaplaceHeldScale.lean`


```lean
theorem heldScale_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x z ↦ UnivariateML.Laplace.logDensity (z 0) (p 1) x) univ m) :
    Consistent P m.estimate (Held.scalar (p 0)) ∧
      Efficient P m.estimate (Held.scalar (p 0))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))
```

The Laplace location-only criterion is the absolute-loss criterion. The held coordinate transfer uses the existing nonsmooth location-scale theorem and the scalar information submatrix. In physical coordinates the information is $1/\sigma^2$; the inverse information is $\sigma^2$. The location escape is excluded by the convex consistency argument; the held width cannot collapse or diverge. No consistency or local-expansion hypothesis is left to the caller.

### Triangle, held a+b — closed

`Families/TriangHeldMode.lean`


```lean
theorem held_mode_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) :
    Consistent P m.estimate c ∧
    TendstoInDistribution (rootNError m.estimate c) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((c-a)*(b-c)).toNNReal)
```

The compact mode interval includes the two endpoint-collision limits. A square-root likelihood-ratio separation gives consistency on this compact interval. The empirical left/right counts bracket the maximizer; the bracket has width at most one observation almost surely. The exact CDF has derivative (2/(b-a)) at the true mode, and the fraction to its left is ((c-a)/(b-a)). Relative ECDF tightness and the local increment bound give the scalar linearization, then the CLT. Information in mode coordinates is (1/((c-a)(b-c))). The theorem uses product-likelihood maximization in probability (`ModeFits`), with positive observations in the interior of the fixed support almost surely. No unproved stochastic-equicontinuity premise remains.

### Double Pareto, both rates held — closed

`Families/DoubleParetoFreeScale.lean`


```lean
theorem scale_mle_limit (hp : p ∈ domain) {c : ℝ} (hc : 0<c)
    (sample : IIDSample P (physicalLaw c p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ physicalLogDensity t x p) (Ioi 0) m) :
    Consistent P m.estimate c ∧
    TendstoInDistribution (rootNError m.estimate c) atTop id (fun _ ↦ P)
      (gaussianReal 0 (c^2/(p 0*p 1)).toNNReal)
```

On the log scale, write the positive rates as \(\alpha,\beta\) and the scale as (c>0). The log-location score gives a weighted-quantile crossing, with CDF target $\beta/(\alpha+\beta)$ and slope $\alpha\beta/(\alpha+\beta)$. The log-scale information is $\alpha\beta$; the physical information is $\alpha\beta/c^2$. The crossing excludes log-location escape in both directions. After the log transformation of the sample and exponential delta method the variance is (c^2/$\alpha\beta$). This argument also accommodates nonunique finite-sample maximizers.

### Double Pareto, all free and every held-rate pattern

`Families/DoubleParetoJointLimit.lean`

```lean
theorem held_mle_limit {p : V} (hp : p∈domain) (e : Fin k ↪ Fin 3) (t : F)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x z ↦ criterion x (Held.chart (Held.includeCoordinates e) p t z))
      (slice p hp e t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information (fderiv ℝ (toRate p ∘ Held.chart (Held.includeCoordinates e) p t) t)
        (explicitInformation (kernel p)))
```

Physical coordinates are (α,β,c), with positive rates and scale. Log observations Y=log(X/c) have the asymmetric exponential kernel with truth join zero, widths l=1/α and r=1/β. The relative-rate chart is (log(c′/c),α′/α,β′/β). criterion_eq proves the likelihood transfer for all positive observations; the extra −log x factor is parameter independent, and encodeSample proves the IID law. The physical Jacobian has rows (0,0,1/c), (1/α,0,0), (0,1/β,0); information is the congruence of the explicit kernel matrix below at ν=1, restricted to free coordinates. In particular scale-only information is αβ/c².

The fixed-unit-shape kernel confinement excludes total-width collapse by two separated empirical tail blocks, total-width divergence by the log peak, location escape by the central-block power penalty with bounded width, and each side-width-zero face by a corresponding empirical tail penalty. These side-zero faces are the one-sided Pareto limits in log data. Compact KL separation applies to every held subset containing truth. The local result uses the scalar-half decomposition and smooth pullback. The earlier weighted-quantile crossing proof remains independently valid with both rates held.

### GED, fixed shape (location and standard deviation free)

`Families/GedFixedShapeReported.lean`

```lean
theorem held_shape_reported_mle_limit {μ σ v : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1)
    (sample : IIDSample P (law (heldReportedParam μ σ v))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (reportedCriterion v) jointDomain m) :
    let p := heldReportedParam μ σ v
    let truth : V := WithLp.toLp 2 ![μ,σ]
    Consistent P m.estimate truth ∧ Efficient P m.estimate truth
      (Matrix.diagonal ![locationInformation p,v/σ^2])
```

Here w=σ/sdFactor(v), with 1/2<v≤1. The physical information is diagonal: location information (v/w)² Γ((2v−1)/v)/Γ(1/v), scale information v/σ², cross entry zero. At v=1 these are 2/σ² and 1/σ². The actual positive-shape density is used. The relative-rate criterion with a=(σ₀/σ)^v is a deterministic log normalizer minus a times the scalar loss. GedCuspScalarTail, GedFixedShapeMean, GedFixedShapeTail and GedFixedShapeJoint prove the exact decomposition, population quadratic, and joint relative empirical bound; moment and rank assertions are explicit. The physical delta transfer uses a globally defined inverse also on off-domain estimates. Confinement follows from the symmetric fixed-shape kernel slice: collapse, divergence and moving-location escapes are excluded by the same envelopes as the SGED fixed-shape case below. Shape infinity is absent because shape is held.

### GED, held nu+sd — closed

`Families/GedCuspLocationLimit.lean`


```lean
theorem held_reported_mle_limit {μ σ v : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1)
    (sample : IIDSample P (law (heldReportedParam μ σ v))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion (heldReportedParam μ σ v)) univ m) :
    Consistent P m.estimate (Held.scalar μ) ∧
      Efficient P m.estimate (Held.scalar μ)
        (!![(v/(σ/UnivariateML.Ged.sdFactor v))^2*Gamma ((2*v-1)/v)/Gamma (1/v)])
```

This is the full interval $1/2<\nu\le1$, not just the Laplace endpoint. The parameter used here is the original positive-shape density with physical width $w=\sigma/\mathrm{sdFactor}(\nu)$; the finite log likelihood is proved equal to the existence-library likelihood by `held_reported_finLogLikelihood_eq`. This bypasses the all-free fitted-domain lower bound on shape, without silently clamping a held shape. Positive-shape normalization, strict identification and KL separation are proved independently. The location-escape envelope on \(|x|\le1\) is a normalizing constant minus $R^\nu$ when \(|\mu'|\ge1+wR\); the remaining parameter set is compact. The score has finite second moment exactly in the required range. Shifted scores converge in L2, the contrast is the actual integral of the score across the cusp, and the normalizing identity supplies the population second-order expansion. The local second-moment shell theorem finishes the Gaussian limit. The displayed scalar information is in physical mean units.

### SGED, every fixed-shape reported regime

`Families/SgedFixedShapeJoint.lean`

```lean
theorem fixed_rate_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) fixedRateDomain m) :
    Consistent P m.estimate (fixedTruth p) ∧ Efficient P m.estimate (fixedTruth p) (fixedInformation p)
```

`Families/SgedFixedReportedLimit.lean`

```lean
theorem held_fixed_shape_reported_mle_limit {p : V} (hp : p∈reportedDomain) (hv : 1/2<p 2) (hv1 : p 2≤1)
    (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e) (t : F)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p t z))
      (reportedSlice p hp e t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information (fderiv ℝ (reportedToRate p e t) t) (explicitInformation (SgedRegular.chart p)))
```

`Families/SgedSubunitLimit.lean`

```lean
theorem held_reported_mean_mle_limit {μ σ v ξ : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1) (hξ : 0<ξ)
    (sample : IIDSample P (law (SgedRegular.chart (reportedVector μ σ v ξ))))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x u ↦ logDensity x (SgedRegular.chart (reportedVector (u 0) σ v ξ))) univ m) :
    Consistent P m.estimate (Held.scalar μ) ∧ Efficient P m.estimate (Held.scalar μ)
      (!![joinInformation (SgedRegular.chart (reportedVector μ σ v ξ))])
```

All seven held-shape patterns are covered throughout 1/2<v≤1. SgedPositiveReportedChart extends the actual reported chart (mean, sd, shape, skewness) and its proved smooth inverse to all positive shapes. Put a=l/(l+r), b=r/(l+r), g=v/((l+r)Γ(1/v)), and I₀=v²/(lr)·Γ((2v−1)/v)/Γ(1/v). In join and the two relative-rate coordinates the explicit positive-definite information matrix, proved by fixedInformation_explicit, is

    [ I₀,  g,                         −g                       ]
    [ g,   a(1/v+1)/v − (a/v)²,       −(a/v)(b/v)             ]
    [ −g,  −(a/v)(b/v),                b(1/v+1)/v − (b/v)²    ]

If A is the derivative of reportedToRate at truth in the free coordinates, the exact information is AᵀJA. Injectivity of A follows from the differentiable inverse, not a numerical rank assumption. For mean-only the information is I₀, also proved independently.

Escapes and envelopes: SgedSubunitConfine.fixed_confines proves confinement of fixed-shape upper likelihood levels for all v>0. Denote total width by W=l+r. One of two separated tail blocks is at least unit distance from the join; a uniform positive empirical fraction incurs a penalty at least a constant times W^(−v), dominating the logarithmic peak when W tends to zero. The log peak is a constant minus log W, excluding W tending to infinity. With W bounded, a central empirical block gives a penalty growing as the distance to the escaping join to power v. With both join and total width confined, farther left/right empirical tails exclude vanishing individual side widths by the corresponding power penalties. SgedFixedShapeConsistency.fixed_consistent proves compact KL separation for arbitrary subsets containing truth. This includes width-only and skew-only held slices, despite their moving kernel joins.

Local route: SgedHalfPowerMoments evaluates half-line standardized gamma moments, including negative orders greater than −1; SgedHalfPath proves translated half-score L² continuity and the integral identity across the join; SgedHalfTail proves scalar empirical tails. SgedFixedNormalizer computes the smooth Hessian. SgedFixedShapeMean splits the expected criterion into the two half-loss means, the join contrast and normalizer, obtaining the information quadratic. SgedFixedShapeTail gives relative peeling via the exact finite-sample decomposition. SgedFixedPullback and SgedFixedReportedLimit finish the nonlinear coordinate transfer.

### SGED, free shape at the shape-one boundary

`Families/SgedUnitReportedLimit.lean`

```lean
theorem held_unit_shape_reported_mle_limit {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (unitReportedCriterion p e) (unitReportedSlice p e) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    let I := unitReportedInformation p e
    let H := faceInformation (unitReportedScore_moments hp hv e).posDef
    let b := Face.argmax (C := Face.tangent (unitReportedSlice p e) (Held.freeTruth e p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (unitReported_truth_mem hp e)) H
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop (fun z : F ↦ b (op I z))
      (fun _ ↦ P) (multivariateGaussian 0 I⁻¹)
```

`Families/SgedUnitReportedLimit.lean`

```lean
theorem unitReported_tangent {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2) :
    Face.tangent (unitReportedSlice p e) (Held.freeTruth e p)={h : F | 0≤h i}
```

All seven free-shape patterns are covered at the feasible shape-one face. Kernel coordinates (m,a_L,a_R,v) are join, left/right relative rates and shape. Widths are l₀ a_L^(−1/v) and r₀ a_R^(−1/v); the true relative rates equal one. unitCriterion agrees with the actual log density on the positive chart.

At v=1 let T be the standardized two-piece distance: (m₀−X)/l₀ on the left, (X−m₀)/r₀ on the right. The first three score coordinates are the unit fixed-shape kernel scores; the fourth is Γ′(2)−T log T, with 0 log 0=0. SgedUnitShapeDerivative.unitLogPower_integral identifies the centering constant through the gamma derivative. SgedUnitCriterion.unitCriterion_deriv proves the actual likelihood derivative for observations away from the join, which is a null set. SgedUnitScore.unitScore_moments proves centering, L², covariance and positive definiteness: the t log t direction is independent of the linear rate/join directions (evaluate at standardized distances 1, 2, 4, then use the three-dimensional rank result).

The reported information is unitReportedInformation, the covariance matrix of this explicit four-vector congruenced by the Jacobian of unitReportedToRate with all held coordinates removed. Positive definiteness in every free slice is proved. For Z distributed N(0,I⁻¹), the limit is its information-metric projection onto {h : h_i≥0}, with i the free shape coordinate. In ordinary coordinates the projection is Z + I⁻¹ e_i max(0,−Z_i)/(e_iᵀI⁻¹e_i). The Lean statement uses the unique quadratic argmax; unitReported_tangent checks the cone exactly, and the existing Face.Halfspace formula accounts for the projection. This is not generally a Gaussian distribution.

The fit retains every shape-one competitor. Whole-domain confinement uses SgedKernelConfine, SgedKernelConsistency and SgedRegular.held_consistent. In addition to the side-zero, total-width and location escapes, the uniform shape-infinity limit is separated by the existing strict population gap and likelihood envelope. For the local fit, SgedUnitLocal proves a polynomial Lipschitz bound on the feasible ball via the power inequalities and smooth normalizer. SgedUnitReportedLocal proves the a.e. C1 derivative at truth and transfers the Lipschitz bound to all reported slices. It obtains B(x)=M(1+|x|)³ in L6 and an integrable density-ratio Taylor envelope from the bound C exp(−c|x|) on the compact feasible neighborhood. The generic clamped empirical shell, dominated expected quadratic and cone comparison then discharge the remaining local obligations.

### GED, free shape at the shape-one boundary

`Families/GedUnitReportedLimit.lean`

```lean
theorem held_unit_shape_mle_limit {p : V} (hp : p∈fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 3) (i : Fin k) (hi : e i=2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    let q := symmetricPoint p
    let f := symmetricEmbedding e
    let I := unitReportedInformation q f
    let H := faceInformation (unitReportedScore_moments (symmetricPoint_mem hp) (show q 2=1 from hv) f).posDef
    let b := Face.argmax (C := Face.tangent (unitReportedSlice q f) (Held.freeTruth f q)) isClosed_closure
      (Face.zero_mem_tangent _ _ (unitReported_truth_mem (symmetricPoint_mem hp) f)) H
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop (fun z : F ↦ b (op I z))
      (fun _ ↦ P) (multivariateGaussian 0 I⁻¹)
```

The symmetric embedding inserts skewness exactly one. symmetricFactor, symmetricChart, symmetricLogDensity, symmetricLaw and symmetricSlice_eq prove equality of the actual GED reported density, IID law and fitted held slice with that SGED restriction. The fitted-domain clamp of the GED reported scale factor is inactive throughout the feasible domain. The free physical coordinates are unchanged. The actual information is the same explicit score covariance congruence restricted to the indicated free coordinates. Both all-free, and sd-held, regimes have the halfspace projection above. Global consistency inherits the whole-domain result, including width/location escapes and uniform shape-infinity limit; below-one truth is infeasible with free shape.

## Coverage audit

All covered at their feasible points.

| Family | Held regime | Point | Result / theorem |
|---|---|---|---|
| dblpareto | all free | interior | Gaussian — DoubleParetoJoint.held_mle_limit |
| dblpareto | left_rate | interior | Gaussian — DoubleParetoJoint.held_mle_limit |
| dblpareto | left_rate+right_rate | interior | Gaussian — DoubleParetoJoint.held_mle_limit |
| dblpareto | right_rate | interior | Gaussian — DoubleParetoJoint.held_mle_limit |
| ged | all free | 1/2<nu<=1 | Cone at 1; below 1 infeasible — GedRegular.held_unit_shape_mle_limit |
| ged | nu | 1/2<nu<=1 | Gaussian throughout — GedSubunit.held_shape_reported_mle_limit |
| ged | nu+sd | 1/2<nu<=1 | Gaussian throughout — GedSubunit.held_reported_mle_limit |
| ged | sd | 1/2<nu<=1 | Cone at 1; below 1 infeasible — GedRegular.held_unit_shape_mle_limit |
| laplace | sigma | interior | Gaussian — heldScale_mle_limit |
| sged | all free | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| sged | mean | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| sged | mean+nu | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | mean+nu+sd | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | mean+nu+xi | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | mean+sd | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| sged | mean+xi | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| sged | nu | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | nu+sd | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | nu+sd+xi | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | nu+xi | 1/2<nu<=1 | Gaussian throughout — SgedSubunit.held_fixed_shape_reported_mle_limit |
| sged | sd | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| sged | sd+xi | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| sged | xi | 1/2<nu<=1 | Cone at 1; below 1 infeasible — SgedSubunit.held_unit_shape_reported_mle_limit |
| triang | a+b | interior | Gaussian — held_mode_mle_limit |


No model-specific obligations remain for the 24 rows. The free-shape boundary correction is essential. There is no assertion of a universal multidimensional L² bracketing theorem or of a separate abstract DQM equivalence theorem; the proven exact decompositions and one-sided shell route suffice for these families. Information is exact (gamma formulas or the explicit score covariance and Jacobian congruences), not a numerical estimate.

## Validation

### Initial pass (already in starting branch)

Individual successful Lean checks (elapsed wall time in seconds, peak resident memory in KiB; final successful iteration where recorded). Each was run under the requested CPU reservation, nice priority and one Lean thread; no Mathlib rebuild, cache fetch, non-Lean build, git write or board edit.

| Module | Seconds | Peak KiB |
|---|---:|---:|
| LaplaceHeldScale | 2.40 | 1789920 |
| QuantileCrossing | 6.02 | 2171264 |
| TriangHeldMode | 7.82 | 2189748 |
| DoubleParetoFreeScale | 12.06 | 1881728 |
| DoubleParetoConsistency | 2.38 | 1830160 |
| NonsmoothShell | 3.68 | 1847296 |
| SecondChaining | 2.62 | 1842616 |
| SecondShell | 6.37 | 1951608 |
| L2PathShell | 22.73 | 1882140 |
| L2PathContinuity | 5.37 | 1817352 |
| L2NormalizedMean | 3.11 | 1847424 |
| GedSubunitMoments | 3.27 | 1882960 |
| GedSubunitLocation | 3.65 | 1823488 |
| GedCuspL2 | 2.73 | 1870448 |
| GedCuspMean | 6.59 | 1869328 |
| GedCuspLocationLimit | 3.75 | 1888336 |
| GedUnitShape | 3.19 | 1856748 |
| SgedSubunitMoments | 2.86 | 1854308 |
| ScalarPathLimit | checked | not recorded |

The initial aggregate build timed out at 20 minutes (exit 124, peak RSS 3,762,608 KiB) without a Lean error. Its incremental retry passed (9,876 jobs, exit 0, elapsed 4:58.69, peak 1,943,780 KiB).

### Continuation

All commands use /tmp/umvl-cpu/run4, nice -n 10, and LEAN_NUM_THREADS=1. Iteration checks are sequential. GNU time elapsed wall time includes reservation waits; RSS is per-process-tree maximum, not summed memory over Lake workers.

Every one of the 48 new modules was individually checked successfully, and all 48 were built successfully by Lake in the aggregate run. The table gives the aggregate individual job duration and the recorded successful iteration check elapsed/RSS where measured (dash: iteration measurement not recorded).

| Module | Lake job | Iteration seconds | Iteration peak KiB |
|---|---:|---:|---:|
| DoubleParetoJointLimit | 3.5s | 7.73 | 1922272 |
| EmpiricalLinear | 2.9s | 5.13 | 1821292 |
| FacePeeling | 1.0s | — | — |
| FaceShellFields | 3.6s | — | — |
| FaceShellLimit | 2.5s | — | — |
| GedCuspScalarTail | 1.0s | 18.01 | 1847412 |
| GedFixedShapeJoint | 2.6s | 3.33 | 1887100 |
| GedFixedShapeMean | 4.3s | 4.67 | 1890740 |
| GedFixedShapeMoments | 2.6s | 2.98 | 1888640 |
| GedFixedShapeReported | 2.7s | 3.42 | 1896008 |
| GedFixedShapeTail | 3.3s | 22.19 | 1885872 |
| GedUnitReportedLimit | 2.4s | 5.66 | 1908492 |
| HalfspaceClamp | 1.7s | — | — |
| HalfspaceScoreBound | 2.1s | — | — |
| NonsmoothFaceLimit | 2.0s | — | — |
| NormalizedFaceMean | 3.6s | — | — |
| PeelingLocal | 9.2s | 5.93 | 1909344 |
| PowerLipschitz | 1.8s | — | — |
| ResidualEnvelope | 2.3s | — | — |
| ScalarPathTail | 3.7s | 10.41 | 1838296 |
| ScalarShellTail | 2.9s | 2.71 | 1835748 |
| SgedFixedNormalizer | 4.4s | 5.98 | 1930032 |
| SgedFixedPullback | 1.8s | 2.51 | 1865468 |
| SgedFixedReportedLimit | 2.5s | 4.06 | 1893680 |
| SgedFixedShapeConsistency | 2.5s | 2.79 | 1868956 |
| SgedFixedShapeJoint | 2.6s | 3.15 | 1896520 |
| SgedFixedShapeMean | 5.4s | 7.30 | 1921568 |
| SgedFixedShapeMoments | 3.4s | 3.48 | 1915164 |
| SgedFixedShapeTail | 3.4s | 4.05 | 1904712 |
| SgedHalfPath | 3.9s | 2.81 | 1890476 |
| SgedHalfPowerMoments | 3.3s | 3.13 | 1866436 |
| SgedHalfTail | 3.0s | 2.95 | 1879512 |
| SgedPositiveReportedChart | 2.1s | 2.68 | 2170176 |
| SgedSubunitConfine | 4.4s | 7.41 | 1918028 |
| SgedSubunitConsistency | 3.1s | 2.72 | 1887412 |
| SgedSubunitLimit | 1.0s | — | — |
| SgedSubunitPath | 2.6s | 3.33 | 1878768 |
| SgedSubunitShift | 2.6s | 3.15 | 1859500 |
| SgedUnitCriterion | 4.8s | 8.43 | 1921000 |
| SgedUnitEnvelope | 5.7s | — | — |
| SgedUnitLocal | 2.6s | — | — |
| SgedUnitReportedChart | 2.3s | — | — |
| SgedUnitReportedLimit | 2.5s | 4.82 | 1895716 |
| SgedUnitReportedLocal | 9.3s | — | — |
| SgedUnitScore | 2.7s | 3.38 | 1890396 |
| SgedUnitShapeDerivative | 1.9s | — | — |
| TailShell | 10s | 10.06 | 1939912 |
| TailShellPullback | 11s | 11.53 | 1929016 |


**Final aggregate build: PASS.** Under the blocking run4 reservation, nice -n 10 and LEAN_NUM_THREADS=1, the 48 continuation modules were temporarily imported into Asymptotics.lean. The prescribed lake build Asymptotics completed successfully: **10,096 jobs, exit 0, elapsed 6:08.44, peak RSS 2,058,252 KiB** (GNU time, user 631.25 s, system 49.34 s). No Lean errors; the log includes ordinary style/linter warnings. All 48 continuation modules appeared as successful build jobs. The temporary root imports were removed by the exit trap and the explicit git diff --exit-code dev/lean/Asymptotics.lean passed. All 48 new files begin with module, are shorter than 1,500 lines, and the source scan found no forbidden proof shortcuts. The only tracked source-tree change is this report; all continuation Lean modules are new files. No git write, board edit, Mathlib rebuild/cache fetch, or C++/R/JS build was performed.

**Disposition: 24/24 coverage rows proved, including the nine feasible shape-one cone limits; aggregate Lean validation green.**
