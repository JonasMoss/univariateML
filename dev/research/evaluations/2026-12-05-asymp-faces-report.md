# TASK-670 — finite-information faces

Worktree `codex/asymp-faces`. No commits or board edits. This is a partial
formalization report, not a claim of completion of the coverage map.

## Inventory and result

The literal CSV filter (`local_type = face-finite-information`,
`status = none`, excluding sstd/gb2/fpareto/pareto4) returns **28** rows,
not 29. The following table enumerates all of them. Sixteen previously open rows are closed, with consistency, cone limit
and profiled likelihood-ratio chi-bar-square law.
Two PIG rows ask for a theorem that is false at the stated truth; the
actual atom result is formalized. One LST row is misclassified (the
fitter restriction does not apply with location held). Two growing-size
rows need a lattice-cone rather than the present convex-domain theorem.

| Family | Regime | Point | Status |
|---|---|---|---|
| gompertz | all free | exp [atlas limit 3] | **Closed** in log-initial-hazard chart |
| gompertz | a | exp [atlas limit 2] | **Closed** in physical growth coordinate |
| sgomp | all free | eta=0 (boundary member) | **Closed** in physical (b, eta) chart |
| sgomp | b | eta=0 (boundary member) | **Closed** in physical shape coordinate |
| pig | all free | pois [atlas limit 1] | **Closed** in two-cell (d,u) mass chart |
| pig | mean | pois [atlas limit 1] | **Closed** in held-mean deficit chart |
| pig | all free | shape=0 (boundary member) | Obstructed: atom, mean unidentified; exact counterexample proved |
| pig | mean | shape=0 (boundary member) | Obstructed: deterministic MLE/LR; exact theorem proved |
| cmp | all free | nu=0 (boundary member) | **Closed** in (log lambda, nu) chart |
| cmp | lambda | nu=0 (boundary member) | **Closed** in held-rate dispersion chart |
| cmb | nu | cmp [atlas limit 1] | Obstructed as smooth half-space chart; connected-collar impossibility proved |
| bnbinom | all free | nbinom [atlas limit 1] | Partial: ordered-chart consistency proved; local limit open |
| bnbinom | beta | nbinom [atlas limit 1] | Open |
| bnbinom | size | nbinom [atlas limit 1] | Partial: held-size consistency proved; local limit open |
| burr | shape2 | weibull [atlas limit 2] | **Closed** in powered Lomax seam chart |
| invburr | all free | invweibull [atlas limit 3] | Partial: exact seam chart and conditional local limit proved |
| invburr | shape2 | invweibull [atlas limit 2] | **Closed** by reciprocal powered-data transfer |
| trgamma | all free | lnorm [atlas limit 3] | **Closed** in positive Prentice chart |
| invtrgamma | all free | lnorm [atlas limit 3] | **Closed** in reflected-log Prentice chart |
| frechet | all free | gumbel [atlas limit 3] | **Closed** in standardized GEV chart |
| expweibull | all free | invweibull [atlas limit 4] | Open |
| st | all free | sn [atlas limit 1] | Open away from symmetry; singular at symmetry |
| lst | all free | df=1 fitter restriction (Cauchy) | **Closed** in location/log ordinary scale/inverse df chart |
| lst | mu | df=1 fitter restriction (Cauchy) | Misclassified: held mu exempts lower bound |
| lst | sigma | df=1 fitter restriction (Cauchy) | **Closed** in location/inverse df chart |
| std | mean | t2 in ordinary scale (nu down to 2) | **Closed** in log ordinary scale / inverse df chart |
| bbinom | alpha | negative-binomial growing-size face | Obstructed as smooth half-space chart; connected-collar impossibility proved |
| nig | all free | translated or reflected inverse Gaussian [atlas limit 3] | Open |

## New formal results

These files use the existing existence library; no new postulates. The
statements below are from the checked modules.

### Gompertz

`Asymptotics/Families/GompertzExponentialFace.lean`, namespace
`Asymptotics.GompertzExponentialFace`:

```lean
theorem moment_at_zero {n : ℕ} (x : Fin n → ℝ) (j : ℕ) :
    moment x j 0 = ∑ i, (x i)^(j+1)/((j:ℝ)+1)

theorem logLikelihood_at_zero {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :
    logLik x a 0 = (n:ℝ)*Real.log a - a*sampleSum x

theorem held_score_derivative_at_zero {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :
    HasDerivAt (heldScore x a)
      (-(a * (∑ i, (x i)^3/3))) 0

theorem held_zero_maximizes {n : ℕ} (x : Fin n → ℝ)
    (hx : ∀ i, 0 ≤ x i) (hs : 0 < sampleSum x)
    {a : ℝ} (ha : 0 < a) (h : sampleSum x ≤ a*squareSum x/2) :
    IsMaxOn (logLik x a) (Ici 0) 0
```

The proof imports the proven exposure-moment derivative, integrates
powers at zero growth, and invokes the existing strict comparison with
all positive growth candidates. There is no pointwise likelihood
division by growth at this seam.

### PIG zero atom

`Asymptotics/Families/PIGZeroFace.lean`, namespace
`Asymptotics.PIGZeroFace`, reusing `HeldSweepPIG.all_zero_argmax`
and `Discrete4PIG.held_mean_all_zero`:

```lean
theorem incompatible_mean_maximizers {μ ν : ℝ} (hμ : 0 < μ) (hν : 0 < ν)
    (hne : μ ≠ ν) :
    (∀ n : ℕ, 0 < n →
      IsMaxOn (fun q : ℝ × ℝ ↦ zeroLikelihood n q.1 q.2)
        (Ioi 0 ×ˢ Ici 0) (ν,0)) ∧
    ¬ Tendsto (fun _ : ℕ ↦ (ν, (0:ℝ))) atTop (𝓝 (μ,0))

theorem held_mean_zero_exact {μ : ℝ} (hμ : 0 < μ) {n : ℕ} (hn : 0 < n)
    {s : ℝ} (hs : s ∈ Ici 0)
    (hm : IsMaxOn (zeroLikelihood n μ) (Ici 0) s) :
    s = 0 ∧ 2 * (Real.log (zeroLikelihood n μ s) -
      Real.log (zeroLikelihood n μ 0)) = 0
```

Under this truth the entire sample is zero almost surely. In the first
row an arbitrary wrong positive mean is an exact maximizer for every
positive n. In the second row the shape MLE is identically zero, and the
LR against the true atom is identically zero. The usual positive
information Gaussian cone cannot describe either row.

### Integer-size faces (CMB and beta-binomial)

`Asymptotics/Families/DiscreteGrowingSizeFace.lean`:

```lean
def inverseSize : Set ℝ := {t | t = 0 ∨ ∃ n : ℕ, 0 < n ∧ t = (n:ℝ)⁻¹}

theorem gap {t : ℝ} (ht : t ∈ inverseSize) :
    t = 1 ∨ t ≤ 1/2

theorem inverseSize_not_convex : ¬ Convex ℝ inverseSize

theorem no_local_convex {ε : ℝ} (hε : 0 < ε) :
    ¬ Convex ℝ (inverseSize ∩ Icc 0 ε)
```

The midpoint of consecutive inverses never lies in the inverse-size set,
and such pairs occur in every positive collar of zero. This does **not**
disprove a root-n cone limit: at that scale the lattice can be dense
asymptotically. It disproves the proposed direct use of convexity on
the actual fitted domain, including arbitrarily small collars. A
replacement proof has to demonstrate recovery sequences in the
rescaled lattice (with the nuisance coordinate optimized at the same
integer size), plus uniform local expansion and tightness. Extending a
finite-size density to real size is not sufficient to justify replacing
the actual maximization problem.

### Transformed gamma and inverse transformed gamma: full face experiment

New `Asymptotics/Families/PrenticeNormalFace.lean`.
This uses the *whole-domain* signed generalized-gamma block-Wald
exclusion, including normal truth, not an assumed localization event.
Positive signed shape is exactly the physical transformed gamma, as
`trgamma_chart_surjective` and the pre-existing
`TrGamma.logDensity_eq_chart` prove. Negative orientation can be
treated directly, or the inverse transformed gamma can use reflected
log observations and reciprocal physical scale, with the checked
`invtrgamma_chart_logDensity` and `invtrgamma_chart_surjective`
lemmas. The chart (μ,σ,Q) has σ>0 and Q≥0 (taking reflected log
data for invtrgamma); at Q=0 it is the lognormal member. The full
normal-information matrix is exactly `GenGamma.normalInformation σ`
by `GenGamma.information_at_zero`. The local route uses the actual
integrable Hessian envelope and mean Hessian identity from
`GenGammaLimit`, the uniform Hessian LLN and two successive
mean-value estimates from `GammaFaceGrowth`. These yield both the
uniform-on-balls and the relative expansions without any extra
unproved hypotheses. The projected root-n limit uses the former and
relative tightness uses the latter. The profiled LR is derived
separately using two optimized fits and the standardized Gaussian
coordinate normal to the hyperplane.

Public theorem statements (namespace `Asymptotics.PrenticeNormalFace`;
`Parameter = EuclideanSpace ℝ (Fin 3)`, and `law`, `domain`,
`information`, `logDensity` are the GenGamma definitions):

```lean
theorem normal_face_limit [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (hz : p 2 = 0) (s : ℝ)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity (side s) m) :
    let b := Face.argmax (C := Face.tangent (side s) p) isClosed_closure
      (Face.zero_mem_tangent (side s) p (normal_mem_side hp hz s)) (positiveInformation hp)
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (m.estimate n ω)-
        sampleLogLikelihood sample logDensity n ω p))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)

theorem normal_profile_lr [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (hz : p 2 = 0) {s : ℝ} (hs : s ≠ 0)
    (sample : IIDSample P (law p)) (m f : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity (side s) m)
    (hf : MaximizesInProbability sample logDensity (domain ∩ {q | q 2 = 0}) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P)
      chiBarLaw
```

The named `chiBarLaw` is
`(1/2) • Measure.dirac 0 + (1/2) • (gaussianReal 0 1).map (fun x ↦ x^2)`.
Both fits have the same nuisance location/scale, fitted independently
on the same data. `side_tangent` identifies the tangent as
`{h | 0 ≤ s*h 2}`. In the physical families use s=1; inverse
transformed gamma uses -log observations. There is no claim of a
Gaussian limit for the divergent original scale/shape coefficients.

### Full Gompertz and held initial hazard

Module `GompertzBoundaryLimit.lean`. The two theorems are at b=0 in log-initial-hazard/growth coordinates. The held chart fixes log a and is exactly the free growth coefficient. The entire half-space objective is concave; localization is by the convex likelihood comparison, which controls all distant competitors including the rate/hazard escapes without a separate Wald collar. The ambient exposure integral has a Hessian envelope C exp(2 r x) with r=a/4, integrable under exponential truth (2r<a). The score covariance and mean Hessian are both verified by exact exposure and raw-moment integrals. The information matrix and held principal entry are proved in `GompertzBoundaryMoments.information_zero` and `heldInformation_zero`.

```lean
theorem mle_limit {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s clippedLog (coordinateDomain (1:Fin 2)) m) :
    let H := matrixInformation (clippedScoreMoments hp).posDef
    let b := argmax (C:=tangent (coordinateDomain (1:Fin 2)) p) isClosed_closure
      (zero_mem_tangent _ _ (show p ∈ coordinateDomain (1:Fin 2) by simp [coordinateDomain,hp,ambientPoint])) H
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)

theorem profile_lr {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s clippedLog (coordinateDomain (1:Fin 2)) m)
    (hf : MaximizesInProbability s clippedLog (coordinateNull (1:Fin 2)) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s clippedLog n ω (m.estimate n ω) -
        sampleLogLikelihood s clippedLog n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw

theorem held_mle_limit {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (heldLog p) (coordinateDomain (0:Fin 1)) m) :
    let H := matrixInformation
      (Held.scoreMoments_restrict (clippedScoreMoments hp) (Held.coordinate 1)
        (Held.coordinate_isometry 1).injective).posDef
    let b := argmax (C:=tangent (coordinateDomain (0:Fin 1)) (0:U)) isClosed_closure
      (zero_mem_tangent _ _ (show (0:U) ∈ coordinateDomain (0:Fin 1) by simp [coordinateDomain,Held.point])) H
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (heldInformation p) : U → U)) (fun _ ↦ P)
      (multivariateGaussian 0 (heldInformation p)⁻¹)

theorem held_profile_lr {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (heldLog p) (coordinateDomain (0:Fin 1)) m)
    (hf : MaximizesInProbability s (heldLog p) (coordinateNull (0:Fin 1)) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (heldLog p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (heldLog p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### Held-rate shifted Gompertz

Module `ShiftedGompertzHeldFace.lean`. With b fixed, remove the data-only log-density baseline and set T=exp(-b max(x,0)). The objective is -eta T+log(1+eta(1-T)); it is concave on eta≥0. The verified law moments are E T^j=1/(j+1). The score is 1-2T, its variance and negative expected Hessian are 1/3. The second derivative is bounded by 4 on |eta|≤1/2, and all distant parameters are excluded by the convex comparison. `likelihood_eq` identifies the actual fit criterion.

```lean
theorem mle_limit_face {b : ℝ} (hb : 0 < b)
    (s : IIDSample P (law (b,0))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L b) (coordinateDomain (0:Fin 1)) m) :
    let I := matrixInformation information_posDef
    let a := argmax (C:=tangent (coordinateDomain (0:Fin 1)) (0:U)) isClosed_closure
      (zero_mem_tangent _ _ (show (0:U) ∈ coordinateDomain (0:Fin 1) by simp [coordinateDomain])) I
    Consistent P m.estimate 0 ∧
      TendstoInDistribution (rootNError m.estimate 0) atTop
        (a ∘ (op information : U → U)) (fun _ ↦ P) (multivariateGaussian 0 information⁻¹)

theorem profile_lr {b : ℝ} (hb : 0 < b)
    (s : IIDSample P (law (b,0))) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L b) (coordinateDomain (0:Fin 1)) m)
    (hf : MaximizesInProbability s (L b) (coordinateNull (0:Fin 1)) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L b) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L b) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### Held-power Burr and inverse Burr

Module `BurrHeldWeibullFace.lean`. Use transformed data y=c log x for Burr and y=-c log x for inverse Burr. The chart is (1,1,a^c,1/k), with a the limiting Weibull scale in direct observations (reciprocal to the limiting inverse Weibull scale for inverse Burr). `burr_chart_covers` proves no positive finite scale/shape competitor is omitted, and `burr_chart_logDensity` and `reciprocal_chart_logDensity` are exact data-Jacobian transfers, including the face. The gamma seam local expansion and completed beta-prime block-Wald consistency cover the powered Lomax and its exponential boundary. The extra proof `slice_lr` optimizes the two-coordinate information quadratic, with scale nuisance in both fits; the standardized efficient transverse direction yields the chi-bar-square mixture. The theorem is in transformed-data coordinates; the gamma seam information is the full covariance restricted to its two free coordinate directions.

```lean
theorem mle_limit [IsProbabilityMeasure P] {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent alternative (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)

theorem profile_lr [IsProbabilityMeasure P] {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est)
    (hf : MaximizesInProbability sample logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

## Family analysis and remaining proof obligations

The following score calculations are mathematical diagnostics, not
additional Lean theorems. Information matrices quoted here use expectation
under the indicated truth.

### Gompertz (both rows)

Use chart `(log a,b)`, with b nonnegative. The exposure-integral
representation is smooth through b=0 for each finite x. Let U=aX be
unit exponential. The score at zero growth is
`(1-U, (U-U²/2)/a)`; the information in the chart is
`[[1,1/a],[1/a,2/a²]]`. In reported coordinates (a,b) it is
`[[1/a²,1/a²],[1/a²,2/a²]]`. Holding a leaves information 2/a².
The profiled transverse information is 1/a². The held boundary sign
is exactly the score sign from the new theorem; the all-free boundary
sign uses the profile moment comparison in `Misc.lean`.

The existing interior log-hazard concavity excludes all distant
parameters by a sphere comparison, rather than individual escape
envelopes. The interior exponential-tilt lemma cannot be reused
unchanged: under exponential truth E exp(RX) is finite only for R<a.
A sufficiently small ball, using a bound of the form
C(1+x³) exp(r x), with r<a, suffices for the Hessian. These are now discharged by the new boundary-moments and limit
modules. The separate profiled LR compares the two optimized fits;
it is not the increment against a fixed true parameter.

### Shifted Gompertz (both rows)

The existing `ShiftedGompertzLimit.consistent_mle` takes
`p ∈ fitDomain`, not `p ∈ interior`. Thus eta=0 is already included
in its whole-domain consistency statement and the same positive-margin
exclusion can be restricted to b held. Its proof covers extreme rate
and shape via exponential density block bounds, then compact separation.
At eta=0, with U=bX, the physical-coordinate scores are
`((1-U)/b, 1-2 exp(-U))`. Information is
`[[1/b²,-1/(2b)],[-1/(2b),1/3]]`; determinant 1/(12b²).
The held shape information is 1/3 (formally verified) and the
all-free adjusted information is 1/12.
The new all-free module extends the Hessian through zero on an ambient
collar (eta>-1), using the uniformly positive log argument and a
polynomial-in-x envelope under the exponential truth. Its verified
score covariance equals the negative expected Hessian and has the
matrix above. The full-domain existing positive-margin exclusion is
restricted to the fitted and null domains.

### PIG (Poisson rows)

Use t=1/shape with mean μ. For the Poisson truth the formal seam score
is `μ/2 ((X-μ)²-X)`, from the mixing variance μ³/shape;
the mean score is `(X-μ)/μ`. These are orthogonal and the information
in (μ,t) is diag(1/μ, μ⁴/2); holding μ drops its first entry.
The continuation uses an alternative smooth chart:
`d=-log p(0)`, `u=p(1)/p(0)`, with the physical fitted domain
`d>0, d/2<u≤d`; the Poisson face is `u=d`.
The Bessel argument is `t=2(d-u)/d²`. The interior map is
`shape=u/t, mean=u/(1-d*t)`; the inverse from the physical
parameters is exactly verified. The first two mass cells
recover the chart via a continuous inverse, including at the
Poisson truth. Consequently all distant competitors (including
mean-zero, infinite-mean, and finite-parameter escapes) have
uniform finite-prefix population separation. The exact Bessel
polynomial coefficients give bounds for its first and second
derivative ratios, at most c and c², where c=k(k-1)/2.
The logarithm is continued to negative argument by its C²
Taylor polynomial c t-c t²/2; this is only a differentiable
extension, not a negative-shape density. Its Hessian has a
fourth-degree polynomial envelope under Poisson truth.
The (d,u)-score is the linear pullback of the existing two-coordinate
Poisson score, with the transformation sending h to
(2 h_d-h_u, 2(h_d-h_u)/μ²). Thus the information quadratic is
`(2 h_d-h_u)²/μ + 2(h_d-h_u)²/μ²`; the expected Hessian is
proved to be its negative. The held-mean chart uses r=μ-d,
with u=μ(μ-r)/(μ+r), argument 2r/(μ²-r²), fit domain 0≤r<μ.
The score variance and negative expected Hessian are 2/μ²,
consistent with the inverse-shape formula above under the
smooth chart derivative. Both projected limits and profiled
LR laws are formally proved.

At shape zero, the zero-cell mass is
exp(shape/μ - sqrt(2 shape+(shape/μ)²)). Thus the nonzero leakage is
asymptotic to sqrt(2 shape). The likelihood is a support-change
problem with a different local experiment, not an invertible
information matrix for the shape-zero truth. No root-n Gaussian claim
is made for the two atom rows.

### CMP (both rows)

Use (η,ν)=(log λ, ν). At ν=0 and η<0, the law is geometric;
scores are X-E X and minus log(X!)+E log(X!). Their covariance
matrix is formally proved positive definite in the new CMPGeometricMoments module: evaluating a constant combination at
0, 1, and 2 eliminates both coefficients. Held λ drops the first
coordinate. A collar with η≤η0/2<0 and ν≥0 gives the summable
envelopes exp(η0 k/2) times any fixed power of k and log(k!).
The open ambient-domain exponential-family theorem does not apply
because a negative ν has an infinite partition at every finite η.
The new `CMPGeometricExpansion` module instead gives a one-sided cubic
Taylor bound, using the geometric tilted moments. For a feasible
increment v, the statistic projection is bounded in magnitude by
`2 k² ‖v‖` and above by `k ‖v‖`. Thus the exponential Taylor
remainder is dominated by `8 k⁶ exp(r k) ‖v‖³`. Integration yields
the partition ratio expansion, then the log expansion with covariance
Hessian. The domain is convex, including the geometric face,
and the log partition convex by Jensen and normalization. Constrained
convex comparison provides global localization (all distant
competitors, including atom/escape paths), without a separate escape
analysis. The uniform local expansion is deterministic after subtracting
the random linear score. The held-rate theorem uses an isometric
coordinate inclusion, restricted score covariance, and one-dimensional
half-line comparison. Both LR theorems compare the optimized fit
against the optimized geometric submodel.

### CMB (ν held)

The chart is `η=log odds+ν log N, t=1/N`. At positive held ν,
CMP weights dominate the finite-N weights since the extra factor is
the νth power of the product of (1-j/N), j<k. The formal t-score
is `-ν/2 (X(X-1)-E X(X-1))`, paired with X-E X. Information is
the covariance of these scores, positive definite by values at
0,1,2. The finite-N truncation and growing-size paths are essential:
a tail envelope must control derivatives near the endpoint k=N
where naive reciprocal denominators can blow up. The lattice-cone
recovery step is not in the currently used convex theorem, as the
new nonconvexity lemma establishes.

### Beta-negative-binomial (three rows)

Fix NB size r and ratio q=β/α. Set t=1/α. The limiting NB mean is rq.
For fixed r,q, expanding the three gamma ratios gives the candidate
transverse log-mass derivative
```
1/2 [r(r-1) + k(k-1)/q - (r+k)(r+k-1)/(1+q)].
```
It has finite moments under the NB exponential tail; use the NB
scores for r and q together with this quadratic score for information.
Holding size drops its nuisance; holding beta gives the exchanged
size/beta statement. The all-free labelled model has an exact r/β
symmetry, already proved in `BNBinomObstruction`, so consistency must
be in an ordered or quotient chart, not for arbitrary labels. The
geometric/Poisson and degenerate count escapes and the exchanged
chart have to be handled with full-domain finite-prefix recovery.
The interior `BNBinomLocal` and `BNBinomOrdered` results do not
give a uniform gamma-ratio remainder in this chart near t=0.
No ordered seam result is claimed.

### Burr and inverse Burr

With c held, t=1/k, a=s k^(-1/c), use W=(X/a)^c under unit
exponential truth. The log-density correction has derivative
W²/2-W. With log a as the other coordinate, information is
`[[c²,c],[c,2]]`; adjusted inverse-shape information is 1.
The competing scaled Lomax escape is already analyzed in the
beta-prime gamma seam (for the held c case, powered observations
are just Lomax). In particular
`GammaFace.paretoIV_heldPower_face_limit` has **the same Burr likelihood**
in the chart (1,1,a^c,t), using `exp(y/c)` as the observation.
`GammaFace.betaHeld_tangent` gives its two-dimensional half-space.
That theorem proves consistency and the projected Gaussian limit, not
the profiled LR. `GammaFace.beta_mle_limit` additionally gives an
increment against a fixed truth, not a fitted Weibull. The profiled LR on the simultaneously optimized Weibull face is
now proved in `BurrHeldWeibullFace.profile_lr`, with exact reciprocal
data transfer. All-free inverse Burr still has the power score and
competing Pareto escape. The `BurrFace.excludes_weibull_face` theorem excludes
the Weibull path under **interior Burr** truth, and cannot be used
with the truth and alternative interchanged. Global exclusion with the
Weibull truth (all free) is not established here.

### Transformed gamma and inverse transformed gamma

In log data, set t=k^(-1/2), σ=1/(b sqrt(k)),
μ=log a+log(k)/b. The Binet representation yields the log density
(up to parameter-independent terms)
```
-log σ - (log(2π))/2 - Binet(k)
- (exp(t z)-1-t z)/t²,    z=(y-μ)/σ.
```
The face is standard normal in z, and the candidate score is
( z/σ, (z²-1)/σ, -z³/6 ). Projecting off the two normal nuisance
scores leaves -H3(z)/6, information 1/6. The unadjusted information
in (μ,σ,t) is
`[[1/σ²,0,-1/(2σ)],[0,2/σ²,0],[-1/(2σ),0,5/12]]`.
The direct transformed-gamma confinement excludes the lognormal
collar under interior truth. A better route is to reuse the
**signed Prentice generalized-gamma chart**, whose existing
`GenGammaLimit.mle_limit`, `GenGammaBlockWald.excludes_away`,
`GenGammaLocalBounds.localLikelihood_exists`, and
`GenGammaLimit.mean_hessian` already include Q=0 (normal truth).
`TrGamma.logDensity_eq_chart` identifies the positive side
exactly. The required new step is constrained local quadratic
expansion and projection, and inverse transformed gamma follows
by reflection of log data. The score and information above
are already proved in `GenGamma.information_at_zero`. The
Prentice block-Wald margins exclude power endpoint, concentration
and location/scale drift under normal truth including both signed
orientations; these margins restrict to a single side.

### Fréchet

Use the GEV chart of `FrechetGeometry`, reciprocal shape t,
scale a and centered location b. With y=(x-b)/a the transverse
log-density score is y²/2-y-e^(-y)y²/2 at t=0. The information
is its covariance with Gumbel location and scale scores. Polynomial
powers of y and exp(-y) have the needed moments under Gumbel.
For finite t>0 the density vanishes at x≤b-a/t, so an ordinary
ambient Taylor expansion of the *log* density is not legitimate.
The continuation uses the newer `GEVSeam` confinement and majorant
modules. The completed GEV face has full-domain positive margins
from universal confinement and compact Hellinger separation. The
relative quadratic expansion holds for the smooth upper majorant,
using its integrable Hessian envelope on the compact local box.
The constrained oracle is the information-metric projection onto
the nonnegative reciprocal-shape half-space. The sample-wide
clearance event places all observations in the common support
throughout the shrinking comparison window. Constrained
moving-support comparison proves root-n localization; the same
events give the optimized value error in probability for both
fits, followed by the chi-bar-square profile law. The exact
reported Fréchet chart is supplied by `Frechet.fromGEV`.

### Exponentiated Weibull

Use t=1/log c (c the diverging exponent), b=k t, and
s=a(log c)^(1/b). Then with y=log(x/s),
`(x/a)^b = exp(k t y)/t`. The log of the limiting CDF is
`-exp(-k y)`: the formal first correction comes from
`(1-exp(k t y))/t = -k y - t k²y²/2 + ...`.
The term exp(-1/t) from the powered CDF must also be bounded
uniformly. The competing power endpoint and concentration escapes
are listed in the existence dossier; their statistical envelopes
under inverse-Weibull truth are not yet proved. Current
`ExpWeibull.lean` supplies regular density algebra, not seam
normalization, score covariance or whole-domain separation.
The formal transverse log-density score in log data is
`k y - k² y² (1-exp(-k y))/2`, obtained by differentiating the
log-density form log(b u)+A-exp(A) with A=log c-u. With
W=exp(-k y), this is -log W-(log W)²(1-W)/2. Its covariance
with the inverse-Weibull location and power scores gives the
information in this chart. Uniform control and Lean verification
of that identity remain open.

### Skew Student

At finite nonzero skew and infinite df the candidate t=1/df
coordinate is smooth pointwise; local score expansion includes
both the t-density and t-CDF corrections. Normal and skew-normal
tail envelopes and separation from concentrated and other
skew-t escapes remain to be verified at the face. At skew zero,
the ordinary skew-normal location and skew scores are proportional
(the skew score is a constant times standardized x), so the joint
information is singular at the proposed point. A theorem uniform
over all skew-normal members with invertible information is false;
a separate coupled singular chart is required. No nonzero-skew
information identity or cone limit is established here.

### Location-scale Student and standardized Student (four rows)

For LST with free location, the fitter uses df≥1, so Cauchy at
df=1 is a genuine lower face. The continuation of this work uses
`StudentSmallDfConfine` (subsequent development in master) and
`StudentSmallDf` to establish both all-free and held-scale results.
The former uses a compact-density envelope for Hellinger separation
instead of the nonintegrable inverse square root of the Cauchy density.
Its full-domain positive margin covers normal, small scale, and location
escape comparisons. The latter has log-polynomial local derivative
bounds at every positive inverse df, including 1, with positive
information and the Hessian identity. Restrict to inverse df in [0,1];
the upper face has tangent h_df≤0 in that chart. Holding physical
ordinary scale simply holds the log scale; the covariance submatrix
is the information. Holding mu, however, explicitly exempts the
df≥1 fitting restriction according to the dossier (Details and
existence statement). df=1 at fixed location is an interior truth
in the actual fit domain. This row should be reclassified, not given
a constrained df=1 theorem.

For STD with mean held and df down to 2, set
ordinary scale τ=sd sqrt(1-2/df); the face has finite τ and
divergent public SD. The cone is in (τ,df), not in public SD.
Information is the two-coordinate Student score covariance
at df=2. The competing normal face, tied collapse and extreme scale escapes
are covered by the existing heavy Student population separation:
the t2 truth is strictly inside its larger inverse-df domain (0,1).
Restriction to the held-location plane and inverse df in [0,1/2]
preserves these margins. Local ambient derivatives and the information
submatrix are inherited through the isometric coordinate embedding;
the tangent cone is the nonpositive inverse-df half-space.

### Beta-binomial (alpha held)

Let α be fixed, β=N/q, t=1/N. The NB face is shape α and mean
αq. For fixed count k the candidate t-score, from falling
factorial and gamma ratios, is
```
-k(k-1)/2 + α(α-1)q/2
+ [k(k+1)-α(α-1)] q/(2(1+q)).
```
The NB q-score is linear in k; information is the two score
covariance. The growing-size finite support and competing
all-zero/endpoints require uniform finite-prefix recovery and
tail control. As for CMB the chart is a lattice accumulating
at zero, and no convex-domain theorem directly applies.
The new lattice obstruction applies, not a disproof of the
predicted asymptotic cone.

### NIG

With t=α-|β|>0, h=αδ²>0, q=1/α→0 and fixed orientation,
the characteristic exponent (apart from the location shift) is
```
sqrt(h) [sqrt(2t-q t²) - sqrt(2(t-iu)-q(t-iu)²)]
```
for the positive skew orientation; the reflected limit reverses
u. This gives the translated IG law at q=0. It is not a proof
of a smooth *density* extension and positive rank. The
inverse-Gaussian threshold is moving and the truth has one-sided
support; density leakage outside that support and its interaction
with the location score must be controlled. Other escapes include
normal and Cauchy-type limits and localized spikes. Existing
`NIGBlockBound` and `NIGDistinctEscape` prove finite-data controls,
not population margins for this face. Information and stochastic
localization are open; the candidate half-space has not been
proved or disproved.

### All-free shifted Gompertz — checked statements

Module `ShiftedGompertzBoundaryMoments.lean`.

```lean
theorem mle_limit_face {p : V} (hb : 0<p 0) (hz : p 1=0)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m) :
    let I := matrixInformation (scoreMoments hb hz).posDef
    let b := argmax (C:=tangent fitDomain p) isClosed_closure (zero_mem_tangent _ _ (face_mem hb hz)) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹)

theorem profile_lr {p : V} (hb : 0<p 0) (hz : p 1=0)
    (s : IIDSample P (law (physical p))) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m)
    (hf : MaximizesInProbability s L nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s L n ω (m.estimate n ω) -
        sampleLogLikelihood s L n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### Held-mean standardized Student — checked statements

Module `StdT2Face.lean`.

```lean
theorem mle_limit_face {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain (t p)) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹)

theorem profile_lr {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### CMP geometric seam, all free and held rate — checked statements

Module `CMPGeometricExpansion.lean`.

```lean
theorem mle_limit_face {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity domain m) :
    let I := matrixInformation (scoreMoments hp hz).posDef
    let b := argmax (C:=tangent domain p) isClosed_closure (zero_mem_tangent _ _ (truth_mem hp hz)) I
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)

theorem mle_limit_face {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (CMPGeometric.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let I := matrixInformation (scoreMoments hp hz).posDef
    let b := argmax (C:=tangent fitDomain 0) isClosed_closure (zero_mem_tangent _ _ fit_truth) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹)

theorem profile_lr {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity domain m)
    (hf : MaximizesInProbability s logDensity nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood s logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw

theorem profile_lr {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (CMPGeometric.law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### Location-scale Student at Cauchy, held scale and all free — checked statements

Module `LstCauchyFace.lean`.

```lean
theorem mle_limit_face {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain (t p)) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹)

theorem mle_limit_face {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain (t p)) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹)

theorem profile_lr {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw

theorem profile_lr {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### Fréchet Gumbel seam — checked statements

Module `FrechetGumbelFace.lean`.

```lean
theorem mle_limit_face (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain half) m) :
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (argmax half_closed half_zero I ∘ (op seamInformation : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 seamInformation⁻¹)

theorem profile_lr (s : IIDSample P Frechet.standardLaw) (m f : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain half) m)
    (hf : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain plane) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s realLog n w (m.estimate n w) -
        sampleLogLikelihood s realLog n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw
```

### PIG Poisson seam — checked statements

Namespaces `PIGPoissonFace` and `PIGHeldPoissonFace`.

```lean
theorem mle_limit_face {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (truthLaw μ hμ)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain m) :
    let I := matrixInformation (scoreMoments hμ).posDef
    let b := argmax (C:=tangent domain (truth μ)) isClosed_closure (zero_mem_tangent _ _ (truth_mem hμ)) I
    Consistent P m.estimate (truth μ) ∧
    TendstoInDistribution (rootNError m.estimate (truth μ)) atTop
      (b ∘ (op (information μ) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information μ)⁻¹)

theorem mle_limit_face {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L μ) (fitDomain μ) m) :
    let I := matrixInformation (scoreMoments hμ).posDef
    let b := argmax (C:=tangent (fitDomain μ) 0) isClosed_closure (zero_mem_tangent _ _ (fit_truth hμ)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M μ) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M μ)⁻¹)

theorem profile_lr {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (truthLaw μ hμ)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain m)
    (hf : MaximizesInProbability s extLog nullDomain f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s extLog n w (m.estimate n w)-
        sampleLogLikelihood s extLog n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw

theorem profile_lr {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L μ) (fitDomain μ) m)
    (hf : MaximizesInProbability s (L μ) nullDomain f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (L μ) n w (m.estimate n w)-
        sampleLogLikelihood s (L μ) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw
```

## Check log

All individual Lean invocations used the prescribed CPU wrapper,
`nice -n 10`, and `LEAN_NUM_THREADS=1`. The checkout started with
missing dependency object files (including GompertzConfine), not a
ready-to-check Asymptotics build. Initial baseline build was interrupted
after producing numerous missing predecessor artifacts to allow
individual independent checks. No Mathlib rebuild or cache update
was requested.

| Module | Last successful individual check elapsed | Peak RSS |
|---|---:|---:|
| PIGZeroFace | 2.45 s | 1,376,140 KiB |
| GompertzExponentialFace | 5.80 s | 1,859,984 KiB |
| DiscreteGrowingSizeFace | 5.32 s | 1,741,860 KiB |
| PrenticeNormalFace | 5.67 s | 1,772,468 KiB |
| BurrHeldWeibullFace | 4.17 s | 1,779,264 KiB |
| FaceHessianCommon | 4.42 s (before final coordinate helper additions) | 1,749,380 KiB |
| GompertzBoundaryMoments | 4.81 s (before explicit matrix lemma) | 1,763,852 KiB |
| GompertzBoundaryLimit | 5.11 s | 1,731,216 KiB |
| ShiftedGompertzHeldFace | 5.81 s | 1,775,456 KiB |

| ShiftedGompertzBoundaryMoments | 23.08 s | 1,971,736 KiB |
| StdT2Face | 4.16 s | 1,737,796 KiB |
| CMPGeometricMoments | 3.96 s | 1,956,624 KiB |


The final temporary-import build including all twelve new modules
completed successfully: **9624 jobs**, exit status 0, wall time
**37.92 s**, peak RSS **1,776,388 KiB** (GNU time reports the maximum
resident size of a process, not aggregate concurrent memory). The
temporary imports were removed and `git diff --exit-code --
Asymptotics.lean` succeeded. The prior full integration builds also
succeeded (9604 jobs, 5:34.69, 1,927,880 KiB; 9614 jobs, 16.56 s,
1,589,960 KiB).

Nine rows were closed at the first checkpoint. The two PIG atom rows have checked negative
results, and the held-location LST row needs reclassification. At that checkpoint the
other sixteen rows were **unfinished**, not claimed impossible: in
particular the discrete-growing-size results establish a limitation
of the available convex-domain route rather than failure of the
statistical conclusion. No conditional theorem with an unproved
family-specific confinement or information identity is counted as closed.

Continuation checks through `/tmp/umvl-cpu/run4`:

| Module | Elapsed | Peak RSS |
|---|---:|---:|
| CMPGeometricExpansion | 25.19 s | 2,252,024 KiB |
| LstCauchyFace | 6.67 s | 1,890,260 KiB |
| FrechetGumbelFace | 12.19 s | 1,972,004 KiB |
| PIGPoissonFace (combined all-free and held-mean before completion transfer) | 12.43 s | 2,366,544 KiB |

## Continuation: additional partial results and precise remaining obligations

### Growing integer size

`GrowingSizeTopology.lean` proves the stronger topological obstruction,
not merely nonconvexity in inverse-size coordinates:

```lean
theorem no_connected_chart {E : Type*} [TopologicalSpace E]
    {D : Set E} (hc : IsPreconnected D) {f : E→ℝ} (hf : ContinuousOn f D)
    (hD : MapsTo f D inverseSize) {x y : E} (hx : x∈D) (hy : y∈D)
    (hx0 : f x=0) (hypos : 0<f y) : False
```

Every neighborhood spanning zero and a positive inverse integer size
would have connected image spanning an interval with missing points.
This rules out an actual smooth half-space collar for CMB held nu and
beta-binomial held alpha. It does **not** rule out a lattice asymptotic
cone: establishing recovery sequences at root-n scale and adapting
the quadratic comparison theorem is an alternative unfinished route.

### Beta-negative-binomial

`BNBinomNegativeBinomialFace.lean` uses the exact gamma mass on
positive inverse alpha and the NB mass at zero. In coordinates
(r,q=beta/alpha,t=1/alpha), the successive probability ratio multiplied
by k+1 is (r+k)(q+tk)/(1+q+t(r+k)).
The first four cells determine three consecutive ratios; writing those
ratios as (X+W k+T k²)/(1+Tk) allows continuous recovery at the NB face,
with ordering r t≤q in the all-free fit and direct inversion at fixed
r. Finite-prefix separation of normalized masses excludes every
escape in these charts, without requiring a tail envelope for the
candidate log density. The actual normalized masses and recurrence
are checked against the existence library.

```lean
theorem consistent_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity orderedDomain m) :
    Consistent P m.estimate (truth r q)

theorem consistent_held {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (heldDomain r) m) :
    Consistent P m.estimate (truth r q)
```

The proposed transverse score is
[r(r−1)+k(k−1)/q−(r+k)(r+k−1)/(1+q)]/2.
The gamma-ratio normalizer is available from GammaRatioSeam, but
the count-dependent product expansion, Hessian envelope, expected
Hessian identity, positive information, score CLT and profile LR
are not yet formalized. The held-beta row also needs the exact
exchange of the size and beta labels. These three rows remain open.

### Inverse Burr, all free

`BurrSeamConfine.lean` generalizes the existing two-window envelopes
to arbitrary probability truth with positive interval masses and
integrable truth log density. It excludes low-shape escapes outside
a compact positive Burr chart and large-shape escapes outside bounded
power and shifted log-scale windows. `InvBurrWeibullFace.lean` proves
that the fixed-first-shape GammaFace slice is exactly the Burr
interior, with inverse chart (k,c,m) ↔ (1,c,exp(m−log k/c),1/k).
It proves both directions and convexity of the completed domain.

```lean
theorem logDensity_interior {p : V} (hp : p∈domain) (ht : 0<p 3) (y : ℝ) :
    GammaFace.logDensity y p = Burr.logDensity y (toBurr p)
```

The conditional local theorem `local_limit_of_consistency` specializes
the fully proved GammaFace quadratic experiment and cone limit to
this slice. Its information is the restriction of GammaFace.information
to coordinates (power, stable scale, inverse k); the gamma shape is
fixed at one. Its likelihood-ratio conclusion is against the point
truth, not the profiled null. To close this row still requires transferring
the compact exclusions to the closed seam chart under Weibull truth,
strict compact separation there, the exact reflected-log data transfer
to inverse Burr, and the profiled null/halfspace LR comparison.

### Other still-open rows

- Exponentiated Weibull: the inverse-Weibull escape requires control of
  the chart at diverging exponentiation parameter, including derivatives
  of the remainder and uniform confinement against every competing
  escape. No finite-information proof or LR is claimed.
- Skew Student: the skew-normal face away from zero skew needs
  derivatives of the Student CDF and its skewing factor in inverse-df,
  an integrable local envelope, rank of the information and global
  confinement. The symmetry singularity is separate and does not
  establish obstruction at the nonzero-skew target.
- NIG: the translated/reflected inverse-Gaussian limit changes support.
  A finite-information chart and uniform control of near-support
  observations, support-dependent comparison, full-domain exclusion,
  and LR remain open.

The held-location LST case is not a boundary of the actual fit:
the merged regular theorem `StudentHeldSmallDf.lst_hold_mu` uses
positive df, including df=1 in its interior.

### Continuation integration

The first continuation temporary-import build of eight new modules
(including the split PIG held-mean module and complete atom-transfer
lemmas) was green: 9784 jobs, 58.14 s elapsed, 1,960,524 KiB peak RSS,
exit 0. The Frechet reported-chart identity and the PIG completed
physical chart transfers passed individual checks before this build.
The split keeps each source module below 1500 lines.

Additional individual checks: GrowingSizeTopology 4.06 s /
1,878,172 KiB; BNBinomNegativeBinomialFace 3.53 s / 1,908,152 KiB.
BurrSeamConfine and InvBurrWeibullFace also passed individual checks
(their final individual commands were not wrapped in GNU time).

**Accounting: 16 closed, 2 false atom targets, 2 smooth-chart
topological obstructions, 1 misclassified interior, 7 unfinished.**
A green build establishes the checked declarations, not closure of
the seven remaining statistical claims.

The subsequent final integration including InvBurrWeibullFace completed
**9786 jobs, 7.80 s, peak RSS 1,571,380 KiB, exit status 0** via
`/tmp/umvl-cpu/run4` with `LEAN_NUM_THREADS=1`. The temporary imports
were restored and `git diff --exit-code -- Asymptotics.lean` passed.
