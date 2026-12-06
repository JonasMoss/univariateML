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

## Continuation after the second merged checkpoint

### All-free inverse Burr: closed

`InvBurrSeamConsistency.lean` completes the row at inverse Weibull.
The free chart is (power, stable reciprocal scale, inverse first shape),
translated by its true value `p` (gamma shape fixed at one). Its information
`M p` is the principal submatrix of `GammaFace.information p` on indices
1,2,3. The tangent set is the halfspace with nonnegative last coordinate.
The two-window Burr bounds now apply under Weibull truth; their compact
images in the stable chart include the t=0 edge, and continuity extends
the uniform exclusion there with half the positive margin. Every candidate
is integrable under this truth, is normalized, and is distinct from the true
Weibull except at the truth: the finite Burr tail distinction is
`Burr.weibull_distinct`. The integrable local upper envelope is
`log (power+1)-1`. This gives full-chart compact Wald separation and
consistency. The already established C² gamma-seam expansion restricts
isometrically, including its relative bound, and yields the compressed
positive information Gaussian cone law and profiled chi-bar-square LR.
The exact reflected-log transfer subtracts the common Jacobian log x;
the physical inverse Burr chart covers every strictly positive triple.

```lean
theorem inverse_mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (inverseLaw p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (inverseL p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹)

theorem inverse_profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (inverseLaw p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (inverseL p) (fitDomain p) m)
    (hf : MaximizesInProbability s (inverseL p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (inverseL p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (inverseL p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

The checked module also proves `inverseLog_interior`, `inverseLog_face`,
`physical_covers` and the exact maximization and LR transfers. Its timed
individual check passed in 4.80 s, peak RSS 1,955,456 KiB.

### Beta-negative-binomial: all three rows closed

`BNBinomSeamDensity.lean` proves the log-density extension as the sum
of the normalized zero-cell term
`-r log(1+q) + ratioExt r t - ratioExt r (t/(1+q))`
and finite log-recurrence terms. It agrees exactly with the library
gamma mass and the NB face. Each count section is C² at every feasible
parameter, including t=0. The count recurrence gives the score increments
and shows that no nonzero linear combination of the three scores is
constant (evaluate the quadratic polynomial at counts 0,1,2). The
information is the covariance of this centered score in (r,q,t).
The held-size and held-beta information is its submatrix on indices
1,2, in the centered free chart (q displacement, t).

For any bounded upper nuisance coordinates and arbitrarily large
integer m, `polynomial_tail` proves a uniform mass majorant
C/(k+1)^m in a sufficiently small nonnegative t collar. It follows from
the recurrence and Bernoulli inequality. The local score and Hessian
bounds are C(k+1)^2 and C(k+1)^3, respectively. Taking m=10 permits
differentiation of normalization twice at positive t under counting
measure and passage to zero by dominated convergence, proving score
centering and the full expected-Hessian identity at zero. The
compact-feasible Hessian law of large numbers and convex segment
Taylor theorem in `BNBinomSeamLocal.lean` give both absolute uniform
and relative expansions. For the ordered chart the label-order
restriction is inactive in a neighborhood of the seam; consistency
from the previous checkpoint permits restriction to a convex ball
intersected with the halfspace. For held size the affine slice is
itself convex and the expansion restricts isometrically. For held
beta the exact mass swap gives the same experiment. Coverage of
every physical positive triple (up to the exact label symmetry) and
of every positive held pair is checked.

```lean
theorem mle_limit_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog orderedDomain m) :
    let I := matrixInformation (information_posDef hr hq)
    let C : Set V := coordinateDomain 2
    let b := argmax (C:=C) (isClosed_le continuous_const (pr 2).continuous)
      (by change (0:ℝ)≤0; exact le_rfl) I
    Consistent P m.estimate (truth r q) ∧
    TendstoInDistribution (rootNError m.estimate (truth r q)) atTop
      (b ∘ (op (information (truth r q)) : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information (truth r q))⁻¹)

theorem profile_lr_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog orderedDomain m)
    (hf : MaximizesInProbability s extLog orderedNull f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s extLog n w (m.estimate n w)-
        sampleLogLikelihood s extLog n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw

theorem mle_limit_face {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) (fitDomain r q) m) :
    let I := chartInfo hr hq
    let b := argmax (C:=tangent (fitDomain r q) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hr hq)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M r q) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M r q)⁻¹)

theorem profile_lr {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) (fitDomain r q) m)
    (hf : MaximizesInProbability s (L r q) (nullDomain r q) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (L r q) n w (m.estimate n w) -
        sampleLogLikelihood s (L r q) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw
```

The last two statements are in `BNBinomHeldNegativeBinomialFace`;
`held_beta_mle_limit` and `held_beta_profile_lr` have the identical
statements in the swapped chart justified by `held_beta_actual` and
`held_physical_covers`. The all-free fit is identifiable only in the
ordered label quotient, not the raw duplicate labels.

Individual check timings: density module 19.17 s / 2,074,796 KiB
(before splitting off the local module); final local module 10.02 s /
2,000,236 KiB. Both green.

### Revisit of the two growing-integer-size rows

The connected-collar obstruction remains correct as a statement about
the topology of the exact feasible parameter set. It is **not** a
statistical obstruction to an asymptotic cone. The new
`GrowingSizeCone.lean` proves the following exact rounding bound:

```lean
theorem rounded_inverse {s b : ℝ} (hs : 0<s) (hb : 0≤b) :
    ∃ t∈inverseSize, 0≤s*t ∧ s*t≤b ∧ b-s*t≤b^2/s
```

Here `inverseSize = {0} ∪ {1/N : N positive integer}`. Round
(s/b) upward when (b>0); the error on a bounded ball is at most
(R^2/s), with no interpolation of the fitted size. At (s=\sqrt n)
this yields uniform feasible recovery for the local halfspace.
The nonconvex quadratic comparison theorem gives both the
optimizer law and an optimized-value approximation:

```lean
theorem lattice_local_limit {p : V} (hp : p 1=0)
    {J : V→L[ℝ]V} (H : Information J)
    {U m : ℕ→Ω→V} {Z : Ω'→V} {A : ℕ→Ω→V→ℝ}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain latticeDomain p) A J U)
    (hmin : Tendsto (fun n ↦ P {w | ¬(m n w∈localDomain latticeDomain p n ∧
      IsMinOn (A n w) (localDomain latticeDomain p n) (m n w))}) atTop (𝓝 0))
    (hloc : BoundedInProbability P m) (hmeas : ∀ n, AEMeasurable (m n) P) :
    let b := argmax halfspace_closed halfspace_zero H
    TendstoInDistribution m atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInMeasure P (fun n w ↦ A n w (m n w)-criterion J (U n w) (b (U n w)))
      atTop (fun _ ↦ 0)
```

The square-root inverse-size coordinate does not remove the
disconnected topology and does not have a regular root-n transverse
limit. It does have the following transformed limit, conditional on
the inverse-size limit:

```lean
theorem squared_coordinate_limit {p : V} (hp : p 1=0)
    {m : ℕ→Ω→V} {Z : Ω'→V}
    (h : TendstoInDistribution (rootNError m p) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ Real.sqrt (Real.sqrt (n:ℝ))*Real.sqrt (m n w 1))
      atTop (fun w ↦ Real.sqrt (Z w 1)) (fun _ ↦ P) Q
```

Thus its transverse rate is n^(1/4) and its limit is the square root
of the nonnegative projected coordinate, not a Gaussian quadratic
criterion in the new coordinate. The geometric result and comparison
are unconditional as abstract theorems, but the sample-specific
expansion and tightness hypotheses must still be verified for each
family.

#### CMB, held nu

`CMBGrowingFace.lean` proves actual consistency on the entire
unbounded size lattice including the CMP face, at every positive
held dispersion. Use η=log(lambda), t=1/N. The exact normalized
finite weights are the CMP weights times the falling factorial
correction ∏(j=0,...,k-1)(1-tj)^nu on k≤N and zero thereafter.
`mass_cutWeight` proves the exact identity with the existence-library
finite CMB and CMP face masses; `mass_tendsto` proves coordinatewise
convergence by dominated summation, with envelope CMP.weight (η+1) nu k
on a neighborhood. All polynomial moments of the CMP truth are finite.

Three cell masses recover η=log(w1/w0) and
t=1-2(w0 w2/w1²)^(1/nu), even for N=1. Continuous recovery at the
truth yields a uniform separated-cell gap over every escape.
Since finite-size candidates have missing support, use true **product**
likelihood, not the real-valued Lean log of zero. The generic
`separated_product_excluded` in GrowingSizeCone smooths candidates
toward the positive truth solely for the exclusion bound; it does not
modify the actual maximization. The resulting finite-prefix uniform
separation excludes all escaping candidates.

```lean
theorem consistent (ν : ℝ) (hν : 0<ν) (η : ℝ) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (fitLaw ν hν (truth η)))
    (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m) :
    Consistent P m.estimate (truth η)

theorem mass_cutWeight (ν : ℝ) (hν : 0<ν) {p : V} (hp : p∈latticeDomain) (k : ℕ) :
    mass ν hν k p=cutWeight ν p k/Z ν p

theorem mass_tendsto (ν : ℝ) (hν : 0<ν) (η : ℝ) (k : ℕ) :
    Tendsto (mass ν hν k) (𝓝[latticeDomain] (truth η))
      (𝓝 (mass ν hν k (truth η)))

theorem information_posDef (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    (information ν hν η).PosDef
```

The candidate information is the covariance of (k,-nu*k*(k-1)/2);
finite second moments and strict positive definiteness are proved
using cells 0,1,2. Identifying the normalized score and proving the
uniform partition and log-weight expansions, the one-sided relative
lower bound for product contrasts, and the profiled LR still remain.
The ideal unbounded-size row is **not closed**.

The literal finite cap is different: `cmb_cap_excluded` shows
that a positive-probability true cell above any fixed cap is observed
eventually with probability tending to one. All candidates below that
cap then have zero product likelihood. That is a genuine obstruction
for the capped model, not the ideal row in the coverage matrix.

Individual CMB module check: 10.39 s / 2,203,488 KiB, exit 0.

#### Beta-binomial, held alpha

The same lattice geometry and comparison apply; the smooth-collar
obstruction does not exclude a root-n inverse-size limit.
For fixed alpha=a and chart q=beta/N,t=1/N, the adjacent-mass ratio
multiplied by k+1 is
(a+k)(1-tk)/(1+q-t(k+1)) on the positive support. At the NB truth
the first two ratios give u=a/R0, v=R1/(a+1), with
t=(1-vu)/(1-v), q=u-1+t, since v=1/(1+q)<1 at the truth.
This is a proposed local mass-recovery route, not a checked
family-specific theorem. The exact recurrence, uniform recovery,
normalizer Taylor estimates, support-sensitive comparison and LR
remain to be formalized. This row is **not closed**.

### Continuation ledger

The earlier table is retained as the historical checkpoint. Changes
in disposition in this continuation:

| Family | Regime | Point | Continuation disposition |
|---|---|---|---|
| invburr | all free | invweibull [atlas limit 3] | **Closed**, full consistency and profiled LR |
| bnbinom | all free | nbinom [atlas limit 1] | **Closed**, ordered chart |
| bnbinom | size | nbinom [atlas limit 1] | **Closed**, held-size chart |
| bnbinom | beta | nbinom [atlas limit 1] | **Closed**, exact label exchange |
| cmb | nu | cmp [atlas limit 1] | Partial: exact mass, consistency, covariance rank, lattice comparison; local expansions/LR open |
| bbinom | alpha | negative-binomial growing-size face | Partial: lattice comparison and squared-coordinate transfer; family-specific proofs open |
| expweibull | all free | invweibull [atlas limit 4] | Open: full confinement and seam derivative estimates |
| st | all free | sn [atlas limit 1] | Open: nonzero-skew information/local expansion and confinement |
| nig | all free | translated or reflected inverse Gaussian [atlas limit 3] | Open: support-changing chart, confinement and local expansion |

The remaining rows have mathematical proof obligations, not established
impossibility results; in particular the two lattice rows should not
be marked impossible solely because the feasible topology is
disconnected. Totals over the historical 28-row ledger: **20 closed,
2 false atom targets, 1 misclassified interior, 5 unfinished**.

### Continuation verification

New modules: InvBurrSeamConsistency, BNBinomSeamDensity,
BNBinomSeamLocal, GrowingSizeCone, CMBGrowingFace. All five were
temporarily imported before the root module's public section.
Final `lake build Asymptotics` through
`/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1`:
**10010 jobs, exit 0, 10.07 s elapsed, 1,841,196 KiB peak RSS**.
The root imports were removed and `git diff --exit-code -- Asymptotics.lean`
passed. No commits or board edits were made.


## Continuation: support-changing growing-size rows

### CMB held dispersion — closed on the ideal unbounded size lattice

The earlier three-cell recovery, consistency and covariance positivity
are now supplemented by `CMBGrowingExpansion.lean` and
`CMBGrowingLimit.lean`. Write η=log(lambda), t=1/N,
(T(k)=(k,-\nu k(k-1)/2)), and (B(k)=\sum_{j<k}j^2).
The information is the covariance of T under the CMP truth.
The partition expansion is
(\log Z(\theta+v)-\log Z(\theta)
=\langle ET,v\rangle+\frac12 v^TIv-
\frac12\nu v_t^2 EB+O(\|v\|^3))
uniformly for nonnegative transverse displacement in a fixed collar.

The unnormalized finite-size log correction
`fallLog` is bounded above by its quadratic expansion
(-\nu t\sum j-\nu t^2\sum j^2/2) on its true support, with
absolute error at most (2\nu k^4t^3) for (tk\le1/2).
The cutoff weight and its quadratic approximation differ by at most
the CMP weight times ((2\nu+8)(k+1)^4 t^3), including all counts
outside the support. Expanding the latter weight and integrating gives
a cubic partition remainder dominated by a constant times
((k+1)^9\exp(k)); CMP at positive held dispersion has these tilted
moments, by comparison to the partition with η increased by ten.
The normalization calculation is on the actual finite law, not a
continuously fitted size.

The sample fourth-moment LLN implies all observed counts satisfy
(tk\le1/2) simultaneously on any bounded root-n local lattice ball
with probability tending to one (`small_counts`). The empirical
mean of B removes the B term in the partition expansion. For a
consistent product maximizer outside bounded local balls, the global
one-sided log correction bound yields the relative *lower* quadratic
contrast bound, which suffices for root-n tightness. A zero-product
candidate is assigned a positive contrast in the comparison, never
treated as a finite log likelihood. Positive-product maximizers
minimize this comparison contrast, and the optimized contrast agrees
with actual log likelihood on events whose probabilities tend to one.

The lattice recovery and comparison from GrowingSizeCone give the
limit for the full cone, and the null t=0 is the exact line. The same
score draw drives both optimized criteria. Their difference gives the
profile LR with law (\frac12\chi^2_0+\frac12\chi^2_1).

Checked statements (section variables are (\nu>0,\eta,P,s), with s
IID from the CMP truth):

```lean
theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m) :
    let I := matrixInformation (information_posDef ν hν η)
    let b := argmax halfspace_closed halfspace_zero I
    Consistent P m.estimate (truth η) ∧
    TendstoInDistribution (rootNError m.estimate (truth η)) atTop
      (b ∘ (J ν hν η : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information ν hν η)⁻¹)

theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m)
    (hf : ProductMaximizes s (mass ν hν) nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood s (L ν hν) n w (m.estimate n w)-
      sampleLogLikelihood s (L ν hν) n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw
```

The earlier squared-coordinate transfer now applies unconditionally
to these product maximizers: (n^{1/4}\sqrt{\hat t}) converges to
the square root of the nonnegative projected coordinate. The fixed
implementation cap remains a distinct obstruction as previously
proved, and is not the estimand of this row.

The last timed individual CMBGrowingLimit check passed in 14.35 s,
peak RSS 2,268,472 KiB. The intermediate build including the CMB
expansion and limit and the beta-binomial recovery module passed in
22.73 s, peak RSS 1,895,792 KiB.

### Beta-binomial held alpha — closed on the ideal size lattice

The actual chart is (q=\beta/N>0,t=1/N\ge0) with (t=0) the
NB law of fixed size alpha=a and success probability q/(1+q).
`BBinomGrowingFace.lean` proves the exact finite mass recurrence,
normalization, and three-cell recovery. With
(u=a w_0/w_1), (v=2w_2/(w_1(a+1))), every candidate satisfies
(u=1+q-t) and (v(1+q-2t)=1-t), including N=1. Near the NB
truth v<1, the inverse is continuous, with
(t=(1-vu)/(1-v)), (q=u-1+t). The same finite-prefix
product-exclusion lemma as CMB excludes all competing escapes.
No positivity of the candidate mass off its support is assumed.

`BBinomGrowingSeam.lean` proves an exact Binet reflection identity,
not merely matching first or second derivatives:
`ratioExt a (-1/z) = log Gamma(z+1) - log Gamma(z-a+1) - a log z`
for z>a>0, from evenness of the Binet kernel and the Gamma
recurrence. Thus whenever t<q the actual positive-support
log mass agrees with the BNB extended log mass at
((a,1/(q+(a-1)t),-t/(q+(a-1)t))). This includes the NB seam.

`ClippedLog.lean` proves a globally C² upper extension of log below
a positive threshold d by the quadratic Taylor polynomial at d.
Its second derivative is bounded by d^(-2). In
`BBinomGrowingLocal.lean`, take d=min(1/2,q0/2) and apply it to the
two affine recurrence arguments (1-tj), (1+q-t(j+1)).
The denominator is unchanged on the physical support near truth;
the numerator is unchanged if (tk\le1/2), and otherwise
majorizes the true log. Both arguments are unchanged in a neighborhood
of the truth for each fixed count. The zero-cell smooth Binet term
is retained exactly. The resulting ambient Hessian envelope is
(C(k+1)^3), integrable under the NB truth. The expected Hessian
identity is transferred exactly from the BNB seam, including the
second derivative of the chart: that extra term integrates to zero
by the existing mean-zero score theorem. The information is the
compression (D F^T I_{BNB} D F), where the chart map F is above
and its derivative at truth is injective. In (q,t) coordinates
its nonzero derivative rows are
((-1/q^2,-(a-1)/q^2)) and ((0,-1/q)).

The root-n bounded local sample support follows from the fourth
moment LLN as in CMB. The upper extension gives the one-sided
relative contrast bound even outside bounded local balls;
`GrowingSizeProductLocal.lean` supplies the product likelihood
comparison, consistency-to-tightness and shared-score LR machinery.
The actual local domains have uniform recovery in the halfspace
and the profiled null has recovery in its bounding line.

Checked statements (section variables are a>0, q>0, P and s IID NB):

```lean
theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass a) domain m) :
    let I := matrixInformation (scoreMoments ha hq).posDef
    let b := argmax halfspace_closed halfspace_zero I
    Consistent P m.estimate (truth q) ∧
    TendstoInDistribution (rootNError m.estimate (truth q)) atTop
      (b ∘ (J (a:=a) (q:=q) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information a q)⁻¹)

theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass a) domain m) (hf : ProductMaximizes s (mass a) nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(log (productLikelihood s (mass a) n w (m.estimate n w))-
      log (productLikelihood s (mass a) n w (f.estimate n w)))) atTop id (fun _ ↦ P) chiBarLaw
```

The null and alternative are product maximizers over the actual
integer-size closure, not a relaxed real-size domain. The earlier
squared-coordinate theorem applies directly. All component modules
passed their individual checks; the intermediate root build through
the smooth local witness and generic product comparison passed
10024 jobs.

### Exponentiated Weibull, inverse-Weibull seam — checked information

New module `ExpWeibullInverseSeam.lean`. In log-data y, for physical
shape b, log scale l and exponent c>1, use
t=1/log c, k=b/t, m=l+log(1/t)/b. The face is t=0, k>0.
Writing z=k(y-m), w=z dslope(exp,0,tz), rho=expNegInvGlue(t),
u=rho exp(-w), the exact extended log density is
log k+tz-w-(1-rho)exp(-w)logQuot(-u).
This avoids subtraction of divergent terms and is pointwise C² on
an ambient neighborhood including negative t. It agrees with the
physical density for t>0 and the inverse-Weibull log-data density
at zero. Normalization and the inverse chart for every c>1 are
checked. The truth is a Gumbel location-scale law on log data.

The score in (k,m,t) is
(1/k+(exp(-z)-1)(y-m), k(1-exp(-z)),
 z+(exp(-z)-1)z²/2).
The information is its covariance. Every polynomial times exp(-rz)
for r≥0 is square integrable under truth. Rank follows from the
quadratic and linear terms in the right tail and the nonconstant
exponential term. Centering is checked by integration of the
derivative of the Gumbel density times the transport polynomial
A(z)=v₂z²/2+v₀z/k-kv₁; both that product and its derivative are
integrable.

```lean
theorem extLog_deriv_truth {k : ℝ} (hk : 0<k) (m y : ℝ) :
    HasFDerivAt (extLog y) (innerSL ℝ (faceScore k m y)) (truth k m)

theorem scoreMoments {k : ℝ} (hk : 0<k) (m : ℝ) :
    ScoreMoments (law (truth k m)) (faceScore k m) (information k m)
```

This establishes finite positive information but not the estimator
theorem. Remaining obligations: mean Hessian identity, uniform
one-sided Taylor envelope, and population confinement including
small b with divergent exponent, large b, bounded shape with
escaping scale/exponent, and all physical c≤1 (not covered by this
chart). The support is full; no topological or infinite-information
obstruction has been established. Individual check 4.68 s,
1,938,204 KiB maximum RSS, exit 0.

### Latest continuation ledger

| Family | Regime | Point | Disposition |
|---|---|---|---|
| cmb | nu | cmp | Closed on ideal unbounded integer-size domain |
| bbinom | alpha | negative binomial | Closed on ideal unbounded integer-size domain |
| expweibull | all free | invweibull | Partial: exact normalized smooth seam and positive centered score information; local quadratic expansion and confinement open |
| st | all free | sn | Open as before; zero skew singular, nonzero skew unresolved |
| nig | all free | translated/reflected inverse Gaussian | Open as before; moving support and leakage unresolved |

Totals: **22 closed, 2 false atom targets, 1 misclassified interior,
3 unfinished** out of the historical 28 rows. The remaining three
are not proved impossible; they remain mathematical proof
obligations. No coverage CSV edits.

### Latest continuation integration

Nine new modules temporarily imported: CMBGrowingExpansion,
CMBGrowingLimit, BBinomGrowingFace, BBinomGrowingSeam, ClippedLog,
BBinomGrowingLocal, GrowingSizeProductLocal, BBinomGrowingLimit,
ExpWeibullInverseSeam. Final run through run4, nice 10,
LEAN_NUM_THREADS=1: **Build completed successfully (10028 jobs)**,
17.08 s wall time, 1,856,168 KiB maximum RSS, exit 0.
Root imports restored; git diff --exit-code on Asymptotics.lean
passed. No commits or board changes.
