# TASK-666 — fixed-threshold and fixed-bound regular limits

2026-12-04 · codex/asymp-thold · working copy, no commit

## Result

Unconditional consistency and inverse-information Gaussian limits are proved for Pareto II, III and IV with threshold held, and nonstandard beta with both endpoints held, including every regular coordinate hold. Generalized beta with upper bound **and power** held transfers to beta, including both one-shape slices. No GB2 regular limit theorem is on master; Feller–Pareto is blocked on TASK-662. Generalized-beta free-power regular strata cannot be transferred by a parameter-independent observation transformation.

Of 21 rows with point literally 'interior', 16 are proved (14 newly, two already proved and now also covered by slice transfer); five Feller–Pareto rows remain open. Of six additional generalized-beta rows labeled 'interior (regular stratum)', three are proved by fixed-power transfer; three free-power rows remain open. No threshold-free or moving-bound row is claimed.

The new files use the library's MaximizesInProbability interface: measurable estimator sequences maximizing globally with probability tending to one. They do not prove a root-n limit for arbitrary near-maximizers. In general a vanishing average likelihood slack alone does not imply root-n efficiency; the transported exclusion statements do apply to near-maximizers with vanishing per-observation slack. A separate approximate-argmax local theorem with appropriately small slack is needed for the latter Gaussian conclusion.

### Shared machinery

ThresholdHeldCommon.lean proves that pushforward by a measurable equivalence with a parameter-independent log Jacobian preserves the entire maximization event, transports the IID law, and transfers consistency and efficiency. pullbackSample and excludes_pullback preserve uniform positive-margin exclusion events for pure observation relabelings. The laws are pushforwards of existing source laws; on the support the density agrees with the existence library. Half-line laws already on a positive subtype use translation on that subtype; real-valued source laws use real-valued data maps. Null complement extensions do not affect the supported likelihood.

BetaHeldTransferCommon.lean proves both one-coordinate beta slice laws equal the actual two-shape beta law at the given parameters, and the slice information matrices are exactly the principal submatrices of the full information. This uses the affine slice quadratic-form theorem, not marginal full-fit asymptotic covariance.

All declarations below have section variables {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]. Efficient P m.estimate p J includes positive definiteness and convergence of rootNError to multivariateGaussian 0 J⁻¹.

## Pareto II — threshold held

ParetoIIHeld.lean, Asymptotics.ParetoII. Parameter = Lomax.Parameter = EuclideanSpace ℝ (Fin 2); coordinates (shape, scale), **not rate**. Write threshold a. Source Lomax has (k,1/s); shift the excess law by a. logDensity_eq identifies the criterion with UnivariateML.Transfer.ParetoII.logDensity for every x>a. The source safe extension is retained on the null complement.

Consistency: Lomax.confines excludes small shape-rate product with the constant expected-truth-minus-one envelope, rate tending to infinity with the universal envelope −1−log y improved by −log log(1+rate*y) on a positive-mass window, large product with rate bounded by a window penalty derived from log(product)−product*y/(1+R*y), and rate tending to zero (exponential escape) with the sample mean of the bounded proxy y/(1+e*y). This proxy works at infinite-mean truths. The compact box remaining has compact separation by the integrable universal envelope and strict expected likelihood separation. The new confines maps the compact box and full uniform exclusion to physical scale. Local: Lomax regular local theorem and reciprocal delta method; single holds use the source Hessian envelope, compressed score and reciprocal map on the free coordinate. Source score identity and positive definiteness inherited. Information in (k,s) has entries I11=1/k², I12=I21=−1/[s(k+1)], I22=k/[s²(k+2)]. Code uses the equivalent Jacobian congruence Reparam.targetInformation (inversionJacobian invertScale (rate p)) (Lomax.information (rate p)). No open family-specific step for exact maximizers.

```lean
theorem mle_limit (a : ℝ) {p : Parameter} (hp : p ∈ Lomax.reportedDomain)
    (s : IIDSample P (law a p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity a) Lomax.reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem mle_limit_held (a : ℝ) (e : Fin 1 ↪ Fin 2) {p : Parameter}
    (hp : p ∈ Lomax.reportedDomain) (s : IIDSample P (law a p))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity a x (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (Lomax.Held.sliceInterior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem confines (a : ℝ) {p : Parameter} (hp : p ∈ Lomax.reportedDomain)
    (s : IIDSample P (law a p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ Lomax.reportedDomain ∧ ∃ δ > 0,
      Excludes P (meanGap s (logDensity a) p) (Lomax.reportedDomain \ K) δ
```

## Pareto III — threshold held

ParetoIIIHeld.lean, Asymptotics.ParetoIII; V=EuclideanSpace ℝ (Fin 2), U=EuclideanSpace ℝ (Fin 1), coordinates (shape, scale). The excess law is log-logistic. logDensity_eq gives the equality with UnivariateML.LogLogistic.logDensity, the same shift used by UnivariateML.ParetoIII.logLik_transfer.

The source log-logistic theorem transports the regular concave logistic theorem via its differentiable shape-scale chart. Thus all noncompact paths (shape or scale to zero/infinity, log-excess degeneration) are covered by global concavity and the strictly positive local quadratic information in the latent domain; no separate Wald envelope is needed. Held slices use the source held shape-scale theorem, itself a restricted regular concave theorem and reparametrization. Source logistic score moments and local remainders are proved. Information is LogLocScale.LogLogistic.information, the latent logistic information pulled back by the inverse shape-scale Jacobian. The data shift has no parameter derivative. The single-hold Boolean equals true for held scale and false for held shape. No open step.

```lean
theorem mle_limit (a : ℝ) {p : V} (hp : p ∈ shapeScaleDomain)
    (s : IIDSample P (law a p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity a) shapeScaleDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem mle_limit_held (a : ℝ) {p : V} (hp : p ∈ shapeScaleDomain)
    (s : IIDSample P (law a p)) (b : Bool) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity a x (shapeScaleFreeChart b p z)) shapeScaleFreeDomain m) :
    Consistent P m.estimate (shapeScaleFreeTruth b p) ∧
      Efficient P m.estimate (shapeScaleFreeTruth b p)
        ((information p).submatrix
          (fun _ : Fin 1 ↦ if b then 0 else 1) (fun _ : Fin 1 ↦ if b then 0 else 1))
```

## Pareto IV — threshold held

ParetoIVHeld.lean, Asymptotics.ParetoIV. Burr XII parameter vector (shape1, shape2, scale). logDensity_eq is the existing Burr-held density at x−a, as in ShapeFacesParetoIV.logLik_excess. Shift has unit Jacobian.

Consistency: Burr.confines_low_shape uses positive sample fractions in separated fixed log-observation windows and relative tail decay to confine shape1≤2; Burr.confines_shifted uses the shifted-location chart and the bound log(shape2)+2 log 2−shape2·|y−shiftedLocation| to exclude collapsing or diverging shape2 and shifted location. Burr.excludes_weibull_face handles remaining shape1→∞ in the confined shifted chart by uniform Weibull face separation. On the compact face (1/shape1=0, bounded power and shifted location), each neighborhood envelope uses floor max(Weibull log density, truth log density−2) and constant upper log(hi)−1, followed by a finite subcover and positive-margin minimum. These cover power-to-infinity/Pareto faces via window bounds, shape-to-zero and concentration paths, and Weibull. The union leaves an interior compact set; source compact separation excludes compact sets away from truth. Burr.physical_confines carries the exclusion to physical excess units, and the new confines translates it to x. Local uses BurrLocal and BurrInformation.mean_hessian, scoreMoments, positive definiteness by score independence, then data Jacobian transfer. Burr.mle_limit_held projects local scores and Hessians on any coordinate slice. Information is Burr.information, entries −E[Hᵢⱼ] in the reported coordinates; equals score covariance by source proof. For a free coordinate injection e, information is I.submatrix e e, inverted afterwards. No open step.

```lean
theorem mle_limit (a : ℝ) {p : Parameter} (hp : p ∈ Burr.reportedDomain)
    (s : IIDSample P (law a p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity a) Burr.reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem mle_limit_held (a : ℝ) {k : ℕ} (e : Fin k ↪ Fin 3) {p : Parameter}
    (hp : p ∈ Burr.reportedDomain) (s : IIDSample P (law a p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity a x (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (Burr.reportedInterior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem confines (a : ℝ) {p : Parameter} (hp : p ∈ Burr.reportedDomain)
    (s : IIDSample P (law a p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ Burr.reportedDomain ∧ ∃ δ > 0,
      Excludes P (meanGap s (logDensity a) p) (Burr.reportedDomain \ K) δ
```

## Feller–Pareto — threshold held (blocked)

The dossier/GB2 relation is exact: excess x−a has GB2 density with lower beta shape=shape3, upper beta shape=shape1, power=shape2, scale unchanged. Fixed shift has unit Jacobian; the beta-shape permutation is a linear isometry. However git ls-tree -r --name-only master dev/lean/Asymptotics/Families still has only GB2LogLaw.lean for GB2, with no mle_limit or consistent-global-fit theorem. Source law/chart definitions do not supply the required result. TASK-662 is still in progress. No conditional family theorem or unjustified coverage claim is left.

Missing source proof must handle transformed-gamma faces as either beta shape diverges, lognormal joint-shape face, shifted one-/two-sided Pareto log-law limits, concentration and remaining degenerations. Required source ingredients are global uniform exclusion, compact separation, PD information, local envelope and information identity. Once GB2 all-free and slice limits land, translation and permutation suffice; information is permuted GB2 information or its free-coordinate principal submatrix. All five targets open.

## Nonstandard beta — both endpoints held

NSBetaHeld.lean, Asymptotics.NSBeta; V=EuclideanSpace ℝ (Fin 2), U=EuclideanSpace ℝ (Fin 1); (shape1,shape2). Known interval (a,b), a<b. The affine real bijection sends u to a+(b−a)u. Log Jacobian −log(b−a). logDensity_eq identifies the one-observation likelihood in UnivariateML.NonstandardBeta. Source beta is globally concave, including shape escapes toward zero and both shapes diverging (concentration). Global concavity and the source quadratic expansion replace Wald exhaustion. The source score covariance and curvature agree and are PD. One-coordinate restrictions use ExpFamily.Held.beta_first_mle_limit and beta_second_mle_limit; Beta.HeldTransfer.first_law and second_law prove the source law identities. Reported information I11=ψ₁(α)−ψ₁(α+β), I22=ψ₁(β)−ψ₁(α+β), I12=I21=−ψ₁(α+β). For a one-shape slice the corresponding diagonal entry is used, not marginal full-fit covariance. No open step.

```lean
theorem mle_limit (a b : ℝ) (hab : a < b) {p : V} (ha : 0 < p 0) (hb : 0 < p 1)
    (s : IIDSample P (law a b hab p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity a b) (Beta.parameter p ha hb).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem mle_limit_first (a b : ℝ) (hab : a < b) (c : ℝ) {q : U} (hc : 0 < c)
    (hq : 0 < q 0)
    (s : IIDSample P (((firstSlice ExpFamily.Beta.model c).law q).map (affine a b hab)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x u ↦ logDensity a b x (WithLp.toLp 2 ![u 0,c]))
      (firstSlice ExpFamily.Beta.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((information (WithLp.toLp 2 ![q 0,c])).submatrix
        (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))
```

```lean
theorem mle_limit_second (a b : ℝ) (hab : a < b) (c : ℝ) {q : U} (hc : 0 < c)
    (hq : 0 < q 0)
    (s : IIDSample P (((secondSlice ExpFamily.Beta.model c).law q).map (affine a b hab)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x u ↦ logDensity a b x (WithLp.toLp 2 ![c,u 0]))
      (secondSlice ExpFamily.Beta.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((information (WithLp.toLp 2 ![c,q 0])).submatrix
        (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1))
```

## Generalized beta — upper bound held

GenBetaHeld.lean, Asymptotics.GenBeta; V=EuclideanSpace ℝ (Fin 2), U=EuclideanSpace ℝ (Fin 1); (shape1,shape2) with **fixed power** c>0 and fixed bound b>0. The bijection on positive reals is u↦b·u^(1/c), inverse x↦(x/b)^c; real-line extension identity on x≤0, a null region. Log Jacobian log c−log x+log((x/b)^c). logDensity_eq identifies the one-observation likelihood of UnivariateML.Endpoint2GeneralizedBeta.logLik. Beta's concave limit and its shape holds give exactly the same information and escape control as nonstandard beta. This includes shape2=1 when power is fixed: rank defect occurs in the full model with power free.

**Obstruction for free power.** If c is free, the transform changes with the optimizer, and both statistics and Jacobian depend on c, so there is no single beta sample preserving the global maximization event. At shape2=1, shape1 and power enter through their product; the full bound-held model is nonidentifiable on this seam even though requested regular truth is off it. No all-free bound-held regular theorem on master. A separate proof must exclude the seam and noncompact paths (notably the log-gamma and power faces in the dossier) at regular truths and develop three-coordinate local score/Hessian. The beta slice theorem cannot establish this. Literal point labels are 'interior (regular stratum)' rather than 'interior'; the three fixed-power versions are included proactively, the three free-power versions not claimed.

```lean
theorem mle_limit (b c : ℝ) (hb : 0 < b) (hc : 0 < c) {p : V}
    (ha : 0 < p 0) (hq : 0 < p 1)
    (s : IIDSample P (law b c hb hc p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity b c hb hc) (Beta.parameter p ha hq).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (Beta.information p)
```

```lean
theorem mle_limit_first (b c : ℝ) (hb : 0 < b) (hc : 0 < c) (h : ℝ) {q : U}
    (hh : 0 < h) (hq : 0 < q 0)
    (s : IIDSample P (((firstSlice ExpFamily.Beta.model h).law q).map (power b c hb hc)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x u ↦ logDensity b c hb hc x (WithLp.toLp 2 ![u 0,h]))
      (firstSlice ExpFamily.Beta.model h).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Beta.information (WithLp.toLp 2 ![q 0,h])).submatrix
        (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))
```

```lean
theorem mle_limit_second (b c : ℝ) (hb : 0 < b) (hc : 0 < c) (h : ℝ) {q : U}
    (hh : 0 < h) (hq : 0 < q 0)
    (s : IIDSample P (((secondSlice ExpFamily.Beta.model h).law q).map (power b c hb hc)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x u ↦ logDensity b c hb hc x (WithLp.toLp 2 ![h,u 0]))
      (secondSlice ExpFamily.Beta.model h).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Beta.information (WithLp.toLp 2 ![h,q 0])).submatrix
        (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1))
```

## Coverage inventory

Report only; coverage.csv unchanged.

| Family | Held regime | Point | Result / theorem |
|---|---|---|---|
| pareto2 | min | interior | ParetoII.mle_limit |
| pareto2 | min+scale | interior | ParetoII.mle_limit_held (already covered by threshold theorems) |
| pareto2 | min+shape | interior | ParetoII.mle_limit_held (already covered by threshold theorems) |
| pareto3 | min | interior | ParetoIII.mle_limit |
| pareto3 | min+scale | interior | ParetoIII.mle_limit_held |
| pareto3 | min+shape | interior | ParetoIII.mle_limit_held |
| pareto4 | min | interior | ParetoIV.mle_limit |
| pareto4 | min+scale | interior | ParetoIV.mle_limit_held |
| pareto4 | min+scale+shape1 | interior | ParetoIV.mle_limit_held |
| pareto4 | min+scale+shape2 | interior | ParetoIV.mle_limit_held |
| pareto4 | min+shape1 | interior | ParetoIV.mle_limit_held |
| pareto4 | min+shape1+shape2 | interior | ParetoIV.mle_limit_held |
| pareto4 | min+shape2 | interior | ParetoIV.mle_limit_held |
| fpareto | min | interior | Open — no GB2 regular theorem |
| fpareto | min+scale+shape2 | interior | Open — no GB2 regular theorem |
| fpareto | min+shape1 | interior | Open — no GB2 regular theorem |
| fpareto | min+shape1+shape3 | interior | Open — no GB2 regular theorem |
| fpareto | min+shape3 | interior | Open — no GB2 regular theorem |
| nsbeta | max+min | interior | NSBeta.mle_limit |
| nsbeta | max+min+shape1 | interior | NSBeta.mle_limit_second |
| nsbeta | max+min+shape2 | interior | NSBeta.mle_limit_first |
| genbeta | scale | interior (regular stratum) | Open — free power |
| genbeta | scale+shape1 | interior (regular stratum) | Open — free power |
| genbeta | scale+shape1+shape3 | interior (regular stratum) | GenBeta.mle_limit_second |
| genbeta | scale+shape2 | interior (regular stratum) | Open — free power |
| genbeta | scale+shape2+shape3 | interior (regular stratum) | GenBeta.mle_limit_first |
| genbeta | scale+shape3 | interior (regular stratum) | GenBeta.mle_limit |

## Checks

Individual checks use timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>; builds use the same CPU reservation and runtime thread limit. Times are elapsed wall-clock; peak RSS is maximum reported by GNU time. No C++/R/JS checks, Mathlib rebuild or cache fetch.

| Module | Last individual check (s) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| ThresholdHeldCommon | 2.57 | 1,664,764 | 0 |
| BetaHeldTransferCommon | 4.18 | 1,714,856 | 0 |
| ParetoIIHeld | 2.87 | 1,692,104 | 0 |
| ParetoIIIHeld | 6.86 | 1,678,504 | 0 |
| ParetoIVHeld | 2.67 | 1,671,236 | 0 |
| NSBetaHeld | 3.82 | 1,697,084 | 0 |
| GenBetaHeld | 4.77 | 1,697,320 | 0 |

The worktree's initial olean cache lacked the completed Lomax and Burr source modules. The targeted dependency build succeeded (1:39.94, 1,774,992 KiB). The first aggregate attempt rebuilt other missing Asymptotics modules, then failed solely because the temporary imports were appended after the umbrella's public section (4:13.28, 2,095,292 KiB). The imports were moved to the import header and the aggregate check rerun.

**Final aggregate build:** lake build Asymptotics with all five family modules in the import header (the two shared modules are transitively imported) completed successfully: 9,020 jobs, 15.08 s, 1,519,956 KiB, exit 0. All five family modules were built in this run. Ordinary style/deprecation warnings only. No forbidden proof placeholders or newly introduced axioms in the seven new Lean modules (source grep). The umbrella file was restored and git diff --exit-code dev/lean/Asymptotics.lean passed. The full tracked diff is empty. No commits, board writes, or existing existence-library edits.

### Open-proof appendix

No named sorry is retained. Open mathematical obligations are the GB2 source regular theorem and held slices (Feller–Pareto), independent global and local proof in generalized beta with free power, and an approximate-argmax Gaussian theorem under quantitatively sufficient likelihood slack if one is desired beyond the current exact-maximizer-in-probability interface. The exact-maximizer statements above contain no unproved model-specific hypotheses.
