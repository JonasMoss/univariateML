# TASK-623 · Prentice generalized gamma asymptotics

The model uses the dossier’s coordinates `(mu, sigma, Q)`, with positive `sigma` and real `mu` and `Q`. The Lean observation is `Y = log X`. On the original support `X > 0`, the log density differs by the data-only Jacobian term `-log X`, which cancels from likelihood comparisons. The implementation reuses `GenGammaTwoPoint.logDensity` and `Shape3GenGamma.likelihood_continuous`.

## Status

- The observation law is a probability measure throughout the regime. At zero it is the normal log-observation law. For either sign of nonzero shape, the proof uses a change of variables to a unit-rate gamma variable with shape `1 / Q^2`.
- The displayed score has finite second moments, zero mean, and a positive definite covariance throughout the regime. The covariance has the closed form below at zero shape. Positive definiteness follows because a continuous score projection with zero variance must be constant on the real log-observation line. At zero, evaluations at four points eliminate the coefficients of the cubic. Off zero, two derivatives eliminate the affine part and force the two coefficients of the exponential part to vanish.
- Lean verifies the Fréchet score at nonzero shape. At zero, the covariance of the displayed score is verified and the proof that it is the Fréchet score remains open.
- Lean identifies all three parameters from equality of the log densities, including across zero shape. It also verifies the compactification’s interior neighborhood property, criterion continuity, and integrability of the true block log likelihood. The consistency and efficiency theorems are conditional on the remaining block Wald and Hessian hypotheses.
- The atlas’s all-free existence criterion depends on the sample. The balanced two-level example rules out an unconditional finite-sample maximizer theorem. This job has no theorem selecting a maximizer with probability tending to one.

## Public statements

See the module for the full definitions and the explicit component formulas. The Lean statements below cover normalization, information, and the finite-parameter separation inputs.

```lean
theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p)

theorem hasFDerivAt_logDensity_of_ne_zero {p : Parameter} (hp : p ∈ domain)
    (hq : p 2 ≠ 0) (y : ℝ) : HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    MemLp (fun y ↦ score y p i) 2 (law p)

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ y, ⟪score y p, v⟫_ℝ ∂law p) = 0

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun y ↦ ⟪score y p, v⟫_ℝ; law p] = ⟪op (information p) v, v⟫_ℝ

theorem information_posDef {p : Parameter} (hp : p ∈ domain) :
    (information p).PosDef

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p)

theorem information_at_zero {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0) :
    information p = normalInformation (p 1)

theorem logDensity_identifiable {p p' : Parameter} (hp : p ∈ domain) (hp' : p' ∈ domain)
    (h : (fun y ↦ logDensity y p) = (fun y ↦ logDensity y p')) : p = p'

theorem integrable_block_truth {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun y ↦ finLogLikelihood logDensity y p) (Measure.pi fun _ : Fin k ↦ law p)
```

Here `op` is `Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)`, and the rows of `normalInformation σ` are `[1/σ², 0, -1/(2σ)]`, `[0, 2/σ², 0]`, and `[-1/(2σ), 0, 5/12]`. Off zero, `information` is given entrywise by the covariance integrals. For computing those integrals, write `k = 1/Q²` and `w = Q(Y−mu)/sigma`. Its moment-generating function is `Gamma(k+t)/(Gamma(k) k^t)` for `t > −k`. The score components are linear combinations of `1, w, exp(w), w exp(w)`. Thus the covariance entries can also be obtained from the first two derivatives of this function at `0, 1, 2`.

The following entry points give consistency and the Gaussian limit under the stated conditions.

```lean
theorem consistent_of_blockWald {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain) {k : ℕ} (hk : 0 < k)
    (hW : BlockWaldCondition (law p) k compactify domain p logDensity)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) : Consistent P m.estimate p

theorem mle_limit_of_blockWald_local {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain) {k : ℕ} (hk : 0 < k)
    (hW : BlockWaldCondition (law p) k compactify domain p logDensity)
    {H : ℝ → Parameter → Parameter →L[ℝ] Parameter}
    (hlocal : LocalLikelihood (ν := law p) (interior p hp) logDensity score H)
    (hmean : (∫ y, H y p ∂law p) = -op (information p))
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

`MaximizesInProbability` concerns exact maximization on events whose probabilities tend to one. `Efficient` gives the centered root-sample-size Gaussian limit with inverse information. These statements quantify over measurable estimator sequences.

## Remaining consistency proof

The compactification uses `(mu, d, Q)` in three extended-real coordinates, with `d = sigma(1+|Q|)`. The scale change keeps the two atlas endpoint laws at distinct finite, positive scales. The fixed-sample escape and contrast results in `GT3GeneralizedGamma` and the all-free existence atlas row motivate this chart. They require an integrable random-block bound to yield a Wald condition.

Here is a two-observation bound to formalize. Write the log density as `P(Q) − log d − L_Q((Y−mu)/d)`, where `P(Q) = peak(Q)+log(1+|Q|)`. The two limits of `P` are zero, by the Gamma recurrence at shape zero, and the atlas’s Stirling argument gives its continuity at the normal seam. For nonzero `Q`, the loss is
`L_Q(u) = (exp(v u)−1−v u)/Q²`, with `v = Q(1+|Q|)`. At `u = ±1` its minimum is at least `exp(−2)/2` for `|Q| ≤ 1`, by Taylor’s integral remainder, and at least `1/2` for `|Q| ≥ 1`, by `exp(−|v|)−1+|v| ≥ |v|/2` when `|v| ≥ 2`. The quadratic loss at zero satisfies the same bound. Convexity, zero loss at zero, and nonnegativity now give `L_Q(u) ≥ c(|u|−1)` for all `u`, with `c = exp(−2)/2`. The two-observation log likelihood is therefore at most
`C − 2 log d − c |Y₁−Y₂|/d`. Maximizing the right side over positive `d` yields `C′ − 2 log |Y₁−Y₂|`. The true law has a bounded density, which controls the logarithmic singularity by integrating over `|Y₁−Y₂| < 1`. The absolute log at large separations is bounded by a constant plus the two first absolute moments.

For distinct observations the same bound sends the likelihood to minus infinity as `d` tends to zero, and the mode bound does so as `d` tends to infinity. For finite positive `d` and infinite `mu`, use the original linear bound in each `|Y_i−mu|/d`. At finite `mu` and finite positive `d` with infinite signed shape, the pointwise likelihood tends to the one-sided exponential log likelihood if the block is on the supported side of the wall and to minus infinity otherwise. For sign `e = ±1`, the supported side satisfies `e(Y−mu) < 0` and the per-observation limit there is `−log d + e(Y−mu)/d`. Endpoints have zero probability. Each finite truth puts positive mass outside either wall. At finite competitors, Lean identifies the parameters from the log-density functions. The inequality `log r ≤ r−1` for the density ratio gives the gap once the model is identified, and also accommodates a negative infinite expected log likelihood.

For the application of `exists_integrable_neighborhood_envelope`, clip each limit below at a sufficiently negative constant. The clipping yields a real integrable upper function with strictly smaller mean than the truth, by monotone convergence applied after subtracting the integrable block envelope. The expected truth log likelihood is finite by the verified log-gamma and normal moments. Lean still needs the uniform bound, its integrability, the joint boundary limits in this chart, and the clipped expectation inequalities. No shared-module edit is required for the conditional theorem.

## Remaining local and existence proofs

Off the seam, it remains to supply a continuous locally dominated Hessian and establish the expected Hessian identity. On a small closed parameter ball with fixed sign of `Q`, its entries admit bounds by polynomials in `Y` and exponentials with rates of the truth’s sign. The verified log-gamma tilt moments are suitable for bounding these functions. The expected Hessian identity can use two derivatives of normalization. That proof needs domination of the density derivatives under Lebesgue measure on the chosen parameter ball.

At the seam it remains to justify the derivative in signed shape and the second-order smooth extension of the normalizing term. The continuous density identity from the family library does not provide those derivatives. A route is Binet’s remainder integral in the form `R(1/Q²) = Q² ∫₀∞ exp(−u) r(Q² u) du`, where `r(t) = (1/(exp(t)−1) − 1/t + 1/2)/t` and `r(0) = 1/12`. A removable extension and dominated first and second derivatives would give `peak''(0) = −1/6`. The observation part has the exact extension `z² ∫₀¹ (1−t) exp(t Q z) dt`, with `z = (Y−mu)/sigma`. Derivatives on a small parameter ball are bounded by a polynomial times `exp(C |Y|)` under the Gaussian truth. Once these differentiations hold, direct Gaussian integration gives the negative expected Hessian from the seam matrix. For example its shape entry is the mean of `−1/6 − z⁴/12`, which is `−5/12`.

For measurable existence with probability tending to one, the block argument would need to expose a uniform strict likelihood gap outside some compact interior set. One could then apply `Basic.Argmax` on that compact set and use the compact selector as the estimator at each sample size. The public block Wald theorem currently exposes consistency. A reusable uniform-gap theorem can be extracted from its finite-cover proof for this existence step.

## Source and verification

The only new Lean module is [GenGamma.lean](../../lean/Asymptotics/Families/GenGamma.lean), 1,155 lines. Normalization starts at line 147, the nonzero-shape Fréchet derivative at 622, the score moment bundle at 822, the exact seam matrix at 827, identifiability at 963, true block integrability at 1071, and the conditional asymptotic entry points at 1127 and 1138.

The final standalone module check took 12.88 s and reached 1,984,872 KB peak RSS, measured with `/usr/bin/time -f '%e s %M KB'`. It was the only new module checked. The highest observed RSS during iteration was 2,036,360 KB on an earlier unsuccessful check.

The final `lake build Asymptotics` succeeded with 8,274 jobs, including the temporarily imported family module. Lake reported 22 s for `GenGamma`, and the timed command took 29.41 s with 1,711,184 KB peak RSS. Both checks used `/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1`. The import was removed afterward and `git diff --exit-code dev/lean/Asymptotics.lean` passed. The job left the module and this report uncommitted.
