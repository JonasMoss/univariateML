# General asymptotic power edges — TASK-649

2026-12-02 · `codex/asymp-edge` · working copy, not committed

## Result

[Asymptotics/Edge/General.lean](../../lean/Asymptotics/Edge/General.lean)
now proves all four previously open core targets. There are **no named
sorries or implicit unproved moment/remainder assumptions** in these
results. The exact-law fractional PowerBeta re-derivation through the
generic theorems is also sorry-free. The final standalone and umbrella
checks succeeded.

The sign convention is outward displacement of an upper endpoint;
reflect for a lower endpoint. We normalize by $r_n=(cn)^{1/\alpha}$,
where $c$ is the CDF coefficient, so the canonical Poisson intensity
is $\alpha y^{\alpha-1}\,dy$. The alternative $n^{1/\alpha}$
normalization is obtained by multiplying the canonical points by
$c^{-1/\alpha}$, giving intensity $c\alpha y^{\alpha-1}\,dy$.
We reuse PowerBeta's existing Poisson probability space, including
its independent boxes, marks, dyadic limit and no-atom results.

## Hypotheses

The CDF limit and a.s. positive distance suffice for the interval-count
and rare-window factorization results. The density interface supplies
local restricted-measure equality and the limiting density ratio,
not merely values of an unrelated density function. Probability-law
instances are explicit in the iid theorems.

~~~lean
structure EdgeLaw (ν : Measure ℝ) (c α : ℝ) : Prop where
  exponent_pos : 0 < α
  coefficient_pos : 0 < c
  distance_pos : ∀ᵐ d ∂ν, 0 < d
  tail : Tendsto (fun d : ℝ ↦ ν.real (Iic d) / d^α) (𝓝[>] 0) (𝓝 c)

/-- Optional local density hypothesis, separate from the CDF hypothesis. -/
structure EdgeDensity (ν : Measure ℝ) (c α : ℝ) (p : ℝ → ℝ) : Prop where
  measurable : Measurable p
  nonnegative : ∀ d, 0 ≤ p d
  local_density : ∃ δ > 0, ν.restrict (Ioc 0 δ) =
    (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d))
  asymptotic : Tendsto (fun d : ℝ ↦ p d / (c*α*d^(α-1))) (𝓝[>] 0) (𝓝 1)

@[expose] noncomputable def scale (c α : ℝ) (n : ℕ) : ℝ :=
  (c*(n:ℝ))^α⁻¹
~~~

## Generic interval counts

The scaled mass follows by composing the one-sided CDF limit with
the scaled threshold. Joint count PMFs converge to products of Poisson
PMFs by the existing multinomial rare-cell theorem. The left box
endpoint may be zero. The following are the actual Lean statements;
ambient variables are `Ω`, `P`, `ν`, `c`, `α` with the
probability-measure instances required by the module.

~~~lean
theorem scaled_tail_nonneg {ν : Measure ℝ} {c α : ℝ} (h : EdgeLaw ν c α)
    (t : ℝ) (ht : 0 ≤ t) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Iic (t/scale c α n))) atTop (𝓝 (t^α))
~~~

~~~lean
theorem scaled_box {ν : Measure ℝ} [IsFiniteMeasure ν] {c α : ℝ}
    (h : EdgeLaw ν c α) {a b : ℝ} (ha : 0 ≤ a) (hab : a ≤ b) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Ioc (a/scale c α n) (b/scale c α n)))
      atTop (𝓝 (b^α-a^α))
~~~

~~~lean
theorem box_counts (h : EdgeLaw ν c α) (s : IIDSample P ν)
    {J : Type*} [Fintype J] (a b : J → ℝ)
    (ha : ∀ j, 0 ≤ a j) (hab : ∀ j, a j ≤ b j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (a j/scale c α n) (b j/scale c α n))
      (Ioc (a k/scale c α n) (b k/scale c α n))))
    (k : J → ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ s.obs i ω ∈ Ioc (a j/scale c α n) (b j/scale c α n))).card = k j})
      atTop (𝓝 (∏ j, (poissonMeasure (b j^α-a j^α).toNNReal).real {k j}))
~~~

## Compensated inverse-distance scores

The generic score centers the inverse-distance summands by their true
mean. Feasibility is explicit in the fractional crossing, so the
totalized real inverse at contact is not treated as a meaningful score.

~~~lean
noncomputable def score (ν : Measure ℝ) (α r : ℝ) (n : ℕ)
    (d : ℕ → ℝ) (v : ℝ) : ℝ :=
  (α-1)*(∑ i ∈ Finset.range n, (r*d i+v)⁻¹) -
    (α-1)*(n:ℝ)/r*(∫ x, x⁻¹ ∂ν)

def feasible (r : ℝ) (n : ℕ) (d : ℕ → ℝ) (v : ℝ) : Prop :=
  ∀ i < n, 0 < r*d i+v
~~~

~~~lean
theorem inverse_moment_integrable (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (k : ℕ) (hk : (k:ℝ) < α) :
    Integrable (fun x ↦ (x⁻¹)^k) ν
~~~

~~~lean
theorem inverse_tail_bound (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h1 : 1 < α) (h2 : α < 2) :
    ∃ C > 0, ∀ M : ℝ, 1 ≤ M →
      ∀ᶠ n : ℕ in atTop, (n:ℝ) * (∫ x in Ioi (M/scale c α n),
        (scale c α n*x)⁻¹^2 ∂ν) ≤ C*M^(α-2)
~~~

~~~lean
theorem window_integral_limit (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) {M : ℝ} (hM : 0 < M)
    {B : Set ℝ} (hB : MeasurableSet B) (hsub : B ⊆ Ioc 0 M)
    (f : ℝ → ℝ) (hf : Measurable f) (hfn : ∀ x ∈ B, 0 ≤ f x)
    (hi : IntegrableOn (fun y ↦ α*y^(α-1)*f y) B) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x in (fun x ↦ scale c α n*x) ⁻¹' B,
      f (scale c α n*x) ∂ν) atTop (𝓝 (∫ y in B, α*y^(α-1)*f y))
~~~

~~~lean
theorem fractional_crossing (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P ν) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
      t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v})
      atTop (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t)))
~~~

~~~lean
theorem critical_score (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ score ν 2 (Real.sqrt ((n:ℝ)*Real.log n))
      n (fun i ↦ s.obs i ω) v) atTop id (fun _ ↦ P)
      (gaussianReal (-c*v) c.toNNReal)
~~~

~~~lean
theorem regular_score (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h2 : 2 < α) (s : IIDSample P ν) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ score ν α (Real.sqrt n)
      n (fun i ↦ s.obs i ω) v) atTop id (fun _ ↦ P)
      (gaussianReal (-(α-1)*v*(∫ x, x⁻¹^2 ∂ν))
        (Var[fun x ↦ (α-1)*x⁻¹; ν]).toNNReal)
~~~

### Inverse-tail bound

`density_envelope` extracts a fixed $\delta>0$ with
$p(d)\le 2c\alpha d^{\alpha-1}$ and the local density-measure identity.
`inverse_moment_integrable` separately proves integrability of all
inverse moments of order $k<\alpha$.

For $M\ge1$ and $r_n$ large enough, split the tail at $\delta$:
the local part, before multiplying by $n/r_n^2$, is at most
$2c\alpha (M/r_n)^{\alpha-2}/(2-\alpha)$, by
PowerBeta's `inverse_square_tail_bound`. The far part is at most
$\delta^{-2}$ because $\nu$ is a probability law.
Using $r_n^\alpha=cn$ and $r_n^{\alpha-2}\to0$ proves
`inverse_tail_bound` with $C=2\alpha/(2-\alpha)+1$.
The eventual sample-size threshold can depend on $M$, which is
sufficient for the fixed-window then dyadic-limit proof.

### Fractional crossing

The new `Window` namespace ports the PowerBeta construction:

1. `window_integral_limit` proves the limit for arbitrary measurable
   subsets of bounded windows and nonnegative marks integrable against
   the reference density. The scaled-density ratio converges pointwise
   on positive distance, and the envelope bounds it by two eventually.
   Bochner dominated convergence and positive linear change of
   variables give the displayed result.
2. `Window.window_count_mass_limit` identifies the limiting masses
   of the refined cells with the existing Poisson marked boxes.
   `window_count_event_limit`, `window_label_event_limit` and
   `bounded_window_sum_limit` port the discrete event and lower/upper
   quantization arguments. `fixed_window_crossing_limit` uses
   the same capped inverse, feasibility and no-atom arguments as PowerBeta.
3. `Window.tail_moments` proves the actual iid tail-sum mean and variance
   bound; `shift_moment` bounds the mean absolute shift correction
   using the existing `shifted_inverse_error`.
   `compensator_limit` proves the omitted inverse mean converges to
   $\alpha M^{\alpha-1}/(\alpha-1)$ at scaled normalization.
4. `raw_cut_error`, `cutError_bound` and `crossing_squeeze` combine
   the centered tail, shift error and deterministic compensator error.
   Chebyshev and Markov give a bound proportional to $M^{\alpha-2}$;
   `errorBound_dyadic` sends it to zero.
5. `fractional_crossing` selects a threshold tolerance and then a
   dyadic cutoff using the canonical Poisson path limit and no-atom
   theorem at **every finite score level**, not just at zero.
   The finite-window crossing limits and tail-error squeeze close
   the proof.

For clarity, two central intermediate statements are copied below.

~~~lean
theorem fixed_window_crossing_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} (h : EdgeLaw ν c α)
    {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) (v t : ℝ)
    (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ P.real (sampleCutCrossing (c:=c) (α:=α) s n M v t)) atTop
      (𝓝 ((poissonLaw α).real (poissonCutCrossing α M v t)))
~~~

~~~lean
theorem compensator_limit (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (hα : 1 < α) {M : ℝ} (hM : 0 < M) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν) -
      tailMean ν (scale c α n) n M) atTop
      (𝓝 (α/(α-1)*M^(α-1)))
~~~

~~~lean
theorem cutError_bound (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (hα : 1 < α) (s : IIDSample P ν)
    {C : ℝ} (hC : 0 < C)
    (hbound : ∀ M : ℝ, 1 ≤ M → ∀ᶠ n : ℕ in atTop,
      tailSecond ν (scale c α n) n M ≤ C*M^(α-2))
    (M : ℕ) (hM : 0 < M) {v ε : ℝ} (hMv : 2*|v| ≤ (M:ℝ)) (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, P.real (cutError (c:=c) (α:=α) s n M v ε) ≤
      errorBound C α M v ε
~~~

### Regular and critical Gaussian scores

The `Gaussian` namespace proves common clearance and local drift
lemmas, then discharges the regime-specific LLN and CLT.

For $\alpha>2$, the proven inverse-square integrability gives the
ordinary iid CLT, including zero-variance cases through Mathlib's
centered-sum CLT, and the inverse-square empirical LLN.
`Gaussian.regular_clearance` uses the general CDF ratio and union
bound to show the probability of any point below $K/\sqrt n$ vanishes.
The shared `local_drift` controls the shifted inverse-square
denominator by relative clearance; no third inverse moment is assumed.

For $\alpha=2$, use the existing Smith cutoff
$b_n=(n\sqrt{\log n})^{-1/2}$ (for $n\ge2$) and rate
$r=\sqrt{n\log n}$. The proof now establishes:

- `critical_second_limit`: sandwich the local truncated second
  moment between $2c(1\pm\eta)(\log\delta-\log b_n)$
  and keep the fixed far integral, then divide by $\log n$.
  The result tends to $c$, not $c/2$, because here $c$ is the CDF
  coefficient and the density coefficient is $2c$.
- `critical_mean_limit` and `critical_centering`: dominated
  convergence for the mean, and the missing inverse mean at most
  $4cb_n$ from the density envelope. Its contribution at scale
  $n/r$ tends to zero.
- `critical_cutoff_failure`: vanishing probability of a sample point
  at or below $b_n$.
- `criticalRow_second_limit` and `critical_truncated_clt`: the
  centered truncated row divided by $\sqrt{c\log n}$ has asymptotic
  second moment one. The normalized maximum summand tends to zero
  and the existing bounded-row scalar CLT supplies Lindeberg.
  `critical_truth_clt` removes truncation and restores variance $c$.
- `critical_truncated_square_lln` and `critical_square_lln`:
  the fourth moment of the retained inverse is bounded by
  $b_n^{-2}$ times its second moment, avoiding an exact fourth-moment
  formula. After scaling, the variance bound tends to zero since
  $(b_n^{-1}/r)^2\to0$. Chebyshev and cutoff failure give the
  inverse-square LLN. The shared shift lemma supplies drift
  $-cv$, and Slutsky completes `critical_score`.

The Gaussian states concern the singular centered inverse-distance
component, **not** an arbitrary likelihood with the specified marginal
edge CDF. A smooth score component may contribute root-n variance
and drift in the regular regime. A family-specific likelihood chart
must supply those terms, and nuisance/cross remainder and localization
are separate issues.

Central critical and shared drift statements:

~~~lean
theorem critical_second_limit (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) :
    Tendsto (fun n : ℕ ↦ (∫ x,(tailInverse (criticalCutoff n) x)^2 ∂ν)/Real.log n)
      atTop (𝓝 c)
~~~

~~~lean
theorem critical_centering (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*((∫ x,x⁻¹ ∂ν)-truncatedMean ν n)/criticalRate n)
      atTop (𝓝 0)
~~~

~~~lean
theorem critical_square_lln (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (∑ i ∈ Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2)
      atTop (fun _ ↦ c)
~~~

~~~lean
theorem local_drift (hα : 1 < α) (s : IIDSample P ν) (v : ℝ)
    (r : ℕ → ℝ) (hrpos : ∀ᶠ n in atTop, 0 < r n)
    (I : ℝ) (hI : 0 ≤ I)
    (hLLN : TendstoInMeasure P (fun n ω ↦ (α-1)*(∑ i ∈ Finset.range n,
      (s.obs i ω)⁻¹^2)/(r n)^2) atTop (fun _ ↦ I))
    (hfeas : ∀ K > 0, Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n,
      s.obs i ω ≤ K/r n}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ score ν α (r n) n (fun i ↦ s.obs i ω) v -
      score ν α (r n) n (fun i ↦ s.obs i ω) 0 + v*I) atTop 0
~~~

## Edge/bulk factorization

The disappearing window's square-integrable score mass is controlled
by dominated convergence, then Cauchy–Schwarz with the scaled edge
mass. The existing rare-window telescoping lemma replaces
characteristic marks by their ordinary mean. This produces the
mixed-characteristic product limit for a threshold event, including
a window-score sign after supplying its now-proved marginal limit.
The bulk CLT is an explicit input to this interface.

~~~lean
theorem rare_score_char (h : EdgeLaw ν c α) (M : ℝ) (hM : 0 < M)
    (u : ℝ) (S : ℝ → ℝ) (hs : Measurable S) (h2 : MemLp S 2 ν) :
    let g := bulkChar u S
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (M/scale c α n),
      ‖g n x - ∫ y, g n y ∂ν‖ ∂ν) atTop (𝓝 0)
~~~

~~~lean
theorem window_mixed (h : EdgeLaw ν c α) (s : IIDSample P ν)
    (M : ℝ) (hM : 0 < M) (w : ℕ → ℝ → ℝ)
    (hw : ∀ n, Measurable (w n))
    (hz : ∀ n x, x ∉ Iic (M/scale c α n) → w n x = 0)
    (t : ℕ → ℝ) (S : ℝ → ℝ) (hs : Measurable S) (h2 : MemLp S 2 ν)
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    (q : ℝ) (hq : Tendsto (fun n ↦ P.real {ω | t n <
      ∑ i ∈ Finset.range n, w n (s.obs i ω)}) atTop (𝓝 q)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n < ∑ i ∈ Finset.range n,w n (s.obs i ω)},
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun Q u))
~~~

The result also gives the finite-box event factorization by encoding
counts as digits in base n+1 and subtracting two threshold events.
This count-event encoding and the conversion of mixed-characteristic
limits to a named joint distribution theorem for an indicator/vector
are written consequences not additional Lean declarations here.

## PowerBeta validation

Both generic edge hypotheses at c=1 are proved. The underlying
reflected iid sample gives exactly the existing raw compensated
score, with inverse-distance mean α/(α−1). The normalizer difference
between the true PowerBeta score and raw score tends to zero
for 1 < α < 2. Squeezing the crossings at ±ε and applying the
existing root-transfer theorem recovers the exact same MLE limit
as `Endpoint.powerBeta_mle_limit`, now through the generic
`fractional_crossing` proof with no sorry dependency.

~~~lean
theorem powerBeta_edge (hα : 1 < α) : EdgeLaw (distanceLaw α) 1 α
~~~

~~~lean
theorem powerBeta_density (hα : 1 < α) :
    EdgeDensity (distanceLaw α) 1 α (fun d ↦ α*(max d 0)^(α-1))
~~~

~~~lean
theorem powerBeta_raw_crossing (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω | (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨
      t < sampleRawScore s n v ω}) atTop
      (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t)))
~~~

~~~lean
theorem powerBeta_crossing_from_generic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ) :
    Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop
      (𝓝 ((poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v)))
~~~

~~~lean
theorem powerBeta_mle_from_generic (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α)
~~~

## Negative-shape GEV

For $\xi<0$, $\sigma>0$, the upper endpoint is $b=\mu-\sigma/\xi$;
let $D=b-X$, $a=-\xi/\sigma>0$, $\alpha=-1/\xi>0$. For $d>0$,
the reflected-distance CDF is $1-\exp(-(ad)^\alpha)$ and density
$a^\alpha\alpha d^{\alpha-1}\exp(-(ad)^\alpha)$, so $c=a^\alpha$.
The following analytic limits are proved by the exponential derivative
at zero and continuity, respectively.

~~~lean
theorem gev_tail_ratio {a α : ℝ} (ha : 0 < a) (hα : 0 < α) :
    Tendsto (fun d : ℝ ↦ (1-Real.exp (-(a*d)^α))/d^α)
      (𝓝[>] 0) (𝓝 (a^α))
~~~

~~~lean
theorem gev_density_ratio {a α : ℝ} (ha : 0 < a) (hα : 0 < α) :
    Tendsto (fun d : ℝ ↦
      (a^α*α*d^(α-1)*Real.exp (-(a*d)^α))/(a^α*α*d^(α-1)))
      (𝓝[>] 0) (𝓝 1)
~~~

To instantiate the actual GEV probability measure, supply a.s.
positivity of the reflected distance, the displayed CDF identity
and the local restricted-measure density identity. The analytic
ratio proofs close the asymptotic fields once those identities are
supplied; this module does not construct or identify the actual GEV
measure. Full likelihood use also requires the chart's smooth-score
and shift-normalizer remainders; nuisance fitting needs cross
remainder and rate localization.

## Open items / audit

All requested previously named sorries are closed, including
`inverse_tail_bound`, `fractional_crossing`, `regular_score` and
`critical_score`. `powerBeta_crossing_from_generic` and
`powerBeta_mle_from_generic` now inherit no sorry.

The generic statements are scalar fixed-shift crossing/score limits,
as used by the monotone-crossing route; no joint finite-dimensional
score-process/point-measure topology theorem is claimed. The
box-event encoding and explicit joint-distribution wrapper above
are not new Lean declarations. The actual GEV measure identification
and family-specific likelihood remainder/localization are separate
follow-up work. There are **no unfinished Lean declarations** in
this module.

Temporary `#print axioms` checks on `inverse_tail_bound`,
`fractional_crossing`, `powerBeta_mle_from_generic`,
`regular_score`, `critical_score`, and `window_mixed`
each returned exactly `[propext, Classical.choice, Quot.sound]`.
In particular none depends on `sorryAx` or a custom axiom.
The audit commands were removed from the source after the check.

## Validation and timings

All Lean checks used the specified CPU wrapper, niceness and
`LEAN_NUM_THREADS=1`, timed with `/usr/bin/time -f '%e s %M KB'`.
There is one new module; the original worktree initialization build
was reported in the first pass (60.69 s, failed on then-unfixed
elaboration errors). The continuation reused the built dependencies.

| Check (continuation) | Wall time | Peak RSS |
|---|---:|---:|
| Axiom audit (successful) | 6.27 s | 2256988 KB |
| Final standalone General.lean (successful) | 7.79 s | 2255368 KB |
| Slowest standalone iteration (failed while proving logarithmic moment) | 10.77 s | 2200600 KB |
| Largest observed standalone RSS (successful prior to cleanup) | 7.49 s | 2263744 KB |
| Final lake build Asymptotics | 12.18 s | 2051668 KB |

The standalone check returned zero, with only linter warnings.
The final umbrella build reported `Build completed successfully
(8630 jobs).` The temporary import was removed and
`git diff --exit-code dev/lean/Asymptotics.lean` exited zero.
No Mathlib rebuild, cache update, C++/R/JS build, commit or board edit
was made.
