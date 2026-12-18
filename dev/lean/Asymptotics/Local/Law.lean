module

public import Asymptotics.Local.Near
public import Asymptotics.Convex.Quadratic
public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-!
# The local law of a near-maximizer

Let `a_n` near-maximize a criterion whose rescaled expansion is
`⟨S_n,h⟩ - ⟨Jh,h⟩/2` up to the relative error `ε(1+‖h‖²)` on a shrinking
window. Then `a_n - b_n → 0` in probability, where `b_n` minimizes the
quadratic `q_n(h) = ⟨Jh,h⟩/2 - ⟨S_n,h⟩` over the feasible local set, and the
optimized criterion is `q_n(b_n) + o_P(1)`.

* `comparison` is the deterministic step.
* `tendsto_of_comparison` is the probabilistic step for abstract criterion
  values. It only needs the gap `(k/2)‖a-b‖² ≤ q(a)-q(b)`. This holds for
  `b = J⁻¹S_n` and also for the `J`-projection of `J⁻¹S_n` onto a closed
  convex cone containing `a`, so cone limits are instances.
* `LocalExpansion` states the remainder hypothesis for a sample log
  likelihood. `near_mle_limit_on` treats a feasible set `D` with any oracle
  `b`, and `near_mle_limit` the open domain with `b = J⁻¹S_n`.

Remainder providers: `Chaining.C1LocalLikelihood` (L⁴ chaining),
`Chaining.PeelingLocalLikelihood` (peeling), `RelativeScoreLLN.LocalData`
(relative score envelope). `MovingSupport.limit_of_local_comparison` is the
abstract form with criterion values from moving feasible balls.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.LocalLaw

section Comparison

variable {E : Type*} [NormedAddCommGroup E]

/-- If `A` is close to the quadratic `q` with relative error `ε(1+‖·‖²)`,
`a` minimizes `A` up to slack `ε + k t²/8`, and `q` grows quadratically away
from `b`, then `a` lies within `t` of `b`. -/
theorem quadratic_comparison {k R t : ℝ} (hk : 0 < k) (hR : 0 ≤ R) (ht : 0 < t) :
    ∃ ε > (0 : ℝ), ∀ (a b : E) (qa qb Aa Ab : ℝ),
      ‖b‖ ≤ R → (k/2)*‖a-b‖^2 ≤ qa-qb →
      |Aa-qa| ≤ ε*(1+‖a‖^2) → |Ab-qb| ≤ ε*(1+‖b‖^2) →
      Aa ≤ Ab + ε + k*t^2/8 → ‖a-b‖ < t := by
  let D := 2 + 2*R + 3*R^2
  have hD : 0 < D := by dsimp [D]; positivity
  have hD2 : 2 ≤ D := by dsimp [D]; nlinarith [sq_nonneg R]
  let ε := min (k/24) (k*t^2/(8*D))
  have hε : 0 < ε := lt_min (by positivity) (by positivity)
  refine ⟨ε, hε, ?_⟩
  intro a b qa qb Aa Ab hb hg ha hbb hmin
  by_contra hn
  have htn : t ≤ ‖a-b‖ := le_of_not_gt hn
  have htriangle : ‖a‖ ≤ ‖a-b‖ + R := by
    have h := norm_add_le (a-b) b
    rw [sub_add_cancel] at h
    linarith
  have hsq : ‖a‖^2 ≤ 2*‖a-b‖^2 + 2*R^2 := by
    have h := pow_le_pow_left₀ (norm_nonneg a) htriangle 2
    nlinarith [sq_nonneg (‖a-b‖-R)]
  have hbsq := pow_le_pow_left₀ (norm_nonneg b) hb 2
  have hsum : 1+‖a‖^2+1+‖b‖^2 ≤ 3*‖a-b‖^2+D := by
    dsimp [D]; linarith [sq_nonneg ‖a-b‖]
  have hgap : (k/2)*‖a-b‖^2 ≤ ε*(3*‖a-b‖^2+D) + ε + k*t^2/8 := by
    have h₁ := (abs_le.mp ha).1
    have h₂ := (abs_le.mp hbb).2
    have h₃ := mul_le_mul_of_nonneg_left hsum hε.le
    linarith
  have he₁ : ε ≤ k/24 := min_le_left _ _
  have he₂ : ε * D ≤ k*t^2/8 := by
    have h := (le_div_iff₀ (show 0 < 8*D by positivity)).mp (min_le_right (k/24) (k*t^2/(8*D)))
    change ε * (8*D) ≤ _ at h
    nlinarith
  have he₃ : ε ≤ k*t^2/16 := by nlinarith [mul_le_mul_of_nonneg_left hD2 hε.le]
  have hsq' := pow_le_pow_left₀ ht.le htn 2
  have h₃ := mul_le_mul_of_nonneg_right he₁ (sq_nonneg ‖a-b‖)
  have h₄ := mul_le_mul_of_nonneg_left hsq' (show 0 ≤ k/8 by positivity)
  have hp : 0 < k*‖a-b‖^2 := mul_pos hk (sq_pos_of_pos (ht.trans_le htn))
  nlinarith only [hgap, he₂, he₃, h₃, h₄, hp]

/-- `quadratic_comparison` with slack `ε`, which also pins the optimized
value: `A(a)` is within `t` of `q(b)`. -/
theorem comparison {k R t : ℝ} (hk : 0 < k) (hR : 0 ≤ R) (ht : 0 < t) :
    ∃ ε > (0 : ℝ), ∀ (a b : E) (qa qb Aa Ab : ℝ),
      ‖b‖ ≤ R → (k/2)*‖a-b‖^2 ≤ qa-qb →
      |Aa-qa| ≤ ε*(1+‖a‖^2) → |Ab-qb| ≤ ε*(1+‖b‖^2) →
      Aa ≤ Ab + ε → ‖a-b‖ < t ∧ |Aa-qb| < t := by
  obtain ⟨ε₀, hε₀, h⟩ := quadratic_comparison (E := E) hk hR (lt_min ht one_pos)
  have hC : 0 < 2 + (R+1)^2 := by positivity
  refine ⟨min ε₀ (t/(2*(2 + (R+1)^2))), lt_min hε₀ (by positivity), ?_⟩
  intro a b qa qb Aa Ab hb hg ha hb' hmax
  set ε := min ε₀ (t/(2*(2 + (R+1)^2)))
  have hε : 0 < ε := lt_min hε₀ (by positivity)
  have hε₀' : ε ≤ ε₀ := min_le_left _ _
  have hεC : ε*(2 + (R+1)^2) ≤ t/2 := by
    have h := (le_div_iff₀ (by positivity)).mp (min_le_right ε₀ (t/(2*(2 + (R+1)^2))))
    linarith
  have hab := h a b qa qb Aa Ab hb hg
    (ha.trans (mul_le_mul_of_nonneg_right hε₀' (by positivity)))
    (hb'.trans (mul_le_mul_of_nonneg_right hε₀' (by positivity)))
    (by have := mul_nonneg hk.le (sq_nonneg (min t 1)); linarith)
  have hna : ‖a‖ ≤ R+1 := by
    have := norm_sub_norm_le a b
    linarith [min_le_right t 1]
  have ha2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hna 2) hε.le
  have hb2 := mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (norm_nonneg _) (show ‖b‖ ≤ R+1 by linarith) 2) hε.le
  have hgap0 : 0 ≤ qa - qb := (by positivity : 0 ≤ (k/2)*‖a-b‖^2).trans hg
  refine ⟨hab.trans_le (min_le_left t 1), abs_lt.mpr ⟨?_, ?_⟩⟩
  · nlinarith [(abs_le.mp ha).1]
  · nlinarith [(abs_le.mp hb').2]

end Comparison

section Probability

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E]

/-- The local law for abstract criterion values. On events of probability
tending to one, and whenever the tight oracle `b` is bounded by `R`, the
estimate `a` beats `b` up to slack `ε`, both criterion values are within
`ε(1+‖·‖²)` of the quadratic, and the quadratic grows away from `b`. Then
`a - b → 0` and `A(a) - q(b) → 0` in probability. -/
theorem tendsto_of_comparison {a b : ℕ → Ω → E} {qa qb Aa Ab : ℕ → Ω → ℝ} {k : ℝ}
    (hk : 0 < k) (hb : BoundedInProbability P b)
    (hgood : ∀ ε > (0 : ℝ), ∀ R : ℝ, ∀ η : ℝ≥0∞, 0 < η → ∀ᶠ n in atTop,
      ∃ G : Set Ω, P Gᶜ < η ∧ ∀ w ∈ G, ‖b n w‖ ≤ R →
        (k/2)*‖a n w-b n w‖^2 ≤ qa n w-qb n w ∧
        |Aa n w-qa n w| ≤ ε*(1+‖a n w‖^2) ∧
        |Ab n w-qb n w| ≤ ε*(1+‖b n w‖^2) ∧ Aa n w ≤ Ab n w + ε) :
    TendstoInMeasure P (fun n w ↦ a n w - b n w) atTop (fun _ ↦ 0) ∧
      TendstoInMeasure P (fun n w ↦ Aa n w - qb n w) atTop (fun _ ↦ 0) := by
  have key (t : ℝ) (ht : 0 < t) : Tendsto (fun n ↦ P {w | ¬ (‖a n w - b n w‖ < t ∧
      |Aa n w - qb n w| < t)}) atTop (𝓝 0) := by
    rw [ENNReal.tendsto_nhds_zero]
    intro η hη
    have hη2 : 0 < η/2 := ENNReal.half_pos hη.ne'
    obtain ⟨R, hR, hRt⟩ := hb (η/2) hη2
    obtain ⟨ε, hε, hcmp⟩ := comparison (E := E) hk hR ht
    filter_upwards [hRt, hgood ε hε R (η/2) hη2] with n hn ⟨G, hG, hG'⟩
    calc
      _ ≤ P ({w | R < ‖b n w‖} ∪ Gᶜ) := measure_mono fun w hw ↦ by
          by_contra h
          simp only [mem_union, mem_ofPred_eq, mem_compl_iff, not_or, not_lt, not_not] at h
          obtain ⟨hgap, hA, hB, hAB⟩ := hG' w h.2 h.1
          exact hw (hcmp _ _ _ _ _ _ h.1 hgap hA hB hAB)
      _ ≤ P {w | R < ‖b n w‖} + P Gᶜ := measure_union_le _ _
      _ ≤ η := by simpa [ENNReal.add_halves] using (ENNReal.add_lt_add hn hG).le
  refine ⟨?_, ?_⟩ <;> rw [tendstoInMeasure_iff_norm] <;> intro t ht <;>
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (key t ht)
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono fun w hw h ↦ ?_)
  · exact (not_lt_of_ge (by simpa using hw)) h.1
  · exact (not_lt_of_ge (by simpa [Real.norm_eq_abs] using hw)) h.2

end Probability

section Likelihood

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Relative local asymptotic quadraticity at `θ` on a shrinking window: for
each `ε` and `η` there is a radius `r` such that, eventually with probability
at least `1-η`, every `q` within `r` of `θ` satisfies
`|ℓ_n(θ) - ℓ_n(q) - (⟨Jh,h⟩/2 - ⟨S_n,h⟩)| ≤ ε(1+‖h‖²)` with `h = √n(q-θ)`. -/
@[expose] def LocalExpansion (sample : IIDSample P ν) (ℓ : X → EuclideanSpace ℝ (Fin d) → ℝ)
    (score : X → EuclideanSpace ℝ (Fin d))
    (J : EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d))
    (θ : EuclideanSpace ℝ (Fin d)) : Prop :=
  ∀ ε > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ r > (0 : ℝ), ∀ᶠ n : ℕ in atTop,
    P {w | ¬ ∀ q, dist q θ < r →
      |(sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
        (⟪J (Real.sqrt n • (q - θ)), Real.sqrt n • (q - θ)⟫ / 2 -
          ⟪normalizedScore sample score n w, Real.sqrt n • (q - θ)⟫)| ≤
        ε * (1 + ‖Real.sqrt n • (q - θ)‖^2)} < η

/-- Exact maximizers are near-maximizers. -/
theorem nearMaximizes_of_maximizes {sample : IIDSample P ν} {ℓ : X → V → ℝ} {D : Set V}
    {m : EstimatorSequence Ω V} (h : MaximizesInProbability sample ℓ D m) :
    NearLocal.NearMaximizes sample ℓ D m := fun _ hε ↦
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun _ ↦ measure_mono
      fun _ hw h ↦ hw ⟨h.1, fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩)

/-- The local law for a consistent near-maximizer over a feasible set `D`.
The oracle `b` is any tight sequence whose trial point is feasible near the
truth and from which the quadratic grows on `D`, for example the
`J`-projection of `J⁻¹S_n` onto a cone. -/
theorem near_mle_limit_on {sample : IIDSample P ν} {p : InteriorPoint V} {ℓ : X → V → ℝ}
    {score : X → V} {J : V →L[ℝ] V} {D : Set V} {m : EstimatorSequence Ω V}
    {b : ℕ → Ω → V} {k : ℝ} (hk : 0 < k)
    (hexp : LocalExpansion sample ℓ score J p.truth)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : NearLocal.NearMaximizes sample ℓ D m) (hb : BoundedInProbability P b)
    (htrial : ∀ (n : ℕ) w, 0 < n → p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ p.domain →
      p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ D)
    (hgap : ∀ (n : ℕ) w, 0 < n → m.estimate n w ∈ D →
      (k/2)*‖rootNError m.estimate p.truth n w - b n w‖^2 ≤
        (⟪J (rootNError m.estimate p.truth n w), rootNError m.estimate p.truth n w⟫/2 -
          ⟪normalizedScore sample score n w, rootNError m.estimate p.truth n w⟫) -
        (⟪J (b n w), b n w⟫/2 - ⟪normalizedScore sample score n w, b n w⟫)) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w - b n w)
      atTop (fun _ ↦ 0) ∧
    TendstoInMeasure P (fun n w ↦ sampleLogLikelihood sample ℓ n w p.truth -
      sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      (⟪J (b n w), b n w⟫/2 - ⟪normalizedScore sample score n w, b n w⟫))
      atTop (fun _ ↦ 0) := by
  let A (n : ℕ) (w : Ω) (θ : V) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : V) := ⟪J v, v⟫/2 - ⟪normalizedScore sample score n w, v⟫
  let θb (n : ℕ) (w : Ω) : V := p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w
  obtain ⟨r₀, hr₀, hball⟩ := Metric.isOpen_iff.mp p.isOpen_domain p.truth p.truth_mem
  refine tendsto_of_comparison (a := rootNError m.estimate p.truth)
    (qa := fun n w ↦ q n w (rootNError m.estimate p.truth n w)) (qb := fun n w ↦ q n w (b n w))
    (Aa := fun n w ↦ A n w (m.estimate n w)) (Ab := fun n w ↦ A n w (θb n w)) hk hb ?_
  intro ε hε R η hη
  have hη2 : 0 < η/2 := ENNReal.half_pos hη.ne'
  obtain ⟨r₁, hr₁, hexp'⟩ := hexp ε hε (η/2) hη2
  have hr : 0 < min r₀ r₁ := lt_min hr₀ hr₁
  have hbad : Tendsto (fun n ↦ P {w | min r₀ r₁ ≤ dist (m.estimate n w) p.truth} +
      P {w | ¬ (m.estimate n w ∈ D ∧ ∀ θ ∈ D, sampleLogLikelihood sample ℓ n w θ ≤
        sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε)}) atTop (𝓝 0) := by
    simpa using ((tendstoInMeasure_iff_dist.mp hcons) _ hr).add (hmax ε hε)
  have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hexp', hbad.eventually (Iio_mem_nhds hη2),
    hsqrt.eventually (eventually_gt_atTop (R / min r₀ r₁)), eventually_gt_atTop 0]
    with n hnexp hnbad hnsqrt hn
  let C := {w | min r₀ r₁ ≤ dist (m.estimate n w) p.truth}
  let N := {w | ¬ (m.estimate n w ∈ D ∧ ∀ θ ∈ D, sampleLogLikelihood sample ℓ n w θ ≤
    sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε)}
  let F := {w | ¬ ∀ θ : V, dist θ p.truth < r₁ →
    |A n w θ - q n w (Real.sqrt (n : ℝ) • (θ - p.truth))| ≤
      ε * (1 + ‖Real.sqrt (n : ℝ) • (θ - p.truth)‖^2)}
  refine ⟨(C ∪ N ∪ F)ᶜ, ?_, fun w hw hbR ↦ ?_⟩
  · rw [compl_compl]
    calc
      P (C ∪ N ∪ F) ≤ P C + P N + P F :=
        (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)
      _ < η/2 + η/2 := ENNReal.add_lt_add hnbad hnexp
      _ = η := ENNReal.add_halves η
  simp only [C, N, F, mem_compl_iff, mem_union, mem_ofPred_eq, not_or, not_le, not_not] at hw
  obtain ⟨⟨hC, hN⟩, hF⟩ := hw
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hθb : dist (θb n w) p.truth < min r₀ r₁ := by
    rw [dist_eq_norm, show θb n w - p.truth = (Real.sqrt (n : ℝ))⁻¹ • b n w by simp [θb],
      norm_smul, Real.norm_of_nonneg (inv_nonneg.mpr hs.le), ← div_eq_inv_mul, div_lt_iff₀ hs]
    exact hbR.trans_lt (by rw [mul_comm]; exact (div_lt_iff₀ hr).mp hnsqrt)
  have hbscale : Real.sqrt (n : ℝ) • (θb n w - p.truth) = b n w := by
    simp [θb, smul_smul, mul_inv_cancel₀ hs.ne']
  have heb := hF _ (hθb.trans_le (min_le_right _ _))
  rw [hbscale] at heb
  have hD := hN.2 _ (htrial n w hn (hball (hθb.trans_le (min_le_left _ _))))
  exact ⟨hgap n w hn hN.1, hF _ (hC.trans_le (min_le_right _ _)), heb,
    by simp only [A]; linarith⟩

/-- The local law on the open domain: a consistent near-maximizer satisfies
`√n(θ̂ - θ) - J⁻¹S_n → 0` in probability and inherits the limit of `J⁻¹S_n`. -/
theorem near_mle_limit {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {Z : Ω' → V}
    {sample : IIDSample P ν} {p : InteriorPoint V} {ℓ : X → V → ℝ} {score : X → V}
    {J : V ≃L[ℝ] V} (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫) (hpos : ∀ x, x ≠ 0 → 0 < ⟪J x, x⟫)
    (hexp : LocalExpansion sample ℓ score (J : V →L[ℝ] V) p.truth)
    {m : EstimatorSequence Ω V} (hcons : Consistent P m.estimate p.truth)
    (hmax : NearLocal.NearMaximizes sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound (J : V →L[ℝ] V) hpos
  have h := (near_mle_limit_on hk hexp hcons hmax (boundedInProbability_of_limit hCLT)
    (fun _ _ _ h ↦ h) fun _ _ _ _ ↦
      quadratic_growth (J : V →L[ℝ] V) hsym hbound (J.apply_symm_apply _) _).1
  exact ⟨h, hcons, limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) h⟩

end Likelihood

end Asymptotics.LocalLaw

end
