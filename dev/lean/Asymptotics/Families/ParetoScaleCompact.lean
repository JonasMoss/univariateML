module

public import Asymptotics.Families.ParetoScaleBasic
public import Asymptotics.Families.ParetoJointCompact

set_option linter.style.header false

/-!
# Compact consistency with free Pareto threshold and scale

On a compact set the scale is bounded away from zero. Comparing each
density with the largest scale at the same threshold reduces domination
to the fixed-scale envelope. The support identifies the threshold, then
identification on log excesses determines the scale.

## Deviations

All shapes are fixed at truth and the lower exponent exceeds one. The
fitting set is compact. Total log likelihood error may tend to zero
in probability.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving

variable {p : GB2.Parameter}

private theorem params_continuous (p : GB2.Parameter) : Continuous (params p) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> first | exact continuous_const | exact continuous_id

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region) :=
  ParetoJointCompact.joint_continuous.comp
    (f := fun z : ℝ × (ℝ × ℝ) ↦ (z.1, z.2.1, params p z.2.2))
    (continuous_fst.prodMk ((continuous_fst.comp continuous_snd).prodMk
      ((params_continuous p).comp (continuous_snd.comp continuous_snd)))).continuousOn
    (fun _ hz ↦ ⟨mem_univ _, params_mem hp hz.2, ha⟩)

/-- Joint identification on the superunit slice. -/
theorem identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t : ℝ} {z : ℝ × ℝ} (hz : z ∈ region)
    (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (z.1, params p z.2)) :
    (t, p 3) = z := by
  have h := ParetoJointCompact.identifiable (w := (t, p)) (v := (z.1, params p z.2))
    ⟨hp, ha⟩ ⟨params_mem hp hz, ha⟩ he
  exact congrArg (fun q : Param ↦ (q.1, q.2 3)) h

/-- A smaller scale costs at most the lower-exponent power of the
scale ratio. The denominator is monotone in the opposite direction. -/
theorem density_le_larger_scale (hp : p ∈ GB2.domain)
    {a b c : ℝ} (ha : 0 < a) (hab : a ≤ b) (hbc : b ≤ c) (x t : ℝ) :
    D x (t, params p b) ≤ exp (p 1 * p 0 * (log c - log a)) * D x (t, params p c) := by
  change density t b (p 0) (p 1) (p 2) x ≤ _ * density t c (p 0) (p 1) (p 2) x
  by_cases hx : t < x
  · rw [density, density, ite_eq_left hx, ite_eq_left hx, ← exp_add,
      GB2LogLaw.logDensity_eq, GB2LogLaw.logDensity_eq]
    have hlog := Real.log_le_log (ha.trans_le hab) hbc
    have hden := Real.log_le_log (by positivity : 0 < 1 + exp (p 0 * (log (x-t) - log c)))
      (add_le_add_right (Real.exp_le_exp.mpr
        (mul_le_mul_of_nonneg_left (sub_le_sub_left hlog _) hp.1.le)) 1)
    apply Real.exp_le_exp.mpr
    linarith [mul_le_mul_of_nonneg_left hden (add_pos hp.2.1 hp.2.2.1).le,
      mul_le_mul_of_nonneg_left (Real.log_le_log ha hab) (mul_pos hp.2.1 hp.1).le]
  · simp [density, hx]

theorem compact_envelope (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, params p z.2) ≤ G x := by
  obtain ⟨a, haK, hmin⟩ := hK.exists_isMinOn hne continuous_snd.continuousOn
  obtain ⟨c, hcK, hmax⟩ := hK.exists_isMaxOn hne continuous_snd.continuousOn
  have hp' : params p c.2 ∈ GB2.domain := params_mem hp (hKD hcK)
  obtain ⟨G, hm, hn, hi, hG⟩ :=
    ParetoThresholdGlobal.compact_envelope hp' ha (hK.image continuous_fst)
  let C := exp (p 1 * p 0 * (log c.2 - log a.2))
  have hC : 0 ≤ C := (exp_pos _).le
  refine ⟨fun x ↦ C * G x, hm.const_mul _, fun x ↦ mul_nonneg hC (hn x), hi.const_mul _, ?_⟩
  intro x z hz
  exact (density_le_larger_scale hp (hKD haK) (hmin hz) (hmax hz) x z.1).trans
    (mul_le_mul_of_nonneg_left (hG x z.1 ⟨z, hz, rfl⟩) hC)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_exclusion (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p 3) ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (t, p)))
      (criterion p)) (K ∩ {z | ε ≤ dist z (t, p 3)}) δ := by
  apply ParetoJointCompact.compact_exclusion (fun z : ℝ × ℝ ↦ (z.1, params p z.2))
    (continuous_fst.prodMk ((params_continuous p).comp continuous_snd))
    _ hK (fun _ hz ↦ ⟨params_mem hp (hKD hz), ha⟩) ht
    (compact_envelope hp ha hK hKD ⟨_, ht⟩) s ε hε
  exact fun _ _ _ _ h ↦ congrArg (fun q : Param ↦ (q.1, q.2 3)) h

/-- Joint consistency for all superunit exponents on a compact fitting set. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p 3) ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) K m slack) :
    Consistent P m.estimate (t, p 3) := by
  exact ParetoJointCompact.consistent_of_exclusion (fun z : ℝ × ℝ ↦ (z.1, params p z.2))
    ht s (compact_exclusion hp ha t hK hKD ht s) m slack hs0 hs hm

end Asymptotics.ParetoScaleGlobal
end
