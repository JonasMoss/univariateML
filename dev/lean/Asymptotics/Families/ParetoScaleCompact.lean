module

public import Asymptotics.Families.ParetoScaleBasic
public import Asymptotics.Families.ParetoThresholdCompact
import all Asymptotics.Families.LocalRootDensityRatio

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

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region) := by
  have hz : 1 < p 1 * p 0 := by rwa [mul_comm]
  have hs : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ z.2.2) (univ ×ˢ region) :=
    (continuous_snd.comp continuous_snd).continuousOn
  have hs' (z : ℝ × (ℝ × ℝ)) (h : z ∈ univ ×ˢ region) : 0 < z.2.2 := h.2
  have H : Continuous (fun z : ℝ × (ℝ × ℝ) ↦ max (z.1 - z.2.1) 0) :=
    (continuous_fst.sub (continuous_fst.comp continuous_snd)).max continuous_const
  have hc := Real.continuous_exp.comp_continuousOn
    (continuousOn_const.sub (continuousOn_const.mul (hs.log fun z h ↦ (hs' z h).ne')) :
      ContinuousOn (fun z ↦ log (p 0) - UnivariateML.Beta.logBeta (p 1, p 2) -
        p 1 * p 0 * log z.2.2) (univ ×ˢ region))
  have hd : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦
      1 + z.2.2 ^ (-p 0) * (max (z.1 - z.2.1) 0) ^ (p 0)) (univ ×ˢ region) :=
    continuousOn_const.add ((hs.rpow_const (fun z h ↦ Or.inl (hs' z h).ne')).mul
      (H.rpow_const (fun _ ↦ Or.inr hp.1.le)).continuousOn)
  have hd' (z : ℝ × (ℝ × ℝ)) (h : z ∈ univ ×ˢ region) :
      0 < 1 + z.2.2 ^ (-p 0) * (max (z.1 - z.2.1) 0) ^ (p 0) := by
    have := hs' z h
    positivity
  apply ((hc.mul (H.rpow_const (fun _ ↦ Or.inr (sub_nonneg.mpr hz.le))).continuousOn).div
    (hd.rpow_const (p := p 1 + p 2) (fun z h ↦ Or.inl (hd' z h).ne'))
    (fun z h ↦ (Real.rpow_pos_of_pos (hd' z h) _).ne')).congr
  intro z h
  exact density_eq (hs' z h) hp.1 hz

/-- Joint identification on the superunit slice. -/
theorem identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t : ℝ} {z : ℝ × ℝ} (hz : z ∈ region)
    (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (z.1, params p z.2)) :
    (t, p 3) = z := by
  have hp' : params p z.2 ∈ GB2.domain := params_mem hp hz
  have h := Measure.eq_of_ae_eq he
    ((ParetoThresholdGlobal.joint_continuous hp ha).comp (continuous_id.prodMk continuous_const))
    ((ParetoThresholdGlobal.joint_continuous hp' ha).comp (continuous_id.prodMk continuous_const))
  have ht : t = z.1 := by
    rcases lt_trichotomy t z.1 with hlt | hlt | hlt
    · have h' := congrFun h z.1
      simp only [D, density, ite_eq_left hlt, lt_self_iff_false, ite_false] at h'
      exact ((exp_pos _).ne' h').elim
    · exact hlt
    · have h' := congrFun h t
      simp only [D, density, ite_eq_left hlt, lt_self_iff_false, ite_false] at h'
      exact ((exp_pos _).ne' h'.symm).elim
  have heq : p = params p z.2 := by
    apply GB2.identifiable hp hp'
    funext y
    have hh := congrFun h (t + exp y)
    rw [← ht, D, D, density, density, ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),
      ite_eq_left (lt_add_of_pos_right _ (exp_pos _)), add_sub_cancel_left, log_exp] at hh
    exact sub_left_inj.mp (exp_injective hh)
  exact Prod.ext ht (congrArg (fun q : GB2.Parameter ↦ q 3) heq)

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
  have hA : IsCompact (K ∩ {z | ε ≤ dist z (t, p 3)}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : (t, p 3) ∉ K ∩ {z | ε ≤ dist z (t, p 3)} := by simp [hε]
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal
      (D x (t, params p (p 3))))) := law_probability t hp.1 hp.2.1 hp.2.2.1
  obtain ⟨G, hGm, hGn, hGi, hG⟩ := compact_envelope hp ha hK hKD ⟨_, ht⟩
  have hc (x : ℝ) : ContinuousOn (fun z : ℝ × ℝ ↦ D x (z.1, params p z.2)) K :=
    (joint_continuous hp ha).comp (f := fun z ↦ (x, z))
      (continuous_const.prodMk continuous_id).continuousOn (fun z hz ↦ ⟨mem_univ _, hKD hz⟩)
  refine LocalRootExtended.compact_excludes_of_density (μ := volume) (p := (t, p 3)) (K := K)
    (f := fun x (z : ℝ × ℝ) ↦ D x (z.1, params p z.2)) s hA inter_subset_left ht hnot
    ?_ ?_ ?_ hc ?_ hGm hGn hGi hG ?_
  · exact fun _ _ ↦ density_measurable _ _ _ _ _
  · exact fun _ _ _ ↦ density_nonneg _ _ _ _ _ _
  · exact fun _ _ ↦ density_integrable _ hp.1 hp.2.1 hp.2.2.1
  · exact ParetoThresholdGlobal.truth_log_integrable hp t
  · intro z hz hne hEq
    exact hne (identifiable hp ha (t := t) (z := z) (hKD hz) hEq).symm

/-- Joint consistency for all superunit exponents on a compact fitting set. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p 3) ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) K m slack) :
    Consistent P m.estimate (t, p 3) := by
  have hmeas : Measurable (fun x ↦ D x (t, p)) := density_measurable _ _ _ _ _
  have hpos : ∀ᵐ x ∂(law t (p 3) (p 0) (p 1) (p 2)), 0 < D x (t, p) := by
    apply (ae_withDensity_iff hmeas.ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have he : ∀ᵐ x ∂(law t (p 3) (p 0) (p 1) (p 2)),
      criterion p x (t, p 3) = (log (D x (t, p)) : EReal) := by
    filter_upwards [hpos] with x hx
    exact ite_eq_left hx
  apply LocalRootExtended.consistent_of_exclusion s ht he ?_ m slack hs0 hs hm
  exact compact_exclusion hp ha t hK hKD ht s

end Asymptotics.ParetoScaleGlobal
end
