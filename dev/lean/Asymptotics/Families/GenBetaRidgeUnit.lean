module

public import Asymptotics.Chaining.PowerModulus
public import Asymptotics.Families.CuspChaining

set_option linter.style.header false

/-! # Fourth moment tails on intervals

Pull the process back to the closed unit ball by scaling absolute value
to the desired interval. Chaining controls deviations from the left endpoint
at the fourth power of the interval length. A separate left endpoint
estimate then controls the full supremum on intervals of length at most one.

## Deviations

Continuity is assumed for every sample path on the specified interval.
Increment and endpoint fourth moment estimates are explicit inputs.
-/

public section
open Set Metric MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {C : ℝ}

private theorem fourth_integrable {Y : Ω → ℝ} (hY : MemLp Y 4 P) :
    Integrable (fun w ↦ Y w ^ 4) P := by
  have h : MemLp Y (↑(4 : ℕ)) P := by simpa using hY
  simpa only [Real.norm_eq_abs, Even.pow_abs (by decide : Even 4)] using
    h.integrable_norm_pow (by decide)

private theorem kolmogorov_four {T : Type*} [MetricSpace T]
    {G : T → Ω → ℝ} (hm : ∀ t, MemLp (G t) 4 P)
    {M : ℝ≥0} (hi : ∀ s t, (∫ w, (G s w - G t w) ^ 4 ∂P) ≤ M * dist s t ^ 4) :
    IsAEKolmogorovProcess G P 4 4 M := by
  have hx (t : T) : AEMeasurable (G t) P := (hm t).aemeasurable
  let Y (t : T) := (hx t).mk (G t)
  have hy (t : T) : G t =ᵐ[P] Y t := (hx t).ae_eq_mk
  refine ⟨Y, IsKolmogorovProcess.mk_of_secondCountableTopology
    (fun t ↦ (hx t).measurable_mk) ?_ (by norm_num) (by norm_num), hy⟩
  intro s t
  have hint : Integrable (fun w ↦ (G s w - G t w)^4) P :=
    fourth_integrable ((hm s).sub (hm t))
  calc
    _ = ENNReal.ofReal (∫ w, (G s w - G t w)^4 ∂P) := by
      rw [ofReal_integral_eq_lintegral_ofReal hint (ae_of_all _ fun w ↦ by positivity)]
      apply lintegral_congr_ae
      filter_upwards [hy s, hy t] with w hs ht
      rw [← hs, ← ht, edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg,
        Real.dist_eq, Even.pow_abs (by decide : Even 4)]
    _ ≤ ENNReal.ofReal ((M : ℝ) * dist s t ^ 4) := ENNReal.ofReal_le_ofReal (hi s t)
    _ = _ := by
      rw [ENNReal.ofReal_mul M.coe_nonneg, ENNReal.ofReal_coe_nnreal,
        ENNReal.ofReal_pow dist_nonneg, edist_dist, ENNReal.rpow_ofNat]

private abbrev Ball := closedBall (0 : ℝ) 1

private theorem reindex {u v : ℝ} (huv : u ≤ v) :
    ∃ f : Ball → ℝ, Continuous f ∧ (∀ t, f t ∈ Icc u v) ∧
      f ⟨0, mem_closedBall_self zero_le_one⟩ = u ∧
      (∀ t ∈ Icc u v, ∃ s, f s = t) ∧
      ∀ s t, dist (f s) (f t) ≤ (v - u) * dist s t := by
  let f (s : Ball) := u + (v-u) * |(s : ℝ)|
  refine ⟨f, by unfold f; fun_prop, ?_, by simp [f], ?_, ?_⟩
  · intro t
    have ht : |(t : ℝ)| ≤ 1 := by
      simpa [Real.dist_eq] using (show dist (t : ℝ) 0 ≤ 1 from t.property)
    constructor
    · exact le_add_of_nonneg_right (mul_nonneg (sub_nonneg.mpr huv) (abs_nonneg _))
    unfold f
    linarith only [mul_le_mul_of_nonneg_left ht (sub_nonneg.mpr huv)]
  · intro t ht
    rcases huv.eq_or_lt with h | h
    · exact ⟨⟨0, mem_closedBall_self zero_le_one⟩, by simp [f, ht.1.antisymm (ht.2.trans h.ge)]⟩
    have hp := sub_pos.mpr h
    have ha := div_nonneg (sub_nonneg.mpr ht.1) hp.le
    have hb : (t-u)/(v-u) ≤ 1 := (div_le_one hp).mpr (by linarith [ht.2])
    refine ⟨⟨(t-u)/(v-u), by
      simpa only [mem_closedBall, Real.dist_eq, sub_zero, abs_of_nonneg ha] using hb⟩, ?_⟩
    simp [f, abs_of_nonneg ha, mul_div_cancel₀ _ hp.ne']
  · intro s t
    change dist (f s) (f t) ≤ (v-u) * dist (s : ℝ) (t : ℝ)
    rw [Real.dist_eq, Real.dist_eq]
    unfold f
    rw [add_sub_add_left_eq_sub, ← mul_sub, abs_mul, abs_of_nonneg (sub_nonneg.mpr huv)]
    exact mul_le_mul_of_nonneg_left (abs_abs_sub_abs_le_abs_sub _ _) (sub_nonneg.mpr huv)

open Chaining

private theorem dist_four {u v : ℝ} {X : ℝ → Ω → ℝ}
    (h : ∀ a ∈ Icc u v, ∀ b ∈ Icc u v, a ≤ b →
      (∫ w, (X b w - X a w) ^ 4 ∂P) ≤ C * (b - a) ^ 4)
    {a b : ℝ} (ha : a ∈ Icc u v) (hb : b ∈ Icc u v) :
    (∫ w, (X a w - X b w)^4 ∂P) ≤ C * dist a b ^ 4 := by
  rw [Real.dist_eq, Even.pow_abs (by decide : Even 4)]
  rcases le_total b a with h' | h'
  · exact h b hb a ha h'
  simp_rw [← neg_sub (X b _) (X a _), ← neg_sub b a, Even.neg_pow (by decide : Even 4)]
  exact h a ha b hb h'

theorem interval_increment_tail (hc : 0 < C) :
    ∃ K : ℝ, 0 < K ∧ ∀ (u v : ℝ), u ≤ v → ∀ (X : ℝ → Ω → ℝ),
      (∀ w, ContinuousOn (fun t ↦ X t w) (Icc u v)) →
      (∀ t ∈ Icc u v, MemLp (X t) 4 P) →
      (∀ a ∈ Icc u v, ∀ b ∈ Icc u v, a ≤ b →
        (∫ w, (X b w - X a w)^4 ∂P) ≤ C * (b-a)^4) →
      ∀ R : ℝ, 0 < R →
        P {w | ∃ t ∈ Icc u v, R < |X t w - X u w|} ≤ ENNReal.ofReal (K * (v-u)^4 / R^4) := by
  obtain ⟨c, hct, hcov⟩ := scalar_unit_cover
  let β : ℝ≥0 := 1/2
  let L := constL c 1 4 4 β
  have hL : L ≠ ∞ := (constL_lt_top hct.ne (by norm_num) (by norm_num) (by norm_num)
    (by norm_num [β])).ne
  refine ⟨C * L.toReal + 1, by positivity, ?_⟩
  intro u v huv X hcont hm hi R hR
  obtain ⟨f, hf, hfmem, hf0, hfs, hfd⟩ := reindex huv
  let M : ℝ≥0 := ⟨C * (v-u)^4, by positivity⟩
  let G := fun t ↦ X (f t)
  have hG : IsAEKolmogorovProcess G P 4 4 M := by
    apply kolmogorov_four (fun t ↦ hm _ (hfmem t))
    intro s t
    refine (dist_four hi (hfmem s) (hfmem t)).trans ?_
    change C * dist (f s) (f t) ^ 4 ≤ C * (v-u)^4 * dist s t ^ 4
    rw [mul_assoc, ← mul_pow]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ dist_nonneg (hfd s t) _) hc.le
  have hgc (w : Ω) : Continuous (fun t ↦ G t w) :=
    (hcont w).comp_continuous hf hfmem
  obtain ⟨H, hH, hb, ht⟩ := holder_of_power (by norm_num : (0:ℝ)<4) hcov (by norm_num)
    (by norm_num : (1:ℝ)<4) (by norm_num [β] : 0 < β) hG hgc
  let z : Ball := ⟨0, mem_closedBall_self zero_le_one⟩
  have hs : {w | ∃ t ∈ Icc u v, R < |X t w - X u w|} ⊆
      {w | ENNReal.ofReal (R^4) ≤ H w} := by
    rintro w ⟨t, htm, htw⟩
    obtain ⟨s, rfl⟩ := hfs t htm
    change ENNReal.ofReal (R^4) ≤ H w
    by_cases hw : H w = ∞
    · simp [hw]
    have hd : edist s z ≤ 1 := by
      rw [edist_dist, ENNReal.ofReal_le_one]
      exact s.property
    have hh := ht w hw s z
    have he : edist (G s w) (G z w) ^ (4 : ℝ) ≤ H w := by
      refine hh.trans ?_
      simpa using mul_le_mul' (le_refl (H w))
        (ENNReal.rpow_le_rpow hd (by positivity : 0 ≤ (β:ℝ)*4))
    rw [edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg, Real.dist_eq] at he
    change ENNReal.ofReal (|X (f s) w - X (f ⟨0,mem_closedBall_self zero_le_one⟩) w| ^ 4) ≤ _ at he
    rw [hf0] at he
    exact (ENNReal.ofReal_le_ofReal (pow_le_pow_left₀ hR.le htw.le _)).trans he
  refine (measure_mono hs).trans ((meas_ge_le_lintegral_div hH (by positivity)
    (by finiteness)).trans ?_)
  rw [ENNReal.ofReal_div_of_pos (by positivity)]
  refine ENNReal.div_le_div (hb.trans ?_) le_rfl
  change (M : ℝ≥0∞) * L ≤ _
  rw [← ENNReal.ofReal_coe_nnreal, ← ENNReal.ofReal_toReal hL,
    ← ENNReal.ofReal_mul M.coe_nonneg, ENNReal.toReal_ofReal ENNReal.toReal_nonneg]
  apply ENNReal.ofReal_le_ofReal
  change C * (v-u)^4 * L.toReal ≤ _
  linarith only [show 0 ≤ (v-u)^4 by positivity]

private theorem fourth_tail {Y : Ω → ℝ} (hm : MemLp Y 4 P)
    (h : (∫ w, (Y w) ^ 4 ∂P) ≤ C) {R : ℝ} (hr : 0 < R) :
    P {w | R < |Y w|} ≤ ENNReal.ofReal (C / R^4) := by
  have hsub : {w | R < |Y w|} ⊆ {w | ENNReal.ofReal (R^4) ≤ ENNReal.ofReal ((Y w)^4)} := by
    intro w hw
    have h' : R < |Y w| := hw
    apply ENNReal.ofReal_le_ofReal
    simpa only [Even.pow_abs (by decide : Even 4)] using pow_le_pow_left₀ hr.le h'.le 4
  have h4 := fourth_integrable hm
  rw [ENNReal.ofReal_div_of_pos (by positivity)]
  refine (measure_mono hsub).trans ((meas_ge_le_lintegral_div h4.aemeasurable.ennreal_ofReal
    (by positivity) (by finiteness)).trans (ENNReal.div_le_div ?_ le_rfl))
  rw [← ofReal_integral_eq_lintegral_ofReal h4 (ae_of_all _ fun w ↦ by positivity)]
  exact ENNReal.ofReal_le_ofReal h

theorem unit_tail (hc : 0 < C) :
    ∃ K : ℝ, 0 < K ∧ ∀ (u v : ℝ), u ≤ v → v ≤ u + 1 → ∀ (X : ℝ → Ω → ℝ),
      (∀ w, ContinuousOn (fun t ↦ X t w) (Icc u v)) →
      (∀ t ∈ Icc u v, MemLp (X t) 4 P) →
      (∫ w, (X u w)^4 ∂P) ≤ C →
      (∀ a ∈ Icc u v, ∀ b ∈ Icc u v, a ≤ b →
        (∫ w, (X b w - X a w)^4 ∂P) ≤ C * (b-a)^4) →
      ∀ R : ℝ, 0 < R →
        P {w | ∃ t ∈ Icc u v, R < |X t w|} ≤ ENNReal.ofReal (K / R^4) := by
  obtain ⟨K, hK, h⟩ := interval_increment_tail (P := P) hc
  refine ⟨16 * (K + C), by positivity, ?_⟩
  intro u v huv hv X hcont hm h0 hi R hR
  have hs : {w | ∃ t ∈ Icc u v, R < |X t w|} ⊆
      {w | ∃ t ∈ Icc u v, R/2 < |X t w - X u w|} ∪ {w | R/2 < |X u w|} := by
    rintro w ⟨t, htm, htw⟩
    rcases lt_or_ge (R/2) |X u w| with h' | h'
    · exact Or.inr h'
    exact Or.inl ⟨t, htm, by linarith only [htw, h', abs_sub_abs_le_abs_sub (X t w) (X u w)]⟩
  refine (measure_mono hs).trans ((measure_union_le _ _).trans ((add_le_add
    (h u v huv X hcont hm hi _ (half_pos hR))
    (fourth_tail (hm u (left_mem_Icc.mpr huv)) h0 (half_pos hR))).trans ?_))
  rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
  apply ENNReal.ofReal_le_ofReal
  have hlen : (v-u)^4 ≤ 1 := pow_le_one₀ (sub_nonneg.mpr huv) (by linarith)
  calc
    _ ≤ K / (R/2)^4 + C / (R/2)^4 := by
      gcongr
      exact mul_le_of_le_one_right hK.le hlen
    _ = _ := by field_simp; ring

end Asymptotics.GenBetaRidge
end
