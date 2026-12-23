module

public import Asymptotics.Families.FKMLHeldPathsDef
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverse clearance control before localization of held FKML endpoints

The order-n bound on the total shape score gives an order-n bound on the
sum of the inverse fitted clearances. This step permits the subsequent
shape score improvement to use the mixed derivative estimate.

## Deviations
The path comparison and a bound on its aggregate error are inputs.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Face Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Edge
namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r : ℝ} {s : IIDSample P unitLaw} {H Z : ℕ → Ω → ℝ}

theorem Paths.loose (h : Paths t r s H Z) (_ht : t ∈ Frac) (_hr : r ∈ Frac)
    (hz : Tendsto (fun i ↦ Z i.1 i.2 / (i.1 : ℝ) ^ t) (highProbability P) (𝓝 0)) :
    LooseFits t r s (fun n w ↦ (n:ℝ)^t * H n w) := by
  obtain ⟨K,C,η,A,hK,hC,hη,_,G,hm,hi,hg,hf⟩ := h
  refine ⟨K,C,η,hK,hC,hη,G,hm,hi,hg,?_⟩
  intro ε hε
  have hl := hz.const_mul A
  rw [mul_zero] at hl
  filter_upwards [hf,hl.eventually (gt_mem_nhds hε),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi he hn
  have hp := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn : (0:ℝ) < i.1) t
  rw [mul_div_cancel_left₀ _ hp.ne']
  obtain ⟨hint,E,hs,hb⟩ := hi
  refine ⟨hint,E,hs.trans (mul_le_mul_of_nonneg_right ?_ hp.le),hb⟩
  rw [mul_div_assoc]
  exact le_of_lt he

variable [IsProbabilityMeasure P]

theorem Paths.weights (h : Paths t r s H Z) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {D : ℝ} (hD : 0 < D) (hz : ∀ᶠ i in highProbability P, Z i.1 i.2 ≤ D * (i.1 : ℝ)) :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2) ∧
      (∑ j ∈ Finset.range i.1, Mixed.weight (gap t r (s.obs j i.2)) (H i.1 i.2)) ≤ K * i.1 := by
  obtain ⟨K,C,η,A,hK,hC,hη,hA,G,hm,hi,hg,hf⟩ := h
  let m := ∫ x, x⁻¹ ∂gapLaw t r
  let β := 1 / t - 1
  have hβ : 0 < β := sub_pos.mpr (exponent ht).1
  refine ⟨2 * (|m|+1) + (1+2*A*D) / β, by positivity, ?_⟩
  let y : IIDSample P (gapLaw t r) := s.mapObservations (measurable_gap t r)
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have hint := Edge.inverse_moment_integrable (gap_edge ht' hr') (gap_density ht' hr') 1
    (by simpa using (one_lt_div ht'.1).mpr ht'.2)
  simp only [pow_one] at hint
  have htrue : Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2))⁻¹) / (i.1 : ℝ))
      (highProbability P) (𝓝 (∫ x, x⁻¹ ∂gapLaw t r)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [y.empiricalMean_highProbability (by fun_prop) hint hε] with i hi
    rw [Real.dist_eq,div_eq_inv_mul]
    exact hi
  obtain ⟨δ, hδ, hw⟩ := change_window ht.1 hη hK hC
  have hbase := (basePole_moment ht hr hδ).small s
  have hrem := (true_remainder ht hr).small s
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hmean : Tendsto (fun i ↦ empiricalMean s G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability hm hi he
  have hbound := ((hrem.abs.add hbase.abs).add ((hrate.comp htend).mul hmean)).const_mul 2
  simp only [abs_zero, zero_add, zero_mul, mul_zero] at hbound
  have hm' : m < |m|+1 := by linarith [le_abs_self m]
  filter_upwards [hf,hz,htrue.eventually (gt_mem_nhds hm'),highProbability_atTop P hw,
    highProbability_atTop P (eventually_gt_atTop 0),highProbability_atTop P
    (hrate.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num))),
    hbound.eventually (gt_mem_nhds zero_lt_one)] with i fit hzi hd hw' hn hk he
  refine ⟨fit.1,?_⟩
  obtain ⟨ρ,hρ,hρ',h1,h2⟩ := hw'
  have hn' : 0 < (i.1 : ℝ) := Nat.cast_pos.mpr hn
  have hp := Real.rpow_pos_of_pos hn' t
  have hfit := bound_score ht s y (fun _ _ ↦ rfl) (v := (i.1:ℝ)^t * H i.1 i.2)
    hn hk hg hρ hρ' h1 h2 (by rw [mul_div_cancel_left₀ _ hp.ne']; exact fit)
  have hs := (le_abs_self _).trans (hfit.2.trans (add_le_add he.le le_rfl))
  rw [score_identity y hn i.2 _ (p := fun j ↦ s.obs j i.2) (fun j ↦ rfl),
    mul_div_cancel_left₀ _ hp.ne'] at hs
  unfold poleTerm at hs
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    div_le_iff₀ hp,add_mul,mul_assoc (2:ℝ),div_mul_cancel₀ _ hp.ne',one_mul] at hs
  have hp' : (i.1:ℝ)^t ≤ (i.1:ℝ) := by
    simpa using Real.rpow_le_rpow_of_exponent_le
      (show (1:ℝ) ≤ i.1 by exact_mod_cast hn) ht.2.le
  let B := ∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2) + H i.1 i.2)⁻¹
  have hB : B - (i.1:ℝ) * m ≤ (1+2*A*D) / β * i.1 := by
    rw [div_mul_eq_mul_div, le_div_iff₀ hβ, mul_comm _ β]
    change β * (B - (i.1:ℝ)*m) ≤ _ at hs
    linarith only [hs,hp',mul_le_mul_of_nonneg_left hzi hA.le]
  have hM := mul_le_mul_of_nonneg_left (le_abs_self m) hn'.le
  have hT := (div_lt_iff₀ hn').mp hd
  unfold Mixed.weight
  rw [Finset.sum_add_distrib]
  unfold B at hB
  linarith only [hM,hT,hB,hn']

end Asymptotics.FKMLHeld
