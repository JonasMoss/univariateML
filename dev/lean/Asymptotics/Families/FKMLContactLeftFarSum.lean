module

public import Asymptotics.Families.FKMLContactLeftFarMove
public import Asymptotics.Families.FKMLContactProfileSum
import all Asymptotics.Families.FKMLContactProfileSum
import Mathlib.Tactic

set_option linter.style.header false

/-! # Normalized FKML opposite shape score after moving the support, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {t R ε : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem far_span_sum (ht : t ∈ Ico (1/2:ℝ) 1) (_hR : 0 < R) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n : ℕ := i.1
      let w := i.2
      let e := fixedEdge s t n w
      |e| ≤ R/n → ∀ H : ℝ, (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j w)+H) →
      √(n:ℝ)*|H| ≤ δ →
      let v := fun j ↦ FKMLJoint.trialProb (1+(1+H)/t-e) (gap 1 t (s.obs j w)-e) 1 t
      |(√(n:ℝ))⁻¹*(∑ j ∈ Finset.range n, FKMLJoint.component t 1 (1-v j)) -
        normalizedScore s (fun p ↦ FKMLJoint.component t 1 (1-p)) n w| ≤ ε := by
  obtain ⟨B,hB,hw⟩ := weights s ht
  obtain ⟨C,hC,hc⟩ := Fast.J_bounds
  let D := 8000*C*B
  have hD : 0 < D := by unfold D; positivity
  let δ := min (1/512) (ε/2/D)
  have hδ : 0 < δ := by unfold δ; positivity
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  have hr : Tendsto (fun n : ℕ ↦ R/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hw,hp,highProbability_atTop P (eventually_ge_atTop 1),
    highProbability_atTop P (hr.eventually (ge_mem_nhds hδ))] with i hb hu hn hr'
  intro n w e hE H hH hδ' v
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
  have hn₀ := zero_lt_one.trans_le hn'
  have hsn := one_le_sqrt.mpr hn'
  have hsn' := zero_lt_one.trans_le hsn
  have hsmall : √(n:ℝ)*|e| ≤ δ := by
    apply le_trans _ hr'
    rw [le_div_iff₀ hsn',mul_right_comm,mul_self_sqrt hn₀.le,mul_comm]
    exact (le_div_iff₀ hn₀).mp hE
  have hδ₁ : δ ≤ 1/512 := min_le_left _ _
  have hs : |H|+|e| ≤ 1/256 := by
    linarith only [hδ₁,hδ',hsmall,le_mul_of_one_le_left (abs_nonneg H) hsn,
      le_mul_of_one_le_left (abs_nonneg e) hsn]
  have hpow (x : ℝ) (hx : √(n:ℝ)*|x| ≤ δ) : |x| ≤ (n:ℝ)^(-(1:ℝ)/3) := by
    apply le_trans _ (rpow_le_rpow_of_exponent_le hn' (by norm_num : -(1/2:ℝ) ≤ -1/3))
    rw [rpow_neg hn₀.le,← sqrt_eq_rpow,← one_div,le_div_iff₀ hsn',mul_comm]
    linarith
  have hpoint (j : ℕ) (hj : j ∈ Finset.range n) :
      |FKMLJoint.component t 1 (1-v j) - FKMLJoint.component t 1 (1-s.obs j w)| ≤
      8000*C*(W (s.obs j w)*(1+(gap t 1 (1-s.obs j w))⁻¹)*(|H|+|e|)) := by
    apply (far_span_move ht (hu j) hs hn (hpow e hsmall) (hpow H hδ') _
      (hH j (Finset.mem_range.mp hj)) hC (fun x hx ↦
        (hc t ⟨by linarith [ht.1],ht.2.le⟩ x hx).1)).2
    have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
      change gap 1 t (inside (s.obs j w)) = _
      rw [inside,ite_eq_left (hu j)]
    have hl : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
      rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr (show 0 < n from hn).ne')]
      exact Finset.inf'_le _ hj
    apply (rpow_le_rpow_of_exponent_le hn' (by norm_num : (-2:ℝ) ≤ -(9:ℝ)/8)).trans
    unfold e fixedEdge margin
    linarith
  have h := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hpoint)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.sum_mul] at h
  have h' := h.trans (mul_le_mul_of_nonneg_left
    (mul_le_mul_of_nonneg_right hb.1 (by positivity)) (by positivity))
  rw [normalizedScore,smul_eq_mul,← mul_sub,abs_mul,abs_of_pos (inv_pos.mpr hsn'),
    inv_mul_le_iff₀ hsn']
  apply h'.trans
  have ha : D*(√(n:ℝ)*(|H|+|e|)) ≤ ε := by
    have hd : δ ≤ ε/2/D := min_le_right _ _
    linarith only [(le_div_iff₀ hD).mp hd,mul_le_mul_of_nonneg_left hδ' hD.le,
      mul_le_mul_of_nonneg_left hsmall hD.le]
  have hf := mul_le_mul_of_nonneg_left ha hsn'.le
  unfold D at hf
  rw [← mul_assoc,← mul_assoc,mul_right_comm (√(n:ℝ)),mul_self_sqrt hn₀.le] at hf
  linarith only [hf]

end Asymptotics.FKMLContact
