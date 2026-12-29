module

public import Asymptotics.Families.FKMLContactLeftSpanMove
public import Asymptotics.Families.FKMLContactProfileSum
import all Asymptotics.Families.FKMLContactProfileSum
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML shape score after moving the support, issue #142

The contact edge contributes at most order n^(1/3) before normalization.
The remaining change is uniformly small in a square-root neighborhood.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {t R ε D : ℝ}

private theorem span_margin (hR : 0 < R) (he : 0 < ε) (hD : 0 < D) :
    ∀ᶠ n : ℕ in atTop, ∀ e : ℝ, |e| ≤ R/n →
      D*((n:ℝ)*|e|+(n:ℝ)^((4:ℝ)/3)*|e|) ≤ ε*√(n:ℝ) := by
  have hh : Tendsto (fun n : ℕ ↦ (n:ℝ)^((1:ℝ)/3)/√(n:ℝ)) atTop (𝓝 0) := by
    apply ((tendsto_rpow_neg_atTop (by norm_num : (0:ℝ) < 1/2-1/3)).comp
      tendsto_natCast_atTop_atTop).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    rw [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn),sqrt_eq_rpow]
  have h := hh.const_mul (2*D*R)
  rw [mul_zero] at h
  filter_upwards [h.eventually (ge_mem_nhds he),eventually_ge_atTop 1] with n hx hn e hb
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast hn
  have hn0 := zero_lt_one.trans_le hn'
  rw [← mul_div_assoc,div_le_iff₀ (sqrt_pos.mpr hn0)] at hx
  have h₁ := one_le_rpow hn' (by norm_num : (0:ℝ) ≤ 1/3)
  have h₂ : (n:ℝ)*|e| ≤ R := by rw [mul_comm]; exact (le_div_iff₀ hn0).mp hb
  apply le_trans _ hx
  rw [show (4:ℝ)/3 = 1/3+1 by norm_num,rpow_add_one hn0.ne']
  linarith only [mul_le_mul_of_nonneg_left h₂ hD.le,
    mul_le_mul_of_nonneg_left h₁ (mul_pos hD hR).le,
    mul_le_mul_of_nonneg_left h₂ (mul_pos hD (rpow_pos_of_pos hn0 ((1:ℝ)/3))).le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem left_span_sum (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n : ℕ := i.1
      let w := i.2
      let e := fixedEdge s t n w
      |e| ≤ R/n → ∀ H : ℝ, openAt s t n w H → √(n:ℝ)*|H| ≤ δ →
      let v := fun j ↦ FKMLJoint.trialProb (1+(1+H)/t-e) (gap 1 t (s.obs j w)-e) 1 t
      |(√(n:ℝ))⁻¹*(∑ j ∈ Finset.range n, J t (v j)) - normalizedScore s (J t) n w| ≤ ε := by
  obtain ⟨B,hB,hw⟩ := weights s ht
  let C := 10^9*(200*(1+R))^2
  have hC : 0 < C := by unfold C; positivity
  have hD := mul_pos hC hB
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  have hr : Tendsto (fun n : ℕ ↦ R/(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  refine ⟨min (1/512) (ε/2/(C*B)),by positivity,?_⟩
  filter_upwards [hw,hp,highProbability_atTop P (eventually_ge_atTop 1),
    highProbability_atTop P (hr.eventually_lt_const (by norm_num : (0:ℝ) < 1/512)),
    highProbability_atTop P (span_margin hR (half_pos he) hD)] with i hb hu hn hr' hm
  intro n w e hE H hH hδ v
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
  have hsn := one_le_sqrt.mpr hn'
  have hs : |H|+|e| ≤ 1/256 := by
    change R/(n:ℝ) < 1/512 at hr'
    linarith only [hr',hE,(le_min_iff.mp hδ).1,le_mul_of_one_le_left (abs_nonneg H) hsn]
  have hpoint (j : ℕ) (hj : j ∈ Finset.range n) :
      |J t (v j)-J t (s.obs j w)| ≤ C*(W (s.obs j w)*(1+(gap t 1 (1-s.obs j w))⁻¹)*
        (|H|+|e|)+W (s.obs j w)/s.obs j w*|e|) := by
    apply (left_span_move ht (hu j) hs hn hR hE _ (hH j (Finset.mem_range.mp hj))).2
    have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
      change gap 1 t (inside (s.obs j w)) = _
      rw [inside,ite_eq_left (hu j)]
    have hl : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
      rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr (show 0 < n from hn).ne')]
      exact Finset.inf'_le _ hj
    unfold e fixedEdge
    linarith
  have h := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hpoint)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_add_distrib,
    ← Finset.sum_mul,← Finset.sum_mul] at h
  have h' := h.trans (mul_le_mul_of_nonneg_left (add_le_add
    (mul_le_mul_of_nonneg_right hb.1 (by positivity))
    (mul_le_mul_of_nonneg_right hb.2 (abs_nonneg _))) hC.le)
  have hsn' := zero_lt_one.trans_le hsn
  rw [normalizedScore,smul_eq_mul,← mul_sub,abs_mul,abs_of_pos (inv_pos.mpr hsn'),
    inv_mul_le_iff₀ hsn']
  apply h'.trans
  have h₁ := mul_le_mul_of_nonneg_left ((le_div_iff₀ hD).mp (le_min_iff.mp hδ).2) hsn'.le
  rw [← mul_assoc,← mul_assoc (√(n:ℝ)) (√(n:ℝ)),mul_self_sqrt (Nat.cast_nonneg n)] at h₁
  have h₂ := hm e hE
  change C*B*((n:ℝ)*|e|+(n:ℝ)^((4:ℝ)/3)*|e|) ≤ ε/2*√(n:ℝ) at h₂
  linarith only [h₁,h₂]

end Asymptotics.FKMLContact
