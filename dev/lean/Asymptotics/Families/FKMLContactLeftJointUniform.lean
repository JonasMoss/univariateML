module

public import Asymptotics.Families.FKMLContactBothGradient
public import Asymptotics.Families.FKMLContactLeftBothGradient
public import Asymptotics.Families.FKMLContactFreeHessianSample
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform FKML curvature in every shape direction, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Threshold Asymptotics.Face Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact.Both

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t ε : ℝ}

private theorem joint_fixed {v : Pair} (hv : ‖v‖ ≤ 1) (ht : t ∈ Ico (1/2:ℝ) 1) (hε : 0 < ε) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      |fixedEdge s t n w| ≤ (n:ℝ)^(-(1:ℝ)/3) → ∀ H : ℝ, |H| ≤ (n:ℝ)^(-(1:ℝ)/3) →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j w)+H) →
      ∀ a b : ℝ, |a-1| ≤ d → |b-t| ≤ d → a ≤ 1 →
        ‖(n:ℝ)⁻¹ • jointDeriv s t n w H a b v + fisher t v‖ ≤ ε := by
  obtain ⟨δ₁,hδ₁,hs₁⟩ := hessian_sample_fst s ht hε hv
  obtain ⟨δ₂,hδ₂,hs₂⟩ := hessian_sample_snd s ht hε hv
  let δ := min δ₁ δ₂
  have hδ : 0 < δ := by unfold δ; positivity
  have ht₀ : 0 < t := by linarith [ht.1]
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  have hlim : Tendsto (fun n : ℕ ↦ (n:ℝ)^(-(1:ℝ)/3)) atTop (𝓝 0) := by
    rw [neg_div]
    exact (tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/3)).comp tendsto_natCast_atTop_atTop
  refine ⟨min δ (1/4),⟨by positivity,min_le_right _ _⟩,?_⟩
  filter_upwards [hs₁,hs₂,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hlim.eventually (ge_mem_nhds hδ))] with i hess₁ hess₂ hu hn hsmall
  intro n w he H hH hg a b ha hb ha'
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
  have htiny : 0 < (n:ℝ)^(-2:ℝ) := rpow_pos_of_pos (zero_lt_one.trans_le hn') _
  let e := fixedEdge s t n w
  have hd : ∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap 1 t (s.obs j w)-e ∧
      (n:ℝ)^(-2:ℝ) ≤ 1+(1+H)/t-e-(gap 1 t (s.obs j w)-e) := by
    intro j hj
    constructor
    · apply (rpow_le_rpow_of_exponent_le hn' (by norm_num : (-2:ℝ) ≤ -(9:ℝ)/8)).trans
      have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
        change gap 1 t (inside (s.obs j w)) = _
        rw [inside,ite_eq_left (hu j)]
      have hl : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
        rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr (show 0 < n from hn).ne')]
        exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
      rw [hh] at hl
      unfold e fixedEdge margin
      linarith
    · have hc := contact_gap_complement ht₀ (1-s.obs j w)
      rw [sub_sub_cancel] at hc
      have hgt := (mul_le_of_le_one_left htiny.le ht.2.le).trans (hg j hj)
      apply le_of_mul_le_mul_left _ ht₀
      have hcancel := mul_div_cancel₀ (1+H) ht₀.ne'
      linarith only [hcancel,hc,hgt]
  have h₁ := hess₁ a b e H (ha.trans ((min_le_left _ _).trans (min_le_left _ _)))
    (hb.trans ((min_le_left _ _).trans (min_le_left _ _)))
    ((he.trans hsmall).trans (min_le_left _ _)) ((hH.trans hsmall).trans (min_le_left _ _))
    ha' he hH hd
  have h₂ := hess₂ a b e H (ha.trans ((min_le_left _ _).trans (min_le_right _ _)))
    (hb.trans ((min_le_left _ _).trans (min_le_right _ _)))
    ((he.trans hsmall).trans (min_le_right _ _)) ((hH.trans hsmall).trans (min_le_right _ _))
    ha' he hH hd
  rw [← fst_integral (integrable_H ht hv),population_fisher ht hv,Prod.fst_neg,sub_neg_eq_add] at h₁
  rw [← snd_integral (integrable_H ht hv),population_fisher ht hv,Prod.snd_neg,sub_neg_eq_add] at h₂
  simp only [Prod.norm_def,max_le_iff,Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,
    jointDeriv,Prod.fst_sum,Prod.snd_sum,smul_eq_mul,norm_eq_abs]
  exact ⟨h₁,h₂⟩

omit [IsProbabilityMeasure P] in
theorem joint_basis (t : ℝ) (n : ℕ) (w : Ω) (Y a b : ℝ) (v : Pair) :
    jointDeriv s t n w Y a b v =
      v.1 • jointDeriv s t n w Y a b (1,0) + v.2 • jointDeriv s t n w Y a b (0,1) := by
  simp only [jointDeriv,Finset.smul_sum,← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro j _
  rw [FKMLJoint.H,FKMLJoint.H,FKMLJoint.H,← map_smul,← map_smul,← map_add]
  congr 1
  ext <;> simp [FKMLJoint.project]

theorem joint_uniform (ht : t ∈ Ico (1/2:ℝ) 1) (hε : 0 < ε) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      |fixedEdge s t n w| ≤ (n:ℝ)^(-(1:ℝ)/3) → ∀ H : ℝ, |H| ≤ (n:ℝ)^(-(1:ℝ)/3) →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j w)+H) →
      ∀ a b : ℝ, |a-1| ≤ d → |b-t| ≤ d → a ≤ 1 → ∀ v : Pair,
        ‖(n:ℝ)⁻¹ • jointDeriv s t n w H a b v + fisher t v‖ ≤ ε*‖v‖ := by
  obtain ⟨d₁,hd₁,hs₁⟩ := joint_fixed s (v:=(1,0)) (by simp [Prod.norm_def]) ht (half_pos hε)
  obtain ⟨d₂,hd₂,hs₂⟩ := joint_fixed s (v:=(0,1)) (by simp [Prod.norm_def]) ht (half_pos hε)
  refine ⟨min d₁ d₂,⟨lt_min hd₁.1 hd₂.1,(min_le_left _ _).trans hd₁.2⟩,?_⟩
  filter_upwards [hs₁,hs₂] with i h₁ h₂
  intro n w he H hh hg a b ha hb ha' v
  rw [joint_basis,smul_add,smul_comm (n:ℝ)⁻¹ v.1,smul_comm (n:ℝ)⁻¹ v.2]
  exact hessian_pair (h₁ he H hh hg a b (le_min_iff.mp ha).1 (le_min_iff.mp hb).1 ha')
    (h₂ he H hh hg a b (le_min_iff.mp ha).2 (le_min_iff.mp hb).2 ha') v

end Asymptotics.FKMLContact.Both
