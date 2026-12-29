module

public import Asymptotics.Families.FKMLContactLeftSpanDeriv
public import Asymptotics.Families.FKMLContactFreeSpanJoint
public import Asymptotics.Families.FKMLContactFreeHessianSample
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform FKML shape curvature at fixed endpoints, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Threshold Asymptotics.Face Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t ε : ℝ}

theorem span_curvature (ht : t ∈ Ico (1/2:ℝ) 1) (hε : 0 < ε) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      |fixedEdge s t n w| ≤ (n:ℝ)^(-(1:ℝ)/3) → ∀ H : ℝ, |H| ≤ (n:ℝ)^(-(1:ℝ)/3) →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j w)+H) →
      ∀ b ∈ Ioo (1-d) 1, ∃ D, HasDerivAt (spanGradient s t n w H) D b ∧
        |D/(√(n:ℝ))^2+spanInfo t| ≤ ε := by
  obtain ⟨δ,hδ,hs⟩ := hessian_sample s ht hε
  have ht₀ : 0 < t := by linarith [ht.1]
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  have hlim : Tendsto (fun n : ℕ ↦ (n:ℝ)^(-(1:ℝ)/3)) atTop (𝓝 0) := by
    rw [neg_div]
    exact (tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/3)).comp tendsto_natCast_atTop_atTop
  refine ⟨min δ (1/4),⟨by positivity,min_le_right _ _⟩,?_⟩
  filter_upwards [hs,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hlim.eventually (ge_mem_nhds hδ))] with i hess hu hn hsmall
  intro n w he H hH hg b hb
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
  have htiny : 0 < (n:ℝ)^(-2:ℝ) := rpow_pos_of_pos (zero_lt_one.trans_le hn') _
  have hopen : openAt s t n w H := fun j hj ↦ htiny.trans_le (hg j hj)
  have hb' : b ∈ Ioo (1/2:ℝ) 1 :=
    ⟨by linarith [hb.1,min_le_right δ (1/4)],hb.2⟩
  refine ⟨_,span_gradient_deriv s ht hn hu hopen hb',?_⟩
  rw [sq_sqrt (Nat.cast_nonneg n),div_eq_inv_mul]
  have hδb : |b-1| ≤ δ := by
    rw [abs_of_neg (sub_neg.mpr hb.2)]
    linarith [hb.1,min_le_left δ (1/4)]
  apply hess b t _ H hδb (by simpa using hδ.le) (he.trans hsmall) (hH.trans hsmall) hb.2.le he hH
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
    unfold fixedEdge margin
    linarith
  · have hc := contact_gap_complement ht₀ (1-s.obs j w)
    rw [sub_sub_cancel] at hc
    have hgt := (mul_le_of_le_one_left htiny.le ht.2.le).trans (hg j hj)
    apply le_of_mul_le_mul_left _ ht₀
    have hcancel := mul_div_cancel₀ (1+H) ht₀.ne'
    linarith only [hcancel,hc,hgt]

end Asymptotics.FKMLContact
