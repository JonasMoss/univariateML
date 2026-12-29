module

public import Asymptotics.Families.FKMLContactProfileError
public import Asymptotics.Families.FKMLContactGapDrift
public import Asymptotics.Families.FKMLContactFreeEnvelope
public import Asymptotics.Families.FKMLContactLeftNoiseLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Summing the contact profile error uniformly in the shift -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t R k : ℝ} {L : Bool}

private theorem weights (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      (∑ j ∈ Finset.range i.1, W (s.obs j i.2)*(1+(gap t 1 (1-s.obs j i.2))⁻¹)) ≤ B*i.1 ∧
      (∑ j ∈ Finset.range i.1, W (s.obs j i.2)/(s.obs j i.2)) ≤ B*(i.1:ℝ)^((4:ℝ)/3) := by
  obtain ⟨B,hB,h⟩ := envelope_sum s ht
  refine ⟨B,hB,highProbability_of_ae_imp (Eventually.of_forall fun _ ↦ trivial) ?_ ?_⟩
  · intro n
    have hm (j) := (s.law j).aemeasurable
    simp only [ofPred_and,opposite_contact_gap]
    unfold W
    apply NullMeasurableSet.inter <;> apply nullMeasurableSet_le <;> fun_prop
  exact h.mono fun _ hw ↦ hw.mono fun _ hn _ ↦ hn

def openAt (t : ℝ) (n : ℕ) (w : Ω) (H : ℝ) :=
  ∀ j < n, 0 < gap t 1 (1-s.obs j w)+H

omit [IsProbabilityMeasure P] in
theorem feasible_iff {n : ℕ} {w : Ω} {H : ℝ} (ht : 0 < t)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) :
    feasible s L t n w H ↔ -1 < H ∧ allowed L t (fixedEdge s t n w) H ∧ openAt s t n w H := by
  unfold feasible openAt
  refine and_congr_right fun _ ↦ and_congr_right fun _ ↦ forall_congr' fun j ↦
    forall_congr' fun _ ↦ ?_
  have he : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
    change gap 1 t (inside (s.obs j w)) = _
    rw [inside,ite_eq_left (hp j)]
  rw [he]
  have hh := contact_gap_complement ht (1-s.obs j w)
  rw [sub_sub_cancel] at hh
  constructor <;> intro h <;> linarith

theorem profile_sum (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) (hR : 0 < R) :
    ∃ D > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      |e| ≤ R/n → ∀ H : ℝ, feasible s L t n w H →
      |H|+|e| ≤ 1/256 → |H|+|e| ≤ k/100 →
      ∃ σ ∈ Icc (1/2:ℝ) 2, ∃ U : ℝ, HasDerivAt (profileTotal s L t n w) (U/σ) H ∧
        |U - rawPole s t n w H - ∑ j ∈ Finset.range n, smoothPart L t (s.obs j w)| ≤
          D*((n:ℝ)*(|H|+|e|)+(n:ℝ)^((4:ℝ)/3)*|e|) +
          k*(∑ j ∈ Finset.range n, |poleTerm t 1 (1-s.obs j w) H-basePole t 1 (1-s.obs j w)|) := by
  obtain ⟨B,hB,hw⟩ := weights s ht
  obtain ⟨C,hC,hc⟩ := profile_error ht hk hR
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  refine ⟨C*B,by positivity,?_⟩
  filter_upwards [hw,hp,highProbability_atTop P (eventually_gt_atTop 0)] with i hb hu hn
  intro n w e he H hf hs hk'
  let y := path L t e H
  obtain ⟨_,v,hv,hderiv⟩ := path_sample s ⟨by linarith [ht.1],ht.2⟩ hn hf
  refine ⟨y.1.2,(profile_geometry ht hf.2.1 le_rfl hs).1,_,hderiv,?_⟩
  have h (j : ℕ) (hj : j ∈ Finset.range n) :
      physical y (v j) = gap 1 t (s.obs j w) ∧ margin n ≤ gap 1 t (s.obs j w)-e := by
    have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
      change gap 1 t (inside (s.obs j w)) = _
      rw [inside,ite_eq_left (hu j)]
    rw [← hh]
    refine ⟨(hv j (Finset.mem_range.mp hj)).2,?_⟩
    have hm : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
      rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
      exact Finset.inf'_le _ hj
    unfold e fixedEdge
    linarith
  have hh := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun j hj ↦
    hc hf.2.1 le_rfl hs hk' (hu j) (hv j (Finset.mem_range.mp hj)).1
      (h j hj).1 hn he (h j hj).2)
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,
    ← Finset.mul_sum,Finset.sum_add_distrib,← Finset.sum_mul,← Finset.sum_mul] at hh
  apply hh.trans
  rw [mul_assoc,mul_add B,← mul_assoc B,← mul_assoc B]
  exact add_le_add_left (mul_le_mul_of_nonneg_left (add_le_add
    (mul_le_mul_of_nonneg_right hb.1 (by positivity))
    (mul_le_mul_of_nonneg_right hb.2 (abs_nonneg _))) hC.le) _

end Asymptotics.FKMLContact
