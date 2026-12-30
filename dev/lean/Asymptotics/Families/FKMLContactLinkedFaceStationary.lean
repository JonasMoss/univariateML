module

public import Asymptotics.Families.FKMLContactLinkedFaceSum
import all Asymptotics.Families.FKMLContactGapSpanFloor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The linked FKML profile equation at the fitted minimum

At a slack maximum the shape equation and the available physical
equation imply the profile equation on the actual fitted interval.
The sample minimum keeps the contact edge above the artificial margin.

## Deviations
The probability assertions hold under either physical hold with
opposite shape fixed and a free contact shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {L : Bool} {n : ℕ} {w : Ω} {q : Chart}

omit [IsProbabilityMeasure P] in
theorem stationary (ht : t ∈ Ico (1/2:ℝ) 1)
    (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hq : q ∈ holds t (pairMask L)) (hmax : IsMaxOn (logTotal s t n w) (holds t (pairMask L)) q)
    (ha : q.2.1 ∈ Ioo (0:ℝ) 1) :
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioo (0:ℝ) 1 ∧ physical q (v j) = gap 1 t (s.obs j w)) ∧
      ∑ j ∈ Finset.range n, profiled L t q.2.1 (v j) = 0 := by
  have hb : q.2.2 = t := hq.2.2.2.2 rfl
  obtain ⟨v,hv,hs⟩ := free_stationary s ⟨by linarith [ht.1],ht.2⟩ hn hp hq hmax rfl ha
    (hb.trans_lt ht.2)
  have hh := Clearance.spatial_stationary s hq hmax (by cases L <;> simp [pairMask]) hv
  refine ⟨v,fun j hj ↦ ⟨(hv j hj).1,?_⟩,?_⟩
  · rw [(hv j hj).2]
    simp only [leftGaps,inside,ite_eq_left (hp j)]
  rw [hb] at hs hh
  cases L
  · have h₁ : ∑ j ∈ Finset.range n, scaleScore q.2.1 t (v j) = 0 := by
      rw [← neg_eq_zero,← Finset.sum_neg_distrib]
      apply Eq.trans _ hh
      refine Finset.sum_congr rfl fun i _ ↦ ?_
      simp [pairMask,Clearance.smooth,Clearance.pole,Clearance.multiplier,scaleScore,locationScore]
      ring
    simp only [profiled,Bool.false_eq_true,↓reduceIte,Finset.sum_add_distrib,← Finset.mul_sum,hs,h₁]
    ring
  have h₁ : ∑ j ∈ Finset.range n, locationScore q.2.1 t (v j) = 0 := by
    simpa [pairMask,Clearance.smooth,Clearance.pole,Clearance.multiplier,locationScore] using hh
  simp only [profiled,↓reduceIte,← Finset.sum_div,Finset.sum_sub_distrib,← Finset.mul_sum,hs,h₁]
  ring

omit [IsProbabilityMeasure P] in
theorem margin_floor (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∀ᶠ i in highProbability P, 2*margin i.1 ≤ sampleMin (leftGaps s 1 t) i.1 i.2 := by
  apply away (orientedRight s)
  intro a ha
  have hh : Tendsto (fun n : ℕ ↦ (n:ℝ)*(2*margin n)) atTop (𝓝 0) := by
    have h := ((tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/8)).comp
      (tendsto_natCast_atTop_atTop (R:=ℝ)) |>.const_mul 2)
    rw [mul_zero] at h
    apply h.congr'
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      have hn₀ : 0 < (n:ℝ) := by positivity
      rw [Function.comp_apply,margin,show -((1:ℝ)/8) = 1 + -(9:ℝ)/8 by ring,
        rpow_add hn₀,rpow_one]
      ring
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hp,highProbability_atTop P (hh.eventually (ge_mem_nhds ha)),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hp he hn hx
  rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne'),Finset.le_inf'_iff]
  intro j hj
  have hh := he.trans (hx j (Finset.mem_range.mp hj))
  simp only [orientedRight,sub_sub_cancel,inside,ite_eq_left (hp j)] at hh
  have hj' := le_of_mul_le_mul_left hh (Nat.cast_pos.mpr hn)
  simp only [leftGaps,inside,ite_eq_left (hp j)]
  apply hj'.trans
  simpa using power_le_gap one_pos (show t ∈ Icc (-1:ℝ) 1 from
    ⟨by linarith [ht.1],ht.2.le⟩) ⟨(hp j).1.le,(hp j).2⟩

end LinkedFace
end Asymptotics.FKMLContact
