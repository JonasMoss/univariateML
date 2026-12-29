module

public import Asymptotics.Families.FKMLContactBothGradient
import all Asymptotics.Families.FKMLContactLeftSpanDeriv
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML shape paths with both endpoints fixed, issue #142

With all four parameters free the endpoints and both shapes can serve
as coordinates. Holding the endpoints fixed determines the scale, so
directional derivatives use the two fixed-endpoint shape scores.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def fullMask : FKMLMixed.Free := ⟨true,true,true,true⟩

def fullScale (t e H a b : ℝ) := (1+(1+H)/t-e)/(1/a+1/b)

variable {t e H a b x : ℝ}

theorem fullScale_pos (hl : 0 < 1+(1+H)/t-e) (ha : 0 < a) (hb : 0 < b) :
    0 < fullScale t e H a b := by unfold fullScale; positivity

theorem full_farShape (ht : 0 < t) (hl : 0 < 1+(1+H)/t-e) (ha : 0 < a) (hb : 0 < b) :
    farShape t e H a (fullScale t e H a b) = b := by
  have hs := fullScale_pos hl ha hb
  have hid : fullScale t e H a b*(1/a+1/b) = 1+(1+H)/t-e :=
    div_mul_cancel₀ _ (by positivity)
  have he : 1+H-t*(e+fullScale t e H a b/a-1) = t*fullScale t e H a b/b := by
    rw [mul_add,← mul_div_assoc,← mul_div_assoc,mul_one] at hid
    field_simp at hid ⊢
    linarith
  rw [farShape,he,div_div_eq_mul_div,mul_div_cancel_left₀ _ (mul_pos ht hs).ne']

theorem fullScale_recovers (ht : 0 < t) {q : Chart} (ha : 0 < q.2.1) (hb : 0 < q.2.2) :
    fullScale t (edge q) (bothShift t q) q.2.1 q.2.2 = q.1.2 := by
  rw [fullScale,div_eq_iff (by positivity)]
  unfold edge bothShift
  field_simp
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {n : ℕ} {w : Ω}

def fullTotal (t : ℝ) (n : ℕ) (w : Ω) (H a b : ℝ) :=
  bothTotal s t n w a (fullScale t (fixedEdge s t n w) H a b) H

theorem full_span_pos (ht : 0 < t) (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hH : openAt s t n w H) : 0 < 1+(1+H)/t-fixedEdge s t n w := by
  have hd := (span_data s ht hn hp hH (Finset.mem_range.mpr hn)).2
  exact hd.1.trans hd.2

theorem full_total_deriv (ht : 0 < t) (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hH : openAt s t n w H) (ha : 0 < a) (hb : 0 < b) (v : ℝ × ℝ) :
    HasDerivAt (fun y ↦ fullTotal s t n w H (a+y*v.1) (b+y*v.2))
      (FKMLJoint.project v (jointSum s t n w H a b)) 0 := by
  have hl := full_span_pos s ht hn hp hH
  unfold fullTotal bothTotal realTotal jointSum
  simp only [FKMLJoint.project,Prod.fst_sum,Prod.snd_sum,Finset.mul_sum,← Finset.sum_add_distrib]
  apply HasDerivAt.fun_sum
  intro j hj
  obtain ⟨hh,hd⟩ := span_data s ht hn hp hH hj
  obtain ⟨hu,hg⟩ := FKMLJoint.trial_eq ha hb hl hd
  rw [hh]
  apply (FKMLJoint.log_deriv ha hb hl hd hu hg v).congr_of_eventuallyEq
  have hpos (a c : ℝ) (ha : 0 < a) : ∀ᶠ y : ℝ in 𝓝 0, 0 < a+y*c :=
    (show ContinuousAt (fun y : ℝ ↦ a+y*c) 0 by fun_prop).eventually
      (lt_mem_nhds (by simpa using ha))
  filter_upwards [hpos _ v.1 ha,hpos _ v.2 hb] with y ha' hb'
  have hfar := full_farShape ht hl ha' hb'
  rw [both_log ht ha' (fullScale_pos hl ha' hb') (hfar.symm ▸ hb') hd,hfar]

theorem full_curve_deriv (ht : 0 < t) (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hH : openAt s t n w H) (v : ℝ × ℝ) (x : ℝ) (ha : 0 < a+x*v.1) (hb : 0 < b+x*v.2) :
    HasDerivAt (fun y ↦ fullTotal s t n w H (a+y*v.1) (b+y*v.2))
      (FKMLJoint.project v (jointSum s t n w H (a+x*v.1) (b+x*v.2))) x := by
  have h := full_total_deriv s ht hn hp hH ha hb v
  rw [← sub_self x] at h
  convert h.comp_sub_const x x using 1
  funext y
  congr 1 <;> ring

end Asymptotics.FKMLContact
