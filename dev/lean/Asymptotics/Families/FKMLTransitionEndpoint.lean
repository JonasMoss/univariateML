module

public import Asymptotics.Families.FKMLTransitionBalance
import all Asymptotics.Families.FKMLMixedScalePeak
import all Asymptotics.Families.FKMLTransitionPair
import all Asymptotics.Families.FKMLFractionalCentered
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint score control with both endpoints free

Issue #142. At fixed shapes the opposite pole cancels from the endpoint
score. Its increment costs an integrable weight times the gap change.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed
namespace Asymptotics.FKMLTransition

variable {t r p u e : ℝ}

def endpoint (t r p : ℝ) := endpointScore t r p / (1+t/r)

private theorem expand_endpoint (ht : t ∈ Range) (hr : r ∈ Range)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    endpoint t r p = raw t r p + ((1-gap t r p/(1+t/r))*core t r p -
      ((1/t-1)+(1/r-1)+1)/(1+t/r)) := by
  have ht0 := pos ht
  have hr0 := pos hr
  have h1 : gap t r p * raw t r p = 1/t-1 := by
    unfold raw
    rw [mul_left_comm,mul_inv_cancel₀ (gap_inside ht0 hr0 hp).1.ne',mul_one]
  have h2 : gap r t (1-p) * raw r t (1-p) = 1/r-1 := by
    unfold raw
    rw [mul_left_comm,mul_inv_cancel₀ (gap_inside hr0 ht0 (rev hp)).1.ne',mul_one]
  rw [mirror ht hr] at h2
  unfold endpoint endpointScore core
  have hL : 0 < 1+t/r := by positivity
  field_simp
  linear_combination (norm := (field_simp; ring)) -(r*t)*h1 - (r*t)*h2

private theorem raw_change (t r p u : ℝ) :
    basePole t r u - basePole t r p = raw t r u - raw t r p := by
  simp only [basePole,poleTerm,raw,add_zero]; ring

private theorem cross (ht : t ∈ Range) (hr : r ∈ Range) (hp : p ∈ Ioo (0:ℝ) 1)
    (hu : u ∈ Ioo (0:ℝ) 1) :
    (1-gap t r u/(1+t/r))*(r/t) * |basePole r t (1-u)-basePole r t (1-p)| =
      r/t/(1+t/r) * |raw r t (1-p)| * |gap t r u-gap t r p| := by
  have ht0 := pos ht
  have hr0 := pos hr
  have h := (gap_inside hr0 ht0 (rev hu)).1
  have h' := (gap_inside hr0 ht0 (rev hp)).1
  rw [show (1-gap t r u/(1+t/r))*(r/t) = gap r t (1-u)/(1+t/r) by
    rw [mirror ht hr]; field_simp; ring]
  rw [raw_change,raw,raw,← mul_sub,inv_sub_inv h.ne' h'.ne',
    show gap r t (1-p)-gap r t (1-u) = r/t*(gap t r u-gap t r p) by
      rw [mirror ht hr,mirror ht hr]; ring]
  simp only [abs_mul,abs_div,abs_inv,abs_of_pos ht0,abs_of_pos hr0,abs_of_pos h,abs_of_pos h']
  field_simp

private theorem raw_integrable (ht : t ∈ Range) (hr : r ∈ Range) :
    Integrable (raw t r) unitLaw :=
  (inv_integrable ⟨pos ht,ht.2⟩ (dom hr)).const_mul _

private theorem variation (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ (∀ p, 0 ≤ W p) ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1,
        |endpoint t r u-endpoint t r p-(raw t r u-raw t r p)| ≤
        e * |raw t r u-raw t r p| + W p * |gap t r u-gap t r p| := by
  obtain ⟨C,hC,h⟩ := increment ht hr he
  have ht0 := pos ht
  have hr0 := pos hr
  let L := 1+t/r
  have hL : 0 < L := by unfold L; positivity
  let a := r/t/L
  have ha : 0 < a := by unfold a; positivity
  have hi := raw_integrable hr ht
  refine ⟨fun p ↦ C + e*a * |raw r t (1-p)| + |core t r p|/L, ?_, ?_, fun p ↦ by positivity, ?_⟩
  · have hg := measurable_gap r t
    have hc := core_meas t r
    unfold raw
    fun_prop
  · exact ((integrable_const C).add
      (((FKMLRegular.reflection.integrable_comp hi.aestronglyMeasurable).mpr hi).abs.const_mul
        (e*a))).add ((core_int ht hr).abs.div_const L)
  intro p hp u hu
  let b := 1-gap t r u/L
  have hb : 0 ≤ b := sub_nonneg.mpr ((div_le_one hL).mpr (gap_inside ht0 hr0 hu).2.le)
  have hb' : b ≤ 1 := sub_le_self _ (div_nonneg (gap_inside ht0 hr0 hu).1.le hL.le)
  have hf : endpoint t r u-endpoint t r p-(raw t r u-raw t r p) =
      b*(core t r u-core t r p) - (gap t r u-gap t r p)/L*core t r p := by
    rw [expand_endpoint ht hr hu,expand_endpoint ht hr hp]
    unfold b L
    ring
  have hc := h p hp u hu
  rw [raw_change t r,show rest t r u-rest t r p = core t r u-core t r p by
    simp only [core,rest,raw,basePole,poleTerm,add_zero]; ring] at hc
  rw [hf]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_mul,abs_div,abs_of_pos hL,abs_of_nonneg hb]
  apply (add_le_add (mul_le_mul_of_nonneg_left hc hb) le_rfl).trans
  have hx : b*(r/t) * |basePole r t (1-u)-basePole r t (1-p)| =
      a * |raw r t (1-p)| * |gap t r u-gap t r p| := cross ht hr hp hu
  linear_combination mul_le_mul_of_nonneg_right hb' (show 0 ≤ C * |gap t r u-gap t r p| +
    e * |raw t r u-raw t r p| by positivity) + e*hx

theorem endpoint_change (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) (he' : e ≤ 1/2) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1, ∀ ρ H δ : ℝ,
      0 < ρ → |ρ-1| ≤ e/4 → |ρ-1| ≤ δ → gap t r p + H = ρ * gap t r u →
      |gap t r u-gap t r p| ≤ δ →
      |endpoint t r u-(poleTerm t r p H+smoothTerm t r p)| ≤
        e * |change t r p H| + δ * W p := by
  obtain ⟨W,hm,hi,hw,h⟩ := variation ht hr (show 0 < e/4 by positivity)
  refine ⟨fun p ↦ W p+2 * |raw t r p|,?_,hi.add ((raw_integrable ht hr).abs.const_mul _),?_⟩
  · have hg := measurable_gap t r
    unfold raw
    fun_prop
  intro p hp u hu ρ H δ hρ hs hδ hd hg
  let X := change t r p H
  have hy : raw t r u = ρ * (raw t r p+X) := raw_fit hρ hd
  have hx : ρ*X + (ρ-1)*raw t r p = raw t r u-raw t r p := by rw [hy]; ring
  have hb := error_algebra (X := X) (Y := raw t r p) (W := W p)
    (D := endpoint t r u-endpoint t r p-(raw t r u-raw t r p)) he he' hρ hs hδ (by
      rw [hx,add_comm]
      exact (h p hp u hu).trans (add_le_add le_rfl (mul_le_mul_of_nonneg_left hg (hw _))))
  apply le_trans _ hb
  apply le_of_eq
  congr 1
  rw [hy]
  unfold smoothTerm X change endpoint
  ring

end Asymptotics.FKMLTransition
