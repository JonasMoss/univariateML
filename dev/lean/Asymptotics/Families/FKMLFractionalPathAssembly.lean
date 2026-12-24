module

public import Asymptotics.Families.FKMLFractionalPathDerivative
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From nuisance comparisons to a path estimate

On the active side the path follows the trial score with its pole removed.
Elsewhere the reciprocal increment is Lipschitz, so a constant path suffices.
An integrable envelope covers both sides under the same uniform observation.

## Deviations
The two fixed-distance score comparisons are inputs to this assembly.
-/

@[expose] public section
noncomputable section
open MeasureTheory Real Set Filter Topology
namespace Asymptotics.FKMLFractional.Path

variable {t r η β p y h C K D : ℝ} {q : Chart}

private def weight (t r p : ℝ) := (1+|log p|)/|gap t r p|

private theorem weight_measurable (t r : ℝ) : Measurable (weight t r) := by
  have hm := measurable_gap t r
  unfold weight
  fun_prop

private theorem weight_integrable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Integrable (weight t r) unitLaw := by
  obtain ⟨δ,hδ,hs⟩ := exists_between (sub_pos.mpr ht.2)
  have hi : Integrable (fun x : ℝ ↦ x ^ (-δ-t)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  refine (hi.const_mul (δ⁻¹)).mono' (weight_measurable t r).aestronglyMeasurable ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
  have hp := hx.1
  have hg := power_le_gap (t := t) (r := r) (p := x) (by linarith [ht.1])
    ⟨by linarith [hr.1],hr.2.le⟩ ⟨hp.le,hx.2⟩
  have ha := rpow_pos_of_pos hp t
  have hb := ha.trans_le hg
  have hl := log_le_sub_one_of_pos (rpow_pos_of_pos hp (-δ))
  rw [log_rpow hp] at hl
  have h : 1 + |log x| ≤ δ⁻¹ * x ^ (-δ) := by
    rw [abs_of_nonpos (log_nonpos hp.le hx.2.le), ← div_eq_inv_mul, le_div_iff₀ hδ]
    linarith [ht.1]
  unfold weight
  rw [Real.norm_eq_abs, abs_of_pos (by positivity), abs_of_pos hb,
    Real.rpow_sub hp, ← mul_div_assoc]
  exact div_le_div₀ (by positivity) h ha hg

private def envelope (t r p : ℝ) :=
  (1 + (weight t r p + weight r t (1-p))) + (1/t-1)/|gap t r p|

private theorem envelope_integrable (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) : Integrable (envelope t r) unitLaw := by
  have hm := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1-x) ⁻¹' Ioo (0 : ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1 - x ∧ 1 - x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
  rw [he] at hm
  have h₁ := weight_integrable ht hr
  have h₂ := weight_integrable hr ht
  have h₃ := (hm.integrable_comp h₂.aestronglyMeasurable).mpr h₂
  have hi : Integrable (fun x ↦ |gap t r x|⁻¹) unitLaw := by
    have hg := measurable_gap t r
    apply h₁.mono' (by fun_prop)
    filter_upwards with x
    rw [Real.norm_eq_abs,abs_of_nonneg (by positivity),← one_div]
    exact div_le_div_of_nonneg_right (le_add_of_nonneg_right (abs_nonneg _)) (abs_nonneg _)
  unfold envelope
  simp only [div_eq_mul_inv]
  exact ((integrable_const 1).add (h₁.add h₃)).add (hi.const_mul _)

def Near (t r η K : ℝ) :=
  ∀ {q : Chart} {p u : ℝ}, q.2.1 ∈ Ioo (1/2:ℝ) 1 → q.2.2 ∈ Ioo (1/2:ℝ) 1 →
    η ≤ 1/q.2.1-1 → spanUnits t r q ∈ Icc (1:ℝ) 4 → ‖q - truth t r‖ ≤ 1/64 →
    p ∈ Ioo (0:ℝ) 1 → u ∈ Ioo (0:ℝ) 1 →
    gap q.2.1 q.2.2 u = (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q →
    let β := 1/t-1
    let y := gap t r p
    let L := spanUnits t r q
    let R := pathR q.2.1 q.2.2 L β
    let B := K * ‖q-truth t r‖ * ((1+|log p|)/y + (1+|log (1-p)|)/gap r t (1-p))
    y ≤ 1/16 → |R y + β/y - endpointScore t r p/(1+t/r)| ≤ B

def Far (t r η K : ℝ) :=
  ∀ {q : Chart} {p u : ℝ}, q.2.1 ∈ Ioo (1/2:ℝ) 1 → q.2.2 ∈ Ioo (1/2:ℝ) 1 →
    η ≤ 1/q.2.1-1 → spanUnits t r q ∈ Icc (1:ℝ) 4 → ‖q - truth t r‖ ≤ 1/64 →
    p ∈ Ioo (0:ℝ) 1 → u ∈ Ioo (0:ℝ) 1 →
    gap q.2.1 q.2.2 u = (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q →
    let β := 1/t-1
    let y := gap t r p
    let L := spanUnits t r q
    let a := β / (L * (1/q.2.1 - 1))
    let B := K * ‖q-truth t r‖ * ((1+|log p|)/y + (1+|log (1-p)|)/gap r t (1-p))
    1/16 < y → |endpointScore q.2.1 q.2.2 u * a - endpointScore t r p/(1+t/r)| ≤ B

private theorem far_step (hy : 1 / 16 < y) (hβ : β ∈ Ioc (0 : ℝ) 1) (hh : |h| ≤ D)
    (hD : D ≤ 1 / 64) :
    |β/(y+h)-β/y| ≤ 512 * D := by
  have h₁ : 1/32 ≤ y+h := by linarith [(abs_le.mp hh).1]
  have h₂ : 0 < y+h := by linarith
  have h₃ : 0 < y := by linarith
  have h₄ : 1/512 ≤ (y+h)*y := by
    convert mul_le_mul h₁ hy.le (by norm_num) h₂.le using 1
    norm_num
  rw [div_sub_div _ _ h₂.ne' h₃.ne', show β*y-(y+h)*β = -(β*h) by ring,
    abs_div, abs_neg, abs_mul, abs_of_pos hβ.1, abs_of_pos (mul_pos h₂ h₃)]
  have h₅ := (mul_le_of_le_one_left (abs_nonneg h) hβ.2).trans hh
  rw [div_le_iff₀ (mul_pos h₂ h₃)]
  nlinarith [mul_le_mul_of_nonneg_left h₄ ((abs_nonneg h).trans hh)]

private theorem decompose (t r p h : ℝ) :
    poleTerm t r p h + smoothTerm t r p =
      endpointScore t r p / (1+t/r) + ((1/t-1)/(gap t r p+h) - (1/t-1)/gap t r p) := by
  unfold smoothTerm basePole poleTerm
  simp only [add_zero, div_eq_mul_inv]
  ring

/-- Keep the normalization explicit for integrating scores along a likelihood path. -/
def ScaledEstimate (t r : ℝ) (S : Set Chart) :=
  ∃ C η : ℝ, 0 < C ∧ η ∈ Ioo (0 : ℝ) 1 ∧ ∃ G : ℝ → ℝ,
    Measurable G ∧ Integrable G unitLaw ∧ (∀ x, 0 ≤ G x) ∧
    ∀ q ∈ S, ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      gap q.2.1 q.2.2 u =
        (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q →
      ScorePath t r C η ‖q - truth t r‖ (G p) p q.1.1 (endpointScore q.2.1 q.2.2 u *
        ((1 / t - 1) / (spanUnits t r q * (1 / q.2.1 - 1))))

theorem assembly_scaled {S : Set Chart} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hη : η ∈ Ioo (0 : ℝ) 1)
    (hS : ∀ q ∈ S, q.2.1 ∈ Ioo (1 / 2 : ℝ) 1 ∧ q.2.2 ∈ Ioo (1 / 2 : ℝ) 1 ∧
      η ≤ 1 / q.2.1 - 1 ∧ spanUnits t r q ∈ Icc (1 : ℝ) 4 ∧ ‖q - truth t r‖ ≤ 1 / 64)
    (hn : ∃ K > 0, Near t r η K)
    (hf : ∃ K > 0, Far t r η K) : ScaledEstimate t r S := by
  obtain ⟨N,hN,near⟩ := hn
  obtain ⟨F,hF,far⟩ := hf
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  let β := 1/t-1
  have hβ : β ∈ Ioc (0:ℝ) 1 := by
    unfold β
    exact ⟨sub_pos.mpr ((one_lt_div ht0).mpr ht.2),
      sub_le_iff_le_add.mpr ((div_le_iff₀ ht0).mpr (by linarith [ht.1]))⟩
  have hb0 := hβ.1
  have he0 := hη.1
  have he1 := sub_pos.mpr hη.2
  let C := max (max N (max F 512)) (24000/η/(β*(1-η)))
  have hN' : N ≤ C := (le_max_left _ _).trans (le_max_left _ _)
  have hF' : F ≤ C := (le_max_left _ _).trans ((le_max_right _ _).trans (le_max_left _ _))
  have h512 : 512 ≤ C := (le_max_right _ _).trans ((le_max_right _ _).trans (le_max_left _ _))
  have hC := hN.trans_le hN'
  have hC' : 24000/η ≤ C*β*(1-η) := by
    rw [mul_assoc, ← div_le_iff₀ (by positivity)]
    exact le_max_right _ _
  refine ⟨C,η,hC,hη,envelope t r,?_,envelope_integrable ht hr,?_,?_⟩
  · have hw := weight_measurable t r
    have hw' := weight_measurable r t
    have hg := measurable_gap t r
    unfold envelope
    fun_prop
  · intro x
    change 0 ≤ 1 + (weight t r x + weight r t (1-x)) + β/|gap t r x|
    unfold weight
    positivity
  intro q hq
  obtain ⟨ha,hb,haη,hL,hD⟩ := hS q hq
  let L := spanUnits t r q
  let a := β/(L*(1/q.2.1-1))
  let D := ‖q-truth t r‖
  have hD0 : 0 ≤ D := norm_nonneg _
  have hh : |q.1.1| ≤ D := by simp [D,truth,Prod.norm_def,Real.norm_eq_abs]
  intro p hp u hu he
  let y := gap t r p
  let B := (1+|log p|)/y + (1+|log (1-p)|)/gap r t (1-p)
  have hy : 0 < y := (gap_inside ht0 hr0 hp).1
  have hz := (gap_inside hr0 ht0 (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)).1
  have hB : 0 ≤ B := by unfold B; positivity
  have hG : envelope t r p - β/y = 1 + B := by
    unfold envelope weight
    rw [abs_of_pos hz, abs_of_pos (show 0 < gap t r p from hy), add_sub_cancel_right]
  rcases le_or_gt y (1/16) with h | h
  · let R := pathR q.2.1 q.2.2 L β
    have hu0 := (gap_inside (by linarith [ha.1] : 0 < q.2.1)
      (by linarith [hb.1] : 0 < q.2.2) hu).1
    rw [he] at hu0
    have hL0 : 0 < spanUnits t r q := zero_lt_one.trans_le hL.1
    have hu1 : 0 < y+q.1.1 := by
      have ha0 : 0 < q.2.1 := by linarith [ha.1]
      have hb1 : 0 < q.2.2 := by linarith [hb.1]
      exact (mul_pos_iff_of_pos_left (by positivity : 0 < 1+q.2.1/q.2.2)).mp
        ((div_pos_iff_of_pos_right hL0).mp hu0)
    have hi : uIcc (y+q.1.1) y ⊆ Ioc 0 (1/8) := by
      have h1 : y+q.1.1 ≤ 1/8 := by linarith [(le_abs_self _).trans hh]
      exact fun x hx ↦ ⟨(lt_min hu1 hy).trans_le hx.1,
        hx.2.trans (max_le h1 (by linarith))⟩
    refine ⟨R,fun v hv ↦ (pathR_bound ha hb hL hβ hη haη (hi hv)).1,
      fun v hv ↦ (pathR_bound ha hb hL hβ hη haη (hi hv)).2.trans
        (mul_le_mul_of_nonneg_right hC' (rpow_nonneg (hi hv).1.le _)),?_⟩
    have hR : R (y+q.1.1) = endpointScore q.2.1 q.2.2 u * a - β/(y+q.1.1) := by
      unfold R pathR y L
      rw [← he, show cdfGap q.2.1 q.2.2 (gap q.2.1 q.2.2 u) = u from
        gap_cdf_eq (by linarith [ha.1]) _ hu]
    rw [hR, hG, decompose]
    have hnear : |R y + β/y - endpointScore t r p/(1+t/r)| ≤ N*D*B :=
      near ha hb haη hL hD hp hu he h
    convert hnear.trans (mul_le_mul (mul_le_mul_of_nonneg_right hN' hD0)
      (le_add_of_nonneg_left zero_le_one) hB (mul_nonneg hC.le hD0)) using 2
    unfold y β
    ring
  · refine ⟨fun _ ↦ 0, fun _ _ ↦ differentiableAt_const _, ?_, ?_⟩
    · intro v hv
      rw [deriv_const]
      have hv0 : 0 < v := (lt_min (show 0 < y+q.1.1 by linarith [(abs_le.mp hh).1])
        hy).trans_le hv.1
      rw [abs_zero]
      positivity
    have hfar : |endpointScore q.2.1 q.2.2 u * a - endpointScore t r p/(1+t/r)| ≤ F*D*B :=
      far ha hb haη hL hD hp hu he h
    rw [hG, decompose, sub_self, sub_zero, ← sub_sub]
    refine (abs_sub _ _).trans ?_
    rw [mul_add, mul_one, add_comm (C*D)]
    exact add_le_add (hfar.trans (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right hF' hD0) hB)) ((far_step h hβ hh hD).trans
        (mul_le_mul_of_nonneg_right h512 hD0))

theorem assembly {S : Set Chart} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hη : η ∈ Ioo (0 : ℝ) 1)
    (hS : ∀ q ∈ S, q.2.1 ∈ Ioo (1 / 2 : ℝ) 1 ∧ q.2.2 ∈ Ioo (1 / 2 : ℝ) 1 ∧
      η ≤ 1 / q.2.1 - 1 ∧ spanUnits t r q ∈ Icc (1 : ℝ) 4 ∧ ‖q - truth t r‖ ≤ 1 / 64)
    (hn : ∃ K > 0, Near t r η K)
    (hf : ∃ K > 0, Far t r η K) : PathEstimate t r S := by
  obtain ⟨C, η', hC, hη', G, hm, hi, hg, he⟩ := assembly_scaled ht hr hη hS hn hf
  exact ⟨C, η', hC, hη', G, hm, hi, hg, fun q hq ↦
    ⟨(1 / t - 1) / (spanUnits t r q * (1 / q.2.1 - 1)), he q hq⟩⟩

end Asymptotics.FKMLFractional.Path
