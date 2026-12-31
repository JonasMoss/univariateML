module

public import Asymptotics.Families.FKMLTransitionWindowGain
import all Asymptotics.Families.FKMLDoubleEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Logarithmic weights for asymmetric endpoint shifts, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLTransition

variable {t r : ℝ}

def envelope (t r p : ℝ) := L p * (1 + (gap t r p)⁻¹ + (gap r t (1-p))⁻¹)

theorem measurable_envelope (t r : ℝ) : Measurable (envelope t r) := by
  have hg := measurable_gap t r
  have hh := measurable_gap r t
  unfold envelope L
  fun_prop

private theorem weighted (ht : t ∈ Range) (hr : r ∈ Range) :
    Integrable (fun p ↦ L p * (gap t r p)⁻¹) unitLaw := by
  obtain ⟨δ,hδ,hs⟩ := exists_between (sub_pos.mpr ht.2)
  have hi : Integrable (fun x : ℝ ↦ x ^ (-δ-t)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  apply ((hi.const_mul (2*δ⁻¹)).add (FKMLDouble.integrable_L.const_mul 2)).mono'
  · have hg := measurable_gap t r
    apply Measurable.aestronglyMeasurable
    unfold L
    fun_prop
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
  have hp := hx.1
  have hg := power_le_gap (pos ht) (dom hr) ⟨hp.le,hx.2⟩
  have ha := rpow_pos_of_pos hp t
  have hb := ha.trans_le hg
  have hL := L_pos x
  simp only [Pi.add_apply,norm_eq_abs,abs_of_pos (by positivity : 0 < L x * (gap t r x)⁻¹)]
  rcases le_total (1/2:ℝ) x with h|h
  · apply le_add_of_nonneg_of_le (by positivity)
    rw [mul_comm 2 (L x)]
    apply mul_le_mul_of_nonneg_left _ hL.le
    rw [inv_le_comm₀ hb (by norm_num),← one_div]
    exact h.trans (gap_power_sandwich (show t ∈ ShapeRange from ⟨by linarith [ht.1],ht.2⟩)
      (show r ∈ ShapeRange from ⟨by linarith [hr.1],hr.2⟩) hx).1
  apply le_add_of_le_of_nonneg _ (by positivity)
  have hl := log_le_sub_one_of_pos (rpow_pos_of_pos hp (-δ))
  rw [log_rpow hp] at hl
  have hx' : 1 + |log x| ≤ δ⁻¹ * x ^ (-δ) := by
    rw [abs_of_nonpos (log_nonpos hp.le hx.2.le), ← div_eq_inv_mul, le_div_iff₀ hδ]
    linarith [ht.1]
  have hm : |log (1-x)| ≤ |log x| := by
    rw [abs_of_nonpos (log_nonpos (by linarith) (by linarith)),
      abs_of_nonpos (log_nonpos hp.le hx.2.le)]
    exact neg_le_neg (log_le_log hp (by linarith))
  rw [← div_eq_mul_inv,rpow_sub hp,← mul_div_assoc]
  apply div_le_div₀ (by positivity) _ ha hg
  unfold L
  linarith

theorem integrable_envelope (ht : t ∈ Range) (hr : r ∈ Range) :
    Integrable (envelope t r) unitLaw := by
  have h := FKMLDouble.reflected (weighted hr ht)
  simp only [L_flip] at h
  unfold envelope
  simp only [mul_add,mul_one]
  exact (FKMLDouble.integrable_L.add (weighted ht hr)).add h

theorem wide (ht : t ∈ Range) : t ∈ ShapeRange := ⟨by linarith [ht.1],ht.2⟩

private theorem side (ht : t ∈ Range) (hr : r ∈ Range) {p h : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) (hh : |h| ≤ gap t r p/2) :
    let y := gap t r p
    0 < y+h ∧ |log y| + |log (y+h)| ≤ 8+2*|log p| ∧ (y+h)⁻¹ ≤ 2*y⁻¹ := by
  let y := gap t r p
  have hy : p ≤ y := (gap_power_sandwich (wide ht) (wide hr) hp).1
  have h0 := hp.1.trans_le hy
  have h1 : y < 3 := by
    have hrt : t/r ≤ 2 := (div_le_iff₀ (pos hr)).mpr (by linarith [ht.2,hr.1])
    exact (gap_inside (pos ht) (pos hr) hp).2.trans_le (by linarith)
  change |h| ≤ y/2 at hh
  rw [abs_le] at hh
  have ha {x : ℝ} (hx : y/2 ≤ x) (hx' : x ≤ 5) : |log x| ≤ 4+|log p| := by
    have ht : p/2 ≤ x := by linarith
    have hu := log_le_log (half_pos hp.1) ht
    rw [log_div hp.1.ne' (by norm_num)] at hu
    rw [abs_le]
    constructor
    · linarith [log_le_sub_one_of_pos (by norm_num : (0:ℝ)<2),neg_le_abs (log p)]
    · linarith [log_le_sub_one_of_pos ((half_pos hp.1).trans_le ht),abs_nonneg (log p)]
  have hb : y/2 ≤ y+h := by linarith
  refine ⟨(half_pos h0).trans_le hb,?_,?_⟩
  · change |log y| + |log (y+h)| ≤ _
    linarith [ha (half_le_self h0.le) (by linarith),ha hb (by linarith)]
  exact (inv_anti₀ (half_pos h0) hb).trans_eq (by rw [inv_div,div_eq_mul_inv])

theorem envelope_bound (ht : t ∈ Range) (hr : r ∈ Range) {p h k : ℝ} (hp : p ∈ Ioo (0:ℝ) 1)
    (hh : |h| ≤ gap t r p/2) (hk : |k| ≤ gap r t (1-p)/2) :
    let y := gap t r p
    let z := gap r t (1-p)
    0 < y+h ∧ 0 < z+k ∧
    (1+|log y|+|log z|+|log (y+h)|+|log (z+k)|) *
      (1+y⁻¹+z⁻¹+(y+h)⁻¹+(z+k)⁻¹) ≤ 51*envelope t r p := by
  have hp' : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  obtain ⟨hl,ha,hb⟩ := side ht hr hp hh
  obtain ⟨hr',hd,he⟩ := side hr ht hp' hk
  have hy := (gap_inside (pos ht) (pos hr) hp).1
  have hz := (gap_inside (pos hr) (pos ht) hp').1
  refine ⟨hl,hr',?_⟩
  unfold envelope
  rw [show ∀ a b : ℝ, 51*(a*b) = 17*a*(3*b) by intro _ _; ring]
  apply mul_le_mul
  · unfold L; linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]
  · linarith
  · positivity
  exact mul_nonneg (by norm_num) (L_pos _).le

end Asymptotics.FKMLTransition
