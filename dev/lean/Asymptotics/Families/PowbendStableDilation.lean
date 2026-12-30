module

public import Asymptotics.Families.PowbendStableDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Affine stability of the limiting rank law

For a general positive dilation, the power-bend Lévy exponent scales
with the tail index s−1. Exponential compensation adds a deterministic
shift at and below two. This gives affine stability directly for sums
of independent copies with arbitrary positive coefficients.

## Deviations

The location shift uses the same compensation integral as the rank
comparison. The law has no additional scale normalization.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s a b c : ℝ} {Q : Measure ℝ} [IsProbabilityMeasure Q]

def delta (s a : ℝ) := if 2 < s then 0 else a * drift s a
def adjust (s a x : ℝ) := if 2 < s then 0 else a * density s (difference s a) x

theorem adjustment (hs : 1 < s) (hu : s < 3) (ha : 0 < a) :
    IntegrableOn (adjust s a) (Ioi 0) ∧
    (∫ x in Ioi 0, adjust s a x) / Z (s, 0) = delta s a := by
  unfold adjust delta
  by_cases h : 2 < s
  · simp [h]
  have hw : Window s a a a := ⟨ha.le,le_rfl,le_rfl,Or.inr ha⟩
  have hi := (diff_test hs hu hw).integrable.const_mul a
  simp only [h,ite_false]
  exact ⟨hi,by rw [integral_const_mul,drift,mul_div_assoc]⟩

theorem scaled_kernel (s t : ℝ) (ha : 0 < a) {x : ℝ} (hx : 0 < x) :
    density s (comp s (a * t)) x + (↑(adjust s a x) : ℂ) * t * Complex.I =
      (a ^ s) • density s (comp s t) (a * x) := by
  rw [density,density,smul_smul,mul_rpow ha.le hx.le,
    ← mul_assoc,← rpow_add ha,add_neg_cancel,rpow_zero,one_mul]
  have he : phase (a*t) x = phase t (a*x) := by
    unfold phase
    rw [show a * t * x = t * (a * x) by ring]
  rw [comp,comp,he]
  by_cases h : 2 < s
  · simp only [adjust,h,ite_true,centre,Complex.real_smul]
    push_cast
    ring
  simp only [adjust,h,ite_false,centre,density,difference,tilt,smul_eq_mul,Complex.real_smul]
  push_cast
  ring

theorem dilation (hs : 1 < s) (hu : s < 3) (ha : 0 < a) (t : ℝ) :
    exponent s (a * t) + (delta s a : ℂ) * t * Complex.I =
      (↑(a ^ (s - 1)) : ℂ) * exponent s t := by
  obtain ⟨hi,he⟩ := adjustment hs hu ha
  have h : (∫ x in Ioi 0, density s (comp s (a * t)) x +
      (↑(adjust s a x) : ℂ) * t * Complex.I) =
      ∫ x in Ioi 0, (a ^ s) • density s (comp s t) (a * x) :=
    setIntegral_congr_fun measurableSet_Ioi (fun _ hx ↦ scaled_kernel s t ha hx)
  have hi' : Integrable (fun x ↦ (adjust s a x : ℂ))
      (volume.restrict (Ioi (0 : ℝ))) := Integrable.ofReal hi
  have hg := (hi'.mul_const (t : ℂ)).mul_const Complex.I
  rw [integral_add (comp_test hs hu (le_refl |a*t|)).integrable hg,
    integral_mul_const,integral_mul_const,
    integral_complex_ofReal,integral_smul,integral_comp_mul_left_Ioi _ _ ha,mul_zero,
    smul_smul,Complex.real_smul] at h
  rw [exponent,← he,exponent,rpow_sub ha,rpow_one,div_eq_mul_inv (a^s)]
  push_cast at h ⊢
  linear_combination h / (↑(Z (s,0)) : ℂ)

theorem affine_stable (hs : 1 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) (ha : 0 < a) (hb : 0 < b)
    (hc : 0 < c) (he : a ^ (s - 1) + b ^ (s - 1) = c ^ (s - 1)) :
    (Q.prod Q).map (fun p ↦ a * p.1 + b * p.2) =
      Q.map (fun x ↦ c * x + (delta s c - delta s a - delta s b)) := by
  have hm : Measurable (fun x : ℝ ↦ a*x) := by fun_prop
  have hm' : Measurable (fun x : ℝ ↦ b*x) := by fun_prop
  have hind : IndepFun (fun p : ℝ × ℝ ↦ a * p.1) (fun p ↦ b * p.2) (Q.prod Q) :=
    indepFun_prod hm hm'
  apply Measure.ext_of_charFun
  rw [hind.charFun_map_fun_add_eq_mul (by fun_prop) (by fun_prop)]
  have hel : (Q.prod Q).map (fun p ↦ a * p.1) = Q.map (a * ·) := by
    exact (Measure.map_map hm measurable_fst).symm.trans
      (congrArg (Measure.map (a * ·)) measurePreserving_fst.map_eq)
  have her : (Q.prod Q).map (fun p ↦ b * p.2) = Q.map (b * ·) := by
    exact (Measure.map_map hm' measurable_snd).symm.trans
      (congrArg (Measure.map (b * ·)) measurePreserving_snd.map_eq)
  rw [hel,her]
  let d := delta s c - delta s a - delta s b
  have ht : Q.map (fun x ↦ c * x + d) = (Q.map (c * ·)).map (· + d) :=
    (Measure.map_map (show Measurable (· + d) by fun_prop)
      (show Measurable (c * ·) by fun_prop)).symm
  rw [ht]
  funext t
  rw [Pi.mul_apply,charFun_map_add_const,charFun_map_mul,charFun_map_mul,charFun_map_mul,hQ,
    characteristic,characteristic,characteristic,← Complex.exp_add,← Complex.exp_add,
    Real.inner_apply]
  congr 1
  unfold d
  push_cast
  have he' := congrArg Complex.ofReal he
  push_cast at he'
  linear_combination dilation hs hu ha t + dilation hs hu hb t - dilation hs hu hc t +
    exponent s t * he'

end
end Asymptotics.Powbend.Stable
end
