module

public import Asymptotics.Families.FKMLContactFit
import all Asymptotics.Families.FKMLRegularInformation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Identification by interior quantile velocities at contact, issue #142

The opposite endpoint still isolates the scale and opposite shape.
One interior probability then isolates the remaining shape.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {a b x y z w t u : ℝ}

theorem velocity_detect (hb : b < 1)
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, x + y * quantile a b u + z * velocity a u -
      w * velocity b (1 - u) = 0) :
    x = 0 ∧ y = 0 ∧ z = 0 ∧ w = 0 := by
  have he (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) :
      (y + z * log u) * u ^ (a - 1) + (y + w * log (1 - u)) * (1 - u) ^ (b - 1) = 0 := by
    have hl := velocity_deriv ⟨hu.1, hu.2.le⟩ a
    have hr := (velocity_deriv ⟨sub_pos.mpr hu.2, (sub_lt_self _ hu.1).le⟩ b).comp u
      ((hasDerivAt_id' u).const_sub 1)
    have hd := ((((quantile_deriv (a := a) (b := b) hu).const_mul y).const_add x).add
      (hl.const_mul z)).sub (hr.const_mul w)
    have heq : (fun t ↦ x + y * quantile a b t + z * velocity a t -
        w * velocity b (1 - t)) =ᶠ[𝓝 u] fun _ ↦ (0 : ℝ) := by
      filter_upwards [isOpen_Ioo.mem_nhds hu] with t ht using h t ht
    have hz := hd.unique ((hasDerivAt_const u (0 : ℝ)).congr_of_eventuallyEq heq)
    linarith only [hz]
  obtain ⟨hw,hy⟩ : w = 0 ∧ y = 0 := by
    apply (isolate (a := b) (b := a) (y := y) (z := w) (w := z) hb ?_)
    intro u hu
    simpa only [sub_sub_cancel, add_comm] using he (1 - u)
      ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩
  have hz : z = 0 := by
    have hh := he (1/2) (by constructor <;> norm_num)
    have hl := log_neg (by norm_num : (0:ℝ)<1/2) (by norm_num)
    have hp : 0 < (1/2:ℝ)^(a-1) := by positivity
    simpa only [hy,hw,zero_mul,add_zero,zero_add,mul_eq_zero,hl.ne,hp.ne',or_false] using hh
  refine ⟨?_, hy, hz, hw⟩
  simpa [hy, hz, hw] using h (1 / 2) (by constructor <;> norm_num)

theorem physical_diff (t : ℝ) (hu : u ∈ Ioo (0:ℝ) 1) :
    DifferentiableAt ℝ (fun q ↦ physical q u) (trueParam 1 t) := by
  have h (p : ℝ) (hp : p ∈ Ioc (0:ℝ) 1) (b : ℝ) :
      DifferentiableAt ℝ (fun r ↦ tail r p) b := by
    simpa using (shape_deriv hp b).neg.differentiableAt
  unfold physical
  exact differentiableAt_fst.fst.add (differentiableAt_fst.snd.mul
    (((h _ ⟨sub_pos.mpr hu.2,(sub_lt_self _ hu.1).le⟩ _).comp _ differentiableAt_snd.snd).sub
      ((h _ ⟨hu.1,hu.2.le⟩ _).comp _ differentiableAt_snd.fst)))

theorem physical_direction (t : ℝ) (hu : u ∈ Ioo (0:ℝ) 1) (v : Chart) :
    fderiv ℝ (fun q ↦ physical q u) (trueParam 1 t) v =
      v.1.1 + v.1.2 * quantile 1 t u + v.2.1 * velocity 1 u - v.2.2 * velocity t (1-u) := by
  have hd₀ : HasFDerivAt (fun q ↦ physical q u) (fderiv ℝ (fun q ↦ physical q u) (trueParam 1 t)) (trueParam 1 t + (0:ℝ) • v) := by
    simpa using (physical_diff t hu).hasFDerivAt
  have hd := hd₀.comp_hasDerivAt 0
    (((hasDerivAt_id' (0:ℝ)).smul_const v).const_add (trueParam 1 t))
  simp only [one_smul] at hd
  have h₁ := (shape_deriv ⟨hu.1,hu.2.le⟩ (1+0*v.2.1)).comp 0
    (((hasDerivAt_id' (0:ℝ)).mul_const v.2.1).const_add 1)
  have h₂ := (shape_deriv ⟨sub_pos.mpr hu.2,(sub_lt_self _ hu.1).le⟩ (t+0*v.2.2)).comp 0
    (((hasDerivAt_id' (0:ℝ)).mul_const v.2.2).const_add t)
  have h₃ := (((hasDerivAt_id' (0:ℝ)).mul_const v.1.1).const_add 1).add
    ((((hasDerivAt_id' (0:ℝ)).mul_const v.1.2).const_add 1).mul (h₂.neg.sub h₁.neg))
  have hh : HasDerivAt (fun r : ℝ ↦ physical (trueParam 1 t + r • v) u)
      (v.1.1+(v.1.2*(tail t (1-u)-tail 1 u) +
        (-(velocity t (1-u)*v.2.2) - -(velocity 1 u*v.2.1)))) 0 := by
    convert h₃ using 1
    · ext r
      simp [physical,trueParam,sub_eq_add_neg]
    · simp
  have he := hd.unique hh
  rw [he,quantile]
  ring

theorem physical_detect (ht : t ∈ Ico (-1:ℝ) 1) {v : Chart}
    (h : ∀ u ∈ Ioo (0:ℝ) 1, fderiv ℝ (fun q ↦ physical q u) (trueParam 1 t) v = 0) :
    v = 0 := by
  obtain ⟨hm,hs,ha,hb⟩ := velocity_detect (a:=1) (x:=v.1.1) (y:=v.1.2)
    (z:=v.2.1) (w:=v.2.2) ht.2 fun u hu ↦ (physical_direction t hu v).symm.trans (h u hu)
  exact Prod.ext (Prod.ext hm hs) (Prod.ext ha hb)

end Asymptotics.FKMLContact
