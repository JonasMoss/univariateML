module

public import Asymptotics.Face.PolynomialJet
public import Asymptotics.Families.Twopiece3NormalStandardLip

import all Asymptotics.Special.Binet
import all Asymptotics.Face.StudentTUnconditional

set_option linter.style.header false

/-! # Scalar curvature bounds for the Student log kernel

Control the removable singularities in the normal limit, including
the Binet remainder and the quotient log(1+x)/x.

## Deviations

Only nonnegative reciprocal degrees of freedom are used.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.StudentKernelCurvature
noncomputable section

open Face.Lines Binet

theorem compact_regular {S : Set ℝ} (hs : IsCompact S) {f : ℝ → ℝ}
    (h : ∀ x ∈ S, DifferentiableAt ℝ f x ∧ DifferentiableAt ℝ (deriv f) x ∧
      ContinuousAt (deriv (deriv f)) x) : Regular S f := by
  have hc : ContinuousOn (deriv f) S := fun x hx ↦ (h x hx).2.1.continuousAt.continuousWithinAt
  have hd : ContinuousOn (deriv (deriv f)) S := fun x hx ↦ (h x hx).2.2.continuousWithinAt
  obtain ⟨M, hM⟩ := (hs.image_of_continuousOn hc).isBounded.exists_norm_le
  obtain ⟨N, hN⟩ := (hs.image_of_continuousOn hd).isBounded.exists_norm_le
  refine ⟨|M| + |N|, by positivity, fun x hx ↦ ⟨(h x hx).1, (h x hx).2.1, ?_, ?_⟩⟩
  · rw [← Real.norm_eq_abs]
    exact (hM _ ⟨x, hx, rfl⟩).trans ((le_abs_self _).trans (le_add_of_nonneg_right (abs_nonneg _)))
  rw [← Real.norm_eq_abs]
  exact (hN _ ⟨x, hx, rfl⟩).trans ((le_abs_self _).trans (le_add_of_nonneg_left (abs_nonneg _)))

theorem seam_regular : Regular (Icc 0 2) seam := by
  have hc : Continuous (deriv (deriv kernel)) :=
    continuous_iff_continuousAt.mpr fun x ↦ (kernel_analytic x).deriv.deriv.continuousAt
  obtain ⟨M, _, hM⟩ := kernel_second_bounded
  have ht : Continuous (fun a : ℝ ↦ ∫ u in Ioi (0 : ℝ),
      exp (-u) * u ^ 2 * deriv (deriv kernel) (a * u)) := by
    refine continuous_of_dominated (fun a ↦ (weighted_integrable hc hM 2 a).aestronglyMeasurable)
      (fun a ↦ ?_) ((exp_power_integrable 2).mul_const M) (ae_of_all _ fun u ↦ ?_)
    · filter_upwards [] with u
      rw [norm_mul, Real.norm_of_nonneg (by positivity : 0 ≤ exp (-u) * u ^ 2)]
      exact mul_le_mul_of_nonneg_left (hM _) (by positivity)
    exact continuous_const.mul (hc.comp (continuous_id.mul continuous_const))
  have hf : Continuous transformFirst :=
    continuous_iff_continuousAt.mpr fun a ↦ (transform_second a).continuousAt
  refine compact_regular isCompact_Icc fun x _ ↦
    ⟨(seam_hasDeriv x).differentiableAt, (seam_hasDeriv_deriv x).differentiableAt, ?_⟩
  rw [show deriv (deriv seam) = fun a ↦ 2 * transformFirst a + a * (∫ u in Ioi (0 : ℝ),
    exp (-u) * u ^ 2 * deriv (deriv kernel) (a * u)) from
      funext fun a ↦ (seam_hasDeriv_deriv a).deriv]
  exact ((continuous_const.mul hf).add (continuous_id.mul ht)).continuousAt

theorem quotient_regular : Regular (Ici 0) logQuot := by
  have h : Regular (Icc 0 1) logQuot := by
    apply compact_regular isCompact_Icc
    intro x hx
    have ha := logQuot_analytic (show -1 < x by linarith [hx.1])
    exact ⟨ha.differentiableAt, ha.deriv.differentiableAt, ha.deriv.deriv.continuousAt⟩
  obtain ⟨M, hm, hh⟩ := h
  refine ⟨M + 4, by positivity, fun x hx ↦ ?_⟩
  change 0 ≤ x at hx
  have ha := logQuot_analytic (show -1 < x by linarith)
  refine ⟨ha.differentiableAt, ha.deriv.differentiableAt, ?_⟩
  rcases le_total x 1 with h1|h1
  · obtain ⟨h₂, h₃⟩ := (hh x ⟨hx, h1⟩).2.2
    constructor <;> linarith
  have he := Face.StudentT.logQuot_product_derivative (show -1 < x by linarith)
  have hb := Face.StudentT.logQuot_bounds hx
  have hi : (1 + x)⁻¹ ≤ 1 := inv_le_one_of_one_le₀ (by linarith)
  have hn : 0 ≤ (1 + x)⁻¹ := by positivity
  have hd : |deriv logQuot x| ≤ 1 := by
    apply abs_le.mpr
    constructor <;> nlinarith [hb.1, hb.2]
  have hd' := (ha.differentiableAt.hasDerivAt.add
    ((hasDerivAt_id' x).fun_mul ha.deriv.differentiableAt.hasDerivAt))
  have hv := ((hasDerivAt_id' x).const_add 1).inv (by linarith : 1 + x ≠ 0)
  have hv' := hd'.unique (hv.congr_of_eventuallyEq (by
    filter_upwards [lt_mem_nhds (show -1 < x by linarith)] with t ht
    exact Face.StudentT.logQuot_product_derivative ht))
  have hf : 1 / (1 + x) ^ 2 ≤ 1 := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 1)
    (by nlinarith) |>.trans (by norm_num)
  have hp : 0 ≤ 1 / (1 + x) ^ 2 := by positivity
  simp only [neg_div] at hv'
  refine ⟨by linarith, abs_le.mpr ?_⟩
  constructor <;> nlinarith [(abs_le.mp hd).1, (abs_le.mp hd).2]

theorem inv_regular {c : ℝ} (hc : 0 < c) : Regular (Ici c) (fun x ↦ x⁻¹) := by
  refine ⟨(c ^ 2)⁻¹ + 2 * (c ^ 3)⁻¹, by positivity, fun x hx ↦ ?_⟩
  have h : 0 < x := hc.trans_le hx
  have hd : HasDerivAt (deriv (fun y : ℝ ↦ y⁻¹)) (2 * (x ^ 3)⁻¹) x := by
    rw [show deriv (fun y : ℝ ↦ y⁻¹) = fun y ↦ -(y ^ 2)⁻¹ from funext fun _ ↦ deriv_inv]
    convert (((hasDerivAt_id' x).pow 2).inv (by change x ^ 2 ≠ 0; positivity)).neg using 1
    simp only [Pi.pow_apply]
    field_simp
    ring
  refine ⟨(hasDerivAt_inv h.ne').differentiableAt, hd.differentiableAt, ?_⟩
  rw [deriv_inv, abs_neg, abs_of_pos (by positivity : 0 < (x ^ 2)⁻¹), hd.deriv,
    abs_of_pos (by positivity : 0 < 2 * (x ^ 3)⁻¹)]
  exact ⟨(inv_anti₀ (by positivity) (pow_le_pow_left₀ hc.le hx 2)).trans
    (le_add_of_nonneg_right (by positivity)),
    (mul_le_mul_of_nonneg_left (inv_anti₀ (by positivity) (pow_le_pow_left₀ hc.le hx 3))
      (by norm_num)).trans (le_add_of_nonneg_left (by positivity))⟩

theorem log_regular {c : ℝ} (hc : 0 < c) : Regular (Ici c) log := by
  refine ⟨c⁻¹ + (c ^ 2)⁻¹, by positivity, fun x hx ↦ ?_⟩
  have h : 0 < x := hc.trans_le hx
  rw [show deriv log = fun y ↦ y⁻¹ from funext Real.deriv_log]
  refine ⟨(hasDerivAt_log h.ne').differentiableAt, (hasDerivAt_inv h.ne').differentiableAt,
    ?_, ?_⟩
  · rw [abs_of_pos (by positivity : 0 < x⁻¹)]
    exact (inv_anti₀ hc hx).trans (le_add_of_nonneg_right (by positivity))
  rw [deriv_inv, abs_neg, abs_of_pos (by positivity : 0 < (x ^ 2)⁻¹)]
  exact (inv_anti₀ (by positivity) (pow_le_pow_left₀ hc.le hx 2)).trans
    (le_add_of_nonneg_left (by positivity))

theorem sqrt_regular : Regular (Ici 1) sqrt := by
  refine ⟨1, zero_le_one, fun x hx ↦ ?_⟩
  have h : 0 < x := zero_lt_one.trans_le hx
  have h₁ : 1 ≤ √x := by simpa using sqrt_le_sqrt (show 1 ≤ x from hx)
  have hd := hasDerivAt_sqrt h.ne'
  have he : HasDerivAt (deriv sqrt) (-(2 * (1 / (2 * √x))) / (2 * √x) ^ 2) x := by
    apply ((hd.const_mul 2).inv (by positivity)).congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds h] with y hy
    simpa only [Pi.inv_apply, one_div] using (hasDerivAt_sqrt hy.ne').deriv
  refine ⟨hd.differentiableAt, he.differentiableAt, ?_⟩
  rw [hd.deriv, he.deriv, abs_div, abs_one, abs_of_pos (by positivity : 0 < 2 * √x),
    abs_div, abs_neg, abs_of_pos (by positivity : 0 < 2 * (1 / (2 * √x))),
    abs_of_pos (by positivity : 0 < (2 * √x) ^ 2)]
  have hb : 1 / (2 * √x) ≤ 1 := (div_le_one (by positivity)).mpr (by linarith)
  exact ⟨hb, (div_le_one (by positivity)).mpr (by nlinarith)⟩

variable {ι : Type*} {L : Face.Lines ι} {t z : ι → ℝ → ℝ}

theorem inverse (a : L.Jet z) {c : ℝ} (hc : 0 < c)
    (h : ∀ i, ∀ u ∈ L.steps i, c ≤ z i u) : L.Jet (fun i u ↦ (z i u)⁻¹) :=
  a.comp (inv_regular hc) (convex_Ici _) nonempty_Ici h

theorem quotient (a : L.Jet z) (h : ∀ i, ∀ u ∈ L.steps i, 0 ≤ z i u) :
    L.Jet (fun i u ↦ logQuot (z i u)) :=
  a.comp quotient_regular (convex_Ici _) nonempty_Ici h

theorem ratio (a : L.Jet t) (h : ∀ i, ∀ u ∈ L.steps i, t i u ∈ Icc 0 1) :
    L.Jet (fun i u ↦ tRatioExt (t i u)) := by
  have hn := fun i u hu ↦ (h i u hu).1
  have b := (Jet.const L 2).mul a
  have c := inverse ((Jet.const L 1).add a) zero_lt_one
    (fun i u hu ↦ le_add_of_nonneg_right (hn i u hu))
  have e := (b.mul c).comp seam_regular (convex_Icc _ _) (nonempty_Icc.mpr (by norm_num))
    (by
      intro i u hu
      obtain ⟨h₁, h₂⟩ := h i u hu
      rw [← div_eq_mul_inv]
      exact ⟨by positivity, (div_le_iff₀ (by positivity)).mpr (by linarith)⟩)
  have d := b.comp seam_regular (convex_Icc _ _) (nonempty_Icc.mpr (by norm_num))
    (fun i u hu ↦ by
      obtain ⟨h₁, h₂⟩ := h i u hu
      exact ⟨mul_nonneg (by norm_num) h₁, by linarith⟩)
  simpa only [tRatioExt, div_eq_mul_inv] using
    ((((quotient a hn).mul (.const L (2 : ℝ)⁻¹)).sub (.const L (1 / 2))).add e).sub d

open SkewStudentNormalCDF
theorem kernel_log (a : L.Jet t) (b : L.Jet z)
    (h : ∀ i, ∀ u ∈ L.steps i, t i u ∈ Icc 0 1) :
    L.Jet (fun i u ↦ log (kernelExt (t i u) (z i u))) := by
  have c : L.Jet (fun i u ↦ z i u ^ 2) := by simpa only [sq] using b.mul b
  have d := quotient (a.mul c) (fun i u hu ↦ mul_nonneg (h i u hu).1 (sq_nonneg _))
  simpa only [kernelExt, log_exp, div_eq_mul_inv] using
    ((Jet.const L (-(log (2 * π) / 2))).add (ratio a h)).sub
      (((((Jet.const L 1).add a).mul c).mul d).mul (.const L (2 : ℝ)⁻¹))

end
end Asymptotics.StudentKernelCurvature
end
