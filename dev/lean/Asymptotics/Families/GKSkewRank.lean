module

public import Asymptotics.Families.GKSkewEnvelope
public import Asymptotics.Families.GKTailRank
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-!
# Full rank of the variable-skew g-and-k score

A direction annihilating the score leaves every inverse quantile
stationary. At latent zero this fixes location. At opposite latent
coordinates the skew contribution changes sign after removing the common
factor. This fixes skew, and the different absolute coordinates one
and two separate scale and tail.

## Deviations

Rank is shown on each injective affine slice, including at zero skew
and zero tail. Differentiation uses the open extension at zero tail.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

def Independent (C : Chart d) :=
  ∀ v : V, ⟪C.a, v⟫ = 0 → ⟪C.b, v⟫ = 0 → ⟪C.c, v⟫ = 0 → ⟪C.e, v⟫ = 0 → v = 0

private theorem opposite {a b u v x y : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hu : 0 < u) (hv : 0 < v)
    (h : a * x + u * y = 0) (k : b * x - v * y = 0) : y = 0 := by
  apply (mul_eq_zero.mp (show (b * u + a * v) * y = 0 from ?_)).resolve_left
    (show 0 < b * u + a * v by positivity).ne'
  linarith [congrArg (fun t ↦ b * t) h, congrArg (fun t ↦ a * t) k]

private theorem detect (hr : Independent C) (hq : q ∈ fit C) {v : V}
    (h : ∀ x, ⟪dZ C x q, v⟫ = 0) : v = 0 := by
  let g := skew C q
  let s := (par C q).1.2
  have hs : 0 < s := (show par C q ∈ D from hq).1
  have he (z) : ⟪delta C z q, v⟫ = 0 := by
    have hi := h (Q g (par C q) z)
    have hj := pos_jac (extend hq) g z
    unfold dZ J Z at hi
    rw [inverse (extend hq), real_inner_smul_left] at hi
    exact (mul_eq_zero.mp hi).resolve_left (neg_ne_zero.mpr (inv_ne_zero hj.ne'))
  have ha : ⟪C.a, v⟫ = 0 := by simpa [delta, GK.shape] using he 0
  let U (z : ℝ) := ⟪C.b, v⟫ + s * (GK.shape g).L z * ⟪C.c, v⟫
  have hb (z : ℝ) (hz : z ≠ 0) : factor (g * z) * U z +
      s * z * slope (g * z) * ⟪C.e, v⟫ = 0 := by
    let E := exp ((par C q).2 * (GK.shape g).L z)
    apply (mul_eq_zero.mp (show E * z * (factor (g * z) * U z +
      s * z * slope (g * z) * ⟪C.e, v⟫) = 0 from ?_)).resolve_left
      (mul_ne_zero (exp_pos _).ne' hz)
    have hh := he z
    simp only [delta, shape_B, inner_add_left, real_inner_smul_left, ha] at hh
    unfold U s E g
    linarith
  have hu : U (-1) = U 1 := by norm_num [U, GK.shape]
  have hy : ⟪C.e, v⟫ = 0 := by
    apply opposite (x := U 1) (factor_pos g) (factor_pos (-g))
      (mul_pos hs (slope_pos g)) (mul_pos hs (slope_pos (-g)))
    · simpa only [mul_one] using hb 1 one_ne_zero
    · simpa only [mul_neg_one, neg_mul, hu, sub_eq_add_neg] using hb (-1) (by norm_num)
  have hw (z : ℝ) (hz : z ≠ 0) : U z = 0 := by
    have hh := hb z hz
    rw [hy, mul_zero, add_zero] at hh
    exact (mul_eq_zero.mp hh).resolve_left (factor_pos _).ne'
  have hL : (GK.shape g).L 1 < (GK.shape g).L 2 :=
    log_lt_log (by norm_num) (by norm_num)
  have ht := mul_lt_mul_of_pos_left hL hs
  have hc : ⟪C.c, v⟫ = 0 := by
    apply (mul_eq_zero.mp (show (s * (GK.shape g).L 2 -
      s * (GK.shape g).L 1) * ⟪C.c, v⟫ = 0 from ?_)).resolve_left
      (sub_pos.mpr ht).ne'
    have h1 := hw 1 one_ne_zero
    have h2 := hw 2 (by norm_num)
    unfold U at h1 h2
    linarith
  exact hr v ha (by simpa only [U, hc, mul_zero, add_zero] using hw 1 one_ne_zero) hc hy

theorem rank (hr : Independent C) (hq : q ∈ fit C) (hK : K ∈ 𝓝 q) (hc : IsCompact K)
    (hs : K ⊆ dom C) (v : V)
    (hv : ∀ᵐ x ∂μ (skew C q) (par C q), ⟪grad C x q, v⟫ = 0) : v = 0 := by
  have h0 := mem_of_mem_nhds hK
  have hg := smooth_grad hc hs
  obtain ⟨n, hn⟩ := hg.grow
  obtain ⟨W, hw, hb⟩ := envelope hc hs hq h0 n
  let F (w : V) (x : ℝ) := exp (ell C x w - ell C x q)
  let H (w : V) (x : ℝ) := F w x • innerSL ℝ (grad C x w)
  have hf (w) (h : w ∈ K) : Measurable (F w) :=
    ((log_data (hs h) (skew C w)).measurable.sub (log_data (hs h0) (skew C q)).measurable).exp
  have hhm : Measurable (H q) :=
    (hf q h0).smul ((innerSL ℝ).continuous.measurable.comp (hg.data q h0).measurable)
  have hh (x w) (h : w ∈ K) : ‖H w x‖ ≤ W x := by
    unfold H F
    rw [norm_smul, innerSL_apply_norm, Real.norm_of_nonneg (exp_pos _).le]
    exact (mul_le_mul_of_nonneg_left (hn x w h) (exp_pos _).le).trans (hb x w h)
  apply detect hr hq
  intro x
  let ν := (μ (skew C q) (par C q)).restrict (Iic x)
  have hhi : Integrable (H q) ν :=
    hw.restrict.mono' hhm.aestronglyMeasurable (ae_of_all _ fun y ↦ hh y q h0)
  have hi : Integrable (F q) ν := by
    let _ := prob hq (skew C q)
    simp [F]
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := F) (F' := H) (μ := ν) hK
    (eventually_of_mem hK fun t ht ↦ (hf t ht).aestronglyMeasurable) hi
    hhm.aestronglyMeasurable (ae_of_all _ hh) hw.restrict
    (ae_of_all _ fun y t ht ↦ ((deriv_ell y (hs ht)).sub_const (ell C y q)).exp)
  have he : Φ ∘ Z C x =ᶠ[𝓝 q] fun t ↦ ∫ y, F t y ∂ν :=
    eventually_of_mem hK fun t ht ↦ (ratio_cdf hq (hs ht) x).symm
  have hd := (GKTail.Regular.deriv_Φ (Z C x q)).comp_hasFDerivAt q (deriv_Z x (hs h0))
  have h := congrArg (fun A : V →L[ℝ] ℝ ↦ A v) (hd.unique (hder.congr_of_eventuallyEq he))
  rw [ContinuousLinearMap.integral_apply hhi] at h
  have hz : (∫ y, H q y v ∂ν) = 0 := by
    apply integral_eq_zero_of_ae
    filter_upwards [ae_restrict_of_ae hv] with y hy
    simp [H, hy]
  rw [hz] at h
  exact (mul_eq_zero.mp h).resolve_left (gaussianPDFReal_pos _ _ _ one_ne_zero).ne'


end
end Asymptotics.GKSkew.Regular
end
