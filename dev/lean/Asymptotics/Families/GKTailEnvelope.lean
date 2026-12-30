module

public import Asymptotics.Families.GKTailGradient
import Mathlib.Analysis.SpecialFunctions.JapaneseBracket

set_option linter.style.header false

/-!
# Integrated envelopes for the g-and-k tail model

The expansion factor has at most exponential growth in the absolute
normal coordinate. Consequently the density absorbs any fixed polynomial
in the observation, uniformly on a compact parameter neighborhood. We use
the same integrable majorant for the Hessian at a trial parameter and for
the two derivatives of the likelihood ratio.

## Deviations

The dominating probability measure is the law at truth, which must
have a nonnegative exponent. Only trials may use the extension.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {g x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}


private theorem upper_B (g z : ℝ) : |(GK.shape g).B z| ≤ |z| * 2 := by
  dsimp only [GK.shape]
  rw [abs_mul, abs_of_pos (by positivity :
    0 < (9 * exp (g * z) + 1) / (5 * (exp (g * z) + 1)))]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  rw [div_le_iff₀ (by positivity)]
  linarith [exp_pos (g * z)]

private theorem upper_L (g z : ℝ) : (GK.shape g).L z ≤ 2 * |z| := by
  dsimp only [GK.shape]
  rw [log_le_iff_le_exp (by positivity), two_mul, exp_add]
  have h := add_one_le_exp |z|
  nlinarith [sq_abs z, abs_nonneg z]

private theorem log_R {p : Param} (hp : p ∈ Ext) {A : ℝ}
    (ha : 1 ≤ A) (hm : |p.1.1| ≤ A) (hs : p.1.2 ≤ A) (hk : p.2 ≤ A) (g z : ℝ) :
    log (R (Q g p z)) ≤ log (2 + 3 * A) + (2 * A + 1) * |z| := by
  have ha' : 0 < A := zero_lt_one.trans_le ha
  have hL : p.2 * (GK.shape g).L z ≤ 2 * A * |z| := by
    rw [show 2 * A * |z| = A * (2 * |z|) by ring]
    exact (mul_le_mul_of_nonneg_right hk (log_nonneg (by nlinarith) :
      0 ≤ (GK.shape g).L z)).trans (mul_le_mul_of_nonneg_left (upper_L g z) ha'.le)
  have hB : |(GK.shape g).B z| ≤ exp |z| * 2 :=
    (upper_B g z).trans (by linarith [add_one_le_exp |z|])
  have hs' := hp.1
  have h1 := mul_le_mul (mul_le_mul hs (exp_le_exp.mpr hL) (exp_pos _).le ha'.le)
    hB (abs_nonneg _) (by positivity)
  have h2 : 1 ≤ exp (2 * A * |z|) * exp |z| := by
    rw [← exp_add, one_le_exp_iff]
    positivity
  rw [log_le_iff_le_exp (R_pos _), exp_add, exp_log (by positivity),
    add_mul (2 * A), one_mul, exp_add, R, Q, forward]
  have hx := abs_add_le p.1.1 (p.1.2 * exp (p.2 * (GK.shape g).L z) * (GK.shape g).B z)
  rw [abs_mul, abs_of_pos (by positivity : 0 < p.1.2 * exp (p.2 * (GK.shape g).L z))] at hx
  nlinarith [mul_le_mul_of_nonneg_left h2 ha'.le]

private theorem log_bound {p : Param} (hp : p ∈ Ext) {A : ℝ}
    (hs : -log p.1.2 ≤ A) (g z : ℝ) :
    logD g (Q g p z) p ≤ -(z ^ 2) / 2 + A + 2 * |z| - log (1 / 1000) := by
  have hm := log_le_log (by norm_num) (M_lower hp.2 g z)
  have hk : -1 ≤ p.2 := (by norm_num : (-1:ℝ) ≤ -(1 / 4000)).trans hp.2.le
  have h := mul_le_mul_of_nonneg_right hk
    (show 0 ≤ (GK.shape g).L z from log_nonneg (by nlinarith))
  have hpm := M_pos' hp.2 g z
  unfold M at hpm
  rw [logD, inverse hp, score, jac, log_mul (mul_pos hp.1 (exp_pos _)).ne'
    hpm.ne', log_mul hp.1.ne' (exp_pos _).ne', log_exp]
  unfold M at hm
  linarith [upper_L g z]

theorem absorbs (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ) (n : ℕ) :
    ∃ A : ℝ, ∀ x q, q ∈ K → exp (ell C g x q) * R x ^ n ≤ A := by
  have ht := par_cont C
  have hl : ContinuousOn (fun q ↦ log (par C q).1.2) K :=
    ht.fst.snd.continuousOn.log fun q hq ↦ (show par C q ∈ Ext from hs hq).1.ne'
  obtain ⟨a, ha⟩ := hc.exists_bound_of_continuousOn ht.continuousOn
  obtain ⟨b, hb⟩ := hc.exists_bound_of_continuousOn hl
  let A := max a 1
  let B := 2 + n * (2 * A + 1)
  refine ⟨exp (b - log (1 / 1000) + n * log (2 + 3 * A) + B ^ 2 / 2), ?_⟩
  intro x q hq
  have h : ‖par C q‖ ≤ A := (ha q hq).trans (le_max_left _ _)
  rw [Prod.norm_def, Prod.norm_def, max_le_iff, max_le_iff] at h
  have hp := hs hq
  obtain ⟨z, rfl⟩ := onto hp g x
  have hr := log_R hp (le_max_right a 1) h.1.1
    ((le_abs_self _).trans h.1.2) ((le_abs_self _).trans h.2) g z
  have he := log_bound hp ((neg_le_abs _).trans (hb q hq)) g z
  rw [← exp_log (R_pos _), ← exp_nat_mul, ← exp_add, exp_le_exp]
  unfold ell
  have hu := sq_nonneg (|z| - B)
  rw [sub_sq, sq_abs] at hu
  unfold B at *
  nlinarith [mul_le_mul_of_nonneg_left hr (Nat.cast_nonneg n : (0:ℝ) ≤ n)]

theorem envelope (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ)
    (hq : q ∈ fit C) (hK : q ∈ K) (n : ℕ) :
    ∃ W : ℝ → ℝ, Integrable W (μ g (par C q)) ∧
      ∀ x r, r ∈ K → exp (ell C g x r - ell C g x q) * R x ^ n ≤ W x := by
  obtain ⟨A, hA⟩ := absorbs hc hs g (n + 2)
  let u (x : ℝ) := A * (1 + ‖x‖) ^ (-(2:ℝ))
  let W (x : ℝ) := u x / exp (ell C g x q)
  have hc' : Continuous (fun x ↦ ell C g x q) := log_data (hs hK) g
  have hi : Integrable (fun x : ℝ ↦ (1 + ‖x‖) ^ (-(2:ℝ))) :=
    integrable_one_add_norm (by norm_num)
  have hw : Integrable W (μ g (par C q)) := by
    have hp : par C q ∈ D := hq
    apply GQuantileBounds.density_integrable (GKConsistency.transport g hp.2) (loc_mem hp)
    · exact (show Continuous u from continuous_const.mul
        ((continuous_const.add continuous_id.norm).rpow_const
          (fun _ ↦ Or.inl (by dsimp; positivity)))).div
        hc'.rexp (fun _ ↦ (exp_pos _).ne')
    · refine (hi.const_mul A).congr (ae_of_all _ fun x ↦ ?_)
      change u x = exp (L g x (par C q)) * W x
      unfold W ell
      rw [logD_eq hp, mul_div_cancel₀ _ (exp_pos _).ne']
  refine ⟨W, hw, fun x r hr ↦ ?_⟩
  unfold W u
  rw [exp_sub, div_mul_eq_mul_div, div_le_div_iff_of_pos_right (exp_pos _),
    Real.rpow_neg (by positivity), Real.rpow_two, ← div_eq_mul_inv, le_div_iff₀ (by positivity)]
  have h := pow_le_pow_left₀ (by positivity : 0 ≤ 1 + ‖x‖)
    (by unfold R; rw [Real.norm_eq_abs]; linarith : 1 + ‖x‖ ≤ R x) 2
  refine (mul_le_mul_of_nonneg_left h (mul_nonneg (exp_pos _).le
    (pow_nonneg (R_pos x).le _))).trans ?_
  rw [mul_assoc, ← pow_add]
  exact hA x r hr

theorem weighted_integral {p r : Param} (hp : p ∈ D) (hr : r ∈ Ext) (g : ℝ)
    {f : ℝ → ℝ} (hf : Measurable f) :
    (∫ y, f y * exp (logD g y r - logD g y p) ∂μ g p) =
      ∫ y, f y * density g r y := by
  have hm : Measurable (fun y ↦ f y * exp (logD g y r - logD g y p)) :=
    hf.mul (((log_data hr g).measurable.sub (log_data (extend hp) g).measurable).exp)
  change (∫ y, f y * exp (logD g y r - logD g y p)
    ∂(gaussianReal 0 1).map (Q g p)) = _
  rw [integral_map (Q_cont hp g).measurable.aemeasurable hm.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num), subst_Q (extend hp) g
      (fun y ↦ f y * density g r y)]
  apply integral_congr_ae
  refine ae_of_all _ fun z ↦ ?_
  dsimp only
  rw [← pdf_eq (extend hp) g z, smul_eq_mul, exp_sub]
  unfold density
  field_simp

theorem ratio_total {r : V} (hq : q ∈ fit C) (hr : r ∈ dom C) (g : ℝ) :
    (∫ y, exp (ell C g y r - ell C g y q) ∂μ g (par C q)) = 1 := by
  simpa only [one_mul, normalized hr, ell] using
    weighted_integral hq hr g (show Measurable (fun _ : ℝ ↦ (1:ℝ)) from measurable_const)

theorem ratio_cdf {r : V} (hq : q ∈ fit C) (hr : r ∈ dom C) (g x : ℝ) :
    (∫ y in Iic x, exp (ell C g y r - ell C g y q) ∂μ g (par C q)) = Φ (Z C g x r) := by
  have hw := weighted_integral hq hr g
    ((show Measurable (fun _ : ℝ ↦ (1:ℝ)) from measurable_const).indicator
      (measurableSet_Iic (a := x)))
  have ht (f : ℝ → ℝ) :
      (fun y ↦ (Iic x).indicator (fun _ ↦ (1:ℝ)) y * f y) = (Iic x).indicator f := by
    funext y
    by_cases h : y ∈ Iic x <;> simp [h]
  rw [ht (fun y ↦ exp (logD g y (par C r) - logD g y (par C q))),
    ht (density g (par C r)), integral_indicator measurableSet_Iic,
    integral_indicator measurableSet_Iic, cdf hr] at hw
  exact hw

end
end Asymptotics.GKTail.Regular
end
