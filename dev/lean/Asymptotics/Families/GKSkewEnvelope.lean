module

public import Asymptotics.Families.GKSkewGradient
import all Asymptotics.Families.GKTailEnvelope
import Mathlib.Analysis.SpecialFunctions.JapaneseBracket

set_option linter.style.header false

/-!
# Integrated domination for the variable-skew score

The quantile and Jacobian tail bounds are independent of the skew.
This extends polynomial absorption to neighborhoods where all free
coordinates vary together. Likelihood-ratio integrals also allow
different skew parameters at trial and truth.

## Deviations

The true exponent is nonnegative. The trials include an open
neighborhood across zero for the two differentiations.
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

open GKTail.Regular (onto R_pos subst_Q pdf_eq density normalized cdf)


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

theorem absorbs (hc : IsCompact K) (hs : K ⊆ dom C) (n : ℕ) :
    ∃ A : ℝ, ∀ x q, q ∈ K → exp (ell C x q) * R x ^ n ≤ A := by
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
  obtain ⟨z, rfl⟩ := onto hp (skew C q) x
  have hr := GKTail.Regular.log_R hp (le_max_right a 1) h.1.1
    ((le_abs_self _).trans h.1.2) ((le_abs_self _).trans h.2) (skew C q) z
  have he := GKTail.Regular.log_bound hp ((neg_le_abs _).trans (hb q hq)) (skew C q) z
  rw [← exp_log (R_pos _), ← exp_nat_mul, ← exp_add, exp_le_exp]
  unfold ell
  have hu := sq_nonneg (|z| - B)
  rw [sub_sq, sq_abs] at hu
  unfold B at *
  nlinarith [mul_le_mul_of_nonneg_left hr (Nat.cast_nonneg n : (0:ℝ) ≤ n)]

theorem envelope (hc : IsCompact K) (hs : K ⊆ dom C)
    (hq : q ∈ fit C) (hK : q ∈ K) (n : ℕ) :
    ∃ W : ℝ → ℝ, Integrable W (μ (skew C q) (par C q)) ∧
      ∀ x r, r ∈ K → exp (ell C x r - ell C x q) * R x ^ n ≤ W x := by
  obtain ⟨A, hA⟩ := absorbs hc hs (n + 2)
  let u (x : ℝ) := A * (1 + ‖x‖) ^ (-(2:ℝ))
  let W (x : ℝ) := u x / exp (ell C x q)
  have hc' : Continuous (fun x ↦ ell C x q) := log_data (hs hK) (skew C q)
  have hi : Integrable (fun x : ℝ ↦ (1 + ‖x‖) ^ (-(2:ℝ))) :=
    integrable_one_add_norm (by norm_num)
  have hw : Integrable W (μ (skew C q) (par C q)) := by
    have hp : par C q ∈ D := hq
    apply GQuantileBounds.density_integrable (GKConsistency.transport (skew C q) hp.2) (loc_mem hp)
    · exact (show Continuous u from continuous_const.mul
        ((continuous_const.add continuous_id.norm).rpow_const
          (fun _ ↦ Or.inl (by dsimp; positivity)))).div
        hc'.rexp (fun _ ↦ (exp_pos _).ne')
    · refine (hi.const_mul A).congr (ae_of_all _ fun x ↦ ?_)
      change u x = exp (L (skew C q) x (par C q)) * W x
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


theorem weighted_integral {p r : Param} (hp : p ∈ D) (hr : r ∈ Ext) (g a : ℝ)
    {f : ℝ → ℝ} (hf : Measurable f) :
    (∫ y, f y * exp (logD a y r - logD g y p) ∂μ g p) =
      ∫ y, f y * density a r y := by
  have hm : Measurable (fun y ↦ f y * exp (logD a y r - logD g y p)) :=
    hf.mul (((log_data hr a).measurable.sub (log_data (extend hp) g).measurable).exp)
  change (∫ y, f y * exp (logD a y r - logD g y p)
    ∂(gaussianReal 0 1).map (Q g p)) = _
  rw [integral_map (Q_cont hp g).measurable.aemeasurable hm.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num), subst_Q (extend hp) g
      (fun y ↦ f y * density a r y)]
  apply integral_congr_ae
  refine ae_of_all _ fun z ↦ ?_
  dsimp only
  rw [← pdf_eq (extend hp) g z, smul_eq_mul, exp_sub]
  unfold density
  field_simp


theorem ratio_total {r : V} (hq : q ∈ fit C) (hr : r ∈ dom C) :
    (∫ y, exp (ell C y r - ell C y q) ∂μ (skew C q) (par C q)) = 1 := by
  simpa only [one_mul, normalized hr, ell] using
    weighted_integral hq hr (skew C q) (skew C r)
      (show Measurable (fun _ : ℝ ↦ (1:ℝ)) from measurable_const)

theorem ratio_cdf {r : V} (hq : q ∈ fit C) (hr : r ∈ dom C) (x : ℝ) :
    (∫ y in Iic x, exp (ell C y r - ell C y q) ∂μ (skew C q) (par C q)) = Φ (Z C x r) := by
  have hw := weighted_integral hq hr (skew C q) (skew C r)
    ((show Measurable (fun _ : ℝ ↦ (1:ℝ)) from measurable_const).indicator
      (measurableSet_Iic (a := x)))
  have ht (f : ℝ → ℝ) :
      (fun y ↦ (Iic x).indicator (fun _ ↦ (1:ℝ)) y * f y) = (Iic x).indicator f := by
    funext y
    by_cases h : y ∈ Iic x <;> simp [h]
  rw [ht (fun y ↦ exp (logD (skew C r) y (par C r) - logD (skew C q) y (par C q))),
    ht (density (skew C r) (par C r)), integral_indicator measurableSet_Iic,
    integral_indicator measurableSet_Iic, cdf hr] at hw
  exact hw


end
end Asymptotics.GKSkew.Regular
end
