module

public import Asymptotics.Families.NIGLevyStable
public import Asymptotics.Families.NIGLevyProfile
public import Asymptotics.Families.NIGLevyScoreInverse
public import Asymptotics.Inference.Wilks
import Mathlib.Tactic

set_option linter.style.header false

/-! # The Lévy tempering gain and rate have one Gaussian driver

At fixed shape and threshold the doubled likelihood gain h/T has the
chi-square law with one degree of freedom. The rate on the n² scale
is the square of this same gain divided by 2h. These identities in law
hold for every positive sample size by positive Lévy stability.

## Deviations

Here T is the n²-normalized sum of positive distances at truth. The
joint law identifies the limiting pair for the full maximization once
the separate approximation by these statistics has been established.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGLevyGain
open NIGContinuationIGLaw

variable {h t : ℝ}

/-- Transform of the square of a standard Gaussian. -/
theorem gaussian_square_mgf (ht : 2 * t < 1) :
    mgf id (chiSquareLaw 1) t = sqrt (1 / (1 - 2 * t)) := by
  rw [chiSquareLaw_one, mgf_id_map (by fun_prop), mgf,
    integral_gaussianReal_eq_integral_smul one_ne_zero]
  have he (x : ℝ) : -x^2 / 2 + t * x^2 = -(1 / 2 - t) * x^2 := by ring
  simp only [gaussianPDFReal, smul_eq_mul, NNReal.coe_one, mul_one, sub_zero,
    mul_assoc, ← exp_add, he]
  rw [integral_const_mul, integral_gaussian, ← sqrt_inv, ← sqrt_mul (by positivity)]
  congr 1
  have hs : 0 < 1 / 2 - t := by linarith
  have hd := sub_pos.mpr ht
  field_simp

theorem gain_mgf (hh : 0 < h) (ht : 2 * t < 1) :
    mgf (fun y : ℝ ↦ h / y) (law h 0) t = sqrt (1 / (1 - 2 * t)) := by
  have ht' : 2 * (h * t) < h := by linarith [mul_lt_mul_of_pos_left ht hh]
  simp only [div_eq_mul_inv (a := h)]
  rw [mgf_const_mul, NIGLevyScore.inverse_mgf hh ht', exp_half, exp_sub, exp_log hh,
    exp_log (sub_pos.mpr ht')]
  congr 1
  have hd := sub_pos.mpr ht
  have hd' := sub_pos.mpr ht'
  field_simp

theorem gain_law (hh : 0 < h) :
    HasLaw (fun y : ℝ ↦ h / y) (chiSquareLaw 1) (law h 0) := by
  refine ⟨by fun_prop, LaplaceDetermination.ext_of_mgf (t := 0) ?_ ?_⟩
  · rw [mgf_id_map (by fun_prop)]
    filter_upwards [gt_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num)] with s hs
    have ht : 2 * s < 1 := by linarith
    rw [gain_mgf hh ht, gaussian_square_mgf ht]
  · rw [mgf_id_map (by fun_prop)]
    filter_upwards [gt_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num)] with s hs
    have ht : 2 * s < 1 := by linarith
    rw [gain_mgf hh ht]
    exact (sqrt_pos.mpr (one_div_pos.mpr (sub_pos.mpr ht))).ne'

/-- The scaled rate and doubled gain are driven by the same Gaussian. -/
theorem joint (hh : 0 < h) :
    HasLaw (fun y : ℝ ↦ (h / (2 * y^2), h / y))
      ((gaussianReal 0 1).map (fun g ↦ (g^4 / (2 * h), g^2))) (law h 0) := by
  let F (u : ℝ) := (u^2 / (2 * h), u)
  have hm : Measurable F := by unfold F; fun_prop
  have hf : HasLaw F ((chiSquareLaw 1).map F) (chiSquareLaw 1) := ⟨hm.aemeasurable,rfl⟩
  have he := hf.fun_comp (gain_law hh)
  rw [chiSquareLaw_one, Measure.map_map hm (by fun_prop)] at he
  have hG : F ∘ (fun g : ℝ ↦ g^2) = fun g ↦ (g^4 / (2 * h), g^2) := by
    funext g
    simp only [F, Function.comp_apply, ← pow_mul]
  rw [hG] at he
  apply he.congr
  filter_upwards [NIGLevyLaw.positive_side h] with y hy
  simp only [F, Prod.mk.injEq, and_true]
  field_simp

theorem sample_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hh : 0 < h) (sample : IIDSample P (law h 0)) {n : ℕ} (hn : 0 < n) :
    HasLaw (fun ω ↦
        let y := ((n : ℝ)^2)⁻¹ * (∑ i ∈ Finset.range n, sample.obs i ω)
        (h / (2 * y^2), h / y))
      ((gaussianReal 0 1).map (fun g ↦ (g^4 / (2 * h), g^2))) P :=
  (joint hh).fun_comp (NIGLevyStable.normalized_sum_law hh sample hn)

open NIGLevyProfile

/-- Rate-only IG fit with shape and threshold fixed at truth. The two
components are the scaled rate and twice the gain over zero rate. -/
noncomputable def fit (h : ℝ) {n : ℕ} (y : Fin n → ℝ) :=
  let a := rate h 0 (average y)
  ((n : ℝ)^2 * a, 2 * (logLik y h 0 a - logLik y h 0 0))

theorem fit_eq {n : ℕ} (hn : 0 < n) (hh : 0 < h) (y : Fin n → ℝ) (hy : ∀ i, 0 < y i) :
    let T := ((n : ℝ)^2)⁻¹ * ∑ i, y i
    fit h y = (h / (2 * T^2), h / T) := by
  have hn' := (Nat.cast_pos (α := ℝ)).mpr hn
  have hs : 0 < ∑ i, y i := Finset.sum_pos (fun i _ ↦ hy i)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hw : 0 < average y := div_pos hs hn'
  have hd : D h 0 (average y) = average y := by simp [D, sqrt_sq hw.le]
  have hp := (profile hn y hh le_rfl (fun _ ↦ hy) hw).2.2.1
  dsimp only [fit]
  rw [hp]
  simp only [rate, gain, hd, Prod.mk.injEq, ← two_mul]
  unfold NIGLevyProfile.average
  constructor <;> field_simp

/-- The rate-only IG experiment has an exact joint fit law at every
positive sample size, with both coordinates driven by one Gaussian. -/
theorem fit_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hh : 0 < h) (s : IIDSample P (law h 0)) {n : ℕ} (hn : 0 < n) :
    HasLaw (fun ω ↦ fit h (fun i : Fin n ↦ s.obs i.val ω))
      ((gaussianReal 0 1).map (fun g ↦ (g^4 / (2 * h), g^2))) P := by
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (NIGLevyLaw.positive_side h)
  apply (sample_joint hh s hn).congr
  filter_upwards [hpos] with ω hω
  rw [fit_eq hn hh _ (fun i ↦ hω i), Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω) n]

end Asymptotics.NIGLevyGain
