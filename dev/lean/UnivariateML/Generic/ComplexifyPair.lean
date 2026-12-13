module

public import Mathlib.Analysis.Analytic.Basic
public import Mathlib.Analysis.Complex.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Local complexification in two variables

Expand each real multilinear coefficient on the two coordinate vectors.
The complex coefficient has at most twice as many terms per slot, so
halving a positive convergence radius gives a positive radius again.
-/

@[expose] public section

namespace UnivariateML.ComplexifyPair

open Filter Topology
open scoped NNReal ENNReal
noncomputable section

private def e (b : Bool) : ℝ × ℝ := if b then (1, 0) else (0, 1)

private def coord (b : Bool) : ℂ × ℂ →L[ℂ] ℂ :=
  if b then ContinuousLinearMap.fst ℂ ℂ ℂ else ContinuousLinearMap.snd ℂ ℂ ℂ

private def series (p : FormalMultilinearSeries ℝ (ℝ × ℝ) ℝ) :
    FormalMultilinearSeries ℂ (ℂ × ℂ) ℂ := fun n ↦
  ∑ b : Fin n → Bool, (p n (fun i ↦ e (b i)) : ℂ) •
    (ContinuousMultilinearMap.mkPiAlgebra ℂ (Fin n) ℂ).compContinuousLinearMap
      (fun i ↦ coord (b i))

variable (p : FormalMultilinearSeries ℝ (ℝ × ℝ) ℝ)

private theorem series_apply (n : ℕ) (v : Fin n → ℂ × ℂ) :
    series p n v = ∑ b : Fin n → Bool, (p n (fun i ↦ e (b i)) : ℂ) *
      ∏ i, coord (b i) (v i) := by
  simp [series, sum_apply, ContinuousMultilinearMap.compContinuousLinearMap_apply,
    ContinuousMultilinearMap.mkPiAlgebra_apply]

private theorem series_real (n : ℕ) (z : ℝ × ℝ) :
    series p n (fun _ ↦ (z.1, z.2)) = (p n (fun _ ↦ z) : ℂ) := by
  let a (b : Bool) : ℝ := if b then z.1 else z.2
  have ha : ∑ b, a b • e b = z := by
    ext <;> simp [a, e]
  have hc (b : Bool) : coord b (z.1, z.2) = (a b : ℂ) := by cases b <;> simp [coord, a]
  have h := (p n).map_sum (α := fun _ ↦ Bool) (fun _ b ↦ a b • e b)
  simp only [ha] at h
  rw [series_apply, h, Complex.ofReal_sum]
  refine Finset.sum_congr rfl fun b _ ↦ ?_
  rw [(p n).map_smul_univ (fun i ↦ a (b i)) (fun i ↦ e (b i))]
  simp [hc, smul_eq_mul, mul_comm]

private theorem series_norm (n : ℕ) : ‖series p n‖ ≤ 2 ^ n * ‖p n‖ := by
  apply ContinuousMultilinearMap.opNorm_le_bound (by positivity)
  intro v
  rw [series_apply]
  refine (norm_sum_le _ _).trans ?_
  calc
    _ ≤ ∑ _ : Fin n → Bool, ‖p n‖ * ∏ i, ‖v i‖ := by
      apply Finset.sum_le_sum
      intro b _
      rw [norm_mul, Complex.norm_real, norm_prod]
      apply mul_le_mul _ _ (by positivity) (norm_nonneg _)
      · apply (p n).unit_le_opNorm
        refine (pi_norm_le_iff_of_nonneg zero_le_one).mpr fun i ↦ ?_
        cases h : b i <;> simp [e, Prod.norm_def]
      · refine Finset.prod_le_prod₀ (fun _ _ ↦ norm_nonneg _) fun i _ ↦ ?_
        cases h : b i <;> simp [coord, Prod.norm_def]
    _ = _ := by simp [mul_assoc]

private theorem series_radius (h : 0 < p.radius) : 0 < (series p).radius := by
  obtain ⟨r, h₀, hr⟩ := ENNReal.lt_iff_exists_nnreal_btwn.mp h
  have hr' : 0 < r := ENNReal.coe_pos.mp h₀
  obtain ⟨C, _, hC⟩ := p.norm_mul_pow_le_of_lt_radius hr
  refine lt_of_lt_of_le (by positivity : (0 : ℝ≥0∞) < ↑(r / 2))
    ((series p).le_radius_of_bound C ?_)
  intro n
  refine (mul_le_mul_of_nonneg_right (series_norm p n) (by positivity)).trans ?_
  rw [mul_comm _ ‖p n‖, mul_assoc, ← mul_pow, NNReal.coe_div, NNReal.coe_ofNat,
    mul_div_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0)]
  exact hC n

/-- A real analytic function of two real variables extends locally to a
holomorphic function of two complex variables. -/
theorem extendAt {f : ℝ × ℝ → ℝ} {x : ℝ × ℝ} (h : AnalyticAt ℝ f x) :
    ∃ F : ℂ × ℂ → ℂ, AnalyticAt ℂ F (x.1, x.2) ∧
      ∀ᶠ z : ℝ × ℝ in 𝓝 x, F (z.1, z.2) = (f z : ℂ) := by
  obtain ⟨p, r, hp⟩ := h
  let w : ℂ × ℂ := (x.1, x.2)
  let F (u : ℂ × ℂ) := ∑' n, series p n (fun _ ↦ u - w)
  refine ⟨F, ?_, ?_⟩
  · refine ⟨series p, (series p).radius, le_rfl, series_radius p (hp.r_pos.trans_le hp.r_le), ?_⟩
    intro u hu
    change HasSum _ (F (w + u))
    simp only [F, add_sub_cancel_left]
    exact ((series p).summable hu).hasSum
  · filter_upwards [hp.eventually_hasSum_sub] with z hz
    have he : ((z.1, z.2) : ℂ × ℂ) - w = ((↑(z - x).1, ↑(z - x).2) : ℂ × ℂ) := by
      ext <;> simp [w]
    simp only [F, he, series_real, ← Complex.ofReal_tsum, hz.tsum_eq]

/-- Complexification at a point of the transverse axis. -/
theorem extend {f : ℝ × ℝ → ℝ} {c : ℝ} (h : AnalyticAt ℝ f (0, c)) :
    ∃ F : ℂ × ℂ → ℂ, AnalyticAt ℂ F (0, (c : ℂ)) ∧
      ∀ᶠ z : ℝ × ℝ in 𝓝 (0, c), F (z.1, z.2) = (f z : ℂ) := by
  simpa only [Complex.ofReal_zero] using extendAt h

end
end UnivariateML.ComplexifyPair
