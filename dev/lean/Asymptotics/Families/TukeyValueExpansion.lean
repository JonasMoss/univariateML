module

public import Asymptotics.Families.TukeyScoreExpansion
public import Asymptotics.Families.TukeyStrongGap
import Asymptotics.Local.MovingSupport

set_option linter.style.header false

/-!
# Quadratic expansion of the Tukey log likelihood gain

A bound on the mean Hessian error throughout a smooth window controls the
Taylor remainder for the total log likelihood along each segment from truth.

## Deviations

The gain uses real logarithms. The smooth window guarantees positive density
for every observation along each segment considered here.
-/

@[expose] public section

open Real Set MeasureTheory
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V} {D : Set V}

local notation "op" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

noncomputable def logGain (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (q : V) :=
  sampleLogLikelihood s (fun x z ↦ Real.log (density x z)) n ω q -
  sampleLogLikelihood s (fun x z ↦ Real.log (density x z)) n ω p

theorem SmoothWindow.value_expansion {n : ℕ} {ω : Ω} {r ε : ℝ} (s : IIDSample P (law p))
    (hw : SmoothWindow p D r (fun i : Fin n ↦ s.obs i ω)) (hn : 0 < n)
    (hε : 0 ≤ ε)
    (hh : ∀ z : V, ‖z - p‖ ≤ r → ‖meanHessian s n ω z + op (information p)‖ ≤ ε)
    {q : V} (hq : ‖q - p‖ ≤ r) :
    let x := Real.sqrt (n : ℝ) • (q - p)
    |logGain s n ω q - ⟪normalizedScore s (gradient p) n ω, x⟫_ℝ +
      ⟪op (information p) x, x⟫_ℝ / 2| ≤ ε * ‖x‖ ^ 2 := by
  intro x
  let y (t : ℝ) := p + t • (q - p)
  let data (i : Fin n) := s.obs i ω
  let f (t : ℝ) := ∑ i, log (density (data i) (y t))
  let g (t : ℝ) := (n : ℝ) * ⟪q - p, averageScore data (y t)⟫_ℝ
  let h (t : ℝ) := ⟪meanHessian s n ω (y t) x, x⟫_ℝ
  have seg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : ‖y t - p‖ ≤ r := by
    rw [show y t - p = t • (q - p) by simp [y], norm_smul, Real.norm_of_nonneg ht.1]
    exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hq
  have dy (t : ℝ) : HasDerivAt y (q - p) t := by
    simpa [y] using ((hasDerivAt_id' t).smul_const (q - p)).const_add p
  have hf (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt f (g t) t := by
    apply ((hw.sum_derivative (seg t ht)).comp_hasDerivAt t (dy t)).congr_deriv
    have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
    unfold g
    rw [innerSL_apply_apply, averageScore, real_inner_smul_right,
      mul_inv_cancel_left₀ hn'.ne']
    exact real_inner_comm _ _
  have hg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt g (h t) t := by
    have hs := (hw.score_derivative s (seg t ht)).comp_hasDerivAt t (dy t)
    apply (((innerSL ℝ (q - p)).hasFDerivAt.comp_hasDerivAt t hs).const_mul
      (n : ℝ)).congr_deriv
    unfold h
    rw [innerSL_apply_apply, show x = Real.sqrt (n : ℝ) • (q - p) from rfl,
      map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc,
      ← sq, Real.sq_sqrt (by positivity), real_inner_comm]
  have hb (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      |h t - -⟪op (information p) x, x⟫_ℝ| ≤ ε * ‖x‖ ^ 2 := by
    let A := meanHessian s n ω (y t) + op (information p)
    have ha := (A.le_opNorm x).trans (mul_le_mul_of_nonneg_right (hh _ (seg t ht)) (norm_nonneg x))
    unfold h
    rw [sub_neg_eq_add, ← inner_add_left, sq, ← mul_assoc]
    exact (abs_real_inner_le_norm (A x) x).trans (mul_le_mul_of_nonneg_right ha (norm_nonneg x))
  have hr := MovingSupport.scalar_segment_remainder (mul_nonneg hε (sq_nonneg _)) hf hg hb
  have hgain : logGain s n ω q = f 1 - f 0 := by
    rw [logGain, sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin]
    simp only [finLogLikelihood, f, y, data, one_smul, add_sub_cancel, zero_smul, add_zero]
  have hg0 : ⟪normalizedScore s (gradient p) n ω, x⟫_ℝ = g 0 := by
    rw [normalizedScore_eq_averageScore, show x = Real.sqrt (n : ℝ) • (q - p) from rfl,
      real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← sq,
      Real.sq_sqrt (by positivity), real_inner_comm]
    simp only [g, y, data, zero_smul, add_zero]
  rw [hgain, hg0]
  rwa [neg_div, sub_neg_eq_add] at hr

end Asymptotics.TukeyLambdaRegular.Seam

end
