module

public import UnivariateML.Family.SS3HeldMomentsShape
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Differentiability of the finite skew Student charts -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3VariableShape

open TwoPieceStudent SS3HeldShapeSkew SS3HeldMomentsShape

variable {n : ℕ}

private theorem diff_Gamma {s : ℝ} (hs : 0 < s) : DifferentiableAt ℝ Gamma s :=
  differentiableAt_Gamma fun k ↦ by
    have h : 0 ≤ (k : ℝ) := by positivity
    linarith

private theorem diff_Gamma_arg (a : ℝ) {q : ℝ} (ha : 0 < (q+a)/2) :
    DifferentiableAt ℝ (fun t : ℝ ↦ Gamma ((t+a)/2)) q := by
  change DifferentiableAt ℝ (Gamma ∘ fun t : ℝ ↦ (t+a)/2) q
  exact (diff_Gamma ha).comp q (by fun_prop)

/-- The half-mean factor is differentiable throughout the Student moment chart. -/
theorem halfMoment_differentiableAt {q : ℝ} (hq : 1 < q) :
    DifferentiableAt ℝ halfMoment q := by
  unfold halfMoment
  have h₁ := diff_Gamma_arg (-1) (by linarith : 0 < (q+(-1))/2)
  have h₂ := diff_Gamma_arg 0 (by linarith : 0 < (q+0)/2)
  simp only [add_zero, ← sub_eq_add_neg] at h₁ h₂
  exact h₁.div (h₂.const_mul _) (mul_pos (sqrt_pos.2 pi_pos)
    (Gamma_pos_of_pos (by linarith : 0 < q/2))).ne'

private theorem logPeak_differentiableAt {q : ℝ} (hq : 0 < q) :
    DifferentiableAt ℝ logPeak q := by
  unfold logPeak TDist.logNormalizer
  have h₁ := (diff_Gamma_arg 1 (by positivity : 0 < (q+1)/2)).log
    (Gamma_pos_of_pos (by positivity : 0 < (q+1)/2)).ne'
  have h₂ := (diff_Gamma_arg 0 (by positivity : 0 < (q+0)/2)).log
    (Gamma_pos_of_pos (by positivity : 0 < (q+0)/2)).ne'
  simp only [add_zero] at h₂
  have hπ : DifferentiableAt ℝ (fun t : ℝ ↦ log (t*π)) q :=
    (differentiableAt_id.mul_const _).log (mul_pos hq pi_pos).ne'
  exact (((h₁.sub h₂).sub (hπ.div_const 2)).const_add _).add
    ((hasDerivAt_log hq.ne').differentiableAt.div_const 2)

/-- The finite product is differentiable along a differentiable chart
in shape, location, inverse denominator width and interior skew, including
when observations equal the join. -/
theorem value_differentiableAt {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (x : Fin n → ℝ) {q c u w : E → ℝ} {p : E}
    (hq : DifferentiableAt ℝ q p) (hc : DifferentiableAt ℝ c p)
    (hu : DifferentiableAt ℝ u p) (hw : DifferentiableAt ℝ w p)
    (hqp : 0 < q p) (hup : 0 < u p) (hwp : w p ∈ Ioo 0 1) :
    DifferentiableAt ℝ (fun t ↦ value x (q t) (w t) (c t,u t)) p := by
  let r (i : Fin n) (t : E) := (x i-c t)*u t
  change DifferentiableAt ℝ (fun t ↦ exp
    (n * (logPeak (q t)+log (u t)) - (q t+1)/2 * ∑ i, loss (w t) (r i t))) p
  apply differentiable_exp.differentiableAt.comp p
  have hsum : DifferentiableAt ℝ (fun t ↦ ∑ i, loss (w t) (r i t)) p := by
    apply DifferentiableAt.fun_sum
    intro i _
    exact SS3Sides.differentiableAt_loss ((hc.const_sub _).mul hu) hw
      hwp.1.ne' (sub_pos.mpr hwp.2).ne'
  have hP := (logPeak_differentiableAt hqp).comp p hq
  have hU := (hasDerivAt_log hup.ne').differentiableAt.comp p hu
  have hf : DifferentiableAt ℝ (fun t ↦ (q t+1)/2) p := by
    simpa only [div_eq_mul_inv] using (hq.add_const 1).mul_const ((2 : ℝ)⁻¹)
  exact ((hP.add hU).const_mul _).sub (hf.mul hsum)

/-- Standard deviation fixes a differentiable inverse width at every
interior shape and skew. -/
theorem inverseWidth_differentiableAt {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {q w : E → ℝ} {p : E} {σ : ℝ} (hq : DifferentiableAt ℝ q p)
    (hw : DifferentiableAt ℝ w p) (hqp : 2 < q p) (hwp : w p ∈ Icc 0 1) :
    DifferentiableAt ℝ (fun t ↦ inverseWidth (q t) σ (w t)) p := by
  have hA := (hq.sub_const 2).inv (sub_pos.mpr hqp).ne'
  have hM := (halfMoment_differentiableAt (show 1 < q p by linarith)).comp p hq
  have hZ := ((hw.const_mul 2).const_sub 1).pow 2
  have hV : DifferentiableAt ℝ (fun t ↦ varianceFraction (q t) (w t)) p := by
    unfold varianceFraction
    simp only [div_eq_mul_inv, one_mul]
    change DifferentiableAt ℝ
      (((fun t ↦ q t-2)⁻¹ - (halfMoment ∘ q)^2) * (fun t ↦ 1-2*w t)^2 +
        (w * fun t ↦ 1-w t) * (fun t ↦ q t-2)⁻¹) p
    exact ((hA.sub (hM.pow 2)).mul hZ).add ((hw.mul (hw.const_sub 1)).mul hA)
  change DifferentiableAt ℝ ((fun a : ℝ ↦ sqrt a/σ) ∘ fun t ↦ varianceFraction (q t) (w t)) p
  exact ((hasDerivAt_sqrt (varianceFraction_pos hqp hwp).ne').div_const σ).differentiableAt.comp p hV


/-- The shape-two face and every other finite positive-width profile
are joint limits when the limiting skew is interior. -/
theorem finite_shape_face {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {q c u w : ι → ℝ} {b y a z : ℝ} (hb : 0 < b) (ha : 0 < a) (hz : z ∈ Ioo 0 1)
    (hq : Tendsto q l (𝓝 b)) (hc : Tendsto c l (𝓝 y))
    (hu : Tendsto u l (𝓝 a)) (hw : Tendsto w l (𝓝 z)) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 (value x b z (y,a))) := by
  have hL (v r : ℝ) : loss v r = log (1 + (min r 0/v)^2 + (max r 0/(1-v))^2) := by
    by_cases h : r < 0
    · simp [loss,side,h,min_eq_left h.le,max_eq_right h.le]
    · simp [loss,side,h,min_eq_right (le_of_not_gt h),max_eq_left (le_of_not_gt h)]
  have hK (i : Fin n) :
      Tendsto (fun t ↦ loss (w t) ((x i-c t)*u t)) l (𝓝 (loss z ((x i-y)*a))) := by
    have hr := ((tendsto_const_nhds (x := x i)).sub hc).mul hu
    have hmin := ((hr.min (tendsto_const_nhds (x := 0))).div hw hz.1.ne').pow 2
    have hmax := ((hr.max (tendsto_const_nhds (x := 0))).div (hw.const_sub 1)
      (sub_pos.mpr hz.2).ne').pow 2
    simp_rw [hL]
    exact ((hmin.const_add 1).add hmax).log (by positivity)
  have hP := ((((logPeak_differentiableAt hb).continuousAt.tendsto.comp hq).add
    (hu.log ha.ne')).const_mul (n : ℝ))
  have hsum := ((hq.add_const 1).div_const 2).mul (tendsto_finsetSum Finset.univ fun i _ ↦ hK i)
  exact continuous_exp.continuousAt.tendsto.comp (hP.sub hsum)

end UnivariateML.SS3VariableShape
end
