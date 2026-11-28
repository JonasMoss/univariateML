module

public import Mathlib.Analysis.Calculus.DSlope
public import Mathlib.Analysis.Analytic.Order
public import Mathlib.Analysis.Analytic.Constructions
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
public import Mathlib.MeasureTheory.Integral.Bochner.Set

import Mathlib.Tactic

set_option linter.style.header false

/-! Analytic continuation of the Laplace kernel for the held-scale
Student shape score. The value at zero is assigned by divided difference. -/

@[expose] public section

open Real Set Filter MeasureTheory
open scoped Topology

namespace UnivariateML.AE16Laplace

noncomputable section

/-- Twice the per-observation kernel, with squared standardized residual `r`. -/
def shapeKernel (r t : ℝ) : ℝ :=
  2 / (1 + exp (-t)) + (r - 1) * exp (-r*t) +
    dslope (fun u : ℝ ↦ exp (-r*u)) 0 t

theorem shapeKernel_eq {r t : ℝ} (ht : t ≠ 0) :
    shapeKernel r t =
      2 / (1 + exp (-t)) + (r - 1) * exp (-r*t) - (1 - exp (-r*t)) / t := by
  rw [shapeKernel, dslope_of_ne _ ht, slope_def_field]
  simp only [mul_zero, exp_zero, sub_zero]
  ring

private theorem analytic_shapeKernel (r t : ℝ) : AnalyticAt ℝ (shapeKernel r) t := by
  have hr : AnalyticAt ℝ (fun u : ℝ ↦ exp (-r*u)) t :=
    (analyticAt_const.mul analyticAt_id).rexp'
  have hs : AnalyticAt ℝ (fun u : ℝ ↦ exp (-u)) t := analyticAt_id.neg.rexp'
  have hd : AnalyticAt ℝ (fun u : ℝ ↦ 1 + exp (-u)) t := analyticAt_const.add hs
  exact ((analyticAt_const.div hd (by positivity)).add
    (analyticAt_const.mul hr)).add (hr.dslope 0)

private theorem kernel_four_positive {r : ℝ} (hr : 0 ≤ r) : 0 < shapeKernel r 4 := by
  rw [shapeKernel_eq (by norm_num : (4 : ℝ) ≠ 0)]
  have hExp : exp (-r * 4) ≤ 1 := exp_le_one_iff.mpr (by linarith)
  have hLower : -1 ≤ (r - 1) * exp (-r * 4) := by
    nlinarith [mul_nonneg hr (exp_pos (-r * 4)).le]
  have hE : exp (-4 : ℝ) ≤ 1/5 := by
    rw [exp_neg, ← one_div]
    exact one_div_le_one_div_of_le (by norm_num) (by linarith [add_one_le_exp (4 : ℝ)])
  have hLogistic : (3:ℝ)/2 ≤ 2 / (1 + exp (-4)) := by
    apply (le_div_iff₀ (by positivity)).2
    linarith
  linarith [exp_pos (-r*4)]

/-- The heterogeneous kernel is analytic through zero and is nonzero at
a common positive argument, also when some residuals are zero. -/
theorem analytic_nontrivial_sum {n : ℕ} (hn : 0 < n) (r : Fin n → ℝ)
    (hr : ∀ i, 0 ≤ r i) :
    (∀ t, AnalyticAt ℝ (fun u ↦ ∑ i, shapeKernel (r i) u) t) ∧
      0 < ∑ i, shapeKernel (r i) 4 := by
  refine ⟨fun t ↦ Finset.analyticAt_fun_sum _ (fun i _ ↦ analytic_shapeKernel (r i) t), ?_⟩
  exact Finset.sum_pos (fun i _ ↦ kernel_four_positive (hr i))
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩

/-- The first nonzero analytic term fixes the sign on a positive collar,
even if any prescribed initial Taylor coefficients vanish. -/
theorem eventually_signed_sum {n : ℕ} (hn : 0 < n) (r : Fin n → ℝ)
    (hr : ∀ i, 0 ≤ r i) :
    (∀ᶠ t in 𝓝[>] (0 : ℝ), 0 < ∑ i, shapeKernel (r i) t) ∨
      (∀ᶠ t in 𝓝[>] (0 : ℝ), (∑ i, shapeKernel (r i) t) < 0) := by
  let K := fun t ↦ ∑ i, shapeKernel (r i) t
  obtain ⟨hA,hP⟩ := analytic_nontrivial_sum hn r hr
  have hAnalytic : AnalyticAt ℝ K 0 := hA 0
  have hOrder : analyticOrderAt K 0 ≠ ⊤ := by
    intro h
    have hAll : AnalyticOnNhd ℝ K univ := fun t _ ↦ hA t
    exact hP.ne' (hAll.eqOn_zero_of_preconnected_of_eventuallyEq_zero
      isPreconnected_univ (mem_univ 0) (analyticOrderAt_eq_top.mp h) (mem_univ 4))
  obtain ⟨g,hg,hg0,hEq⟩ := hAnalytic.analyticOrderAt_ne_top.mp hOrder
  have hFactor := hEq.filter_mono (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  have hCont := hg.continuousAt.continuousWithinAt (s := Ioi (0 : ℝ))
  rcases lt_or_gt_of_ne hg0 with hNeg | hPos
  · right
    filter_upwards [hFactor, hCont.eventually_lt_const hNeg,
      self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht he hz
    change K t < 0
    rw [ht, sub_zero, smul_eq_mul]
    exact mul_neg_of_pos_of_neg (pow_pos hz _) he
  · left
    filter_upwards [hFactor, hCont.eventually_const_lt hPos,
      self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht he hz
    change 0 < K t
    rw [ht, sub_zero, smul_eq_mul]
    exact mul_pos (pow_pos hz _) he


/-- A strictly positive initial collar controls the sign of a Laplace
transform at large arguments. The kernel can have further sign changes. -/
theorem eventually_positive_transform {K : ℝ → ℝ} (hK : Continuous K)
    {b v₀ : ℝ} (hb : 0 < b) (hPos : ∀ t ∈ Ioo 0 b, 0 < K t)
    (hI : IntegrableOn (fun t ↦ exp (-v₀*t)*K t) (Ioi 0)) :
    ∀ᶠ v : ℝ in atTop, 0 < ∫ t in Ioi (0 : ℝ), exp (-v*t)*K t := by
  let a := b / 2
  let S := Ioi (0 : ℝ)
  let J := Ioo (0 : ℝ) a
  let g := fun t ↦ exp (-v₀*t)*K t
  let g₀ := J.indicator g
  let D := ∫ t in S, g₀ t
  let C := ∫ t in S, |g t|
  have ha : 0 < a := half_pos hb
  have hab : a < b := by dsimp [a]; linarith
  have hi₀ : IntegrableOn g₀ S := by
    apply ((hI.mono_set (show J ⊆ S from fun _ h ↦ h.1)).integrable_indicator
      measurableSet_Ioo).integrableOn
  have hiAbs : IntegrableOn (fun t ↦ |g t|) S := hI.abs
  have hD : 0 < D := by
    unfold D
    rw [integral_pos_iff_support_of_nonneg_ae _ hi₀]
    · have hSub : J ⊆ Function.support g₀ := by
        intro t ht
        simp only [Function.mem_support, g₀, Set.indicator_of_mem ht]
        exact (mul_pos (exp_pos _) (hPos t ⟨ht.1,ht.2.trans hab⟩)).ne'
      apply lt_of_lt_of_le _ (measure_mono hSub)
      rw [Measure.restrict_apply measurableSet_Ioo,
        inter_eq_left.mpr (show J ⊆ S from fun _ h ↦ h.1), Real.volume_Ioo, sub_zero]
      exact ENNReal.ofReal_pos.mpr ha
    · exact ae_of_all _ fun t ↦ by
        by_cases ht : t ∈ J
        · simp only [g₀, Set.indicator_of_mem ht]
          exact (mul_pos (exp_pos _) (hPos t ⟨ht.1,ht.2.trans hab⟩)).le
        · simp [g₀, ht]
  have hLim : Tendsto (fun v : ℝ ↦ C * exp ((v-v₀)*(a-b))) atTop (𝓝 0) := by
    have ht : Tendsto (fun v : ℝ ↦ v-v₀) atTop atTop :=
      by simpa only [sub_eq_add_neg, id_eq] using tendsto_atTop_add_const_right atTop (-v₀) tendsto_id
    simpa using (tendsto_exp_atBot.comp (ht.atTop_mul_const_of_neg (sub_neg.mpr hab))).const_mul C
  filter_upwards [eventually_ge_atTop v₀, hLim.eventually_lt_const hD] with v hv hSmall
  let W := fun t ↦ exp (-(v-v₀)*t)
  let A := W a
  let B := W b
  have hW : Antitone W := fun x y hxy ↦
    exp_le_exp.mpr (mul_le_mul_of_nonpos_left hxy (by linarith))
  have hMul (t : ℝ) : W t * g t = exp (-v*t)*K t := by
    dsimp [W,g]
    rw [← mul_assoc, ← exp_add]
    congr 2
    ring
  have iV : IntegrableOn (fun t ↦ W t * g t) S := by
    have hCW : Continuous W := by dsimp [W]; fun_prop
    have hCG : Continuous g := ((continuous_const.mul continuous_id).rexp).mul hK
    apply Integrable.mono hI ((hCW.mul hCG).aestronglyMeasurable)
    apply (ae_restrict_iff' measurableSet_Ioi).2
    exact ae_of_all _ fun t ht ↦ by
      change ‖W t * g t‖ ≤ ‖g t‖
      rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_mul, abs_of_pos (show 0 < W t from exp_pos _)]
      have ht₀ : 0 < t := ht
      have ht' : W t ≤ 1 := (hW ht₀.le).trans_eq (by simp [W])
      exact mul_le_of_le_one_left (abs_nonneg _) ht'
  have hBound : ∀ᵐ t ∂volume.restrict S, A*g₀ t - B*|g t| ≤ W t*g t := by
    apply (ae_restrict_iff' measurableSet_Ioi).2
    refine ae_of_all _ fun t ht ↦ ?_
    have ht' : 0 < t := ht
    have hTail : 0 ≤ B*|g t| := mul_nonneg (exp_pos _).le (abs_nonneg _)
    by_cases hj : t ∈ J
    · simp only [g₀, Set.indicator_of_mem hj]
      exact (sub_le_self _ hTail).trans
        (mul_le_mul_of_nonneg_right (hW hj.2.le)
          (mul_pos (exp_pos _) (hPos t ⟨hj.1,hj.2.trans hab⟩)).le)
    simp only [g₀, Set.indicator_of_notMem hj, mul_zero, zero_sub]
    by_cases htb : t < b
    · exact (neg_nonpos.mpr hTail).trans
        (mul_pos (exp_pos _) (mul_pos (exp_pos _) (hPos t ⟨ht',htb⟩))).le
    · have hh := mul_le_mul_of_nonneg_right (hW (le_of_not_gt htb)) (abs_nonneg (g t))
      exact (neg_le_neg hh).trans (by
        rw [← mul_neg]
        exact mul_le_mul_of_nonneg_left (neg_abs_le _) (exp_pos _).le)
  have hInt := integral_mono_ae ((hi₀.const_mul A).sub (hiAbs.const_mul B)) iV hBound
  simp only [Pi.sub_apply] at hInt
  rw [integral_sub (hi₀.const_mul A) (hiAbs.const_mul B),
    integral_const_mul, integral_const_mul] at hInt
  change A*D-B*C ≤ _ at hInt
  have hBA : B = A * exp ((v-v₀)*(a-b)) := by
    dsimp [A,B,W]
    rw [← exp_add]
    congr 1
    ring
  have hLower : 0 < A*D-B*C := by
    rw [hBA, show A * exp ((v-v₀)*(a-b)) * C = A * (C * exp ((v-v₀)*(a-b))) by ring,
      ← mul_sub]
    exact mul_pos (exp_pos _) (sub_pos.mpr hSmall)
  simpa only [hMul] using hLower.trans_le hInt

end

end UnivariateML.AE16Laplace

end
