module

public import Asymptotics.Families.EdgeCompact
public import Asymptotics.Families.EdgePhysical
public import Asymptotics.Families.EdgeStrict

set_option linter.style.header false

/-! # Local upper envelopes for the mixed log likelihood

Move each residual toward zero by the neighborhood radius, increase
each width by that radius, and decrease the total width by twice the
radius. At a vanishing width the enlarged kernel tends to zero on the
excluded side. The mixed logarithm then has an integrable bound even
when the proposed density is zero.

## Deviations

The total width is positive. Strict negativity at the center of the
neighborhood is assumed, and the radii may depend on the center.
-/

public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ} {c x d a b w δ : ℝ}

private theorem RadialLoss.tail_top (h : RadialLoss L φ c) : Tendsto φ atTop atTop := by
  obtain ⟨A, B, hA, ht⟩ := h.tail
  have hq := (tendsto_pow_atTop (α := ℝ) (by norm_num : (2 : ℕ) ≠ 0)).atTop_div_const two_pos
  have hh := (tendsto_log_atTop.comp (tendsto_atTop_add_const_left _ 1 hq)).const_mul_atTop
    (show 0 < A by linarith)
  refine tendsto_atTop_mono' _ ?_ (tendsto_atTop_add_const_right _ (-B) hh)
  filter_upwards [eventually_ge_atTop (0 : ℝ)] with y hy
  exact sub_le_iff_le_add'.mpr (ht y hy)

private noncomputable def faceFactor (φ : ℝ → ℝ) (x w : ℝ) :=
  if w = 0 ∧ 0 < x then 0 else exp (-φ (max x 0 / w))

private noncomputable def wideFactor (φ : ℝ → ℝ) (x w δ : ℝ) :=
  exp (-φ (max (x - δ) 0 / (w + δ)))

private theorem RadialLoss.factor_limit (h : RadialLoss L φ c) (x w : ℝ) :
    Tendsto (wideFactor φ x w) (𝓝[>] 0) (𝓝 (faceFactor φ x w)) := by
  by_cases hw : w = 0
  · subst w
    by_cases hx : 0 < x
    · rw [faceFactor, ite_eq_left ⟨rfl,hx⟩]
      have hq : Tendsto (fun δ : ℝ ↦ max (x - δ) 0 / (0 + δ)) (𝓝[>] 0) atTop := by
        apply tendsto_atTop_mono' _ _ (tendsto_inv_nhdsGT_zero.const_mul_atTop (half_pos hx))
        filter_upwards [self_mem_nhdsWithin,
          mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (half_pos hx))] with δ hδ hd
        rw [zero_add, ← div_eq_mul_inv]
        exact div_le_div_of_nonneg_right
          (le_trans (by linarith [mem_Iio.mp hd]) (le_max_left _ _)) (mem_Ioi.mp hδ).le
      exact tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp (h.tail_top.comp hq))
    · apply tendsto_const_nhds.congr'
      filter_upwards [self_mem_nhdsWithin] with δ hδ
      have hle : x - δ ≤ 0 := sub_nonpos.mpr ((le_of_not_gt hx).trans (mem_Ioi.mp hδ).le)
      simp [wideFactor, faceFactor, hx, max_eq_right hle]
  have he : ContinuousAt (wideFactor φ x w) 0 := by
    have hφ := h.cont
    unfold wideFactor
    fun_prop (disch := simp [hw])
  simpa [wideFactor, faceFactor, hw] using he.continuousWithinAt (s := Ioi 0) |>.tendsto

private theorem RadialLoss.factor_le (h : RadialLoss L φ c) {y v : ℝ}
    (hv : 0 ≤ v) (hy : x - δ ≤ y) (hw : v ≤ w + δ) :
    faceFactor φ y v ≤ wideFactor φ x w δ := by
  rw [faceFactor, wideFactor]
  split
  · exact (exp_pos _).le
  next he =>
    apply exp_le_exp.mpr
    apply neg_le_neg
    have hle : max (x - δ) 0 / (w + δ) ≤ max y 0 / v := by
      rcases hv.eq_or_lt with hv|hv
      · have hy' := le_of_not_gt (fun hpos ↦ he ⟨hv.symm, hpos⟩)
        rw [max_eq_right (hy.trans hy'), zero_div, max_eq_right hy', zero_div]
      exact (div_le_div_of_nonneg_right (max_le_max hy le_rfl) (hv.le.trans hw)).trans
        (div_le_div_of_nonneg_left (le_max_right _ _) hv hw)
    exact h.mono (div_nonneg (le_max_right _ _) (hv.trans hw))
      (div_nonneg (le_max_right _ _) hv) hle

private theorem physical_factors (φ : ℝ → ℝ) (c x d a b : ℝ) :
    physicalDensity φ c x d a b =
      c * exp (-log (a + b)) * faceFactor φ (x - d) b * faceFactor φ (d - x) a := by
  simp only [physicalDensity, physicalLog, faceFactor, sub_pos]
  simp only [sub_eq_add_neg, exp_add]
  split_ifs <;> first | tauto | ring

private noncomputable def wideDensity (φ : ℝ → ℝ) (c d a b δ x : ℝ) :=
  c * exp (-log (a + b - 2 * δ)) * wideFactor φ (x - d) b δ * wideFactor φ (d - x) a δ

private theorem RadialLoss.wide_limit (h : RadialLoss L φ c) (hw : 0 < a + b) (x d : ℝ) :
    Tendsto (fun δ ↦ wideDensity φ c d a b δ x) (𝓝[>] 0)
      (𝓝 (physicalDensity φ c x d a b)) := by
  have he : ContinuousAt (fun δ : ℝ ↦ c * exp (-log (a + b - 2 * δ))) 0 := by
    fun_prop (disch := simp [hw.ne'])
  rw [physical_factors]
  have ht := he.continuousWithinAt (s := Ioi 0) |>.tendsto
  simp only [mul_zero, sub_zero] at ht
  exact (ht.mul (h.factor_limit (x - d) b)).mul (h.factor_limit (d - x) a)

private theorem RadialLoss.wide_upper (h : RadialLoss L φ c)
    (hw : 0 < a + b - 2 * δ)
    (x : ℝ) {d' a' b' : ℝ} (hd : |d' - d| < δ)
    (ha' : |a' - a| < δ) (hb' : |b' - b| < δ) (hma : 0 ≤ a') (hmb : 0 ≤ b') :
    physicalDensity φ c x d' a' b' ≤ wideDensity φ c d a b δ x := by
  have hc := h.peak
  have hn (x w : ℝ) : 0 ≤ faceFactor φ x w := by unfold faceFactor; split <;> positivity
  rw [physical_factors, wideDensity]
  rw [abs_lt] at hd ha' hb'
  refine mul_le_mul (mul_le_mul ?_ (h.factor_le hmb (by linarith) (by linarith))
    (hn _ _) (by positivity)) (h.factor_le hma (by linarith) (by linarith))
    (hn _ _) (by unfold wideFactor; positivity)
  exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg (log_le_log hw
    (by linarith)))) hc.le

private theorem RadialLoss.wide_bound (h : RadialLoss L φ c) (ha : 0 ≤ a)
    (hb : 0 ≤ b) (hδ : 0 < δ) (hδ' : δ < (a + b) / 4) (x d : ℝ) :
    wideDensity φ c d a b δ x ≤ c * exp (-log ((a + b) / 2)) := by
  have hc := h.peak
  have hf (y w : ℝ) (hw : 0 ≤ w) : wideFactor φ y w δ ≤ 1 :=
    exp_le_one_iff.mpr (neg_nonpos.mpr (h.nonneg (div_nonneg (le_max_right _ _) (by positivity))))
  unfold wideDensity
  apply le_trans (mul_le_of_le_one_right (by unfold wideFactor; positivity) (hf _ _ ha))
  apply le_trans (mul_le_of_le_one_right (by positivity) (hf _ _ hb))
  exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg (log_le_log
    (by linarith) (by linarith)))) hc.le

theorem RadialLoss.mix_envelope (h : RadialLoss L φ c) {d a b : ℝ}
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hw : 0 < a + b)
    (hneg : (∫ x, mixLog (fun y ↦ physicalDensity φ c y d a b) L c x ∂halfLaw L c) < 0) :
    ∃ (U : Set (ℝ × ℝ × ℝ)) (g : ℝ → ℝ), IsOpen U ∧ (d, a, b) ∈ U ∧
      Measurable g ∧ Integrable g (halfLaw L c) ∧
      (∀ᵐ x ∂halfLaw L c, ∀ z ∈ U, 0 ≤ z.2.1 → 0 ≤ z.2.2 → 0 < z.2.1 + z.2.2 →
        mixLog (fun y ↦ physicalDensity φ c y z.1 z.2.1 z.2.2) L c x ≤ g x) ∧
      (∫ x, g x ∂halfLaw L c) < 0 := by
  let _ := h.probability
  let M := c * exp (-log ((a + b) / 2))
  let G := fun δ ↦ mixLog (wideDensity φ c d a b δ) L c
  let H := fun x ↦ log 2 + M / c + φ x
  let Q := fun y ↦ physicalDensity φ c y d a b
  have hc := h.peak
  have hm (δ : ℝ) : Measurable (G δ) := by
    have hφ := h.cont.measurable
    unfold G mixLog wideDensity wideFactor
    rw [funext h.density]
    fun_prop
  have hi : Integrable H (halfLaw L c) := (integrable_const _).add h.integrable
  have hs : ∀ᶠ δ in 𝓝[>] (0 : ℝ), 0 < δ ∧ δ < (a + b) / 4 :=
    Eventually.and self_mem_nhdsWithin
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by positivity)))
  have hbnd : ∀ᶠ δ in 𝓝[>] (0 : ℝ), ∀ᵐ x ∂halfLaw L c, ‖G δ x‖ ≤ H x := by
    filter_upwards [hs] with δ hd
    simp only [Real.norm_eq_abs]
    exact h.mixLog_bound (fun x ↦ by unfold wideDensity wideFactor; positivity)
      (fun x ↦ h.wide_bound ha hb hd.1 hd.2 x d)
  have ht : Tendsto (fun δ ↦ ∫ x, G δ x ∂halfLaw L c) (𝓝[>] 0)
      (𝓝 (∫ x, mixLog Q L c x ∂halfLaw L c)) := by
    apply tendsto_integral_filter_of_dominated_convergence H
      (Eventually.of_forall fun δ ↦ (hm δ).aestronglyMeasurable) hbnd hi
    filter_upwards with x
    have hp : 0 < halfDensity L c x := mul_pos hc (exp_pos _)
    have hq := h.physical_nonneg x d a b
    exact ((tendsto_const_nhds.add ((h.wide_limit hw x d).div_const _)).div_const _).log
      (by positivity)
  obtain ⟨δ, ⟨hd, hd'⟩, hbd, hlt⟩ := (hs.and (hbnd.and (ht.eventually (gt_mem_nhds hneg)))).exists
  let U := {z : ℝ × ℝ × ℝ | |z.1 - d| < δ ∧ |z.2.1 - a| < δ ∧ |z.2.2 - b| < δ}
  have ho : IsOpen U := by
    have hopen (f : ℝ × ℝ × ℝ → ℝ) (hf : Continuous f) (r : ℝ) :
        IsOpen {z | |f z - r| < δ} := isOpen_lt (hf.sub continuous_const).abs continuous_const
    exact (hopen _ continuous_fst d).inter ((hopen _ continuous_snd.fst a).inter
      (hopen _ continuous_snd.snd b))
  refine ⟨U, G δ, ho, by simp [U, hd], hm δ, hi.mono' (hm δ).aestronglyMeasurable hbd, ?_, hlt⟩
  filter_upwards with x z hz hza hzb _
  have hp : 0 < halfDensity L c x := mul_pos hc (exp_pos _)
  have hq := h.physical_nonneg x z.1 z.2.1 z.2.2
  apply log_le_log (by positivity)
  exact div_le_div_of_nonneg_right (add_le_add_right
    (div_le_div_of_nonneg_right
      (h.wide_upper (by linarith) x hz.1 hz.2.1 hz.2.2 hza hzb) hp.le) _) zero_le_two

end Asymptotics.ThinEdge
