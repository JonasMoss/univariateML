module

public import Asymptotics.Families.PearsonIVCollapseFit
public import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV and the inverse gamma endpoint

Write the skew as −e/d where e is the orientation and d tends to
zero through positive values. The scale d w leaves a nontrivial
limit at w positive. Removing the angle's constant π/2 leaves a
penalty which tends to w/y on the supported side. At the threshold,
a lower bound on this penalty controls even moving residuals.

## Deviations

This is an unnormalized pointwise kernel limit for fixed power.
At simultaneous collapse of w and y the bound requires a separate
modal comparison, so that corner is excluded here.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {ι : Type*} {l : Filter ι} {d w y : ι → ℝ} {m a b : ℝ}

def gap (d w y : ℝ) := (π / 2 - arctan (y / (d * w))) / d

def factor (m d w y : ℝ) := exp (-log ((d * w) ^ 2 + y ^ 2) * m - gap d w y)

def endpoint (m w y : ℝ) := if 0 < y then exp (-log (y ^ 2) * m - w / y) else 0

theorem gap_pos {d : ℝ} (hd : 0 < d) (w y : ℝ) : 0 < gap d w y :=
  div_pos (sub_pos.mpr (arctan_mem_Ioo _).2) hd

theorem gap_limit (hd : Tendsto d l (𝓝[>] 0)) (hw : Tendsto w l (𝓝 a))
    (hp : ∀ᶠ i in l, 0 < w i) (hy : Tendsto y l (𝓝 b)) (hb : 0 < b) :
    Tendsto (fun i ↦ gap (d i) (w i) (y i)) l (𝓝 (a / b)) := by
  let u (i : ι) := (d i * w i) / y i
  obtain ⟨hd',hdp⟩ := tendsto_nhdsWithin_iff.mp hd
  have hu : Tendsto u l (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · have h := (hd'.mul hw).div hy hb.ne'
      rw [zero_mul, zero_div] at h
      exact h
    filter_upwards [hdp,hp,hy.eventually (eventually_gt_nhds hb)] with i hi hj hk
    exact div_pos (mul_pos hi hj) hk
  have hl : Tendsto (fun z ↦ z⁻¹ * arctan z) (𝓝[>] 0) (𝓝 1) := by
    simpa [smul_eq_mul] using (hasDerivAt_arctan 0).tendsto_slope_zero_right
  simpa only [one_mul] using (((hl.comp hu).mul (hw.div hy hb.ne')).congr'
    (f₂ := fun i ↦ gap (d i) (w i) (y i)) (by
      filter_upwards [hdp,hp,hy.eventually (eventually_gt_nhds hb)] with i hi hj hk
      have hi' : 0 < d i := hi
      have he := arctan_inv_of_pos (div_pos (mul_pos hi' hj) hk)
      rw [inv_div] at he
      simp only [Function.comp_apply, u, gap, he, Pi.div_apply]
      field_simp
      ring))

private theorem gap_bound {d w : ℝ} (hd : 0 < d) (hw : 0 < w) (y : ℝ) :
    w / √((d*w)^2 + y^2) ≤ gap d w y := by
  have h := sin_le (sub_nonneg.mpr (arctan_mem_Ioo (y/(d*w))).2.le)
  rw [sin_pi_div_two_sub, cos_arctan, show 1 + (y/(d*w))^2 =
    ((d*w)^2 + y^2)/(d*w)^2 by field_simp, sqrt_div (by positivity), sqrt_sq (by positivity)] at h
  unfold gap
  rw [le_div_iff₀ hd]
  convert h using 1
  field_simp

private theorem zero_limit (hd : Tendsto d l (𝓝[>] 0)) (hw : Tendsto w l (𝓝 a))
    (hp : ∀ᶠ i in l, 0 < w i) (hy : Tendsto y l (𝓝 0)) (ha : 0 < a) (m : ℝ) :
    Tendsto (fun i ↦ factor m (d i) (w i) (y i)) l (𝓝 0) := by
  let r (i : ι) := √((d i * w i)^2 + y i^2)
  obtain ⟨hd',hdp⟩ := tendsto_nhdsWithin_iff.mp hd
  have hr : Tendsto r l (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · simpa using (((hd'.mul hw).pow 2).add (hy.pow 2)).sqrt
    filter_upwards [hdp,hp] with i hi hj
    have hi' : 0 < d i := hi
    exact sqrt_pos.mpr (by positivity)
  have hh : Tendsto (fun i ↦ r i * log (r i) * (-2*m) - w i) l (𝓝 (-a)) := by
    simpa using (((continuous_mul_log.tendsto 0).comp
      (tendsto_nhds_of_tendsto_nhdsWithin hr)).mul_const (-2*m)).sub hw
  refine tendsto_exp_atBot.comp (tendsto_atBot_mono' l ?_
    (Tendsto.neg_mul_atTop (neg_neg_of_pos ha) hh (tendsto_inv_nhdsGT_zero.comp hr)))
  filter_upwards [hdp,hp] with i hi hj
  have hi' : 0 < d i := hi
  have hr' : 0 < r i := sqrt_pos.mpr (by positivity)
  have he := gap_bound hi' hj (y i)
  change _ ≤ _ * (r i)⁻¹
  rw [show (r i * log (r i) * (-2*m) - w i) * (r i)⁻¹ =
    log (r i) * (-2*m) - w i / r i by field_simp]
  unfold r
  rw [log_sqrt (by positivity)]
  linarith

theorem factor_limit (hd : Tendsto d l (𝓝[>] 0)) (hw : Tendsto w l (𝓝 a))
    (hp : ∀ᶠ i in l, 0 < w i) (hy : Tendsto y l (𝓝 b)) (hne : b = 0 → 0 < a) (m : ℝ) :
    Tendsto (fun i ↦ factor m (d i) (w i) (y i)) l (𝓝 (endpoint m a b)) := by
  by_cases hb : b = 0
  · subst b
    simpa [endpoint] using zero_limit hd hw hp hy (hne rfl) m
  obtain ⟨hd',hdp⟩ := tendsto_nhdsWithin_iff.mp hd
  have hq : Tendsto (fun i ↦ -log ((d i * w i)^2 + y i^2) * m) l (𝓝 (-log (b^2) * m)) := by
    have hh : Tendsto (fun i ↦ (d i * w i)^2 + y i^2) l (𝓝 (b^2)) := by
      simpa using ((hd'.mul hw).pow 2).add (hy.pow 2)
    exact (hh.log (by positivity)).neg.mul_const _
  rcases lt_or_gt_of_ne hb with h|h
  · rw [endpoint, ite_eq_right h.not_gt]
    apply tendsto_exp_atBot.comp
    apply tendsto_atBot.mpr
    intro B
    have ht := tendsto_inv_nhdsGT_zero.comp hd
    filter_upwards [hdp,hp,hy.eventually (eventually_lt_nhds h),hq.eventually
      (eventually_lt_nhds (lt_add_one _)),ht.eventually
      (eventually_gt_atTop ((-log (b^2) * m + 1 - B)/(π/2)))] with i hi hj hk hl hm
    have hi' : 0 < d i := hi
    have ha := arctan_strictMono (div_neg_of_neg_of_pos hk (mul_pos hi' hj))
    rw [arctan_zero] at ha
    have hc := mul_neg_of_neg_of_pos ha (inv_pos.mpr hi')
    have hh := (div_lt_iff₀ (by positivity : 0 < π/2)).mp hm
    simp only [Function.comp_apply] at hh
    dsimp only [gap]
    rw [div_eq_mul_inv]
    linarith
  rw [endpoint, ite_eq_left h]
  exact (hq.sub (gap_limit hd hw hp hy h)).rexp

end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
