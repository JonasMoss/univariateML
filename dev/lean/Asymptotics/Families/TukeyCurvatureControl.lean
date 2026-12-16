module

public import Asymptotics.Families.TukeyCurvatureAlgebra
public import Asymptotics.Families.TukeyCurvatureEnvelope
public import Asymptotics.Families.TukeyRatioBounds
public import Asymptotics.Families.TukeyFluxBounds

set_option linter.style.header false

/-! # Locally uniform curvature control for Tukey lambda

A finite collection of continuous coefficients has a common local upper
bound. Choose the singularity exponent strictly between the positive part
of the true shape and one half. The same exponent then works near truth.

## Deviations

The constants depend on the two directions and on the center. The
conclusion is local in the parameter and global in the probability rank.
-/

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V}

private theorem coeff_bound (f : V → ℝ) (h : ContinuousAt f p) :
    ∀ᶠ M in atTop, ∀ᶠ q in 𝓝 p, f q ≤ M := by
  filter_upwards [eventually_gt_atTop (f p)] with M hM
  exact (h.eventually (gt_mem_nhds hM)).mono fun _ hx ↦ le_of_lt hx

private theorem component_bounds (hs : 0 < p 1) (v : V) :
    ∀ᶠ M : ℝ in atTop, ∀ᶠ q in 𝓝 p,
      |v 1 / q 1| + |v 2| ≤ M ∧
      |v 1 / q 1| * |q 2 - 1| + |v 2| * (1 + |q 2 - 1|) ≤ M ∧
      fluxConstant q v ≤ M := by
  filter_upwards [
    coeff_bound (p := p) (fun q ↦ |v 1 / q 1| + |v 2|) (by fun_prop (disch := exact hs.ne')),
    coeff_bound (p := p) (fun q ↦ |v 1 / q 1| * |q 2 - 1| + |v 2| * (1 + |q 2 - 1|))
      (by fun_prop (disch := exact hs.ne')),
    coeff_bound (p := p) (fun q ↦ fluxConstant q v)
      (by unfold fluxConstant; fun_prop (disch := exact hs.ne'))] with M ha hc hf
  exact ha.and (hc.and hf)

theorem curvature_control (hs : 0 < p 1) (hl : p 2 < 1 / 2) (v w : V) :
    CurvatureControl p v w := by
  obtain ⟨b,hb,hb'⟩ := exists_between (max_lt hl (by norm_num : (0 : ℝ) < 1 / 2))
  have hb0 : 0 ≤ b := (le_max_right _ _).trans hb.le
  have h := (eventually_ge_atTop (1 : ℝ)).and ((component_bounds hs v).and
    ((component_bounds hs w).and
    ((coeff_bound (p := p) (fun q ↦ |q 2 - 1|) (by fun_prop)).and
    ((coeff_bound (p := p) (fun q ↦ |q 2 - 1| * |q 2 - 2|) (by fun_prop)).and
    ((coeff_bound (p := p) (fun q ↦ |(v 1 * w 2 + w 1 * v 2) / q 1| + |v 2 * w 2|)
      (by fun_prop (disch := exact hs.ne'))).and
    (coeff_bound (p := p) (fun q ↦ (|v 1 * w 2 + w 1 * v 2| + |q 1 * v 2 * w 2|) / q 1)
      (by fun_prop (disch := exact hs.ne'))))))))
  obtain ⟨M,hM,hv,hw,hB,hD,hAA,hF⟩ := h.exists
  refine ⟨b,hb0,hb',16 * M^4,?_⟩
  filter_upwards [hv,hw,hB,hD,hAA,hF,
    (PiLp.continuous_apply 2 _ 1).continuousAt.eventually (lt_mem_nhds hs),
    (PiLp.continuous_apply 2 _ 2).continuousAt.eventually
      (gt_mem_nhds ((le_max_left _ _).trans_lt hb))]
    with q ⟨hav,hcv,hfv⟩ ⟨haw,hcw,hfw⟩ hBq hDq hAAq hFq (hq : 0 < q 1) (hqb : q 2 < b) u hu
  intro m E
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm' : m ≤ 1 := (min_le_left _ _).trans hu.2.le
  have hpow := one_le_rpow_of_pos_of_le_one_of_nonpos hm hm' (neg_nonpos.mpr hb0)
  have he : 1 ≤ E := one_le_mul_of_one_le_of_one_le hpow
    (le_add_of_nonneg_right (sq_nonneg _))
  have he' : 0 < E := zero_lt_one.trans_le he
  have hlog : |log u| + |log (1 - u)| ≤ E := by
    apply le_trans _ (le_mul_of_one_le_left (by positivity) hpow)
    nlinarith [sq_nonneg (|log u| + |log (1 - u)| - 1)]
  obtain ⟨hav',hcv'⟩ := ratio_ac_bound q v hu he hlog
  obtain ⟨haw',hcw'⟩ := ratio_ac_bound q w hu he hlog
  have hbq := max_le hqb.le hb0
  obtain ⟨hfv',hf₂⟩ := flux_pair_bound hq v w hu hbq
  have hfw' := (flux_pair_bound hq w v hu hbq).1
  apply curvature_algebra hM hm he
  · exact hav'.trans (mul_le_mul_of_nonneg_right hav he'.le)
  · exact haw'.trans (mul_le_mul_of_nonneg_right haw he'.le)
  · exact (slope_prob_bound hu (q 2)).trans (div_le_div_of_nonneg_right hBq hm.le)
  · exact hcv'.trans (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right hcv he'.le) hm.le)
  · exact hcw'.trans (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right hcw he'.le) hm.le)
  · exact (slope_uu_bound hu (q 2)).trans (div_le_div_of_nonneg_right hDq (sq_nonneg _))
  · exact (ratio_aa_bound q v w hu he hlog).trans
      (mul_le_mul_of_nonneg_right hAAq (sq_nonneg _))
  · exact hfv'.trans (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hfv hm.le) he'.le)
  · exact hfw'.trans (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hfw hm.le) he'.le)
  · exact hf₂.trans (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hFq hm.le)
      (sq_nonneg _))

end Asymptotics.TukeyLambdaRegular.Seam
