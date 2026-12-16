module

public import Asymptotics.Families.TukeySeamLikelihood
import all Asymptotics.Families.TukeyBoundedCap
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.Calculus.Deriv.Shift

set_option linter.style.header false

/-! # Local Lipschitz continuity of the Tukey density across support changes

Bound the increase along a parameter segment starting at the last time the
density was at most its initial value. The remaining open interval has positive
density, so the ordinary likelihood score controls it. Reversing the segment
gives the absolute difference bound.

## Deviations

The uniform bound on the density times the directional score is a hypothesis.
No derivative at a support endpoint is assumed.
-/

public section

open Real Set Filter Topology

namespace Asymptotics.TukeyLambdaRegular.Seam

private theorem increase_le_of_pos_deriv {f : ℝ → ℝ} {B : ℝ} (hB : 0 ≤ B)
    (hf : ContinuousOn f (Icc 0 1)) (h0 : 0 ≤ f 0)
    (hd : ∀ t ∈ Ioo (0 : ℝ) 1, 0 < f t → ∃ d, HasDerivAt f d t ∧ d ≤ B) :
    f 1 - f 0 ≤ B := by
  by_cases he : f 1 ≤ f 0
  · exact (sub_nonpos.mpr he).trans hB
  have hc : IsCompact (Icc (0 : ℝ) 1 ∩ f ⁻¹' Iic (f 0)) :=
    isCompact_Icc.of_isClosed_subset
      (hf.preimage_isClosed_of_isClosed isClosed_Icc isClosed_Iic) inter_subset_left
  obtain ⟨a,⟨⟨ha,ha'⟩,hfa⟩,hmax⟩ := hc.exists_isGreatest ⟨0,⟨le_rfl,zero_le_one⟩,le_rfl⟩
  change f a ≤ f 0 at hfa
  have ha1 : a < 1 := ha'.lt_of_ne fun h ↦ he (h ▸ hfa)
  have hg (t : ℝ) (ht : t ∈ Ioo a 1) : ∃ d, HasDerivAt f d t ∧ d ≤ B := by
    have ht0 := ha.trans_lt ht.1
    refine hd t ⟨ht0,ht.2⟩ (h0.trans_lt (lt_of_not_ge ?_))
    exact fun h ↦ ht.1.not_ge (hmax ⟨⟨ht0.le,ht.2.le⟩,h⟩)
  obtain ⟨t,ht,hs⟩ := exists_deriv_eq_slope f ha1 (hf.mono (Icc_subset_Icc ha le_rfl))
    fun t ht ↦ (hg t ht).choose_spec.1.differentiableAt.differentiableWithinAt
  obtain ⟨d,hd',hdB⟩ := hg t ht
  rw [hd'.deriv] at hs
  have h := (div_le_iff₀ (sub_pos.mpr ha1)).mp (hs.symm.le.trans hdB)
  nlinarith [mul_nonneg hB ha]

private theorem density_line_deriv {p : V} (hs : 0 < p 1) (hl : p 2 < 1) (v : V)
    {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun t : ℝ ↦ density (physical p u) (p + t • v))
      (density (physical p u) p * score p v u) 0 := by
  have hpos := eventually_density_pos hs hl v hu
  have h := (score_deriv hs hl v hu).exp
  rw [exp_log hpos.self_of_nhds, zero_smul, add_zero] at h
  exact h.congr_of_eventuallyEq (hpos.mono fun _ ht ↦ (exp_log ht).symm)

private theorem density_segment_increase {p : V} {r C : ℝ} (hC : 0 < C)
    (hcap : Metric.ball p r ⊆ boundedCap (1 / 2))
    (hb : ∀ q ∈ Metric.ball p r, ∀ v : V, ∀ u ∈ Ioo (0 : ℝ) 1,
      |density (physical q u) q * score q v u| ≤ C * ‖v‖)
    (x : ℝ) {q z : V} (hq : q ∈ Metric.ball p r) (hz : z ∈ Metric.ball p r) :
    density x q - density x z ≤ C * ‖q - z‖ := by
  let g (t : ℝ) := z + t • (q - z)
  have hball (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : g t ∈ Metric.ball p r := by
    rw [show g t = (1 - t) • z + t • q by simp only [g, sub_smul, one_smul, smul_sub]; abel]
    exact convex_ball p r hz hq (sub_nonneg.mpr ht.2) ht.1 (sub_add_cancel 1 t)
  have h1 : (1 / 2 : ℝ) < 1 := by norm_num
  have hc : ContinuousOn (fun t ↦ density x (g t)) (Icc (0 : ℝ) 1) :=
    (boundedCap_density_joint h1).comp (f := fun t ↦ (x,g t))
      (by unfold g; fun_prop) (fun t ht ↦ ⟨mem_univ _,hcap (hball t ht)⟩)
  have h0 : 0 ≤ density x (g 0) :=
    density_nonneg_wide (hcap (hball 0 ⟨le_rfl,zero_le_one⟩)).1 x
  rw [show density x q - density x z = density x (g 1) - density x (g 0) by simp [g]]
  apply increase_le_of_pos_deriv (mul_nonneg hC.le (norm_nonneg _)) hc h0
  intro t ht hpos
  have ht' := hball t (Ioo_subset_Icc_self ht)
  have hgt := hcap ht'
  obtain ⟨u,hu,rfl⟩ : x ∈ physical (g t) '' Ioo 0 1 := by
    by_contra hoff
    exact hpos.ne' (boundedCap_density_off_image h1 hgt hoff)
  refine ⟨_, ?_, (le_abs_self _).trans (hb (g t) ht' (q - z) u hu)⟩
  have h := density_line_deriv hgt.1.1 (hgt.2.trans_lt h1) (q - z) hu
  rw [← sub_self t] at h
  convert h.comp_sub_const t t using 1
  funext s
  rw [show g t + (s - t) • (q - z) = g s by unfold g; rw [sub_smul]; abel]

theorem density_lipschitz_of_bound {p : V} (hs : 0 < p 1) (hl : p 2 < 1 / 2)
    {R C : ℝ} (hR : 0 < R) (hC : 0 < C)
    (hb : ∀ q ∈ Metric.ball p R, ∀ v : V, ∀ u ∈ Ioo (0 : ℝ) 1,
      |density (physical q u) q * score q v u| ≤ C * ‖v‖) :
    ∃ r > 0, ∀ x : ℝ, ∀ q ∈ Metric.ball p r, ∀ z ∈ Metric.ball p r,
      |density x q - density x z| ≤ C * ‖q - z‖ := by
  have hmem : Metric.ball p R ∩ boundedCap (1 / 2) ∈ 𝓝 p := by
    apply inter_mem (Metric.ball_mem_nhds p hR)
    filter_upwards [(PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt.eventually
      (lt_mem_nhds hs), (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.eventually
      (gt_mem_nhds hl)] with q (hs' : 0 < q 1) (hl' : q 2 < 1 / 2)
    exact ⟨⟨hs',hl'.le.trans (by norm_num)⟩,hl'.le⟩
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hmem
  refine ⟨r,hr,?_⟩
  intro x q hq z hz
  have h := @density_segment_increase p r C hC (fun _ h ↦ (hsub h).2)
    (fun y hy ↦ hb y (hsub hy).1) x
  apply abs_sub_le_iff.mpr
  exact ⟨h hq hz, by rw [norm_sub_rev]; exact h hz hq⟩

end Asymptotics.TukeyLambdaRegular.Seam
