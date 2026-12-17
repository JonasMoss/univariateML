module

public import Asymptotics.Families.NIGIGSelectorOrientation
public import Asymptotics.Families.NIGIGDecision
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global comparison to the inverse Gaussian truth under holds

Four-observation block exclusion gives one event controlling all finite
competitors within a fixed total log-likelihood error of truth. A supported
inverse Gaussian trial can be approximated by ordinary trials to within
one additional unit. Both results apply to constrained fits without
requiring them to approach the unconstrained supremum.

## Deviations

The sampling law has positive shape and rate and threshold zero.
Inverse Gaussian trials may have either orientation and positive rate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse

namespace Asymptotics.NIGIGHeld
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGIdentify NIGIGOrientation
open NIGBoundaryConfinement NIGSecondIGTrace NIGIGApprox NIGIGExpansion NIGIGSelect Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t : ℝ}

theorem localize_total (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    (C : ℝ) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ p ∈ feasible,
      base s i.1 i.2 ≤ sampleLogLikelihood s nigLog i.1 i.2 p + C →
      0 ≤ p.2.1 ∧ ‖shift h t (chart p)‖ ≤ δ := by
  have hz : shift h t (h,t,0,0) = 0 := by ext i; fin_cases i <;> simp [shift]
  obtain ⟨ε,hε,hu⟩ := Metric.continuousAt_iff.mp
    ((shift_continuous h t).continuousAt (x := (h,t,0,0))) δ hd
  obtain ⟨b,hb,G,hG,hE⟩ := global_chart_exclusion hh ht hε s
  have hg : ∀ᶠ z in highProbability P, z.2 ∈ G z.1 := hG
  have hi : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  have hi2 := hi.mul_const C
  rw [zero_mul] at hi2
  filter_upwards [hg,highProbability_atTop P (hi2.eventually (gt_mem_nhds hb))]
    with z hzG he p hp hf
  have hok : ¬ (ε ≤ dist (chart p) (h,t,0,0) ∨ p.2.1 < 0) := by
    intro hbad
    have hgap := hE z.1 z.2 hzG _ ⟨p,hp,rfl,hbad⟩
    apply not_le_of_gt hgap
    unfold meanGap empiricalMean
    simp only [boundaryLog,smul_eq_mul,←mul_sub]
    exact (mul_le_mul_of_nonneg_left (sub_le_iff_le_add'.mpr hf)
      (inv_nonneg.mpr (Nat.cast_nonneg _))).trans he.le
  obtain ⟨ha,hb⟩ := not_or.mp hok
  refine ⟨le_of_not_gt hb,?_⟩
  simpa only [hz,dist_zero_right] using (hu (lt_of_not_ge ha)).le

theorem localize (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ p ∈ feasible,
      base s i.1 i.2 ≤ sampleLogLikelihood s nigLog i.1 i.2 p + 1 →
      0 ≤ p.2.1 ∧ ‖shift h t (chart p)‖ ≤ δ :=
  localize_total hh ht s 1 hd

theorem localize_ig (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ σ H T u : ℝ, (σ = 1 ∨ σ = -1) → 0 < H → 0 < T →
      (∀ j : Fin i.1, 0 < σ*(data s i.1 i.2 j - u)) →
      base s i.1 i.2 ≤ (∑ j : Fin i.1, log (igDensity H T (σ*(data s i.1 i.2 j - u)))) + 1 →
      σ = 1 ∧ ‖shift h t (H,T,u,0)‖ ≤ δ := by
  filter_upwards [localize_total hh ht s 2 hd]
    with i he σ H T u hσ hH hT hx hb
  let q (a : ℝ) : Param := (a,a-T,sqrt (H/a),0)
  let p (a : ℝ) := restore σ u (q a)
  let L := ∑ j : Fin i.1, log (igDensity H T (σ*(data s i.1 i.2 j - u)))
  have hl : Tendsto (fun a ↦ sampleLogLikelihood s nigLog i.1 i.2 (p a)) atTop (𝓝 L) := by
    simp only [← data_ll]
    apply tendsto_finsetSum
    intro j _
    have hp := (side_pos_iff (t := T) hH).mpr (hx j)
    simp only [p,← log_eq hσ u (data s i.1 i.2 j),orient_restore hσ]
    simpa only [nigLog,observationDensity,q,sub_zero,Function.comp_def] using
      (Real.continuousAt_log hp.ne').tendsto.comp
        (ig_face_path hH hT (σ*(data s i.1 i.2 j - u))).2
  have ha : ∀ᶠ a : ℝ in atTop, T < a ∧ 0 ≤ (p a).2.1 ∧ ‖shift h t (chart (p a))‖ ≤ δ := by
    filter_upwards [eventually_gt_atTop T,(ig_face_path hH hT 0).1,hl.eventually
      (lt_mem_nhds (sub_lt_self L one_pos))] with a ha hf hg
    have hu : L + 1 ≤ sampleLogLikelihood s nigLog i.1 i.2 (p a) + 2 := by linarith only [hg]
    refine ⟨ha,he (p a) ?_ (hb.trans hu)⟩
    unfold p
    rw [← feasible_iff hσ u,orient_restore hσ]
    exact hf
  have hσ' : σ = 1 := by
    rcases hσ with e | e
    · exact e
    obtain ⟨a,hat,hp,_⟩ := ha.exists
    exact ((not_le_of_gt (neg_neg_of_pos (sub_pos.mpr hat)))
      (by simpa [p,q,restore,e] using hp)).elim
  have hc : Tendsto (fun a ↦ chart (p a)) atTop (𝓝 (H,T,u,0)) := by
    have hu : Tendsto (fun a : ℝ ↦ (H,T,u,a⁻¹)) atTop (𝓝 (H,T,u,0)) :=
      tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds
        (tendsto_const_nhds.prodMk_nhds tendsto_inv_atTop_zero))
    apply hu.congr'
    filter_upwards [eventually_gt_atTop T] with a hat
    have ha' := hT.trans hat
    simp only [chart,p,q,restore,hσ',one_mul,add_zero,
      sq_sqrt (div_nonneg hH.le ha'.le),mul_div_cancel₀ H ha'.ne',
      abs_of_pos (sub_pos.mpr hat),sub_sub_cancel]
  exact ⟨hσ',le_of_tendsto ((shift_continuous h t).continuousAt.tendsto.comp hc).norm
    (ha.mono fun _ h ↦ h.2.2)⟩

theorem localize_right (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ H T : ℝ, 0 < H → 0 < T →
      base s i.1 i.2 ≤ (∑ j ∈ Finset.range i.1, log (igDensity H T (s.obs j i.2))) + 1 →
      ‖shift h t (H,T,0,0)‖ ≤ δ := by
  have hs : ∀ᶠ i in highProbability P, ∀ j, 0 < s.obs j i.2 := by
    have hpos : ∀ᵐ ω ∂P, ∀ j, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
      ((s.law j).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
        (positive_side hh ht)
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hpos).symm
  filter_upwards [localize_ig hh ht s hd, hs] with i hi hx H T hH hT he
  have H' := hi 1 H T 0 (Or.inl rfl) hH hT
  simp only [one_mul, sub_zero, data,
    Fin.sum_univ_eq_sum_range (fun j ↦ log (igDensity H T (s.obs j i.2)))] at H'
  exact (H' (fun j ↦ hx j) he).2

end Asymptotics.NIGIGHeld
