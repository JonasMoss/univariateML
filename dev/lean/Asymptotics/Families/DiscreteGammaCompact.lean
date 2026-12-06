module

public import Asymptotics.Families.DiscreteGammaRegular
public import UnivariateML.Family.AllFreeDGamma
import all UnivariateML.Family.AllFreeDGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma UnivariateML.AllFreeDGamma

/-- A uniform compact superlevel for two separated, positively occupied
cells. Unlike finite-sample attainment, the bound depends only on the
cell mass lower bound, not on sample size or counts. -/
theorem separated_cells_compact {W : ℝ} (hW : 0 < W) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ (Ioi 0 ×ˢ Ioi 0) ∧
      ∀ a r : ℝ, 0 < a → 0 < r → W ≤ cellProb a r 0 → W ≤ cellProb a r 2 →
      (a,r) ∈ K := by
  have hsmall : Tendsto (fun a : ℝ ↦ a / ((2:ℝ) * Gamma (a+1))) (𝓝[>] 0) (𝓝 0) := by
    have ht : Tendsto (fun a : ℝ ↦ a) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    have hg := (hasDerivAt_Gamma_of_pos (s:=1) one_pos).continuousAt.tendsto.comp
      (show Tendsto (fun a : ℝ ↦ a+1) (𝓝[>] 0) (𝓝 1) from by simpa using ht.add_const 1)
    simp only [Gamma_one] at hg
    simpa [Function.comp_def,Pi.div_def] using ht.div (hg.const_mul 2) (by norm_num)
  obtain ⟨L,hL0,hLs⟩ := (mem_nhdsGT_iff_exists_Ioo_subset).mp
    (hsmall.eventually (Iio_mem_nhds hW))
  let l := min L 1
  have hl : 0 < l := lt_min hL0 zero_lt_one
  let e : ℝ := 1/3
  let H := max 1 ((e^2*W)⁻¹)
  have hlH : l ≤ H := (min_le_right _ _).trans (le_max_left _ _)
  have hshape {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
      (h0 : W ≤ cellProb a r 0) (h2 : W ≤ cellProb a r 2) : a ∈ Icc l H := by
    constructor
    · by_contra! h
      have hs := hLs (show a ∈ Ioo 0 L from ⟨ha,h.trans_le (min_le_left _ _)⟩)
      have hb := cell_small_shape ha (h.le.trans (min_le_right _ _)) hr (j:=2) (by omega)
      norm_num at hb
      exact (not_lt_of_ge (h2.trans hb)) hs
    · have hab : W ≤ (e^2*a)⁻¹ := by
        apply (le_min h0 h2).trans
        have hh := cell_pair_large_shape ha hr (j:=0) (k:=2) (by omega)
        norm_num at hh ⊢
        exact hh
      have hab' : W*(e^2*a) ≤ 1 := by
        apply (le_inv_mul_iff₀' (by dsimp [e]; positivity : 0 < e^2*a)).mp
        simpa using hab
      apply le_max_of_le_right
      suffices a ≤ (e^2*W)⁻¹*1 by simpa using this
      apply (le_inv_mul_iff₀' (by dsimp [e]; positivity)).2
      linarith only [hab',show a*(e^2*W)=W*(e^2*a) by ring]
  obtain ⟨C,hC,hc⟩ := cdf_envelope hl hlH
  have h0 : Tendsto (fun r : ℝ ↦ C*(cdf (gammaMeasure l 1) (3*r)+
      cdf (gammaMeasure H 1) (3*r))) (𝓝[>] 0) (𝓝 0) := by
    simpa using ((cdf_rate_zero (c:=3) hl).add
      (cdf_rate_zero (c:=3) (hl.trans_le hlH))).const_mul C
  obtain ⟨lo,hlo,hlos⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (h0.eventually (Iio_mem_nhds hW))
  have hTail (a : ℝ) : Tendsto (fun r : ℝ ↦ 1-cdf (gammaMeasure a 1) (2*r)) atTop (𝓝 0) := by
    simpa [Function.comp_def] using ((tendsto_cdf_atTop (gammaMeasure a 1)).comp
      (tendsto_id.const_mul_atTop (by norm_num : 0<(2:ℝ)))).const_sub 1
  have htop := ((hTail l).add (hTail H)).const_mul C
  simp only [add_zero,mul_zero] at htop
  obtain ⟨hi,hhis⟩ := eventually_atTop.mp (htop.eventually (Iio_mem_nhds hW))
  let K : Set (ℝ × ℝ) := Icc l H ×ˢ Icc lo (max hi 1)
  refine ⟨K,isCompact_Icc.prod isCompact_Icc,fun _ h ↦ ⟨hl.trans_le h.1.1,hlo.trans_le h.2.1⟩,?_⟩
  intro a r ha hr h0 h2
  have hs := hshape ha hr h0 h2
  refine ⟨hs,?_,?_⟩
  · by_contra! h
    have hbad := hlos (show r ∈ Ioo 0 lo from ⟨hr,h⟩)
    have hU := (hc a hs (3*r)).1
    unfold cellProb at h2
    norm_num at h2
    change _ < W at hbad
    linarith [cdf_nonneg (gammaMeasure a 1) (2*r)]
  · by_contra! h
    have hbad := hhis r ((le_max_left _ _).trans h.le)
    have hU := (hc a hs (2*r)).2
    unfold cellProb at h2
    norm_num at h2
    change _ < W at hbad
    linarith [cdf_le_one (gammaMeasure a 1) (3*r)]

end Asymptotics.DiscreteGamma

end
