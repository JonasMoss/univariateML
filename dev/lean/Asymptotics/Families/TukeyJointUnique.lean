module

public import Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Edge.CurvatureSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global Tukey uniqueness and local selection on all coordinate slices

Uniform separation confines every global maximizer to the chart.
Strict concavity on its feasible part then identifies all global
maximizers and every relative local maximum there, on one event of
probability tending to one. The likelihood comparison uses the actual
extended log likelihood on the entire fitted branch.

## Deviations

Pointwise at each fixed truth with shape in [1/2,1). Global existence
and confinement hold with probability tending to one. No rate is
asserted here, and no claim is made about distant local maxima.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Joint
open OneSidedCurvature Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : V} {k n : ℕ} {r : ℝ} {X : ℕ → ℝ} {e : Fin k ↪ Fin 3}

noncomputable def window (e : Fin k ↪ Fin 3) (p : V) (r : ℝ) (n : ℕ) (X : ℕ → ℝ) : Set E :=
  (Metric.ball (truth (p 2)) r ∩
    {q | ∀ i ∈ Finset.range n, q ∈ valid (normalize p (X i))}) ∩ holds e (p 2)

noncomputable def objective (p : V) (n : ℕ) (X : ℕ → ℝ) (q : E) :=
  ∑ i ∈ Finset.range n, term (normalize p (X i)) q

def Global (e : Fin k ↪ Fin 3) (p : V) (n : ℕ) (X : ℕ → ℝ)
    (z : EuclideanSpace ℝ (Fin k)) : Prop :=
  z ∈ slice e p ⁻¹' trialDomain e ∧
    IsMaxOn (fun u ↦ ∑ i ∈ Finset.range n, logE (X i) (slice e p u))
      (slice e p ⁻¹' trialDomain e) z

/-- The same ball works for all maximizers. The selector need not be unique
in the hypotheses. -/
structure Selection (e : Fin k ↪ Fin 3) (p : V) (r : ℝ) (n : ℕ) (X : ℕ → ℝ) : Prop where
  strict : StrictConcaveOn ℝ (window e p r n X) (objective p n X)
  attained : ∃ z, Global e p n X z
  inside : ∀ z, Global e p n X z →
    let q := encode p (slice e p z)
    report p q = slice e p z ∧ q ∈ window e p r n X ∧
      IsMaxOn (objective p n X) (window e p r n X) q

theorem Selection.unique (h : Selection e p r n X) : ∃! z, Global e p n X z := by
  obtain ⟨z,hz⟩ := h.attained
  refine ⟨z,hz,?_⟩
  intro y hy
  obtain ⟨he,hq,hm⟩ := h.inside z hz
  obtain ⟨he',hq',hm'⟩ := h.inside y hy
  have hqeq := h.strict.eq_of_isMaxOn hm' hm hq' hq
  have hslice := he'.symm.trans ((congrArg (report p) hqeq).trans he)
  ext i
  exact (Held.chart_free e p y i).symm.trans
    ((congrArg (fun v : V ↦ v (e i)) hslice).trans (Held.chart_free e p z i))

theorem Selection.local_eq (h : Selection e p r n X) {q : E}
    (hq : q ∈ window e p r n X) (hm : IsLocalMaxOn (objective p n X) (window e p r n X) q)
    {z : EuclideanSpace ℝ (Fin k)} (hz : Global e p n X z) :
    q = encode p (slice e p z) ∧ report p q = slice e p z := by
  obtain ⟨he,hq',hm'⟩ := h.inside z hz
  have h' : q = encode p (slice e p z) := by
    by_contra hn
    exact (beats_of_local h.strict hq hm hq' hn).not_ge (hm' hq)
  exact ⟨h',h' ▸ he⟩

private theorem inside (hp : 0 < p 1) (hs : 0 < p 2) (hn : 0 < n)
    {z : EuclideanSpace ℝ (Fin k)} (hz : Global e p n X z)
    (ht : slice e p z 2 ∈ Ioo (0 : ℝ) 1)
    (hb : encode p (slice e p z) ∈ Metric.ball (truth (p 2)) r)
    (hf : ⊥ < ∑ i ∈ Finset.range n, logE (X i) (slice e p z)) :
    let q := encode p (slice e p z)
    report p q = slice e p z ∧ q ∈ window e p r n X ∧
      IsMaxOn (objective p n X) (window e p r n X) q := by
  intro q
  have hr : 0 < radius p := div_pos hp hs
  have hw := (trialDomain_wide e (show slice e p z ∈ trialDomain e from hz.1)).1
  have hq : interiorTrial q := ⟨ht,mul_pos hr (div_pos ht.1 hw)⟩
  have he : report p q = slice e p z := report_encode hr hw ht.1
  have hv : ∀ i ∈ Finset.range n, q ∈ valid (normalize p (X i)) := by
    intro i hi
    apply valid_of_finite hr hq
    rw [he]
    intro hzero
    rw [← Finset.add_sum_erase _ _ hi,logE,ite_eq_left hzero,EReal.bot_add] at hf
    exact lt_irrefl _ hf
  refine ⟨he,⟨⟨hb,hv⟩,(report_slice e hp hs hq.2).mp ⟨z,he.symm⟩⟩,?_⟩
  intro v hV
  have h0 := hV.1.2 0 (Finset.mem_range.mpr hn)
  obtain ⟨u,hu⟩ := (report_slice e hp hs h0.2.1).mpr hV.2
  have hu' : u ∈ slice e p ⁻¹' trialDomain e := by
    rw [mem_preimage,hu]
    exact report_mem e hr ⟨h0.1,h0.2.1⟩
  have hcmp := hz.2 hu'
  change (∑ i ∈ Finset.range n, logE (X i) (slice e p u)) ≤
    ∑ i ∈ Finset.range n, logE (X i) (slice e p z) at hcmp
  rw [hu,← he,sum_report hr hV.1.2,sum_report hr hv,EReal.coe_le_coe_iff,
    sub_le_sub_iff_right] at hcmp
  exact hcmp

variable [IsProbabilityMeasure P]

/-- No choice of a candidate root or prior bound on its rate is required. -/
theorem selection_event (e : Fin k ↪ Fin 3) (hp : 0 < p 1)
    (hs : 1 / 2 ≤ p 2) (h1 : p 2 < 1) (sample : IIDSample P (law p)) :
    ∃ r > 0, Tendsto (fun n ↦ P {ω | ¬ Selection e p r n (fun i ↦ sample.obs i ω)})
      atTop (𝓝 0) := by
  have hs0 : 0 < p 2 := by linarith
  have hp' : p ∈ trialDomain e := by
    unfold trialDomain
    split
    · exact ⟨hp,by linarith,h1.le⟩
    · exact ⟨hp,h1.le⟩
  let Y := normalized hp hs0 h1 sample
  obtain ⟨r,hr,G,hG,_,hstrict⟩ := strictConcave_event hs h1 Y
  have hnear : ∀ᶠ w : V in 𝓝 p,
      w 2 ∈ Ioo (0 : ℝ) 1 ∧ encode p w ∈ Metric.ball (truth (p 2)) r := by
    rw [← encode_truth hp hs0]
    exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.eventually
      (Ioo_mem_nhds hs0 h1)).and ((encode_cont hp).eventually (Metric.ball_mem_nhds _ hr))
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp hnear
  obtain ⟨δ,hδ,he⟩ := trialDomain_excludes e hp' h1 sample a ha
  obtain ⟨B,hB,hconf⟩ := he.confines
  obtain ⟨m,hm⟩ := (slice_global e hp' h1 sample).1
  have hx : ∀ᵐ ω ∂P, ∀ i, 0 < density (sample.obs i ω) p := by
    have hc : p ∈ boundedCap (p 2) := ⟨⟨hp,h1.le⟩,le_rfl⟩
    exact ae_all_iff.mpr fun i ↦ ((sample.law i).ae_iff (p := fun x ↦ 0 < density x p)
      (measurableSet_lt measurable_const
        (boundedCap_fixed_density_continuous h1 hc).measurable).mem).mpr
          (boundedCap_density_positive_ae h1 hc)
  have hall := (hG.add hB).add hm
  rw [zero_add,zero_add] at hall
  refine ⟨r,hr,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply le_trans _ ((measure_union_le ((G n)ᶜ ∪ (B n)ᶜ) _).trans
    (add_le_add (measure_union_le _ _) le_rfl))
  apply measure_mono_ae
  filter_upwards [hx] with ω hω
  intro hbad
  by_contra hh
  obtain ⟨hgood,hmax⟩ := not_or.mp hh
  obtain ⟨hg,hb⟩ := not_or.mp hgood
  apply hbad
  have hsc : StrictConcaveOn ℝ (window e p r n (fun i ↦ sample.obs i ω))
      (objective p n (fun i ↦ sample.obs i ω)) := by
    have hc := hstrict n ω (not_not.mp hg)
    exact hc.subset inter_subset_left (hc.1.inter (holds_convex e (p 2)))
  refine ⟨hsc,⟨m.estimate n ω,not_not.mp hmax⟩,?_⟩
  intro z hz
  let w := slice e p z
  have htruth : slice e p (Held.freeTruth e p) = p := by simp [slice,Held.chart]
  have ht : Held.freeTruth e p ∈ slice e p ⁻¹' trialDomain e := by
    rwa [mem_preimage,htruth]
  have hcmp : (((∑ i ∈ Finset.range n, log (density (sample.obs i ω) p)) : ℝ) : EReal) ≤
      ∑ i ∈ Finset.range n, logE (sample.obs i ω) w := by
    have h := hz.2 ht
    change (∑ i ∈ Finset.range n, logE (sample.obs i ω) (slice e p (Held.freeTruth e p))) ≤
      ∑ i ∈ Finset.range n, logE (sample.obs i ω) w at h
    rw [htruth] at h
    rw [coe_sum_ereal]
    apply le_trans (le_of_eq _) h
    exact Finset.sum_congr rfl fun i _ ↦ (ite_eq_right (hω i).ne').symm
  have hgap : extendedMeanGap sample (fun x ↦ log (density x p)) logE n ω w ≤ 0 :=
    extendedMeanGap_le_of_competitive sample hn le_rfl (by simpa only
      [mul_zero,EReal.coe_zero,add_zero] using hcmp)
  have hw := hconf n ω (not_not.mp hb) w ⟨hz.1,z,rfl⟩ (hgap.trans hδ.le)
  obtain ⟨ht',hw'⟩ := hsub hw
  exact inside hp hs0 hn hz ht' hw' ((EReal.bot_lt_coe _).trans_le hcmp)

/-- All free-coordinate embeddings, including the full three-parameter
fit and the slices without a lower bound on trial shape. -/
theorem global_unique (e : Fin k ↪ Fin 3) (hp : 0 < p 1)
    (hs : 1 / 2 ≤ p 2) (h1 : p 2 < 1) (sample : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! z, z ∈ slice e p ⁻¹' trialDomain e ∧
      IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n, logE (sample.obs i ω) (slice e p q))
        (slice e p ⁻¹' trialDomain e) z}) atTop (𝓝 0) := by
  obtain ⟨_,_,h⟩ := selection_event e hp hs h1 sample
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
    (fun _ ↦ measure_mono fun _ hbad hw ↦ hbad (Selection.unique hw))

end Asymptotics.TukeyLambdaRegular.Joint
