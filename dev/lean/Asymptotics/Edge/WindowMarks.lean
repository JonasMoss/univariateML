module

public import Asymptotics.Edge.WindowApprox
import all Asymptotics.Edge.WindowApprox
public import Asymptotics.Edge.General
import Mathlib.Topology.Algebra.Module.Cardinality
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Arbitrary finite lists of marks on a power-edge window

Finite-valued marks reduce to counts in a common partition. Pointwise
approximation suffices for other measurable marks, because the Poisson
window has finitely many points and the capped approximation error is
a bounded nonnegative mark. In particular logarithmic singularities and
indicators testing support can be carried together.

## Deviations

The window is fixed. No continuity or moment assumption on the mark
is needed. Removing the window requires separate tail estimates.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Set Topology
open Asymptotics.Endpoint
namespace Asymptotics.Edge.Window

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ} {p : ℝ → ℝ}
  {ι : Type*} [Fintype ι]


def observed (c α : ℝ) (s : IIDSample P ν) (M : ℕ) (f : ℝ → ι → ℝ)
    (n : ℕ) (w : Ω) (i : ι) :=
  sampleWindowSum (c := c) (α := α) s n M (fun y ↦ f y i) w

def marked (α : ℝ) (M : ℕ) (f : ℝ → ι → ℝ) (w : PoissonSpace) (i : ι) :=
  poissonWindowSum α M (fun y ↦ f y i) w

omit [Fintype ι] in
theorem marked_measurable (α : ℝ) (M : ℕ) {f : ℝ → ι → ℝ} (hf : Measurable f) :
    Measurable (marked α M f) :=
  Measurable.of_eval fun i ↦ measurable_poissonWindowSum α M ((measurable_pi_apply i).comp hf)

omit [Fintype ι] in
theorem observed_measurable [Finite ι] (c α : ℝ) (s : IIDSample P ν) (M : ℕ) {f : ℝ → ι → ℝ}
    (hf : Measurable f) (n : ℕ) : AEMeasurable (observed c α s M f n) P := by
  let := Fintype.ofFinite ι
  apply AEMeasurable.of_eval
  intro i
  exact Finset.aemeasurable_fun_sum (Finset.range n) fun j _ ↦
    (((measurable_pi_apply i).comp hf).indicator
      (measurableSet_Ioc (a := (0 : ℝ)) (b := (M : ℝ)))).comp_aemeasurable
      (sampleDistance_law (c := c) (α := α) s n j).aemeasurable

omit [Fintype ι] in
theorem marked_tendsto {f : ℝ → ι → ℝ} {g : ℕ → ℝ → ι → ℝ}
    (hg : ∀ y, Tendsto (fun k ↦ g k y) atTop (𝓝 (f y))) (α : ℝ) (M : ℕ)
    (w : PoissonSpace) :
    Tendsto (fun k ↦ marked α M (g k) w) atTop (𝓝 (marked α M f w)) := by
  apply tendsto_pi_nhds.mpr
  intro i
  exact tendsto_finsetSum (Finset.range M) fun j _ ↦
    tendsto_finsetSum (Finset.range (w j).1) fun l _ ↦
    tendsto_pi_nhds.mp (hg (location α w j l)) i

private theorem cap_error {n : ℕ} (u v : ℕ → ℝ) {δ t : ℝ} (ht : t < min δ 1)
    (h : δ ≤ dist (∑ i ∈ Finset.range n, u i) (∑ i ∈ Finset.range n, v i)) :
    t < ∑ i ∈ Finset.range n, min (dist (u i) (v i)) 1 := by
  by_contra! he
  obtain ⟨hd,h1⟩ := lt_min_iff.mp ht
  have hi (i : ℕ) (hi : i ∈ Finset.range n) : min (dist (u i) (v i)) 1 = dist (u i) (v i) := by
    have hl := (Finset.single_le_sum (f := fun i ↦ min (dist (u i) (v i)) 1)
      (fun _ _ ↦ le_min dist_nonneg zero_le_one) hi).trans he
    exact min_eq_left (le_of_lt (lt_of_not_ge fun hge ↦ by rw [min_eq_right hge] at hl; linarith))
  rw [Finset.sum_congr rfl hi] at he
  exact hd.not_ge (h.trans ((dist_sum_sum_le_of_le _ (fun i _ ↦ le_rfl)).trans he))

theorem approx_sum (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) {f : ℝ → ℝ} {g : ℕ → ℝ → ℝ}
    (hf : Measurable f) (hm : ∀ k, Measurable (g k))
    (hg : ∀ y, Tendsto (fun k ↦ g k y) atTop (𝓝 (f y))) :
    WindowApprox P (fun n ↦ sampleWindowSum (c := c) (α := α) s n M f)
      (fun k n ↦ sampleWindowSum (c := c) (α := α) s n M (g k)) := by
  have := poissonLaw_probability α
  intro δ hd ε he
  let d k y := min (dist (g k y) (f y)) 1
  have dm k : Measurable (d k) := ((hm k).dist hf).min measurable_const
  let W k := poissonWindowSum α M (d k)
  have wm k : Measurable (W k) := measurable_poissonWindowSum α M (dm k)
  have hc := Set.countable_iUnion fun k ↦
    Measure.countable_meas_level_set_pos (μ := poissonLaw α) (wm k)
  obtain ⟨t,hn,⟨ht,ht'⟩⟩ := (hc.dense_compl (𝕜 := ℝ)).exists_mem_open
    isOpen_Ioo (nonempty_Ioo.mpr (lt_min hd one_pos))
  have hw (w : PoissonSpace) : Tendsto (fun k ↦ W k w) atTop (𝓝 0) := by
    have hh (y : ℝ) : Tendsto (fun k ↦ d k y) atTop (𝓝 0) := by
      simpa [d] using ((hg y).dist (tendsto_const_nhds (x := f y))).min
        (tendsto_const_nhds (x := (1 : ℝ)))
    simpa [W,poissonWindowSum] using tendsto_finsetSum (Finset.range M) fun j _ ↦
      tendsto_finsetSum (Finset.range (w j).1) fun i _ ↦ hh (location α w j i)
  have hw' : Tendsto (fun k ↦ (poissonLaw α).real {w | t < W k w}) atTop (𝓝 0) := by
    simpa [ht.not_gt] using tailProb_of_ae_tendsto (Q := poissonLaw α) wm
      (measurable_const (a := (0 : ℝ))) (ae_of_all _ hw) (t := t) (by simp [ht.ne])
  filter_upwards [hw'.eventually (gt_mem_nhds he)] with k hk
  have hnull : poissonLaw α {w | W k w = t} = 0 :=
    le_bot_iff.mp (not_lt.mp (fun h' ↦ hn (mem_iUnion.mpr ⟨k,h'⟩)))
  have hl := bounded_window_sum_limit h hp hα s M (d k) (dm k) 1
    (fun _ ↦ le_min dist_nonneg zero_le_one) (fun _ ↦ by simp [d]) t hnull
  filter_upwards [hl.eventually (gt_mem_nhds hk)] with n hne
  refine le_trans (measureReal_mono ?_) hne.le
  intro w hw
  have hcap := cap_error (n := n)
    (fun i ↦ (Ioc (0 : ℝ) M).indicator (g k) (sampleDistance c α s n i w))
    (fun i ↦ (Ioc (0 : ℝ) M).indicator f (sampleDistance c α s n i w)) ht' hw
  apply hcap.trans_le
  apply Finset.sum_le_sum
  intro i _
  by_cases hi : sampleDistance c α s n i w ∈ Ioc (0 : ℝ) M <;> simp [hi,d]

theorem approx_observed (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) {f : ℝ → ι → ℝ} {g : ℕ → ℝ → ι → ℝ}
    (hf : Measurable f) (hm : ∀ k, Measurable (g k))
    (hg : ∀ y, Tendsto (fun k ↦ g k y) atTop (𝓝 (f y))) :
    WindowApprox P (observed c α s M f) (fun k ↦ observed c α s M (g k)) :=
  WindowApprox.list fun i ↦ approx_sum h hp hα s M ((measurable_pi_apply i).comp hf)
    (fun k ↦ (measurable_pi_apply i).comp (hm k)) (fun y ↦ tendsto_pi_nhds.mp (hg y) i)

attribute [local instance] poissonLaw_probability

omit [Fintype ι] in
theorem simple_law [Finite ι] (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) (f : SimpleFunc ℝ (ι → ℝ)) :
    TendstoInDistribution (observed c α s M f) atTop (marked α M f)
      (fun _ ↦ P) (poissonLaw α) := by
  let := Fintype.ofFinite ι
  classical
  have := poissonLaw_probability α
  let J := ↥f.range
  let l : ℝ → J := fun y ↦ ⟨f y,f.mem_range_self y⟩
  let C (j : J) := l ⁻¹' {j}
  have hm : Measurable l := f.measurable.subtype_mk
  have hC (j : J) : MeasurableSet (C j) := hm (measurableSet_singleton _)
  have hd : Pairwise (fun j k ↦ Disjoint (C j) (C k)) := by
    intro j k hne
    exact (disjoint_singleton.mpr hne).preimage _
  let total (v : Fin M × J → ℕ) (i : ι) := ∑ j, j.2.val i * (v j : ℝ)
  have he (n : ℕ) (w : Ω) : observed c α s M f n w =
      total (sampleCellCounts (c := c) (α := α) s C n w) := by
    funext i
    exact sampleWindowSum_of_label (c := c) (α := α) s n M l (fun j ↦ j.val i) w
  have ht (w : PoissonSpace) : marked α M f w = total (poissonCellCounts α C w) := by
    funext i
    exact poissonWindowSum_of_label α M l (fun j ↦ j.val i) w
  apply winner_of_windows (observed_measurable c α s M f.measurable)
    (marked_measurable α M f.measurable).aemeasurable
  intro ε _ S _
  simp_rw [he,ht]
  have hw := window_count_event_limit h hp hα s C hC hd (fun y ↦ ⟨l y,rfl⟩) (total ⁻¹' S)
  have hw' := ENNReal.tendsto_ofReal hw
  simp only [measureReal_def, ENNReal.ofReal_toReal (measure_ne_top _ _)] at hw'
  exact hw'.limsup_eq.le.trans (le_self_add.trans le_self_add)

omit [Fintype ι] in
theorem marks_law [Finite ι] (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) {f : ℝ → ι → ℝ} (hf : Measurable f) :
    TendstoInDistribution (observed c α s M f) atTop (marked α M f)
      (fun _ ↦ P) (poissonLaw α) := by
  let := Fintype.ofFinite ι
  have := poissonLaw_probability α
  let g := hf.stronglyMeasurable.approx
  have hg (k : ℕ) : AEMeasurable (marked α M (g k)) (poissonLaw α) :=
    (marked_measurable α M (g k).measurable).aemeasurable
  apply (approx_observed h hp hα s M hf (fun k ↦ (g k).measurable)
    hf.stronglyMeasurable.tendsto_approx).transfer (observed_measurable c α s M hf)
    (fun k ↦ simple_law h hp hα s M (g k))
  apply TendstoInMeasure.tendstoInDistribution _ hg
  exact tendstoInMeasure_of_tendsto_ae (fun k ↦ (hg k).aestronglyMeasurable)
    (ae_of_all _ (marked_tendsto hf.stronglyMeasurable.tendsto_approx α M))

end Asymptotics.Edge.Window
