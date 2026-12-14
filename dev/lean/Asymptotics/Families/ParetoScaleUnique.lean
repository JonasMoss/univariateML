module

public import Asymptotics.Families.ParetoScaleGlobal
public import Asymptotics.Families.ParetoScaleCurvatureRegular
public import Asymptotics.Families.ParetoScaleTransfer
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Simultaneous localization and uniqueness of a joint Pareto fit

The exterior comparison and the compact annulus bound exclude all
distant maximizers on one event. Strict local
concavity therefore excludes every tie on a set of probability tending
to one, including ties between parameters chosen after seeing the data.

## Deviations

The threshold and scale are free. Localization and uniqueness hold with
probability tending to one for every fixed exponent above one.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving
open ParetoThresholdGlobal (excesses)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- A single event controls the entire set of maximizers. -/
theorem localizes_all (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) {r : ℝ} (hr : 0 < r) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → (∀ i, t < s.obs i ω) ∧
        ∀ q ∈ region, IsMaxOn (extendedTotal s (criterion p) n ω) region q →
          dist q (t, p 3) < r := by
  obtain ⟨K, hK, hKD, ht, A, hA, hfar⟩ := exterior hp ha t s
  obtain ⟨δ, hδ, hex⟩ := compact_exclusion hp ha t hK hKD ht s r hr
  have hpos : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2), t < x := by
    rw [law_eq_map]
    apply (ae_map_iff (show Measurable (fun y : ℝ ↦ t + exp y) by fun_prop).aemeasurable
      (p := fun x ↦ t < x) measurableSet_Ioi).mpr
    exact ae_of_all _ fun y ↦ lt_add_of_pos_right _ (exp_pos y)
  have he : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2),
      criterion p x (t, p 3) = (log (D x (t, p)) : EReal) := by
    filter_upwards [hpos] with x hx
    exact ite_eq_left (show 0 < D x (t, p) from density_pos hx)
  obtain ⟨B, hB, hnear⟩ := hex.benchmark hδ.le he
  let S := {ω | ∀ i, t < s.obs i ω}
  have hS : P Sᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := hpos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  refine ⟨fun n ↦ (A n ∩ B n) ∩ S, ?_, ?_⟩
  · have h := hA.add hB
    rw [zero_add] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ ?_
    rw [compl_inter, compl_inter]
    exact (measure_union_le _ _).trans (by rw [hS, add_zero]; exact measure_union_le _ _)
  rintro n ω ⟨⟨hω, hω'⟩, hs⟩
  refine ⟨hs, fun q hqr hq ↦ ?_⟩
  have hq' : q ∈ K := by
    by_contra ho
    obtain ⟨y, hyK, hy⟩ := hfar n ω hω q ⟨hqr, ho⟩
    exact hy.not_ge ((hq (hKD hyK)).trans (le_add_of_nonneg_right (by positivity)))
  by_contra! h
  exact (hnear n ω hω' q ⟨hq', h⟩).not_ge
    ((hq (hKD ht)).trans (le_add_of_nonneg_right (by positivity)))

private theorem unique_in_ball (hp : p ∈ GB2.domain) (t : ℝ) {n : ℕ} (d : Fin n → ℝ)
    (hd : ∀ i, 0 < d i) {r : ℝ}
    (hc : StrictConcaveOn ℝ
      (Metric.ball ((0, p 3) : ℝ × ℝ) r ∩ {z | ∀ i, 0 < d i + z.1}) (outward p d))
    (hl : ∀ q ∈ region, IsMaxOn (fun u ↦ ∑ i, criterion p (t + d i) u) region q →
      dist q (t, p 3) < r)
    {q z : ℝ × ℝ} (hq : q ∈ region ∧ IsMaxOn (fun u ↦ ∑ i, criterion p (t + d i) u) region q)
    (hz : z ∈ region ∧ IsMaxOn (fun u ↦ ∑ i, criterion p (t + d i) u) region z) : q = z := by
  let K := (Metric.ball ((0, p 3) : ℝ × ℝ) r ∩ {z | ∀ i, 0 < d i + z.1}) ∩ region
  have hconv : Convex ℝ region := convex_halfSpace_gt (LinearMap.snd ℝ ℝ ℝ).isLinear 0
  have hc' : StrictConcaveOn ℝ K (outward p d) :=
    hc.subset inter_subset_left (hc.1.inter hconv)
  have mem (u : ℝ × ℝ) (hu : u ∈ region ∧
      IsMaxOn (fun v ↦ ∑ i, criterion p (t + d i) v) region u) : (t - u.1, u.2) ∈ K := by
    refine ⟨⟨?_, (dominates p t d (x := (0, p 3)) hp.2.2.2 (by simpa) hu.2).1⟩, hu.1⟩
    simpa only [Metric.mem_ball, Prod.dist_eq, Real.dist_eq, sub_zero, abs_sub_comm t]
      using hl u hu.1 hu.2
  have eq := hc'.eq_of_isMaxOn
    (fun w hw ↦ (dominates p t d (x := w) hw.2 hw.1.2 hq.2).2)
    (fun w hw ↦ (dominates p t d (x := w) hw.2 hw.1.2 hz.2).2)
    (mem q hq) (mem z hz)
  rw [Prod.mk.injEq] at eq
  exact Prod.ext (sub_right_injective eq.1) eq.2

/-- One event of asymptotically full probability gives both existence and
uniqueness over the entire open scale half-plane. -/
theorem global_unique (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region ∧
      IsMaxOn (extendedTotal s (criterion p) n ω) region q}) atTop (𝓝 0) := by
  obtain ⟨r, hr, A, hA, _, hc⟩ := strictConcave_event_all hp ha (excesses t p s)
  obtain ⟨B, hB, hl⟩ := localizes_all hp ha t s hr
  obtain ⟨m, hm⟩ := exists_global_fit hp ha t s
  let C (n : ℕ) := {ω | m.estimate n ω ∈ region ∧
    IsMaxOn (extendedTotal s (criterion p) n ω) region (m.estimate n ω)}
  have hC : Tendsto (fun n ↦ P (C n)ᶜ) atTop (𝓝 0) := hm
  have h := (hA.add hB).add hC
  rw [zero_add, zero_add] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  refine le_trans (b := P (((A n)ᶜ ∪ (B n)ᶜ) ∪ (C n)ᶜ)) (measure_mono ?_)
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hω
  by_contra hn
  obtain ⟨h12, h3⟩ := not_or.mp hn
  obtain ⟨h1, h2⟩ := not_or.mp h12
  obtain ⟨hs, hloc⟩ := hl n ω (not_not.mp h2)
  let d (i : Fin n) := (excesses t p s).obs i ω
  have hd (i : Fin n) : 0 < d i := sub_pos.mpr (hs i)
  have he (i : Fin n) : t + d i = s.obs i ω := by
    change t + (s.obs i ω - t) = _
    ring
  have heq : (fun q ↦ ∑ i, criterion p (t + d i) q) = extendedTotal s (criterion p) n ω := by
    funext q
    simp only [he, extendedTotal]
    exact Fin.sum_univ_eq_sum_range (fun j ↦ criterion p (s.obs j ω) q) n
  apply hω
  have hmax : m.estimate n ω ∈ region ∧
      IsMaxOn (extendedTotal s (criterion p) n ω) region (m.estimate n ω) := not_not.mp h3
  refine ⟨_, hmax, fun z hz ↦ ?_⟩
  rw [← heq] at hloc hz hmax
  exact unique_in_ball hp t d hd (hc n ω (not_not.mp h1)) hloc hz hmax

end Asymptotics.ParetoScaleGlobal
end
