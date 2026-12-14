module

public import Asymptotics.Families.ParetoThresholdTransfer
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Simultaneous localization and uniqueness of a Pareto threshold fit

The exterior comparison and the compact annulus bound exclude all
distant maximizers on one event. Strict local
concavity therefore excludes every tie on a set of probability tending
to one, including ties between parameters chosen after seeing the data.

## Deviations

The threshold alone is free. Localization and uniqueness hold with
probability tending to one for every fixed exponent above one.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ParetoThresholdGlobal

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- A single event controls the entire set of maximizers. -/
theorem localizes_all (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) {r : ℝ} (hr : 0 < r) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → (∀ i, t < s.obs i ω) ∧
        ∀ q, IsMaxOn (extendedTotal s (criterion p) n ω) univ q → dist q t < r := by
  obtain ⟨R, hR, A, hA, hfar⟩ := exterior hp t s
  have ht : t ∈ Icc (t - R) (t + R) := ⟨sub_le_self _ hR.le, le_add_of_nonneg_right hR.le⟩
  obtain ⟨δ, hδ, hex⟩ := compact_exclusion hp ha isCompact_Icc ht
    (truth_log_integrable hp t) s r hr
  have hpos : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2), t < x := by
    rw [law_eq_map]
    apply (ae_map_iff (show Measurable (fun y : ℝ ↦ t + exp y) by fun_prop).aemeasurable
      (p := fun x ↦ t < x) measurableSet_Ioi).mpr
    exact ae_of_all _ fun y ↦ lt_add_of_pos_right _ (exp_pos y)
  have he : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2),
      sliceLog (fun u ↦ (u, p)) x t = (log (D x (t, p)) : EReal) := by
    filter_upwards [hpos] with x hx
    rw [sliceLog, LocalRootExtended.densityLog,
      ite_eq_left (show 0 < D x (t, p) from density_pos hx)]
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
  refine ⟨hs, fun q hq ↦ ?_⟩
  have hq' : q ∈ Icc (t - R) (t + R) := by
    by_contra ho
    obtain ⟨y, _, hy⟩ := hfar n ω hω q ⟨trivial, ho⟩
    exact hy.not_ge ((hq (mem_univ y)).trans (le_add_of_nonneg_right (by positivity)))
  by_contra! h
  exact (hnear n ω hω' q ⟨hq', h⟩).not_ge
    ((hq (mem_univ t)).trans (le_add_of_nonneg_right (by positivity)))

private theorem unique_in_ball {n : ℕ} (p : GB2.Parameter) (t : ℝ) (d : Fin n → ℝ)
    (hd : ∀ i, 0 < d i) {r : ℝ}
    (hc : StrictConcaveOn ℝ (Metric.ball (0 : ℝ) r ∩ {v | ∀ i, 0 < d i + v})
      (outward p d))
    (hl : ∀ q, IsMaxOn (fun u ↦ ∑ i, criterion p (t + d i) u) univ q → dist q t < r)
    {q z : ℝ} (hq : IsMaxOn (fun u ↦ ∑ i, criterion p (t + d i) u) univ q)
    (hz : IsMaxOn (fun u ↦ ∑ i, criterion p (t + d i) u) univ z) : q = z := by
  let K := Metric.ball (0 : ℝ) r ∩ {v | ∀ i, 0 < d i + v}
  have mem (u : ℝ) (hu : IsMaxOn (fun v ↦ ∑ i, criterion p (t + d i) v) univ u) :
      t - u ∈ K := by
    refine ⟨?_, (dominates p t d (x := 0) (by simpa) hu).1⟩
    simpa only [Metric.mem_ball, Real.dist_eq, sub_zero, abs_sub_comm t] using hl u hu
  have hmax : IsMaxOn (outward p d) K (t - q) :=
    fun _ hv ↦ (dominates p t d hv.2 hq).2
  by_contra h
  exact (OneSidedCurvature.beats_of_local hc (mem _ hq) hmax.isLocalMaxOn
    (mem _ hz) (sub_right_injective.ne h)).not_ge (dominates p t d (mem _ hq).2 hz).2

theorem global_unique (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, IsMaxOn (extendedTotal s (criterion p) n ω) univ q})
      atTop (𝓝 0) := by
  obtain ⟨r, hr, A, hA, hc⟩ := strictConcave_event hp ha (excesses t p s)
  obtain ⟨B, hB, hl⟩ := localizes_all hp ha t s hr
  have h := hA.add hB
  rw [zero_add] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_contra hn
  obtain ⟨h1, h2⟩ := not_or.mp hn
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
  rw [← heq] at hloc ⊢
  obtain ⟨a, _, hmax⟩ := global_rule hp ha n
  refine ⟨_, (hmax (fun i ↦ t + d i)).2, ?_⟩
  exact fun _ hz ↦ unique_in_ball p t d hd (hc n ω (not_not.mp h1)) hloc hz
    (hmax (fun i ↦ t + d i)).2

end Asymptotics.ParetoThresholdGlobal
end
