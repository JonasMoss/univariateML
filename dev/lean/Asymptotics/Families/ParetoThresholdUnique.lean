module

public import Asymptotics.Families.ParetoJointUnique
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
  obtain ⟨R, hR, hg⟩ := exterior hp t s
  have ht : t ∈ Icc (t - R) (t + R) := ⟨sub_le_self _ hR.le, le_add_of_nonneg_right hR.le⟩
  obtain ⟨δ, hδ, hex⟩ := compact_exclusion hp ha isCompact_Icc ht s r hr
  obtain ⟨G, hG, hl⟩ := ParetoJointTransfer.localizes_all (fun u : ℝ ↦ (u, p)) rfl s
    (subset_univ _) ht hg hδ hex
  exact ⟨G, hG, fun n ω hω ↦ ⟨(hl n ω hω).1, fun q hq ↦ (hl n ω hω).2 q trivial hq⟩⟩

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
