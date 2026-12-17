module

public import Asymptotics.Families.NIGSideReport
public import Asymptotics.Families.NIGSideCoercive
public import Asymptotics.Basic.CompactLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint maximization on the two scales

Bound the shifted regular coordinate and the square root of the gap
together. The shift then vanishes on the regular scale. A single trial
point in the actual fitting subspace suffices to identify every limit.

## Deviations

This comparison applies to any exact global maximizing choice. It does
not prove uniqueness within the winning branch.
-/

@[expose] public section
open Set Real MeasureTheory Filter Topology
open UnivariateML.NIG2Escape
open Asymptotics.Face (highProbability criterion exists_limit_of_bounded)
namespace Asymptotics.NIGSide

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {F : Ultrafilter (ℕ × Ω)} {s : IIDSample P (law p)} {q : ℕ × Ω → Param}
  {U : Submodule ℝ V} {side : Bool} {S : ℝ} {z : V}

private theorem gap_nonneg {a : Param} (ha : a ∈ feasibleSet p U side) : 0 ≤ gap a :=
  sub_nonneg.mpr ((le_abs_self _).trans ha.2.1)

theorem decision (hp : p ∈ domain) (hf : (F : Filter _) ≤ highProbability P)
    (hS : 0 < S) (hs : Tendsto (sumStat s) (F : Filter _) (𝓝 S))
    (hz : Tendsto (Z s) (F : Filter _) (𝓝 z))
    (hw : ∀ᶠ i in highProbability P, Wins s U side i.1 i.2 (q i)) :
    Tendsto (fun i ↦ regular p i.1 (q i)) (F : Filter _) (𝓝 (best (curvature hp) U z)) ∧
    Tendsto (fun i ↦ root i.1 (q i)) (F : Filter _) (𝓝 (radius p side S)) ∧
    Tendsto (fun i ↦ gain s i (q i)) (F : Filter _)
      (𝓝 (value p (J p) S z (best (curvature hp) U z) (radius p side S))) := by
  have hq := (consistent hp hw).mono_left hf
  have hw' := hw.filter_mono hf
  have hg := hw'.mono fun _ h ↦ gap_nonneg h.1
  have hn := sample_size hf
  have hn' := hn.eventually (eventually_gt_atTop 0)
  let I := curvature hp
  obtain ⟨M₁,h₁⟩ := hz.norm.isBoundedUnder_le.eventually_le
  obtain ⟨M₂,h₂⟩ := (coeff_limit hq).abs.isBoundedUnder_le.eventually_le
  obtain ⟨R,hR⟩ := coercive I (half_pos hS) (max M₁ M₂)
  have hb : ∀ᶠ i in (F : Filter _), ‖moved p i.1 (q i)‖ ≤ R ∧ ‖root i.1 (q i)‖ ≤ R := by
    filter_upwards [h₁,h₂, (cost_limit hf hq hs).eventually_const_le (half_lt_self hS),
      relative hp s hf hq (div_pos I.positive (by norm_num : (0:ℝ) < 4)),
      hw',hn',(base_limit hq).eventually (domain_open.mem_nhds hp)] with i hz' hc hd he hi hni hi'
    apply hR (Z s i) _ _ (coeff (q i)) (cost i.1 (sumStat s i) (q i)) _
      (hz'.trans (le_max_left _ _)) (hc.trans (le_max_right _ _)) hd he
    rw [← gain_eq hp s i hni _ hi' (gap_nonneg hi.1)]
    exact sub_nonneg.mpr (hi.2 (point_mem hp U side))
  obtain ⟨v,hm⟩ := exists_limit_of_bounded F (hb.mono fun _ h ↦ h.1)
  obtain ⟨r,hr⟩ := exists_limit_of_bounded F (hb.mono fun _ h ↦ h.2)
  have hv : Tendsto (fun i ↦ regular p i.1 (q i)) (F : Filter _) (𝓝 v) := by
    simpa only [sub_sub_cancel,sub_zero] using hm.sub (correction (p:=p) hf hg hr)
  have hU : v ∈ U := U.isClosed_of_finiteDimensional.mem_of_tendsto hv
    (hw'.mono fun i h ↦ U.smul_mem _ h.1.2.2.1)
  have hside (he : side = true) : r = 0 := by
    apply tendsto_nhds_unique hr
    apply tendsto_const_nhds.congr'
    filter_upwards [hw'] with i hi
    simp [root,gap,hi.1.2.2.2 he]
  have ha := gain_limit hp hf hq hg hs hz hv hr
  let u := best I U z
  let a := radius p side S
  let y (i : ℕ × Ω) := trial p u a i.1
  have ht : ∀ᶠ i in (F : Filter _), y i ∈ feasibleSet p U side :=
    hn.eventually (trial_mem hp (best_mem I U z) (side:=side) (r:=a)
      (fun h ↦ by simp [a,h]))
  have hy : Tendsto y (F : Filter _) (𝓝 (point p 0)) := (trial_limit p u a).comp hn
  have hyv : Tendsto (fun i ↦ regular p i.1 (y i)) (F : Filter _) (𝓝 u) :=
    tendsto_const_nhds.congr' (hn'.mono fun _ hi ↦ (trial_regular p u a hi).symm)
  have hyr : Tendsto (fun i ↦ root i.1 (y i)) (F : Filter _) (𝓝 a) :=
    tendsto_const_nhds.congr' (hn'.mono fun _ hi ↦
      (trial_root p u (radius_nonneg hp side hS) hi).symm)
  have hy' := gain_limit hp hf hy (ht.mono fun _ h ↦ gap_nonneg h) hs hz hyv hyr
  have hle : value p (J p) S z u a ≤ value p (J p) S z v r := by
    apply le_of_tendsto_of_tendsto hy' ha
    filter_upwards [ht,hw'] with i hi hw''
    exact sub_le_sub (hw''.2 hi) le_rfl
  obtain ⟨rfl,rfl⟩ := optimum hp I hS hU hside hle
  exact ⟨hv,hr,ha⟩

end Asymptotics.NIGSide
