module

public import Asymptotics.Families.NIGCauchyWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The two Cauchy maximizers on a convergent path

The tail coordinates and the regular coordinates may be estimated jointly.
Their unique limiting optima can be combined in a single feasible trial.

## Deviations

The conclusion applies to every maximizing sequence on a good path.
It requires no tie-breaking rule within a sample.
-/

@[expose] public section
open Real Set Filter Topology
open UnivariateML.NIG2Escape
open Asymptotics.Face (criterion exists_limit_of_bounded)
namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)

noncomputable def selected (held apex : Bool) (x : Input) :=
  if apex then (0 : ℝ × ℝ) else winner held x

variable {ι : Type*} {F : Ultrafilter ι} {p : BhattRace.Path} {N : ι → ℕ} {q : ι → Param}
  {S : ℝ} {z : V} {U : Submodule ℝ V} {held apex : Bool}

theorem selected_mem {x : Input} (hx : x.1 ∈ good) (held apex : Bool) :
    selected held apex x ∈ cone held := by
  cases apex
  · exact (fit_interior (shape_spec held hx).1 held x.2).2
  · simp [selected,cone]

theorem selected_strict {x : Input} (hx : x.1 ∈ good) {a : ℝ × ℝ} (ha : a ∈ cone held)
    (he : apex = true → a = 0) (hne : a ≠ selected held apex x) :
    objective (points x.1) x.2 a < objective (points x.1) x.2 (selected held apex x) := by
  cases apex
  · exact strict_winner (sizes hx) (shape_spec held hx).1 (shape_spec held hx).2 ha hne
  · exact (hne (he rfl)).elim

theorem decision (hx : p.2 ∈ good) (hn : Tendsto N (F : Filter _) atTop)
    (hs : Tendsto (fun j ↦ mean (obs (N j) p)) (F : Filter _) (𝓝 S))
    (hz : Tendsto (fun j ↦ bulk (N j) p) (F : Filter _) (𝓝 z))
    (he : Expansion p N (F : Filter _)) (hq : Tendsto q (F : Filter _) (𝓝 truth))
    (hw : ∀ᶠ j in (F : Filter _), Win (obs (N j) p) U held apex (q j)) :
    Tendsto (fun j ↦ regular (N j) (q j)) (F : Filter _) (𝓝 (best U z)) ∧
    Tendsto (fun j ↦ scaled (N j) (q j)) (F : Filter _) (𝓝 (selected held apex (p.2,S))) ∧
    Tendsto (fun j ↦ gain (obs (N j) p) (q j)) (F : Filter _)
      (𝓝 (-criterion J z (best U z) + objective (points p.2) S (selected held apex (p.2,S)))) := by
  obtain ⟨B,hB⟩ := window (p:=p) hx hn hs hz he hq hw
  obtain ⟨v,hv⟩ := exists_limit_of_bounded F (hB.mono fun _ h ↦ h.1)
  obtain ⟨a,ha⟩ := exists_limit_of_bounded F (hB.mono fun _ h ↦ h.2)
  have hU : v ∈ U := U.isClosed_of_finiteDimensional.mem_of_tendsto hv
    (hw.mono fun _ h ↦ U.smul_mem _ h.1.2.2.1)
  have hc : a ∈ cone held := by
    have h := hw.mono fun j hj ↦ scaled_mem (N j) hj.1
    exact ⟨le_of_tendsto_of_tendsto ha.snd_nhds.abs ha.fst_nhds (h.mono fun _ hi ↦ hi.1),
      fun ht ↦ tendsto_nhds_unique ha.snd_nhds
        (tendsto_const_nhds.congr' (h.mono fun _ hi ↦ (hi.2 ht).symm))⟩
  have hap (h : apex = true) : a = 0 := by
    subst apex
    exact tendsto_nhds_unique ha (tendsto_const_nhds.congr'
      (hw.mono fun j hj ↦ (scaled_zero (N j) hj.1).symm))
  have hg := gain_limit (p:=p) hx hn hs hz he hq (hw.mono fun _ h ↦ h.1) hv ha
  let u := best U z
  let b := selected held apex (p.2,S)
  let y := fun j ↦ trial u b (N j)
  have ht : ∀ᶠ j in (F : Filter _), y j ∈ feasibleSet U held apex :=
    hn.eventually (trial_mem (best_mem U z) (selected_mem (x:=(p.2,S)) hx held apex)
      (fun h ↦ by simp [selected,h]))
  have hn' := hn.eventually (eventually_gt_atTop 0)
  have hy : Tendsto y (F : Filter _) (𝓝 truth) := (trial_limit u b).comp hn
  have hyv : Tendsto (fun j ↦ regular (N j) (y j)) (F : Filter _) (𝓝 u) :=
    tendsto_const_nhds.congr' (hn'.mono fun _ h ↦ (trial_regular u b h).symm)
  have hya : Tendsto (fun j ↦ scaled (N j) (y j)) (F : Filter _) (𝓝 b) :=
    tendsto_const_nhds.congr' (hn'.mono fun _ h ↦ (trial_scaled u b h).symm)
  have htrial := gain_limit (p:=p) hx hn hs hz he hy ht hyv hya
  have hh := le_of_tendsto_of_tendsto htrial hg
    ((ht.and hw).mono fun _ h ↦ sub_le_sub (h.2.2 h.1) le_rfl)
  have hmin : criterion J z u ≤ criterion J z v := best_min U z hU
  have heq : a = b := by
    by_contra hne
    have hlt : objective (points p.2) S a < objective (points p.2) S b :=
      selected_strict (x:=(p.2,S)) hx hc hap hne
    linarith
  subst a
  have hm : IsMinOn (criterion J z) (U : Set V) v := by
    intro x hx'
    have hle : criterion J z v ≤ criterion J z u := by linarith
    exact hle.trans (best_min U z hx')
  have hve : v = u := Face.argmax_unique U.convex curvature hU (best_mem U z) hm (best_min U z)
  subst v
  exact ⟨hv,ha,hg⟩

end Asymptotics.NIGCauchy
