module

public import Asymptotics.Families.BhattWin
import all Asymptotics.Families.BhattClosed

set_option linter.style.header false

/-! # Attainment in the ordinary Bhattacharjee model

An ordinary fit competes with zero half-width by continuity at positive
noise. It then competes with hard intervals by the covering approximation
in `BhattClosed.win_of_soft`. Thus the same ordinary maximizer wins in the
closure, even if a boundary fit ties it.

## Deviations

Both scales are free and strictly positive in the ordinary model. The
equivalence is deterministic and allows either centre restriction.
-/

@[expose] public section
open Set Filter Topology

namespace Asymptotics.BhattInterior
open BhattClosed

def ordinary (held : Bool) (m : ℝ) : Set Bhatt.Param :=
  {q ∈ chart held m | 0 < q.1 ∧ 0 < q.2.2}

def finiteMLE (held : Bool) (m : ℝ) {n : ℕ} (x : Fin n → ℝ) :=
  ∃ q ∈ ordinary held m, IsMaxOn (fun p ↦ ∏ i, density (x i) p) (ordinary held m) q

theorem win_of_ordinary {held : Bool} {m : ℝ} {n : ℕ} {x : Fin n → ℝ} {q : Bhatt.Param}
    (hq : q ∈ ordinary held m)
    (h : IsMaxOn (fun p ↦ ∏ i, density (x i) p) (ordinary held m) q) : win held m x q := by
  apply win_of_soft hq.1
  intro p hp hs
  let r (a : ℝ) : Bhatt.Param := (a, p.2)
  have hr (a : ℝ) (ha : p.1 < a) : r a ∈ ordinary held m := by
    have ha' := hp.1.1.trans_lt ha
    exact ⟨⟨fit_subset ⟨ha'.le, hs⟩, hp.2⟩, ha', hs⟩
  have hc (i : Fin n) :
      Tendsto (fun a ↦ density (x i) (r a)) (𝓝[>] p.1) (𝓝 (density (x i) p)) := by
    have ht : Tendsto (fun a ↦ (x i, r a)) (𝓝[>] p.1) (𝓝[univ ×ˢ D] (x i, p)) := by
      apply tendsto_nhdsWithin_iff.mpr
      refine ⟨?_, ?_⟩
      · exact tendsto_const_nhds.prodMk_nhds
          (tendsto_nhdsWithin_of_tendsto_nhds (tendsto_id.prodMk_nhds tendsto_const_nhds))
      · filter_upwards [self_mem_nhdsWithin] with a ha
        exact ⟨mem_univ _, (hr a ha).1.1⟩
    exact (soft_continuous (w := (x i, p)) ⟨mem_univ _, hp.1⟩ hs).tendsto.comp ht
  apply le_of_tendsto (tendsto_finsetProd Finset.univ fun i _ ↦ hc i)
  filter_upwards [self_mem_nhdsWithin] with a ha
  exact h (hr a ha)

theorem finite_iff (held : Bool) (m : ℝ) {n : ℕ} (x : Fin n → ℝ) :
    finiteMLE held m x ↔ ∃ q, win held m x q ∧ 0 < q.1 ∧ 0 < q.2.2 := by
  constructor
  · rintro ⟨q, hq, h⟩
    exact ⟨q, win_of_ordinary hq h, hq.2⟩
  · rintro ⟨q, h, hq⟩
    exact ⟨q, ⟨h.1, hq⟩, fun p hp ↦ h.2 p hp.1⟩

end Asymptotics.BhattInterior
