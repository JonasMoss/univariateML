module

public import Asymptotics.Basic.MovingArgmax
import Mathlib.Topology.Order.Compact
import Mathlib.Topology.Separation.Hausdorff

set_option linter.style.header false

/-! # Selection between a hard fit and positive smoothing widths

Center at the optimal hard fit `h` and subtract its value. On a coupling,
it suffices to confine competitive smooth fits to a compact subset of the
positive-width trials. No continuity across zero width is needed. The
conclusion controls *all* maximizers simultaneously, including ties.

## Deviations

The confinement and moving-trial estimates are pathwise inputs. A unique
limit is required only for selection, not for existence. Reporting the
physical parameters and constructing a measurable coupling are separate.
-/

@[expose] public section

open Set Filter Topology

namespace Asymptotics.SmoothingWinner

variable {X : Type*} [TopologicalSpace X] [T2Space X] [FirstCountableTopology X]
  {h : X} {S K : Set X} {D : ℕ → Set X} {f : ℕ → X → ℝ} {F : X → ℝ}

/-- The hard trial is distinguished even if the parameter domain varies.
`D n` and `S` contain only positive-width trials. -/
structure Window (h : X) (D : ℕ → Set X) (f : ℕ → X → ℝ)
    (S : Set X) (F : X → ℝ) (K : Set X) : Prop where
  compact : IsCompact K
  inside : K ⊆ S
  separate : h ∉ S
  hard : F h = 0
  sample : ∀ᶠ n in atTop, f n h = 0 ∧ ∀ x ∈ D n, 0 ≤ f n x → x ∈ K
  trial : ∀ x ∈ S, (∀ᶠ n in atTop, x ∈ D n) ∧ Tendsto (fun n ↦ f n x) atTop (𝓝 (F x))
  moving : ∀ (u : ℕ → ℕ), Tendsto u atTop atTop → ∀ (z : ℕ → X), ∀ x ∈ K,
    Tendsto z atTop (𝓝 x) → Tendsto (fun j ↦ f (u j) (z j)) atTop (𝓝 (F x))

omit [T2Space X] [FirstCountableTopology X] in
/-- Existence for each sufficiently large sample follows from continuity
on the positive-width window alone. The window may be empty. -/
theorem Window.attain (W : Window h D f S F K)
    (hc : ∀ᶠ n in atTop, K ⊆ D n ∧ ContinuousOn (f n) K) :
    ∀ᶠ n in atTop, ∃ x ∈ insert h (D n), IsMaxOn (f n) (insert h (D n)) x := by
  filter_upwards [W.sample, hc] with n hn hcn
  by_cases hp : ∃ x ∈ D n, 0 < f n x
  · obtain ⟨x, hx, hpos⟩ := hp
    have hxK := hn.2 x hx hpos.le
    obtain ⟨y, hy, hm⟩ := W.compact.exists_isMaxOn ⟨x, hxK⟩ hcn.2
    refine ⟨y, Or.inr (hcn.1 hy), ?_⟩
    have hy0 := hpos.le.trans (hm hxK)
    rintro z (rfl | hz)
    · exact hn.1.le.trans hy0
    · exact (le_total (f n z) 0).elim (fun hl ↦ hl.trans hy0) (fun hl ↦ hm (hn.2 z hz hl))
  · refine ⟨h, Or.inl rfl, ?_⟩
    rintro z (rfl | hz)
    · exact le_rfl
    · exact (le_of_not_gt fun hg ↦ hp ⟨z, hz, hg⟩).trans hn.1.ge

/-- Every sequence of winners has a further subsequence recovering a
limiting maximum, its gain and the exact hard decision. -/
theorem Window.extract (W : Window h D f S F K) {u : ℕ → ℕ} (hu : Tendsto u atTop atTop)
    {z : ℕ → X} (hz : ∀ᶠ j in atTop, z j ∈ insert h (D (u j)) ∧
      IsMaxOn (f (u j)) (insert h (D (u j))) (z j)) :
    ∃ x ∈ insert h S, IsMaxOn F (insert h S) x ∧
      ∃ v : ℕ → ℕ, StrictMono v ∧ Tendsto (z ∘ v) atTop (𝓝 x) ∧
        Tendsto (fun j ↦ f (u (v j)) (z (v j))) atTop (𝓝 (F x)) ∧
        ∀ᶠ j in atTop, z (v j) = h ↔ x = h := by
  have hb : ∀ᶠ j in atTop, z j ∈ insert h K := by
    filter_upwards [hz, hu.eventually W.sample] with j hj hs
    exact hj.1.imp_right fun hd ↦ hs.2 _ hd
      (hs.1.ge.trans (hj.2 (mem_insert _ _)))
  obtain ⟨x, hx, v, hv, ht⟩ := (W.compact.insert h).tendsto_subseq' hb.frequently
  have hvu := hu.comp hv.tendsto_atTop
  have he : ∀ᶠ j in atTop, z (v j) = h ↔ x = h := by
    by_cases hxh : x = h
    · subst x
      have hn : h ∈ Kᶜ := fun hh ↦ W.separate (W.inside hh)
      filter_upwards [ht.eventually (W.compact.isClosed.isOpen_compl.mem_nhds hn),
        hv.tendsto_atTop.eventually hb] with j hj hj'
      exact iff_of_true (hj'.resolve_right hj) rfl
    · filter_upwards [ht.eventually (isClosed_singleton.isOpen_compl.mem_nhds
        (show x ∈ ({h} : Set X)ᶜ from hxh))] with j hj
      exact iff_of_false hj hxh
  have hvf : Tendsto (fun j ↦ f (u (v j)) (z (v j))) atTop (𝓝 (F x)) := by
    rcases hx with hxh | hxK
    · rw [hxh, W.hard]
      apply tendsto_const_nhds.congr'
      filter_upwards [he, hvu.eventually W.sample] with j hj hs
      rw [hj.mpr hxh]
      exact hs.1.symm
    · exact W.moving _ hvu _ x hxK ht
  refine ⟨x, hx.imp_right (fun hk ↦ W.inside hk), ?_, v, hv, ht, hvf, he⟩
  rintro y (rfl | hy)
  · change F y ≤ F x
    rw [W.hard]
    apply ge_of_tendsto hvf
    filter_upwards [hv.tendsto_atTop.eventually hz, hvu.eventually W.sample] with j hj hs
    exact hs.1.ge.trans (hj.2 (mem_insert _ _))
  · apply le_of_tendsto_of_tendsto ((W.trial y hy).2.comp hvu) hvf
    filter_upwards [hv.tendsto_atTop.eventually hz, hvu.eventually (W.trial y hy).1] with j hj hs
    exact hj.2 (Or.inr hs)

/-- Existence in the limit needs no separate compactness estimate on
the infinite series. -/
theorem Window.exists_limit (W : Window h D f S F K)
    (ha : ∀ᶠ n in atTop, ∃ x ∈ insert h (D n), IsMaxOn (f n) (insert h (D n)) x) :
    ∃ x ∈ insert h S, IsMaxOn F (insert h S) x := by
  obtain ⟨z, hz⟩ := eventually_iff_exists_mem.mp ha
  classical
  let a (n : ℕ) := if hn : n ∈ z then (hz.2 n hn).choose else h
  have hw : ∀ᶠ n in atTop, a n ∈ insert h (D n) ∧ IsMaxOn (f n) (insert h (D n)) (a n) := by
    filter_upwards [hz.1] with n hn
    simpa only [a, dite_eq_left hn] using (hz.2 n hn).choose_spec
  obtain ⟨x, hx, hm, _⟩ := W.extract (u := id) tendsto_id hw
  exact ⟨x, hx, hm⟩

/-- Uniformly over the entire sample argmax set, the gain and index
approach the unique winner and the decision stabilizes exactly. -/
theorem Window.all_winners (W : Window h D f S F K)
    (hi : {x | x ∈ insert h S ∧ IsMaxOn F (insert h S) x}.Subsingleton)
    {a : X} (ha : a ∈ insert h S) (hma : IsMaxOn F (insert h S) a)
    {U : Set (X × ℝ)} (hU : U ∈ 𝓝 (a, F a)) :
    ∀ᶠ n in atTop, ∀ x ∈ insert h (D n), IsMaxOn (f n) (insert h (D n)) x →
      (x, f n x) ∈ U ∧ (x = h ↔ a = h) := by
  by_contra he
  obtain ⟨u, hu, hbad⟩ := extraction_of_frequently_atTop (not_eventually.mp he)
  push Not at hbad
  choose z hz hm hb using hbad
  obtain ⟨x, hx, hmx, v, _, ht, hval, heq⟩ := W.extract hu.tendsto_atTop
    (z := z) (Eventually.of_forall fun j ↦ ⟨hz j, hm j⟩)
  have hexa : x = a := hi ⟨hx, hmx⟩ ⟨ha, hma⟩
  subst x
  obtain ⟨j, hj, hj'⟩ := (((ht.prodMk_nhds hval).eventually hU).and heq).exists
  rcases hb (v j) hj with ⟨hz, ha⟩ | ⟨hz, ha⟩
  · exact ha (hj'.mp hz)
  · exact hz (hj'.mpr ha)

/-- Joint pathwise law for an arbitrary choice, with hard indicator as
a real coordinate for subsequent use in weak convergence. -/
theorem Window.selection [DecidableEq X] (W : Window h D f S F K)
    (hi : {x | x ∈ insert h S ∧ IsMaxOn F (insert h S) x}.Subsingleton)
    {a : X} (ha : a ∈ insert h S) (hma : IsMaxOn F (insert h S) a)
    {w : ℕ → X} (hw : ∀ᶠ n in atTop, w n ∈ insert h (D n) ∧
      IsMaxOn (f n) (insert h (D n)) (w n)) :
    Tendsto (fun n ↦ ((w n, f n (w n)), if w n = h then (1 : ℝ) else 0))
      atTop (𝓝 ((a, F a), if a = h then (1 : ℝ) else 0)) := by
  have ht : Tendsto (fun n ↦ (w n, f n (w n))) atTop (𝓝 (a, F a)) := by
    apply tendsto_def.mpr
    intro U hU
    filter_upwards [W.all_winners hi ha hma hU, hw] with n hn h
    exact (hn _ h.1 h.2).1
  refine ht.prodMk_nhds (tendsto_const_nhds.congr' ?_)
  filter_upwards [W.all_winners hi ha hma univ_mem, hw] with n hn hw'
  simp [(hn _ hw'.1 hw'.2).2]

end Asymptotics.SmoothingWinner
