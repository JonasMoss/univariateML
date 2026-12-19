module

public import Asymptotics.Basic.MovingArgmax
public import Asymptotics.Basic.SmoothingSelector
import Mathlib.Topology.Order.Compact
import Mathlib.Topology.Order.MonotoneConvergence
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Topology.Separation.Hausdorff

set_option linter.style.header false

/-! # Selection between a hard fit and positive smoothing widths

Center at the optimal hard fit `h` and subtract its value. On a coupling,
it suffices to confine competitive smooth fits to a compact subset of the
positive-width trials. No continuity across zero width is needed. The
conclusion controls *all* maximizers simultaneously, including ties.

In the limit experiment, a `Winner` is a measurable maximizer on a good
set of paths. When the positive-width criterion is a base value minus a
series of nonnegative continuous penalties, `series_winner` builds one from
`selector` through the envelope of partial sums, and `attain_of_usc` gives
attainment from a compact window.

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
/-- A maximum over the hard trial and the positive widths exists when the
competitive widths lie in a compact window on which the criterion is
upper semicontinuous. -/
theorem attain_of_usc (hK : IsCompact K) (hKS : K ⊆ S) (h0 : F h = 0)
    (hc : ∀ p ∈ S, 0 ≤ F p → p ∈ K) (hu : UpperSemicontinuousOn F K) :
    ∃ p ∈ insert h S, IsMaxOn F (insert h S) p := by
  by_cases hp : ∃ p ∈ S, 0 ≤ F p
  · obtain ⟨p, hp, hv⟩ := hp
    obtain ⟨q, hq, hm⟩ := hu.exists_isMaxOn ⟨p, hc p hp hv⟩ hK
    have hq0 := hv.trans (hm (hc p hp hv))
    refine ⟨q, Or.inr (hKS hq), ?_⟩
    rintro r (rfl | hr)
    · exact h0.le.trans hq0
    · exact (le_total (F r) 0).elim (fun hl ↦ hl.trans hq0) (fun hl ↦ hm (hc r hr hl))
  · push Not at hp
    refine ⟨h, Or.inl rfl, ?_⟩
    rintro r (rfl | hr)
    · exact le_rfl
    · exact (hp r hr).le.trans h0.ge

omit [T2Space X] [FirstCountableTopology X] in
/-- Existence for each sufficiently large sample follows from continuity
on the positive-width window alone. The window may be empty. -/
theorem Window.attain (W : Window h D f S F K)
    (hc : ∀ᶠ n in atTop, K ⊆ D n ∧ ContinuousOn (f n) K) :
    ∀ᶠ n in atTop, ∃ x ∈ insert h (D n), IsMaxOn (f n) (insert h (D n)) x := by
  filter_upwards [W.sample, hc] with n hn hcn
  exact attain_of_usc W.compact hcn.1 hn.1 hn.2 hcn.2.upperSemicontinuousOn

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

/-! ### Measurable winners of the limit experiment -/

/-- A measurable trial from `T x` that maximizes `L x` on `T x` for every `x ∈ G`. -/
structure Winner {D A : Type*} [MeasurableSpace D] [MeasurableSpace A]
    (T : D → Set A) (G : Set D) (L : D → A → ℝ) where
  pick : D → A
  measurable : Measurable pick
  mem : ∀ x, pick x ∈ T x
  max : ∀ x ∈ G, IsMaxOn (L x) (T x) (pick x)

namespace Winner

variable {D A : Type*} [MeasurableSpace D] [MeasurableSpace A] {T : D → Set A} {G : Set D}
  {L : D → A → ℝ} (W : Winner T G L) {x : D}

theorem spec (hx : x ∈ G) : W.pick x ∈ T x ∧ IsMaxOn (L x) (T x) (W.pick x) :=
  ⟨W.mem x, W.max x hx⟩

theorem isLUB (hx : x ∈ G) : IsLUB (L x '' T x) (L x (W.pick x)) :=
  (W.max x hx).isLUB (W.mem x)

theorem measurable_value (hL : Measurable (Function.uncurry L)) :
    Measurable fun x ↦ L x (W.pick x) :=
  hL.comp (measurable_id.prodMk W.measurable)

/-- Pull back along a measurable map onto a good set where the criteria agree. -/
def comp {E : Type*} [MeasurableSpace E] {e : E → D} (he : Measurable e) {G' : Set E}
    {L' : E → A → ℝ} (hG : ∀ y ∈ G', e y ∈ G ∧ L (e y) = L' y) :
    Winner (fun y ↦ T (e y)) G' L' :=
  ⟨W.pick ∘ e, W.measurable.comp he, fun y ↦ W.mem (e y),
    fun y hy ↦ (hG y hy).2 ▸ W.max (e y) (hG y hy).1⟩

/-- Almost sure uniqueness identifies every maximizer with the chosen trial. -/
theorem unique_winner {μ : MeasureTheory.Measure D} (hG : ∀ᵐ x ∂μ, x ∈ G)
    (hu : ∀ᵐ x ∂μ, {p | p ∈ T x ∧ IsMaxOn (L x) (T x) p}.Subsingleton) :
    ∀ᵐ x ∂μ, ∀ p, (p ∈ T x ∧ IsMaxOn (L x) (T x) p) ↔ p = W.pick x := by
  filter_upwards [hG, hu] with x hx hi p
  exact ⟨fun hp ↦ hi hp (W.spec hx), fun he ↦ he.symm ▸ W.spec hx⟩

end Winner

/-! ### Series criteria on the positive-width trials -/

section Series

variable {D A : Type*} [TopologicalSpace D] [TopologicalSpace A]

/-- Infimum of the partial criteria `b p - ∑_{i<n} t x p i`. -/
noncomputable def envelope (b : A → ℝ) (t : D → A → ℕ → ℝ) (x : D) (p : A) : EReal :=
  ⨅ n : ℕ, ((b p - ∑ i ∈ Finset.range n, t x p i : ℝ) : EReal)

theorem envelope_usc {S : Set A} {b : A → ℝ} {t : D → A → ℕ → ℝ} (hb : ContinuousOn b S)
    (ht : ∀ i, ContinuousOn (fun z : D × A ↦ t z.1 z.2 i) (univ ×ˢ S)) :
    UpperSemicontinuousOn (Function.uncurry (envelope b t)) (univ ×ˢ S) :=
  upperSemicontinuousOn_iInf (f := fun n (z : D × A) ↦
    ((b z.2 - ∑ i ∈ Finset.range n, t z.1 z.2 i : ℝ) : EReal)) fun _ ↦
    (continuous_coe_real_ereal.comp_continuousOn ((hb.comp (s := univ ×ˢ S)
      continuous_snd.continuousOn fun _ hz ↦ hz.2).sub (continuousOn_finsetSum _ fun i _ ↦ ht i))).upperSemicontinuousOn

omit [TopologicalSpace D] [TopologicalSpace A] in
theorem envelope_eq {b : A → ℝ} {t : D → A → ℕ → ℝ} {x : D} {p : A}
    (h0 : ∀ i, 0 ≤ t x p i) (hs : Summable (t x p)) :
    envelope b t x p = ((b p - ∑' i, t x p i : ℝ) : EReal) :=
  iInf_eq_of_tendsto (fun _ _ hmn ↦ EReal.coe_le_coe (sub_le_sub_left
    (Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hmn)
      fun i _ _ ↦ h0 i) _))
    ((continuous_coe_real_ereal.tendsto _).comp (hs.hasSum.tendsto_sum_nat.const_sub _))

/-- On a slice where the criterion is the series, it is upper semicontinuous. -/
theorem series_usc {x : D} {S : Set A} {b : A → ℝ} {t : D → A → ℕ → ℝ} (hb : ContinuousOn b S)
    (ht : ∀ i, ContinuousOn (fun z : D × A ↦ t z.1 z.2 i) (univ ×ˢ S))
    (h0 : ∀ p i, 0 ≤ t x p i) {F : A → ℝ}
    (hF : ∀ p ∈ S, Summable (t x p) ∧ F p = b p - ∑' i, t x p i) :
    UpperSemicontinuousOn F S := by
  have hu := (envelope_usc hb ht).comp (Continuous.prodMk_right x).continuousOn
    (fun p hp ↦ ⟨trivial, hp⟩)
  have he (q : A) (hq : q ∈ S) :
      (Function.uncurry (envelope b t) ∘ fun q ↦ (x, q)) q = (F q : EReal) := by
    change envelope b t x q = _
    rw [envelope_eq (h0 q) (hF q hq).1, (hF q hq).2]
  intro p hp y hy
  filter_upwards [hu p hp y (by beta_reduce; rw [he p hp]; exact EReal.coe_lt_coe hy),
    self_mem_nhdsWithin] with q hq hqS
  beta_reduce at hq
  rw [he q hqS] at hq
  exact EReal.coe_lt_coe_iff.mp hq

variable [MeasurableSpace D] [OpensMeasurableSpace D]
  [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

/-- **Series winner.** A criterion equal on positive widths to a base
value minus a series of nonnegative continuous penalties has a measurable
winner on every path where its maximum is attained. -/
theorem series_winner {S : Set A} (h : A) (hs : IsSigmaCompact S) (hne : S.Nonempty)
    {F : D → A → ℝ} (hf : Measurable (Function.uncurry F)) {b : A → ℝ} (hb : ContinuousOn b S)
    {t : D → A → ℕ → ℝ} (ht : ∀ i, ContinuousOn (fun z : D × A ↦ t z.1 z.2 i) (univ ×ˢ S))
    (h0 : ∀ x p i, 0 ≤ t x p i) {G : Set D}
    (hG : ∀ x ∈ G, (∀ p ∈ S, Summable (t x p) ∧ F x p = b p - ∑' i, t x p i) ∧
      ∃ q ∈ insert h S, IsMaxOn (F x) (insert h S) q) :
    Nonempty (Winner (fun _ ↦ insert h S) G F) := by
  obtain ⟨a, ha, hw⟩ := selector h hs hne hf (envelope_usc hb ht)
  refine ⟨⟨a, ha, fun x ↦ (hw x).1, fun x hx ↦ ((hw x).2 (fun p hp ↦ ?_) (hG x hx).2).1⟩⟩
  rw [envelope_eq (h0 x p) ((hG x hx).1 p hp).1, ((hG x hx).1 p hp).2]

end Series

end Asymptotics.SmoothingWinner
