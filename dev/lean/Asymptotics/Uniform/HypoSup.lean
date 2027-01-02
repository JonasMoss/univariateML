module

public import Mathlib.Topology.Instances.EReal.Lemmas
public import Mathlib.Topology.MetricSpace.ProperSpace
import Mathlib.Topology.Sequences
import Mathlib.Tactic

set_option linter.style.header false

/-! # Hypo-convergence, convergence of sets and suprema

`HypoTendsto f g l` is hypo-convergence of functions `f i : H → [-∞, ∞]` to `g`, and
`SetTendsto F G l` is Painlevé-Kuratowski convergence of the sets `F i` to `G`. Both are
stated with an arbitrary filter `l` and neighbourhoods. For sequences they are the usual
definitions: `hypoTendsto_iff_seq`, `setTendsto_iff_seq`.

* `SetTendsto.isClosed`: the limit is closed.
* `exists_subseq_setTendsto`: every sequence of sets has a convergent subsequence.
* `HypoTendsto.eventually_biSup_le`: on a compact set the supremum over `F i` is, in the
  limit, at most the supremum of `g` over `G`.
* `HypoTendsto.eventually_lt_biSup`: over the whole space the lower bound is automatic.
* `tendsto_biSup_of_visible`: over `F i` it holds if a subset `F'` of `G` has the same supremum and
  the values converge at fixed points of `F i` that approach each point of `F'`.

This is the deterministic part of Theorem 27 of `dev/research/uniform-wilks/interest.md`.

## Deviations

The set `F'` need not be countable here. Countability matters for the almost sure version only.
-/

public section

open Filter Set Topology

namespace Asymptotics.Uniform

variable {ι κ H : Type*} [TopologicalSpace H]

/-- Hypo-convergence. Near `t` the `f i` are eventually at most `g t`, up to a small error, and
each neighbourhood of `t` has points with `f i` almost `g t`. -/
structure HypoTendsto (f : ι → H → EReal) (g : H → EReal) (l : Filter ι) : Prop where
  upper : ∀ t c, g t < c → ∀ᶠ q in l ×ˢ 𝓝 t, f q.1 q.2 < c
  lower : ∀ t c, c < g t → ∀ V ∈ 𝓝 t, ∀ᶠ i in l, ∃ x ∈ V, c < f i x

/-- Painlevé-Kuratowski convergence. A point outside `G` has a neighbourhood that is eventually
disjoint from `F i`, and every neighbourhood of a point of `G` eventually meets `F i`. -/
structure SetTendsto (F : ι → Set H) (G : Set H) (l : Filter ι) : Prop where
  upper : ∀ t ∉ G, ∀ᶠ q in l ×ˢ 𝓝 t, q.2 ∉ F q.1
  lower : ∀ t ∈ G, ∀ V ∈ 𝓝 t, ∀ᶠ i in l, (F i ∩ V).Nonempty

section Basic

variable {f : ι → H → EReal} {g : H → EReal} {l : Filter ι} {F : ι → Set H} {G : Set H}

theorem HypoTendsto.comp (h : HypoTendsto f g l) {m : Filter κ} {χ : κ → ι}
    (hχ : Tendsto χ m l) : HypoTendsto (fun k ↦ f (χ k)) g m where
  upper t c hc := (hχ.prodMap tendsto_id).eventually (h.upper t c hc)
  lower t c hc V hV := hχ.eventually (h.lower t c hc V hV)

theorem SetTendsto.comp (h : SetTendsto F G l) {m : Filter κ} {χ : κ → ι}
    (hχ : Tendsto χ m l) : SetTendsto (fun k ↦ F (χ k)) G m where
  upper t ht := (hχ.prodMap tendsto_id).eventually (h.upper t ht)
  lower t ht V hV := hχ.eventually (h.lower t ht V hV)

theorem HypoTendsto.mono {m : Filter ι} (h : HypoTendsto f g l) (hm : m ≤ l) :
    HypoTendsto f g m := h.comp (tendsto_id'.mpr hm)

theorem SetTendsto.mono {m : Filter ι} (h : SetTendsto F G l) (hm : m ≤ l) :
    SetTendsto F G m := h.comp (tendsto_id'.mpr hm)

/-- The upper bound along points that converge. -/
theorem HypoTendsto.eventually_lt (h : HypoTendsto f g l) {u : ι → H} {t : H}
    (hu : Tendsto u l (𝓝 t)) {c : EReal} (hc : g t < c) : ∀ᶠ i in l, f i (u i) < c :=
  (tendsto_id.prodMk hu).eventually (h.upper t c hc)

/-- A limit of points of `F i` is in the limit set, even if the points are in `F i`
frequently only. -/
theorem SetTendsto.mem_of_tendsto (h : SetTendsto F G l) {u : ι → H} {t : H}
    (hu : Tendsto u l (𝓝 t)) (hF : ∃ᶠ i in l, u i ∈ F i) : t ∈ G := by
  by_contra ht
  exact hF ((tendsto_id.prodMk hu).eventually (h.upper t ht))

/-- A limit of sets is closed. -/
theorem SetTendsto.isClosed [l.NeBot] (h : SetTendsto F G l) : IsClosed G := by
  rw [← isOpen_compl_iff, isOpen_iff_mem_nhds]
  intro t ht
  obtain ⟨a, ha, V, hV, hs⟩ := mem_prod_iff.mp (h.upper t ht)
  obtain ⟨W, hWV, hW, htW⟩ := mem_nhds_iff.mp hV
  refine mem_of_superset (hW.mem_nhds htW) fun s hs' hG ↦ ?_
  obtain ⟨i, hi, x, hx, hxW⟩ :=
    ((eventually_mem_set.mpr ha).and (h.lower s hG W (hW.mem_nhds hs'))).exists
  exact hs (mk_mem_prod hi (hWV hxW)) hx

/-- The limit of a convergent family of sets is unique. -/
theorem SetTendsto.unique [l.NeBot] {G' : Set H} (h : SetTendsto F G l)
    (h' : SetTendsto F G' l) : G = G' := by
  have key {A B : Set H} (hA : SetTendsto F A l) (hB : SetTendsto F B l) : A ⊆ B := by
    intro t ht
    by_contra hn
    obtain ⟨a, ha, V, hV, hs⟩ := mem_prod_iff.mp (hB.upper t hn)
    obtain ⟨i, hi, x, hx, hxV⟩ :=
      ((eventually_mem_set.mpr ha).and (hA.lower t ht V hV)).exists
    exact hs (mk_mem_prod hi hxV) hx
  exact (key h h').antisymm (key h' h)

/-- **Compactness of set convergence.** In a second countable space every sequence of sets has
a convergent subsequence, with a closed limit. -/
theorem exists_subseq_setTendsto [SecondCountableTopology H] (F : ℕ → Set H) :
    ∃ χ : ℕ → ℕ, StrictMono χ ∧ ∃ G, IsClosed G ∧ SetTendsto (fun k ↦ F (χ k)) G atTop := by
  classical
  let B := TopologicalSpace.countableBasis H
  have hB := TopologicalSpace.isBasis_countableBasis H
  let a (n : ℕ) (b : B) : Bool := decide (F n ∩ b).Nonempty
  obtain ⟨z, χ, hχ, hz⟩ := CompactSpace.tendsto_subseq a
  have hev (b : B) : ∀ᶠ k in atTop, a (χ k) b = z b :=
    (tendsto_pi_nhds.mp hz b).eventually (eventually_mem_set.mpr (by simp : {z b} ∈ 𝓝 (z b)))
  have hS : SetTendsto (fun k ↦ F (χ k)) {t | ∀ b : B, t ∈ (b : Set H) → z b = true} atTop := by
    constructor
    · intro t ht
      simp only [mem_ofPred_eq, not_forall] at ht
      obtain ⟨b, htb, hzb⟩ := ht
      filter_upwards [(hev b).prod_mk ((hB.isOpen b.2).mem_nhds htb)] with q hq hqF
      refine hzb (hq.1 ▸ ?_)
      exact decide_eq_true ⟨q.2, hqF, hq.2⟩
    · intro t ht V hV
      obtain ⟨b, hb, htb, hbV⟩ := hB.mem_nhds_iff.mp hV
      filter_upwards [hev ⟨b, hb⟩] with k hk
      rw [ht ⟨b, hb⟩ htb] at hk
      exact (of_decide_eq_true hk).mono (inter_subset_inter_right _ hbV)
  exact ⟨χ, hχ, _, hS.isClosed, hS⟩

end Basic

section Seq

variable [FirstCountableTopology H]

omit [FirstCountableTopology H] in
/-- A sequence on a subsequence of the indices extends to all indices, with the same limit. -/
theorem exists_extend_seq {t : H} {v w : ℕ → H} {χ : ℕ → ℕ} (hχ : StrictMono χ)
    (hv : Tendsto v atTop (𝓝 t)) (hw : Tendsto w atTop (𝓝 t)) :
    ∃ u : ℕ → H, Tendsto u atTop (𝓝 t) ∧ (∀ k, u (χ k) = w k) ∧
      ∀ n, (∀ k, χ k ≠ n) → u n = v n := by
  classical
  let u (n : ℕ) : H := if hn : ∃ k, χ k = n then w hn.choose else v n
  have hu (k : ℕ) : u (χ k) = w k := by
    have he : ∃ j, χ j = χ k := ⟨k, rfl⟩
    simp only [u, dite_eq_left he]
    rw [hχ.injective he.choose_spec]
  have hu' (n : ℕ) (hn : ∀ k, χ k ≠ n) : u n = v n :=
    dite_eq_right (not_exists.mpr hn)
  refine ⟨u, tendsto_def.mpr fun V hV ↦ ?_, hu, hu'⟩
  obtain ⟨N, hN⟩ := eventually_atTop.mp (hw.eventually hV)
  filter_upwards [hv.eventually hV, eventually_ge_atTop (χ N)] with n hn hNn
  change u n ∈ V
  by_cases he : ∃ k, χ k = n
  · obtain ⟨k, rfl⟩ := he
    rw [hu]
    exact hN k (hχ.le_iff_le.mp hNn)
  · rw [hu' n (not_exists.mp he)]
    exact hn

/-- Uniformity near a point from sequences. The sequences may be restricted by a relation `R`
that holds along some sequence `v` with the same limit. -/
theorem eventually_prod_nhds_of_seq {t : H} {R Q : ℕ → H → Prop} {v : ℕ → H}
    (hv : Tendsto v atTop (𝓝 t)) (hR : ∀ n, R n (v n))
    (h : ∀ u : ℕ → H, Tendsto u atTop (𝓝 t) → (∀ n, R n (u n)) → ∀ᶠ n in atTop, Q n (u n)) :
    ∀ᶠ q in atTop ×ˢ 𝓝 t, R q.1 q.2 → Q q.1 q.2 := by
  by_contra hn
  obtain ⟨q, hq, hbad⟩ := exists_seq_forall_of_frequently (not_eventually.mp hn)
  rw [tendsto_prod_iff'] at hq
  obtain ⟨χ, hχ, hm⟩ := strictMono_subseq_of_tendsto_atTop hq.1
  obtain ⟨u, ht, hu, hu'⟩ := exists_extend_seq hm hv (hq.2.comp hχ.tendsto_atTop)
  simp only [Function.comp_apply] at hu hu'
  have hRu (n : ℕ) : R n (u n) := by
    by_cases he : ∃ k, (q (χ k)).1 = n
    · obtain ⟨k, rfl⟩ := he
      rw [hu]
      by_contra hr
      exact hbad (χ k) fun h ↦ absurd h hr
    · rw [hu' n (not_exists.mp he)]
      exact hR n
  obtain ⟨k, hk⟩ := (hm.tendsto_atTop.eventually (h u ht hRu)).exists
  simp only [Function.comp_apply] at hk
  rw [hu] at hk
  exact hbad (χ k) fun _ ↦ hk

/-- A sequence of points from points in every neighbourhood. -/
theorem exists_seq_of_eventually_nhds {t : H} {Q : ℕ → ℕ → H → Prop}
    (hQ : ∀ n, Antitone fun m ↦ {x | Q m n x})
    (h : ∀ m, ∀ V ∈ 𝓝 t, ∀ᶠ n in atTop, ∃ x ∈ V, Q m n x) :
    ∃ u : ℕ → H, Tendsto u atTop (𝓝 t) ∧ ∀ m, ∀ᶠ n in atTop, Q m n (u n) := by
  classical
  obtain ⟨V, hV⟩ := (𝓝 t).exists_antitone_basis
  choose N hN using fun m ↦ eventually_atTop.mp (h m (V m) (hV.1.mem_of_mem trivial))
  let m (n : ℕ) : ℕ := Nat.findGreatest (fun j ↦ N j ≤ n) n
  have hm (j : ℕ) : ∀ᶠ n in atTop, j ≤ m n := by
    filter_upwards [eventually_ge_atTop (max j (N j))] with n hn
    exact Nat.le_findGreatest (le_of_max_le_left hn) (le_of_max_le_right hn)
  let u (n : ℕ) : H := if hn : ∃ x ∈ V (m n), Q (m n) n x then hn.choose else t
  have hu : ∀ᶠ n in atTop, u n ∈ V (m n) ∧ Q (m n) n (u n) := by
    filter_upwards [eventually_ge_atTop (N 0)] with n hn
    have hmn : N (m n) ≤ n := Nat.findGreatest_spec (P := fun j ↦ N j ≤ n) (Nat.zero_le n) hn
    have he := hN (m n) n hmn
    simp only [u, dite_eq_left he]
    exact he.choose_spec
  refine ⟨u, tendsto_def.mpr fun W hW ↦ ?_, fun j ↦ ?_⟩
  · obtain ⟨j, -, hj⟩ := hV.1.mem_iff.mp hW
    filter_upwards [hu, hm j] with n hn hjn
    exact hj (hV.2 hjn hn.1)
  · filter_upwards [hu, hm j] with n hn hjn
    exact hQ n hjn hn.2

/-- Set convergence in terms of sequences: `G` contains all limits along subsequences, here in
the form of points that are in `F n` infinitely often, and every point of `G` is a
limit of points of `F n`. -/
theorem setTendsto_iff_seq {F : ℕ → Set H} {G : Set H} : SetTendsto F G atTop ↔
    (∀ t (u : ℕ → H), Tendsto u atTop (𝓝 t) → (∃ᶠ n in atTop, u n ∈ F n) → t ∈ G) ∧
    ∀ t ∈ G, ∃ u : ℕ → H, Tendsto u atTop (𝓝 t) ∧ ∀ᶠ n in atTop, u n ∈ F n := by
  constructor
  · intro h
    refine ⟨fun t u hu hF ↦ h.mem_of_tendsto hu hF, fun t ht ↦ ?_⟩
    obtain ⟨u, hu, hF⟩ := exists_seq_of_eventually_nhds (t := t) (Q := fun _ n x ↦ x ∈ F n)
      (fun _ ↦ antitone_const) fun _ V hV ↦ (h.lower t ht V hV).mono
        fun n ⟨x, hx, hxV⟩ ↦ ⟨x, hxV, hx⟩
    exact ⟨u, hu, hF 0⟩
  · rintro ⟨h1, h2⟩
    constructor
    · intro t ht
      refine (eventually_prod_nhds_of_seq (R := fun _ _ ↦ True) (Q := fun n x ↦ x ∉ F n)
        tendsto_const_nhds (fun _ ↦ trivial) fun u hu _ ↦ ?_).mono fun _ hq ↦ hq trivial
      by_contra hn
      exact ht (h1 t u hu (by simpa using not_eventually.mp hn))
    · intro t ht V hV
      obtain ⟨u, hu, hF⟩ := h2 t ht
      filter_upwards [hu.eventually hV, hF] with n hn hnF using ⟨u n, hnF, hn⟩

/-- Hypo-convergence in terms of sequences. -/
theorem hypoTendsto_iff_seq {f : ℕ → H → EReal} {g : H → EReal} : HypoTendsto f g atTop ↔
    ∀ t, (∀ u : ℕ → H, Tendsto u atTop (𝓝 t) → limsup (fun n ↦ f n (u n)) atTop ≤ g t) ∧
      ∃ u : ℕ → H, Tendsto u atTop (𝓝 t) ∧ Tendsto (fun n ↦ f n (u n)) atTop (𝓝 (g t)) := by
  constructor
  · intro h t
    refine ⟨fun u hu ↦ le_of_forall_gt_imp_ge_of_dense fun c hc ↦
      limsup_le_of_le (by isBoundedDefault) ((h.eventually_lt hu hc).mono fun _ ↦ le_of_lt), ?_⟩
    rcases eq_or_ne (g t) ⊥ with hb | hb
    · refine ⟨fun _ ↦ t, tendsto_const_nhds, ?_⟩
      rw [hb]
      exact tendsto_order.mpr ⟨fun a ha ↦ absurd ha not_lt_bot,
        fun a ha ↦ h.eventually_lt tendsto_const_nhds (hb ▸ ha)⟩
    obtain ⟨c, hc, hl, hct⟩ := exists_seq_strictMono_tendsto' (bot_lt_iff_ne_bot.mpr hb)
    obtain ⟨u, hu, hQ⟩ := exists_seq_of_eventually_nhds (t := t) (Q := fun m n x ↦ c m < f n x)
      (fun n _ _ hab x hx ↦ (hc.monotone hab).trans_lt hx)
      fun m V hV ↦ h.lower t (c m) (hl m).2 V hV
    refine ⟨u, hu, tendsto_order.mpr ⟨fun a ha ↦ ?_, fun a ha ↦ h.eventually_lt hu ha⟩⟩
    obtain ⟨m, hm⟩ := (hct.eventually_const_lt ha).exists
    exact (hQ m).mono fun n hn ↦ hm.trans hn
  · intro h
    constructor
    · intro t c hc
      refine (eventually_prod_nhds_of_seq (R := fun _ _ ↦ True) (Q := fun n x ↦ f n x < c)
        tendsto_const_nhds (fun _ ↦ trivial) fun u hu _ ↦ ?_).mono fun _ hq ↦ hq trivial
      exact eventually_lt_of_limsup_lt (((h t).1 u hu).trans_lt hc) (by isBoundedDefault)
    · intro t c hc V hV
      obtain ⟨u, hu, hf⟩ := (h t).2
      filter_upwards [hu.eventually hV, hf.eventually_const_lt hc] with n hn hcn
      exact ⟨u n, hn, hcn⟩

end Seq

section Sup

variable {f : ι → H → EReal} {g : H → EReal} {l : Filter ι} {F : ι → Set H} {G K : Set H}

/-- **The supremum from above.** Over `F i` and a compact set the supremum of `f i` is in the limit
at most that of `g` over the limit of the `F i`. -/
theorem HypoTendsto.eventually_biSup_le (h : HypoTendsto f g l) (hF : SetTendsto F G l)
    (hK : IsCompact K) {c : EReal} (hc : (⨆ t ∈ G, g t) < c) :
    ∀ᶠ i in l, (⨆ t ∈ F i ∩ K, f i t) ≤ c := by
  have hs : {q : ι × H | q.2 ∈ F q.1 → f q.1 q.2 < c} ∈ l ×ˢ 𝓝ˢ K := by
    refine hK.mem_prod_nhdsSet_of_forall fun t _ ↦ ?_
    by_cases ht : t ∈ G
    · exact (h.upper t c ((le_biSup g ht).trans_lt hc)).mono fun _ hq _ ↦ hq
    · exact (hF.upper t ht).mono fun _ hq hq' ↦ absurd hq' hq
  obtain ⟨a, ha, V, hV, hsub⟩ := mem_prod_iff.mp hs
  filter_upwards [ha] with i hi
  exact iSup₂_le fun t ht ↦ (hsub (mk_mem_prod hi (subset_of_mem_nhdsSet hV ht.2)) ht.1).le

/-- The whole space is the limit of itself. -/
theorem setTendsto_univ : SetTendsto (fun _ : ι ↦ (univ : Set H)) univ l where
  upper t ht := absurd (mem_univ t) ht
  lower t _ _ hV := .of_forall fun _ ↦ ⟨t, mem_univ t, mem_of_mem_nhds hV⟩

/-- **The supremum over the whole space from below.** -/
theorem HypoTendsto.eventually_lt_iSup (h : HypoTendsto f g l) {c : EReal}
    (hc : c < ⨆ t, g t) : ∀ᶠ i in l, c < ⨆ t, f i t := by
  obtain ⟨t, ht⟩ := lt_iSup_iff.mp hc
  filter_upwards [h.lower t c ht univ univ_mem] with i ⟨x, _, hx⟩
  exact hx.trans_le (le_iSup (f i) x)

omit [TopologicalSpace H] in
/-- **The supremum over `F i` from below.** It is enough that the values converge, from below,
at points of `F i` for each point of a set `F'` on which `g` has the same supremum as on `G`. -/
theorem eventually_lt_biSup_of_visible {F' : Set H} (hvis : (⨆ t ∈ F', g t) = ⨆ t ∈ G, g t)
    (hpts : ∀ t ∈ F', ∃ u : ι → H, (∀ᶠ i in l, u i ∈ F i) ∧
      ∀ c < g t, ∀ᶠ i in l, c < f i (u i)) {c : EReal} (hc : c < ⨆ t ∈ G, g t) :
    ∀ᶠ i in l, c < ⨆ t ∈ F i, f i t := by
  rw [← hvis] at hc
  simp only [lt_iSup_iff] at hc
  obtain ⟨t, ht, hct⟩ := hc
  obtain ⟨u, hu, hf⟩ := hpts t ht
  filter_upwards [hu, hf c hct] with i hi hci
  exact hci.trans_le (le_biSup (f i) hi)

/-- **Convergence of the constrained suprema over a compact set**, if the limit of the
constraints is visible through points of `F i ∩ K`. -/
theorem tendsto_biSup_of_visible (h : HypoTendsto f g l) (hF : SetTendsto F G l)
    (hK : IsCompact K) {F' : Set H} (hvis : (⨆ t ∈ F', g t) = ⨆ t ∈ G, g t)
    (hpts : ∀ t ∈ F', ∃ u : ι → H, (∀ᶠ i in l, u i ∈ F i ∩ K) ∧
      Tendsto (fun i ↦ f i (u i)) l (𝓝 (g t))) :
    Tendsto (fun i ↦ ⨆ t ∈ F i ∩ K, f i t) l (𝓝 (⨆ t ∈ G, g t)) := by
  refine tendsto_order.mpr ⟨fun c hc ↦ ?_, fun c hc ↦ ?_⟩
  · refine eventually_lt_biSup_of_visible hvis (fun t ht ↦ ?_) hc
    obtain ⟨u, hu, hf⟩ := hpts t ht
    exact ⟨u, hu, fun c hc ↦ hf.eventually_const_lt hc⟩
  · obtain ⟨d, hd, hdc⟩ := exists_between hc
    exact (h.eventually_biSup_le hF hK hd).mono fun _ hi ↦ hi.trans_lt hdc

/-- If `g < ∞`, the `f i` are eventually bounded above on a compact set by one real number. -/
theorem HypoTendsto.exists_real_bound (h : HypoTendsto f g l) (hg : ∀ t, g t < ⊤)
    (hK : IsCompact K) : ∃ c : ℝ, ∀ᶠ i in l, ∀ t ∈ K, f i t ≤ c := by
  refine hK.induction_on (p := fun s ↦ ∃ c : ℝ, ∀ᶠ i in l, ∀ t ∈ s, f i t ≤ c)
    ⟨0, by simp⟩ (fun s t hst ⟨c, hc⟩ ↦ ⟨c, hc.mono fun _ hi x hx ↦ hi x (hst hx)⟩)
    (fun s t ⟨c, hc⟩ ⟨d, hd⟩ ↦ ⟨max c d, ?_⟩) fun t _ ↦ ?_
  · filter_upwards [hc, hd] with i hi hi'
    rintro x (hx | hx)
    · exact (hi x hx).trans (EReal.coe_le_coe_iff.mpr (le_max_left _ _))
    · exact (hi' x hx).trans (EReal.coe_le_coe_iff.mpr (le_max_right _ _))
  · obtain ⟨c, hc, -⟩ := EReal.lt_iff_exists_real_btwn.mp (hg t)
    obtain ⟨a, ha, V, hV, hs⟩ := mem_prod_iff.mp (h.upper t c hc)
    refine ⟨V, mem_nhdsWithin_of_mem_nhds hV, c, ?_⟩
    filter_upwards [ha] with i hi x hx
    exact (hs (mk_mem_prod hi hx)).le

end Sup

end Asymptotics.Uniform

end
