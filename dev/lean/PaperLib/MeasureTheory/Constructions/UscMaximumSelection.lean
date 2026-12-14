module

public import PaperLib.MeasureTheory.Constructions.BergeMaximum

import Mathlib.Topology.Semicontinuity.Hemicontinuity

/-!
# Upper Semicontinuous Maximum Theorem and Measurable Argmax Selection

This module extends `PaperLib.MeasureTheory.Constructions.BergeMaximum` and
`PaperLib.MeasureTheory.Constructions.MeasurableSelection` from jointly continuous real-valued
objectives to upper semicontinuous extended-real (`EReal`) and real-valued objectives over
compact-valued upper hemicontinuous correspondences. It develops:

- The sequential characterization of compact-valued upper hemicontinuous correspondences
  (subsequence extraction into the limiting fiber under first-countability, the converse from
  sequential compactness along convergent sequences, and the full equivalence on first-countable
  domains into pseudo-metrizable codomains).
- The extended-real supremum value function `MeasureTheory.erealCorrespondenceSup` and argmax
  correspondence `MeasureTheory.erealArgmaxCorrespondence` with complete definitional and order
  APIs.
- The half-Berge maximum theorem in full topological generality: nonemptiness and compactness of
  argmax fibers and upper semicontinuity of the extended-real and real-valued supremum functions
  for objectives that are upper semicontinuous on the correspondence graph.
- Effros measurability of the argmax correspondence into pseudo-metrizable spaces (proved under
  standard Lean axioms via closed-set restrictions and Borel measurability of upper semicontinuous
  `EReal`
  value functions) and Borel measurable argmax selection into Polish Borel spaces (the
  Bäuerle–Rieder / Schäl measurable selection theorem) via Kuratowski–Ryll-Nardzewski selection.

## Main declarations

- `UpperHemicontinuousAt.exists_mapClusterPt_mem`,
  `UpperHemicontinuousAt.exists_subseq_tendsto_mem`,
  `UpperHemicontinuous.exists_subseq_tendsto_mem`,
  `MeasureTheory.upperHemicontinuous_of_forall_seq_exists_subseq`,
  `MeasureTheory.isSeqCompact_of_forall_seq_exists_subseq`,
  `MeasureTheory.upperHemicontinuous_and_isCompact_iff_seq`: sequential characterization of
  compact-valued upper hemicontinuous correspondences.
- `MeasureTheory.erealCorrespondenceSup`, `MeasureTheory.erealArgmaxCorrespondence`: extended-real
  supremum value function $F^*(x) = \sup_{a \in \Gamma(x)} F(x, a)$ and argmax correspondence
  $\Gamma^*(x)$ with `_def`, `@[simp, grind =]`, and order-characterization APIs.
- `MeasureTheory.erealArgmaxCorrespondence_nonempty`,
  `MeasureTheory.isCompact_erealArgmaxCorrespondence`,
  `MeasureTheory.isClosed_erealArgmaxCorrespondence`,
  `MeasureTheory.upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn`,
  `MeasureTheory.upperSemicontinuous_erealCorrespondenceSup`: maximum attainment, compactness of
  argmax fibers, and upper semicontinuity of the extended-real value function.
- `MeasureTheory.isEffrosMeasurable_erealArgmaxCorrespondence_of_upperSemicontinuousOn`,
  `MeasureTheory.isEffrosMeasurable_erealArgmaxCorrespondence`,
  `MeasureTheory.exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn`,
  `MeasureTheory.exists_measurable_mem_erealArgmaxCorrespondence`,
  `MeasureTheory.erealMeasurableArgmaxSelector`: Effros measurability and Borel measurable argmax
  selection for upper semicontinuous `EReal` objectives into Polish Borel spaces.
- `MeasureTheory.upperSemicontinuous_correspondenceSup_of_upperSemicontinuousOn`,
  `MeasureTheory.upperSemicontinuous_correspondenceSup`,
  `MeasureTheory.exists_measurable_mem_argmaxCorrespondence_of_upperSemicontinuousOn`,
  `MeasureTheory.exists_measurable_mem_argmaxCorrespondence_of_upperSemicontinuous`: real-valued
  upper semicontinuous maximum and measurable selection corollaries.
- `MeasureTheory.upperSemicontinuous_indicator_nonpos_zero`,
  `MeasureTheory.not_continuousOn_indicator_nonpos_zero_graph`,
  `MeasureTheory.erealCorrespondenceSup_indicator_nonpos_zero`,
  `MeasureTheory.erealArgmaxCorrespondence_dropAtOne_eq_empty`,
  `MeasureTheory.not_upperSemicontinuousOn_dropAtOne_graph`: nontrivial positive and negative
  witnesses on $\mathbb{R} \times [-1, 1]$.
-/

@[expose] public section

section SequentialUpperHemicontinuity

open Filter Set Topology

section ClusterAndSubseq

variable {X A : Type*} [TopologicalSpace X] [TopologicalSpace A]

/-- If $\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous at $x$ with compact fiber
$\Gamma(x)$, and along a nontrivial filter $l$ we have $u_i \to x$ and $a_i \in \Gamma(u_i)$
eventually, then $(a_i)$ admits a cluster point in $\Gamma(x)$. -/
theorem _root_.UpperHemicontinuousAt.exists_mapClusterPt_mem {Γ : X → Set A} {x : X}
    (hΓ : UpperHemicontinuousAt Γ x) (hcomp : IsCompact (Γ x))
    {ι : Type*} {l : Filter ι} [l.NeBot] {u : ι → X} (hu : Tendsto u l (𝓝 x))
    {a : ι → A} (ha : ∀ᶠ i in l, a i ∈ Γ (u i)) :
    ∃ y ∈ Γ x, MapClusterPt y l a := by
  by_contra h
  push Not at h
  have h_local : ∀ y : A, ∃ U : Set A, IsOpen U ∧
      (y ∈ Γ x → y ∈ U ∧ ∀ᶠ i in l, a i ∉ U) := fun y ↦ by
    by_cases hy : y ∈ Γ x
    · have hnot : ¬ ClusterPt y (map a l) := h y hy
      rw [clusterPt_iff_not_disjoint, not_not, Filter.disjoint_iff] at hnot
      obtain ⟨V, hV, S, hS, hVS⟩ := hnot
      obtain ⟨U, hUV, hU_open, hyU⟩ := mem_nhds_iff.mp hV
      refine ⟨U, hU_open, fun _ ↦ ⟨hyU, ?_⟩⟩
      exact Filter.Eventually.mono (mem_map.mp hS) fun i hi hiU ↦
        hVS.notMem_of_mem_left (hUV hiU) hi
    · exact ⟨univ, isOpen_univ, fun hy' ↦ (hy hy').elim⟩
  choose U hU_open hU_spec using h_local
  obtain ⟨b, hb_sub, hb_fin, hb_cover⟩ := hcomp.elim_finite_subcover_image
    (fun y _ ↦ hU_open y) (fun y hy ↦ mem_biUnion hy (hU_spec y hy).1)
  have hW_open : IsOpen (⋃ y ∈ b, U y) := _root_.isOpen_biUnion fun y _ ↦ hU_open y
  have h_ev_in : ∀ᶠ i in l, a i ∈ ⋃ y ∈ b, U y := by
    filter_upwards [hu.eventually (hΓ.forall_isOpen _ hW_open hb_cover), ha] with i hsub hai
    exact hsub hai
  have h_ev_out : ∀ᶠ i in l, ∀ y ∈ b, a i ∉ U y := by
    have hmem : (⋂ y ∈ b, {i : ι | a i ∉ U y}) ∈ l :=
      (biInter_mem hb_fin).mpr fun y hy ↦ (hU_spec y (hb_sub hy)).2
    filter_upwards [hmem] with i hi y hyb
    exact mem_iInter₂.mp hi y hyb
  have h_false : ∀ᶠ _ in l, False := by
    filter_upwards [h_ev_in, h_ev_out] with i hin hout
    obtain ⟨y, hyb, haiU⟩ := mem_iUnion₂.mp hin
    exact hout y hyb haiU
  exact h_false.exists.elim fun _ hf ↦ hf

/-- If $\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous at $x$ with compact fiber
$\Gamma(x)$ inside a first-countable space $A$, and sequences $u_n \to x$ and
$a_n \in \Gamma(u_n)$ are given, then $(a_n)$ has a strictly increasing subsequence converging to
some $y \in \Gamma(x)$. -/
theorem _root_.UpperHemicontinuousAt.exists_subseq_tendsto_mem [FirstCountableTopology A]
    {Γ : X → Set A} {x : X} (hΓ : UpperHemicontinuousAt Γ x) (hcomp : IsCompact (Γ x))
    {u : ℕ → X} (hu : Tendsto u atTop (𝓝 x)) {a : ℕ → A} (ha : ∀ n, a n ∈ Γ (u n)) :
    ∃ y ∈ Γ x, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (a ∘ φ) atTop (𝓝 y) := by
  obtain ⟨y, hy, hcl⟩ := hΓ.exists_mapClusterPt_mem hcomp hu (Eventually.of_forall ha)
  exact ⟨y, hy, hcl.tendsto_subseq⟩

/-- If $\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous into a first-countable space $A$
with compact fiber $\Gamma(x)$, and sequences $u_n \to x$ and $a_n \in \Gamma(u_n)$ are given, then
$(a_n)$ has a strictly increasing subsequence converging to some $y \in \Gamma(x)$. -/
theorem _root_.UpperHemicontinuous.exists_subseq_tendsto_mem [FirstCountableTopology A]
    {Γ : X → Set A} (hΓ : UpperHemicontinuous Γ) {x : X} (hcomp : IsCompact (Γ x))
    {u : ℕ → X} (hu : Tendsto u atTop (𝓝 x)) {a : ℕ → A} (ha : ∀ n, a n ∈ Γ (u n)) :
    ∃ y ∈ Γ x, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (a ∘ φ) atTop (𝓝 y) :=
  (upperHemicontinuous_iff.mp hΓ x).exists_subseq_tendsto_mem hcomp hu ha

end ClusterAndSubseq

namespace MeasureTheory

variable {X A : Type*} [TopologicalSpace X] [TopologicalSpace A]

/-- If $X$ is first-countable and every pair of sequences $u_n \to x$ and $a_n \in \Gamma(u_n)$
admits a subsequence of $(a_n)$ converging to a point of $\Gamma(x)$, then $\Gamma$ is upper
hemicontinuous. -/
theorem upperHemicontinuous_of_forall_seq_exists_subseq [FirstCountableTopology X]
    {Γ : X → Set A}
    (h : ∀ (x : X) (u : ℕ → X), Tendsto u atTop (𝓝 x) →
      ∀ (a : ℕ → A), (∀ n, a n ∈ Γ (u n)) →
        ∃ y ∈ Γ x, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (a ∘ φ) atTop (𝓝 y)) :
    UpperHemicontinuous Γ := by
  refine UpperHemicontinuous.of_forall_isOpen fun x U hU hsub ↦ ?_
  by_contra hnot
  rw [Filter.not_eventually] at hnot
  obtain ⟨u, hu, hu_not⟩ := exists_seq_forall_of_frequently hnot
  have hex : ∀ n, ∃ a ∈ Γ (u n), a ∉ U := fun n ↦ Set.not_subset.mp (hu_not n)
  choose a ha_mem ha_notU using hex
  obtain ⟨y, hyΓ, φ, _, hφ_lim⟩ := h x u hu a ha_mem
  obtain ⟨k, hk⟩ := (hφ_lim.eventually (hU.mem_nhds (hsub hyΓ))).exists
  exact ha_notU (φ k) hk

/-- If every pair of sequences $u_n \to x$ and $a_n \in \Gamma(u_n)$ admits a subsequence of
$(a_n)$ converging to a point of $\Gamma(x)$, then every fiber $\Gamma(x)$ is sequentially
compact. -/
theorem isSeqCompact_of_forall_seq_exists_subseq {Γ : X → Set A}
    (h : ∀ (x : X) (u : ℕ → X), Tendsto u atTop (𝓝 x) →
      ∀ (a : ℕ → A), (∀ n, a n ∈ Γ (u n)) →
        ∃ y ∈ Γ x, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (a ∘ φ) atTop (𝓝 y))
    (x : X) : IsSeqCompact (Γ x) :=
  fun _ ha ↦ h x (fun _ ↦ x) tendsto_const_nhds _ ha

/-- **Sequential characterization of compact-valued upper hemicontinuity**: let $X$ be a
first-countable topological space and let $A$ be a pseudo-metrizable topological space (including
any metric space). A correspondence $\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with
compact fibers if and only if for every $x \in X$, every sequence $u_n \to x$, and every sequence
$a_n \in \Gamma(u_n)$, there exist $y \in \Gamma(x)$ and a strictly increasing $\varphi$ such that
$a_{\varphi(k)} \to y$. -/
theorem upperHemicontinuous_and_isCompact_iff_seq [FirstCountableTopology X]
    [TopologicalSpace.PseudoMetrizableSpace A] {Γ : X → Set A} :
    (UpperHemicontinuous Γ ∧ ∀ x, IsCompact (Γ x)) ↔
      ∀ (x : X) (u : ℕ → X), Tendsto u atTop (𝓝 x) →
        ∀ (a : ℕ → A), (∀ n, a n ∈ Γ (u n)) →
          ∃ y ∈ Γ x, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (a ∘ φ) atTop (𝓝 y) := by
  let _ : PseudoMetricSpace A := TopologicalSpace.pseudoMetrizableSpacePseudoMetric A
  refine ⟨fun ⟨hΓ, hcomp⟩ x u hu a ha ↦ hΓ.exists_subseq_tendsto_mem (hcomp x) hu ha, fun h ↦ ?_⟩
  exact ⟨upperHemicontinuous_of_forall_seq_exists_subseq h,
    fun x ↦ isCompact_iff_isSeqCompact.mpr (isSeqCompact_of_forall_seq_exists_subseq h x)⟩

end MeasureTheory

end SequentialUpperHemicontinuity

section ERealCorrespondenceSup

open Set

namespace MeasureTheory

variable {X A : Type*}

/-- Let $X$ and $A$ be types, let $\Gamma : X \to \mathcal{P}(A)$ be a set-valued map, and let
$F : X \to A \to \bar{\mathbb{R}}$ be an extended-real-valued objective. The extended-real
supremum value function $F^*$ maps $x \in X$ to $\sup_{a \in \Gamma(x)} F(x, a)$, taking the
canonical value $-\infty = \bot$ when $\Gamma(x) = \emptyset$. -/
noncomputable def erealCorrespondenceSup (Γ : X → Set A) (F : X → A → EReal) (x : X) : EReal :=
  ⨆ a ∈ Γ x, F x a

/-- Pointwise evaluation formula for `MeasureTheory.erealCorrespondenceSup`. -/
@[simp, grind =]
lemma erealCorrespondenceSup_apply (Γ : X → Set A) (F : X → A → EReal) (x : X) :
    erealCorrespondenceSup Γ F x = ⨆ a ∈ Γ x, F x a :=
  rfl

/-- Definitional formula for `MeasureTheory.erealCorrespondenceSup`. -/
lemma erealCorrespondenceSup_def (Γ : X → Set A) (F : X → A → EReal) :
    erealCorrespondenceSup Γ F = fun x ↦ ⨆ a ∈ Γ x, F x a :=
  rfl

/-- The extended-real supremum value function equals `sSup (F x '' Γ x)`. -/
lemma erealCorrespondenceSup_eq_sSup_image (Γ : X → Set A) (F : X → A → EReal) (x : X) :
    erealCorrespondenceSup Γ F x = sSup (F x '' Γ x) := by
  rw [erealCorrespondenceSup_apply, sSup_image]

/-- On an empty fiber $\Gamma(x) = \emptyset$, the extended-real supremum value function equals
$\bot = -\infty$. -/
lemma erealCorrespondenceSup_empty {Γ : X → Set A} {F : X → A → EReal} {x : X}
    (hx : Γ x = ∅) : erealCorrespondenceSup Γ F x = ⊥ := by
  simp [erealCorrespondenceSup_apply, hx]

/-- For every $a \in \Gamma(x)$, we have $F(x, a) \le F^*(x)$. -/
lemma le_erealCorrespondenceSup {Γ : X → Set A} {F : X → A → EReal} {x : X} {a : A}
    (ha : a ∈ Γ x) : F x a ≤ erealCorrespondenceSup Γ F x :=
  le_biSup (F x) ha

/-- The supremum $F^*(x)$ is bounded above by $c \in \bar{\mathbb{R}}$ if and only if
$F(x, a) \le c$ for every $a \in \Gamma(x)$. -/
lemma erealCorrespondenceSup_le_iff {Γ : X → Set A} {F : X → A → EReal} {x : X} {c : EReal} :
    erealCorrespondenceSup Γ F x ≤ c ↔ ∀ a ∈ Γ x, F x a ≤ c :=
  iSup₂_le_iff

/-- Monotonicity of `MeasureTheory.erealCorrespondenceSup` with respect to enlarging the feasible
set $\Gamma(x)$. -/
lemma erealCorrespondenceSup_mono_left {Γ₁ Γ₂ : X → Set A} {F : X → A → EReal} {x : X}
    (hsub : Γ₁ x ⊆ Γ₂ x) :
    erealCorrespondenceSup Γ₁ F x ≤ erealCorrespondenceSup Γ₂ F x :=
  erealCorrespondenceSup_le_iff.mpr fun _ ha ↦ le_erealCorrespondenceSup (hsub ha)

/-- Monotonicity of `MeasureTheory.erealCorrespondenceSup` with respect to pointwise comparison of
the objective $F(x, \cdot)$ on $\Gamma(x)$. -/
lemma erealCorrespondenceSup_mono_right {Γ : X → Set A} {F₁ F₂ : X → A → EReal} {x : X}
    (hF : ∀ a ∈ Γ x, F₁ x a ≤ F₂ x a) :
    erealCorrespondenceSup Γ F₁ x ≤ erealCorrespondenceSup Γ F₂ x :=
  erealCorrespondenceSup_le_iff.mpr fun a ha ↦ (hF a ha).trans (le_erealCorrespondenceSup ha)

/-- Let $X$ and $A$ be types, let $\Gamma : X \to \mathcal{P}(A)$ be a set-valued map, and let
$F : X \to A \to \bar{\mathbb{R}}$ be an extended-real-valued objective. The argmax correspondence
$\Gamma^*(x)$ is the set $\{a \in \Gamma(x) \mid \forall b \in \Gamma(x),\ F(x, b) \le F(x, a)\}$
of maximizers of $F(x, \cdot)$ on $\Gamma(x)$. -/
def erealArgmaxCorrespondence (Γ : X → Set A) (F : X → A → EReal) (x : X) : Set A :=
  {a : A | a ∈ Γ x ∧ IsMaxOn (F x) (Γ x) a}

/-- Definitional formula for `MeasureTheory.erealArgmaxCorrespondence`. -/
lemma erealArgmaxCorrespondence_def (Γ : X → Set A) (F : X → A → EReal) (x : X) :
    erealArgmaxCorrespondence Γ F x = {a : A | a ∈ Γ x ∧ IsMaxOn (F x) (Γ x) a} :=
  rfl

/-- A point $a \in A$ belongs to `MeasureTheory.erealArgmaxCorrespondence Γ F x` if and only if
$a \in \Gamma(x)$ and $a$ maximizes $F(x, \cdot)$ on $\Gamma(x)$. -/
@[simp, grind =]
lemma mem_erealArgmaxCorrespondence_iff {Γ : X → Set A} {F : X → A → EReal} {x : X} {a : A} :
    a ∈ erealArgmaxCorrespondence Γ F x ↔ a ∈ Γ x ∧ IsMaxOn (F x) (Γ x) a :=
  Iff.rfl

/-- For every $x \in X$, the extended-real argmax set $\Gamma^*(x)$ is contained in $\Gamma(x)$. -/
lemma erealArgmaxCorrespondence_subset {Γ : X → Set A} {F : X → A → EReal} {x : X} :
    erealArgmaxCorrespondence Γ F x ⊆ Γ x :=
  fun _ ha ↦ ha.1

/-- Every maximizer $a \in \Gamma^*(x)$ attains the extended-real supremum $F^*(x)$. -/
lemma eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence {Γ : X → Set A}
    {F : X → A → EReal} {x : X} {a : A} (ha : a ∈ erealArgmaxCorrespondence Γ F x) :
    F x a = erealCorrespondenceSup Γ F x :=
  le_antisymm (le_erealCorrespondenceSup ha.1) (erealCorrespondenceSup_le_iff.mpr ha.2)

/-- A point $a \in A$ belongs to the extended-real argmax set $\Gamma^*(x)$ if and only if
$a \in \Gamma(x)$ and $F(x, a) = F^*(x)$. -/
lemma mem_erealArgmaxCorrespondence_iff_eq_erealCorrespondenceSup {Γ : X → Set A}
    {F : X → A → EReal} {x : X} {a : A} :
    a ∈ erealArgmaxCorrespondence Γ F x ↔ a ∈ Γ x ∧ F x a = erealCorrespondenceSup Γ F x := by
  refine ⟨fun ha ↦ ⟨ha.1, eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence ha⟩, ?_⟩
  rintro ⟨ha, heq⟩
  refine ⟨ha, isMaxOn_iff.mpr fun b hb ↦ ?_⟩
  rw [heq]
  exact le_erealCorrespondenceSup hb

end MeasureTheory

end ERealCorrespondenceSup

section UscHalfBerge

open Filter Set Topology

namespace MeasureTheory

section UscSlice

variable {X A : Type*} [TopologicalSpace A]

/-- **Maximum attainment for u.s.c. extended-real objectives**: if $\Gamma(x)$ is nonempty and
compact and $F(x, \cdot) : A \to \bar{\mathbb{R}}$ is upper semicontinuous on $\Gamma(x)$, then
the argmax set $\Gamma^*(x)$ is nonempty. -/
theorem erealArgmaxCorrespondence_nonempty {Γ : X → Set A} {F : X → A → EReal} {x : X}
    (hne : (Γ x).Nonempty) (hcomp : IsCompact (Γ x))
    (hF : UpperSemicontinuousOn (F x) (Γ x)) :
    (erealArgmaxCorrespondence Γ F x).Nonempty :=
  (hF.exists_isMaxOn hne hcomp).imp fun _ ha ↦ ha

/-- **Compactness of argmax fibers for u.s.c. extended-real objectives**: if $\Gamma(x)$ is compact
and $F(x, \cdot) : A \to \bar{\mathbb{R}}$ is upper semicontinuous on $\Gamma(x)$, then the argmax
set $\Gamma^*(x)$ is compact. -/
theorem isCompact_erealArgmaxCorrespondence {Γ : X → Set A} {F : X → A → EReal} {x : X}
    (hcomp : IsCompact (Γ x)) (hF : UpperSemicontinuousOn (F x) (Γ x)) :
    IsCompact (erealArgmaxCorrespondence Γ F x) := by
  have hFs : UpperSemicontinuous ((Γ x).domRestrict (F x)) :=
    upperSemicontinuousOn_iff_restrict.mpr hF
  have h_closed_sub : IsClosed {a : ↥(Γ x) | erealCorrespondenceSup Γ F x ≤ F x a.1} := by
    have h_eq : {a : ↥(Γ x) | erealCorrespondenceSup Γ F x ≤ F x a.1} =
        ((Γ x).domRestrict (F x) ⁻¹' Iio (erealCorrespondenceSup Γ F x))ᶜ := by
      ext a
      simp [Set.domRestrict_apply, not_lt]
    rw [h_eq]
    exact (hFs.isOpen_preimage (erealCorrespondenceSup Γ F x)).isClosed_compl
  have : CompactSpace ↥(Γ x) := isCompact_iff_compactSpace.mp hcomp
  have h_img : Subtype.val '' {a : ↥(Γ x) | erealCorrespondenceSup Γ F x ≤ F x a.1} =
      erealArgmaxCorrespondence Γ F x := by
    ext a
    rw [mem_image]
    refine ⟨?_, fun ha ↦ ⟨⟨a, ha.1⟩,
      (eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence ha).symm.le, rfl⟩⟩
    rintro ⟨⟨a, haΓ⟩, hle, rfl⟩
    rw [mem_erealArgmaxCorrespondence_iff_eq_erealCorrespondenceSup]
    exact ⟨haΓ, le_antisymm (le_erealCorrespondenceSup haΓ) hle⟩
  rw [← h_img]
  exact h_closed_sub.isCompact.image continuous_subtype_val

/-- In a Hausdorff space $A$, if $\Gamma(x)$ is compact and $F(x, \cdot)$ is upper semicontinuous
on $\Gamma(x)$, then the argmax fiber $\Gamma^*(x)$ is closed. -/
theorem isClosed_erealArgmaxCorrespondence [T2Space A] {Γ : X → Set A} {F : X → A → EReal}
    {x : X} (hcomp : IsCompact (Γ x)) (hF : UpperSemicontinuousOn (F x) (Γ x)) :
    IsClosed (erealArgmaxCorrespondence Γ F x) :=
  (isCompact_erealArgmaxCorrespondence hcomp hF).isClosed

end UscSlice

section UscValue

variable {X A : Type*} [TopologicalSpace X] [TopologicalSpace A]

/-- If $F : X \to A \to \beta$ is upper semicontinuous on $\mathrm{graph}(\Gamma)$, then for every
$x \in X$ the slice $F(x, \cdot)$ is upper semicontinuous on $\Gamma(x)$. -/
lemma upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph {β : Type*} [Preorder β]
    {Γ : X → Set A} {F : X → A → β}
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    UpperSemicontinuousOn (F x) (Γ x) :=
  hF.comp (continuous_const.prodMk continuous_id).continuousOn fun _ ha ↦
    SetValuedMap.mem_graph_iff.mpr ha

private lemma exists_open_prod_of_upperSemicontinuousOn_graph {Γ : X → Set A}
    {g : X × A → EReal} (hg : UpperSemicontinuousOn g (SetValuedMap.graph Γ))
    {x : X} {a : A} (ha : a ∈ Γ x) {c : EReal} (hc : g (x, a) < c) :
    ∃ (Vx : Set X) (Ua : Set A), IsOpen Vx ∧ x ∈ Vx ∧ IsOpen Ua ∧ a ∈ Ua ∧
      ∀ x' ∈ Vx, ∀ a' ∈ Γ x' ∩ Ua, g (x', a') < c := by
  obtain ⟨O, hO, hO_sub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp
    (hg (x, a) (SetValuedMap.mem_graph_iff.mpr ha) c hc)
  obtain ⟨Vx, Ua, hVx_open, hxVx, hUa_open, haUa, hprod⟩ := mem_nhds_prod_iff'.mp hO
  exact ⟨Vx, Ua, hVx_open, hxVx, hUa_open, haUa, fun _ hx' _ ha' ↦
    hO_sub ⟨hprod ⟨hx', ha'.2⟩, SetValuedMap.mem_graph_iff.mpr ha'.1⟩⟩

/-- **Half-Berge maximum theorem (upper semicontinuity of the extended-real value function)**:
let $X$ and $A$ be arbitrary topological spaces, let $\Gamma : X \to \mathcal{P}(A)$ be an upper
hemicontinuous correspondence with compact (possibly empty) fibers, and let
$F : X \to A \to \bar{\mathbb{R}}$ be upper semicontinuous on $\mathrm{graph}(\Gamma)$. Then the
supremum value function $x \mapsto \sup_{a \in \Gamma(x)} F(x, a)$ is upper semicontinuous. -/
theorem upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn
    {Γ : X → Set A} {F : X → A → EReal}
    (hcomp : ∀ x, IsCompact (Γ x)) (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    UpperSemicontinuous (erealCorrespondenceSup Γ F) := by
  intro x c hc
  have h_local : ∀ a : A, ∃ (Vx : Set X) (Ua : Set A), IsOpen Vx ∧ x ∈ Vx ∧ IsOpen Ua ∧
        (a ∈ Γ x → a ∈ Ua ∧ ∀ x' ∈ Vx, ∀ a' ∈ Γ x' ∩ Ua, F x' a' < c) := fun a ↦ by
    by_cases ha : a ∈ Γ x
    · have hlt : Function.uncurry F (x, a) < c :=
        (le_erealCorrespondenceSup ha).trans_lt hc
      obtain ⟨Vx, Ua, hVx, hx, hUa, haUa, hsub⟩ :=
        exists_open_prod_of_upperSemicontinuousOn_graph hF ha hlt
      exact ⟨Vx, Ua, hVx, hx, hUa, fun _ ↦ ⟨haUa, hsub⟩⟩
    · exact ⟨univ, univ, isOpen_univ, mem_univ x, isOpen_univ, fun h ↦ (ha h).elim⟩
  choose Vx Ua hVx_open hxVx hUa_open h_bound using h_local
  obtain ⟨b, hb_sub, hb_fin, hb_cover⟩ := (hcomp x).elim_finite_subcover_image
    (fun a _ ↦ hUa_open a) (fun a ha ↦ mem_biUnion ha (h_bound a ha).1)
  have hV₀ := hΓ.forall_isOpen x (⋃ a ∈ b, Ua a)
    (_root_.isOpen_biUnion fun a _ ↦ hUa_open a) hb_cover
  have hV_inter : (⋂ a ∈ b, Vx a) ∈ 𝓝 x :=
    (biInter_mem hb_fin).mpr fun a _ ↦ (hVx_open a).mem_nhds (hxVx a)
  filter_upwards [hV₀, hV_inter] with x' hx'₀ hx'₁
  have h_lt : ∀ a' ∈ Γ x', F x' a' < c := fun a' ha' ↦ by
    obtain ⟨a, hab, ha'Ua⟩ := mem_iUnion₂.mp (hx'₀ ha')
    exact (h_bound a (hb_sub hab)).2 x' (mem_iInter₂.mp hx'₁ a hab) a' ⟨ha', ha'Ua⟩
  rcases (Γ x').eq_empty_or_nonempty with hemp | hne'
  · rw [erealCorrespondenceSup_empty hemp]
    exact bot_le.trans_lt hc
  · obtain ⟨a₀, ha₀⟩ := erealArgmaxCorrespondence_nonempty hne' (hcomp x')
      (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF x')
    rw [← eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence ha₀]
    exact h_lt a₀ ha₀.1

/-- **Half-Berge maximum theorem (jointly upper semicontinuous objective)**: if
$\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with compact fibers and
$F : X \to A \to \bar{\mathbb{R}}$ is jointly upper semicontinuous on $X \times A$, then the
supremum value function $x \mapsto \sup_{a \in \Gamma(x)} F(x, a)$ is upper semicontinuous. -/
theorem upperSemicontinuous_erealCorrespondenceSup
    {Γ : X → Set A} {F : X → A → EReal}
    (hcomp : ∀ x, IsCompact (Γ x)) (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuous (Function.uncurry F)) :
    UpperSemicontinuous (erealCorrespondenceSup Γ F) :=
  upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn hcomp hΓ
    (hF.upperSemicontinuousOn _)

end UscValue

end MeasureTheory

end UscHalfBerge

section UscMeasurableSelection

open Set TopologicalSpace

namespace MeasureTheory

section EffrosMeasurability

variable {X A : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
  [TopologicalSpace A] [PseudoMetrizableSpace A]

/-- **Effros measurability of the argmax correspondence for u.s.c. extended-real objectives**:
let $X$ be a topological measurable space whose open sets are measurable, let $A$ be a
pseudo-metrizable space, let $\Gamma : X \to \mathcal{P}(A)$ be upper hemicontinuous with compact
fibers, and let $F : X \to A \to \bar{\mathbb{R}}$ be upper semicontinuous on
$\mathrm{graph}(\Gamma)$. Then the argmax correspondence $\Gamma^*$ is Effros measurable. -/
theorem isEffrosMeasurable_erealArgmaxCorrespondence_of_upperSemicontinuousOn
    {Γ : X → Set A} {F : X → A → EReal}
    (hcomp : ∀ x, IsCompact (Γ x)) (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    IsEffrosMeasurable (erealArgmaxCorrespondence Γ F) := by
  let _ : PseudoMetricSpace A := pseudoMetrizableSpacePseudoMetric A
  have hsup_meas : Measurable (erealCorrespondenceSup Γ F) :=
    (upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn hcomp hΓ hF).measurable
  have hclosed_pre : ∀ C : Set A, IsClosed C →
      MeasurableSet (SetValuedMap.preimage (erealArgmaxCorrespondence Γ F) C) := fun C hC ↦ by
    let ΓC : X → Set A := fun x ↦ Γ x ∩ C
    have hcompC : ∀ x, IsCompact (ΓC x) := fun x ↦ (hcomp x).inter_right hC
    have hΓC : UpperHemicontinuous ΓC := hΓ.inter hC
    have hgraphC : SetValuedMap.graph ΓC ⊆ SetValuedMap.graph Γ :=
      fun _ hp ↦ (SetValuedMap.mem_graph_iff.mp hp).1
    have hFC : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph ΓC) :=
      hF.mono hgraphC
    have hsupC_meas : Measurable (erealCorrespondenceSup ΓC F) :=
      (upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn
        hcompC hΓC hFC).measurable
    have h_eq : SetValuedMap.preimage (erealArgmaxCorrespondence Γ F) C =
        SetValuedMap.preimage Γ C ∩
          {x : X | erealCorrespondenceSup Γ F x ≤ erealCorrespondenceSup ΓC F x} := by
      ext x
      simp only [SetValuedMap.mem_preimage_iff, mem_inter_iff, mem_ofPred_eq]
      refine ⟨?_, ?_⟩
      · rintro ⟨a, ha_max, haC⟩
        refine ⟨⟨a, ha_max.1, haC⟩, ?_⟩
        rw [← eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence ha_max]
        exact le_erealCorrespondenceSup (Γ := ΓC) ⟨ha_max.1, haC⟩
      · rintro ⟨hneC, hle⟩
        obtain ⟨a, ha_maxC⟩ := erealArgmaxCorrespondence_nonempty (Γ := ΓC) hneC (hcompC x)
          (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hFC x)
        have ha_eq : F x a = erealCorrespondenceSup Γ F x := by
          refine le_antisymm (le_erealCorrespondenceSup ha_maxC.1.1) ?_
          rw [eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence ha_maxC]
          exact hle
        exact ⟨a, mem_erealArgmaxCorrespondence_iff_eq_erealCorrespondenceSup.mpr
          ⟨ha_maxC.1.1, ha_eq⟩, ha_maxC.1.2⟩
    rw [h_eq]
    exact (hΓ.isClosed_preimage_of_isClosed hC).measurableSet.inter
      (measurableSet_le hsup_meas hsupC_meas)
  rw [isEffrosMeasurable_iff]
  intro U hU
  obtain ⟨C, hC_closed, -, hCU, -⟩ := hU.exists_iUnion_isClosed
  rw [← hCU, SetValuedMap.preimage_iUnion]
  exact MeasurableSet.iUnion fun n ↦ hclosed_pre (C n) (hC_closed n)

/-- **Effros measurability of the argmax correspondence (jointly u.s.c. objective)**: if
$\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with compact fibers into a
pseudo-metrizable space $A$ and $F : X \to A \to \bar{\mathbb{R}}$ is jointly upper semicontinuous,
then the argmax correspondence $\Gamma^*$ is Effros measurable. -/
theorem isEffrosMeasurable_erealArgmaxCorrespondence
    {Γ : X → Set A} {F : X → A → EReal}
    (hcomp : ∀ x, IsCompact (Γ x)) (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuous (Function.uncurry F)) :
    IsEffrosMeasurable (erealArgmaxCorrespondence Γ F) :=
  isEffrosMeasurable_erealArgmaxCorrespondence_of_upperSemicontinuousOn hcomp hΓ
    (hF.upperSemicontinuousOn _)

end EffrosMeasurability

section PolishSelection

variable {X A : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
  [TopologicalSpace A] [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

/-- **Borel measurable argmax selection for u.s.c. extended-real objectives (Bäuerle–Rieder /
Schäl measurable selection theorem)**: let $X$ be a topological measurable space whose open sets
are measurable, let $A$ be a Polish space equipped with its Borel $\sigma$-field, let
$\Gamma : X \to \mathcal{P}(A)$ be an upper hemicontinuous correspondence with nonempty compact
fibers, and let $F : X \to A \to \bar{\mathbb{R}}$ be upper semicontinuous on
$\mathrm{graph}(\Gamma)$. Then there exists a Borel measurable map $\sigma : X \to A$ such that
$\sigma(x) \in \Gamma^*(x)$, $\sigma(x) \in \Gamma(x)$, and $F(x, \sigma(x)) = F^*(x)$ for every
$x \in X$. -/
theorem exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
    {Γ : X → Set A} {F : X → A → EReal}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    ∃ σ : X → A, Measurable σ ∧ (∀ x, σ x ∈ erealArgmaxCorrespondence Γ F x) ∧
      (∀ x, σ x ∈ Γ x) ∧ ∀ x, F x (σ x) = erealCorrespondenceSup Γ F x := by
  obtain ⟨σ, hσ⟩ := exists_everywhereMeasurableSelection_of_isEffrosMeasurable
    (fun x ↦ erealArgmaxCorrespondence_nonempty (hne x) (hcomp x)
      (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF x))
    (fun x ↦ isClosed_erealArgmaxCorrespondence (hcomp x)
      (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF x))
    (isEffrosMeasurable_erealArgmaxCorrespondence_of_upperSemicontinuousOn hcomp hΓ hF)
  rw [isEverywhereMeasurableSelection_iff] at hσ
  exact ⟨σ, hσ.1, hσ.2, fun x ↦ (hσ.2 x).1,
    fun x ↦ eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence (hσ.2 x)⟩

/-- **Borel measurable argmax selection for jointly u.s.c. extended-real objectives**: if
$\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with nonempty compact fibers into a Polish
Borel space $A$ and $F : X \to A \to \bar{\mathbb{R}}$ is jointly upper semicontinuous, then there
exists a Borel measurable maximizer selector $\sigma : X \to A$. -/
theorem exists_measurable_mem_erealArgmaxCorrespondence
    {Γ : X → Set A} {F : X → A → EReal}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ) (hF : UpperSemicontinuous (Function.uncurry F)) :
    ∃ σ : X → A, Measurable σ ∧ (∀ x, σ x ∈ erealArgmaxCorrespondence Γ F x) ∧
      (∀ x, σ x ∈ Γ x) ∧ ∀ x, F x (σ x) = erealCorrespondenceSup Γ F x :=
  exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn hne hcomp hΓ
    (hF.upperSemicontinuousOn _)

/-- Given a nonempty compact-valued upper hemicontinuous correspondence
$\Gamma : X \to \mathcal{P}(A)$ into a Polish Borel space $A$ and an objective
$F : X \to A \to \bar{\mathbb{R}}$ upper semicontinuous on $\mathrm{graph}(\Gamma)$,
`MeasureTheory.erealMeasurableArgmaxSelector` extracts a Borel measurable maximizer selector
$\sigma : X \to A$ satisfying $\sigma(x) \in \Gamma^*(x)$ for all $x \in X$. -/
noncomputable def erealMeasurableArgmaxSelector {Γ : X → Set A} {F : X → A → EReal}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) : X → A :=
  (exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn hne hcomp hΓ hF).choose

/-- Definitional formula for `MeasureTheory.erealMeasurableArgmaxSelector`. -/
lemma erealMeasurableArgmaxSelector_def {Γ : X → Set A} {F : X → A → EReal}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    erealMeasurableArgmaxSelector hne hcomp hΓ hF =
      (exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
        hne hcomp hΓ hF).choose :=
  rfl

/-- The extracted optimal selector `MeasureTheory.erealMeasurableArgmaxSelector` is Borel
measurable. -/
lemma measurable_erealMeasurableArgmaxSelector {Γ : X → Set A} {F : X → A → EReal}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    Measurable (erealMeasurableArgmaxSelector hne hcomp hΓ hF) :=
  (exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
    hne hcomp hΓ hF).choose_spec.1

/-- For every $x \in X$, `MeasureTheory.erealMeasurableArgmaxSelector` belongs to $\Gamma^*(x)$. -/
lemma erealMeasurableArgmaxSelector_mem_erealArgmaxCorrespondence {Γ : X → Set A}
    {F : X → A → EReal} (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    erealMeasurableArgmaxSelector hne hcomp hΓ hF x ∈ erealArgmaxCorrespondence Γ F x :=
  (exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
    hne hcomp hΓ hF).choose_spec.2.1 x

/-- For every $x \in X$, `MeasureTheory.erealMeasurableArgmaxSelector` belongs to $\Gamma(x)$. -/
lemma erealMeasurableArgmaxSelector_mem {Γ : X → Set A} {F : X → A → EReal}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    erealMeasurableArgmaxSelector hne hcomp hΓ hF x ∈ Γ x :=
  (exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
    hne hcomp hΓ hF).choose_spec.2.2.1 x

/-- For every $x \in X$, evaluating $F(x, \cdot)$ at
`MeasureTheory.erealMeasurableArgmaxSelector` attains $F^*(x)$. -/
lemma erealMeasurableArgmaxSelector_apply_eq_erealCorrespondenceSup {Γ : X → Set A}
    {F : X → A → EReal} (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    F x (erealMeasurableArgmaxSelector hne hcomp hΓ hF x) = erealCorrespondenceSup Γ F x :=
  (exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
    hne hcomp hΓ hF).choose_spec.2.2.2 x

end PolishSelection

end MeasureTheory

end UscMeasurableSelection

section RealValuedCorollaries

open Filter Set Topology

namespace MeasureTheory

section RealValueUsc

private lemma mem_argmaxCorrespondence_iff_mem_erealArgmaxCorrespondence {X A : Type*}
    {Γ : X → Set A} {F : X → A → ℝ} {x : X} {a : A} :
    a ∈ argmaxCorrespondence Γ F x ↔
      a ∈ erealArgmaxCorrespondence Γ (fun x b ↦ (F x b : EReal)) x := by
  simp only [mem_argmaxCorrespondence_iff, mem_erealArgmaxCorrespondence_iff, isMaxOn_iff,
    EReal.coe_le_coe_iff]

variable {X A : Type*} [TopologicalSpace A]

private lemma coe_correspondenceSup_eq_erealCorrespondenceSup {Γ : X → Set A} {F : X → A → ℝ}
    {x : X} (hne : (Γ x).Nonempty) (hcomp : IsCompact (Γ x))
    (hFs : UpperSemicontinuousOn (F x) (Γ x)) :
    (correspondenceSup Γ F x : EReal) =
      erealCorrespondenceSup Γ (fun y b ↦ (F y b : EReal)) x := by
  obtain ⟨a₀, ha₀Γ, ha₀max⟩ := hFs.exists_isMaxOn hne hcomp
  have hreal : F x a₀ = correspondenceSup Γ F x :=
    le_antisymm
      (le_correspondenceSup_of_mem_of_bddAbove (hFs.bddAbove_of_isCompact hcomp) ha₀Γ)
      (correspondenceSup_le_of_forall_le hne ha₀max)
  have hereal : (F x a₀ : EReal) = erealCorrespondenceSup Γ (fun y b ↦ (F y b : EReal)) x :=
    eq_erealCorrespondenceSup_of_mem_erealArgmaxCorrespondence
      (mem_argmaxCorrespondence_iff_mem_erealArgmaxCorrespondence.mp ⟨ha₀Γ, ha₀max⟩)
  rw [← hreal, hereal]

variable [TopologicalSpace X]

private lemma upperSemicontinuousOn_coe_ereal {Γ : X → Set A} {F : X → A → ℝ}
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    UpperSemicontinuousOn (Function.uncurry fun x a ↦ (F x a : EReal)) (SetValuedMap.graph Γ) := by
  have hcomp := Continuous.comp_upperSemicontinuousOn continuous_coe_real_ereal hF
    EReal.coe_strictMono.monotone
  exact hcomp

/-- **Half-Berge maximum theorem for real-valued u.s.c. objectives**: if
$\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with nonempty compact fibers and
$F : X \to A \to \mathbb{R}$ is upper semicontinuous on $\mathrm{graph}(\Gamma)$, then the
real-valued supremum function $x \mapsto \sup_{a \in \Gamma(x)} F(x, a)$ is upper semicontinuous
on $X$. -/
theorem upperSemicontinuous_correspondenceSup_of_upperSemicontinuousOn
    {Γ : X → Set A} {F : X → A → ℝ}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    UpperSemicontinuous (correspondenceSup Γ F) := by
  have husc := upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn
    hcomp hΓ (upperSemicontinuousOn_coe_ereal hF)
  intro x r hr
  have hlt : erealCorrespondenceSup Γ (fun y b ↦ (F y b : EReal)) x < (r : EReal) := by
    rw [← coe_correspondenceSup_eq_erealCorrespondenceSup (hne x) (hcomp x)
      (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF x)]
    exact EReal.coe_lt_coe_iff.mpr hr
  filter_upwards [husc x (r : EReal) hlt] with x' hx'
  rw [← coe_correspondenceSup_eq_erealCorrespondenceSup (hne x') (hcomp x')
    (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF x')] at hx'
  exact EReal.coe_lt_coe_iff.mp hx'

/-- **Half-Berge maximum theorem for jointly u.s.c. real-valued objectives**: if
$\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with nonempty compact fibers and
$F : X \to A \to \mathbb{R}$ is jointly upper semicontinuous, then `correspondenceSup Γ F` is
upper semicontinuous. -/
theorem upperSemicontinuous_correspondenceSup
    {Γ : X → Set A} {F : X → A → ℝ}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ) (hF : UpperSemicontinuous (Function.uncurry F)) :
    UpperSemicontinuous (correspondenceSup Γ F) :=
  upperSemicontinuous_correspondenceSup_of_upperSemicontinuousOn hne hcomp hΓ
    (hF.upperSemicontinuousOn _)

end RealValueUsc

section RealMeasurableSelection

variable {X A : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
  [TopologicalSpace A] [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

/-- **Borel measurable argmax selection for real-valued u.s.c. objectives**: let $X$ be a
topological measurable space whose open sets are measurable, let $A$ be a Polish space equipped
with its Borel $\sigma$-field, let $\Gamma : X \to \mathcal{P}(A)$ be upper hemicontinuous with
nonempty compact fibers, and let $F : X \to A \to \mathbb{R}$ be upper semicontinuous on
$\mathrm{graph}(\Gamma)$. Then there exists a Borel measurable map $\sigma : X \to A$ such that
$\sigma(x) \in \Gamma^*(x)$, $\sigma(x) \in \Gamma(x)$, and $F(x, \sigma(x)) = F^*(x)$ for every
$x \in X$. -/
theorem exists_measurable_mem_argmaxCorrespondence_of_upperSemicontinuousOn
    {Γ : X → Set A} {F : X → A → ℝ}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ)
    (hF : UpperSemicontinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    ∃ σ : X → A, Measurable σ ∧ (∀ x, σ x ∈ argmaxCorrespondence Γ F x) ∧
      (∀ x, σ x ∈ Γ x) ∧ ∀ x, F x (σ x) = correspondenceSup Γ F x := by
  obtain ⟨σ, hσ_meas, hσ_max, hσ_mem, hσ_val⟩ :=
    exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn hne hcomp hΓ
      (upperSemicontinuousOn_coe_ereal hF)
  refine ⟨σ, hσ_meas,
    fun x ↦ mem_argmaxCorrespondence_iff_mem_erealArgmaxCorrespondence.mpr (hσ_max x),
    hσ_mem, fun x ↦ ?_⟩
  have hval := hσ_val x
  rw [← coe_correspondenceSup_eq_erealCorrespondenceSup (hne x) (hcomp x)
    (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF x)] at hval
  exact EReal.coe_eq_coe_iff.mp hval

/-- **Borel measurable argmax selection for jointly u.s.c. real-valued objectives**: if
$\Gamma : X \to \mathcal{P}(A)$ is upper hemicontinuous with nonempty compact fibers into a Polish
Borel space $A$ and $F : X \to A \to \mathbb{R}$ is jointly upper semicontinuous, then there exists
a Borel measurable maximizer selector $\sigma : X \to A$. -/
theorem exists_measurable_mem_argmaxCorrespondence_of_upperSemicontinuous
    {Γ : X → Set A} {F : X → A → ℝ}
    (hne : ∀ x, (Γ x).Nonempty) (hcomp : ∀ x, IsCompact (Γ x))
    (hΓ : UpperHemicontinuous Γ) (hF : UpperSemicontinuous (Function.uncurry F)) :
    ∃ σ : X → A, Measurable σ ∧ (∀ x, σ x ∈ argmaxCorrespondence Γ F x) ∧
      (∀ x, σ x ∈ Γ x) ∧ ∀ x, F x (σ x) = correspondenceSup Γ F x :=
  exists_measurable_mem_argmaxCorrespondence_of_upperSemicontinuousOn hne hcomp hΓ
    (hF.upperSemicontinuousOn _)

end RealMeasurableSelection

end MeasureTheory

end RealValuedCorollaries

section UscMaximumSelectionExamples

open Filter Metric Set Topology

namespace MeasureTheory

/-- On $\mathbb{R} \times \mathbb{R}$, the indicator of the closed half-line
$(-\infty, 0] \times \{0\}$ taking values in $\bar{\mathbb{R}}$ is jointly upper
semicontinuous. -/
theorem upperSemicontinuous_indicator_nonpos_zero :
    UpperSemicontinuous
      (Function.uncurry fun x a : ℝ ↦
        Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (x, a)) :=
  (isClosed_Iic.prod isClosed_singleton).upperSemicontinuous_indicator zero_le_one

/-- On $\mathbb{R} \times [-1, 1]$, the upper semicontinuous extended-real indicator of
$(-\infty, 0] \times \{0\}$ is not continuous on the graph of the constant correspondence
$x \mapsto [-1, 1]$ (so the continuous Berge theorem does not apply). -/
theorem not_continuousOn_indicator_nonpos_zero_graph :
    ¬ ContinuousOn
      (Function.uncurry fun x a : ℝ ↦
        Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (x, a))
      (SetValuedMap.graph fun _ : ℝ ↦ Icc (-1 : ℝ) 1) := by
  intro hcont
  have hmem : ((0 : ℝ), (0 : ℝ)) ∈ SetValuedMap.graph (fun _ : ℝ ↦ Icc (-1 : ℝ) 1) := by
    simp [SetValuedMap.mem_graph_iff]
  have hca := hcont (0, 0) hmem
  have hval : Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (0, 0) = 1 := by
    simp
  have hnhds : Ioi (0 : EReal) ∈ 𝓝 (1 : EReal) := isOpen_Ioi.mem_nhds (mem_Ioi.mpr zero_lt_one)
  rw [ContinuousWithinAt, tendsto_def] at hca
  have hpre := hca (Ioi (0 : EReal)) (by simpa [Function.uncurry, hval] using hnhds)
  obtain ⟨O, hO, hO_sub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hpre
  obtain ⟨Vx, Ua, _, hxVx, hUa_open, haUa, hprod⟩ := mem_nhds_prod_iff'.mp hO
  obtain ⟨δ, hδ, hball⟩ := Metric.isOpen_iff.mp hUa_open 0 haUa
  let a₁ : ℝ := min (δ / 2) (1 / 2)
  have ha₁_pos : 0 < a₁ := lt_min (half_pos hδ) (by norm_num)
  have ha₁_le : a₁ ≤ 1 := (min_le_right _ _).trans (by norm_num)
  have ha₁_mem_Ua : a₁ ∈ Ua := by
    apply hball
    rw [mem_ball, Real.dist_eq, sub_zero, abs_of_pos ha₁_pos]
    exact (min_le_left _ _).trans_lt (half_lt_self hδ)
  have ha₁_graph : ((0 : ℝ), a₁) ∈ SetValuedMap.graph (fun _ : ℝ ↦ Icc (-1 : ℝ) 1) := by
    simp only [SetValuedMap.mem_graph_iff, mem_Icc]
    exact ⟨by linarith, ha₁_le⟩
  have hgt : (0 : EReal) <
      Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (0, a₁) :=
    hO_sub ⟨hprod ⟨hxVx, ha₁_mem_Ua⟩, ha₁_graph⟩
  have hne : a₁ ≠ 0 := ne_of_gt ha₁_pos
  simp [hne] at hgt

/-- For the constant correspondence $x \mapsto [-1, 1]$ and the upper semicontinuous indicator of
$(-\infty, 0] \times \{0\}$, the extended-real supremum value function equals
`Set.indicator (Iic 0) (fun _ ↦ 1)` (which is upper semicontinuous yet discontinuous at $0$). -/
theorem erealCorrespondenceSup_indicator_nonpos_zero (x : ℝ) :
    erealCorrespondenceSup (fun _ : ℝ ↦ Icc (-1 : ℝ) 1)
      (fun x a : ℝ ↦
        Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (x, a)) x =
      Set.indicator (Iic (0 : ℝ)) (fun _ ↦ (1 : EReal)) x := by
  by_cases hx : x ≤ 0
  · refine le_antisymm ?_ ?_
    · rw [erealCorrespondenceSup_le_iff]
      intro a _
      by_cases ha : a = 0
      · simp [hx, ha]
      · simp [hx, ha]
    · have h0 : (0 : ℝ) ∈ Icc (-1 : ℝ) 1 := by norm_num
      have hle := le_erealCorrespondenceSup (Γ := fun _ : ℝ ↦ Icc (-1 : ℝ) 1)
        (F := fun x a : ℝ ↦
          Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (x, a))
        (x := x) h0
      simpa [hx] using hle
  · refine le_antisymm ?_ ?_
    · rw [erealCorrespondenceSup_le_iff]
      intro a _
      simp [hx]
    · have h0 : (0 : ℝ) ∈ Icc (-1 : ℝ) 1 := by norm_num
      have hle := le_erealCorrespondenceSup (Γ := fun _ : ℝ ↦ Icc (-1 : ℝ) 1)
        (F := fun x a : ℝ ↦
          Set.indicator (Iic (0 : ℝ) ×ˢ ({0} : Set ℝ)) (fun _ ↦ (1 : EReal)) (x, a))
        (x := x) h0
      simpa [hx] using hle

/-- On the compact interval $[-1, 1]$, the non-upper-semicontinuous objective
$F(x, a) = a$ for $a < 1$ and $F(x, a) = -1$ for $a \ge 1$ fails to attain its supremum at every
$x \in \mathbb{R}$, so its argmax correspondence is empty. -/
theorem erealArgmaxCorrespondence_dropAtOne_eq_empty (x : ℝ) :
    erealArgmaxCorrespondence (fun _ : ℝ ↦ Icc (-1 : ℝ) 1)
      (fun _ a : ℝ ↦ if a < 1 then (a : EReal) else (-1 : EReal)) x = ∅ := by
  ext a
  simp only [mem_erealArgmaxCorrespondence_iff, mem_empty_iff_false, iff_false, not_and]
  intro ha hmax
  by_cases hlt : a < 1
  · have hb_mem : (a + 1) / 2 ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [ha.1], by linarith [hlt]⟩
    have hb_lt : (a + 1) / 2 < 1 := by linarith
    have hle := isMaxOn_iff.mp hmax ((a + 1) / 2) hb_mem
    simp only [hlt, hb_lt, ↓reduceIte, EReal.coe_le_coe_iff] at hle
    linarith
  · have h0_mem : (0 : ℝ) ∈ Icc (-1 : ℝ) 1 := by norm_num
    have hle := isMaxOn_iff.mp hmax 0 h0_mem
    simp only [hlt, show (0 : ℝ) < 1 by norm_num, ↓reduceIte] at hle
    have hneg : ¬ ((0 : ℝ) : EReal) ≤ ((-1 : ℝ) : EReal) := by
      rw [EReal.coe_le_coe_iff]
      norm_num
    exact hneg (by simpa using hle)

/-- Consequently, the objective $F(x, a) = a$ for $a < 1$ and $F(x, a) = -1$ for $a \ge 1$ is not
upper semicontinuous on the graph of $x \mapsto [-1, 1]$. -/
theorem not_upperSemicontinuousOn_dropAtOne_graph :
    ¬ UpperSemicontinuousOn
      (Function.uncurry fun _ a : ℝ ↦ if a < 1 then (a : EReal) else (-1 : EReal))
      (SetValuedMap.graph fun _ : ℝ ↦ Icc (-1 : ℝ) 1) := by
  intro hF
  have hne := erealArgmaxCorrespondence_nonempty
    (Γ := fun _ : ℝ ↦ Icc (-1 : ℝ) 1)
    (F := fun _ a : ℝ ↦ if a < 1 then (a : EReal) else (-1 : EReal))
    (x := (0 : ℝ))
    (nonempty_Icc.mpr (by norm_num)) isCompact_Icc
    (upperSemicontinuousOn_slice_of_upperSemicontinuousOn_graph hF 0)
  rw [erealArgmaxCorrespondence_dropAtOne_eq_empty] at hne
  exact not_nonempty_empty hne

end MeasureTheory

end UscMaximumSelectionExamples
