module

public import PaperLib.MeasureTheory.Constructions.MeasurableSelection

import Mathlib.Topology.Semicontinuity.Hemicontinuity

/-!
# Berge's Maximum Theorem and Measurable Maximizer Selection

This module develops continuous set-valued correspondences built directly on Mathlib's
`UpperHemicontinuous` and `LowerHemicontinuous`, the supremum value function and argmax
correspondence with explicit compactness and nonemptiness guards against totalized real suprema,
Berge's maximum theorem (nonemptiness and compactness of argmax fibers, continuity of the optimal
value function, upper hemicontinuity of the argmax correspondence, and continuity of unique
maximizer selectors), Effros measurability of upper hemicontinuous correspondences into
pseudo-metrizable spaces, and Borel measurable maximizer selection on Polish spaces via the
Kuratowski–Ryll-Nardzewski selection theorem.

## Main declarations

- `MeasureTheory.correspondenceSup`, `MeasureTheory.argmaxCorrespondence`: the supremum value
  function $F^*(x) = \sup_{a \in \Gamma(x)} F(x, a)$ and argmax correspondence $\Gamma^*(x)$.
- `MeasureTheory.IsContinuousCorrespondence`, `MeasureTheory.isContinuousCorrespondence_iff`:
  continuous correspondences combining nonempty compact values with `UpperHemicontinuous` and
  `LowerHemicontinuous`.
- `MeasureTheory.argmaxCorrespondence_nonempty`, `MeasureTheory.isCompact_argmaxCorrespondence`,
  `MeasureTheory.continuous_correspondenceSup_of_continuousOn_graph`,
  `MeasureTheory.continuous_correspondenceSup`,
  `MeasureTheory.upperHemicontinuous_argmaxCorrespondence_of_continuousOn_graph`,
  `MeasureTheory.upperHemicontinuous_argmaxCorrespondence`,
  `MeasureTheory.continuous_of_argmaxCorrespondence_eq_singleton_of_continuousOn_graph`,
  `MeasureTheory.continuous_of_argmaxCorrespondence_eq_singleton`: Berge's maximum theorem.
- `UpperHemicontinuous.isClosed_preimage_of_isClosed`,
  `UpperHemicontinuous.isEffrosMeasurable`,
  `MeasureTheory.exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph`,
  `MeasureTheory.exists_measurable_mem_argmaxCorrespondence`,
  `MeasureTheory.measurableArgmaxSelector`: Effros measurability of upper hemicontinuous
  correspondences and Borel measurable maximizer selection into Polish spaces.
-/

@[expose] public section

section CorrespondenceSup

open Set

namespace MeasureTheory

variable {X A : Type*}

/-- Let $X$ and $A$ be types, let $\Gamma : X \to \mathcal{P}(A)$ be a set-valued map, and let
$F : X \to A \to \mathbb{R}$ be a real-valued objective. The supremum value function $F^*$ maps
$x \in X$ to $\sup \{F(x, a) \mid a \in \Gamma(x)\}$. All order bounds on `correspondenceSup`
explicitly guard against empty or unbounded fibers via `(Γ x).Nonempty` and `BddAbove` /
`IsCompact (Γ x)`. -/
noncomputable def correspondenceSup (Γ : X → Set A) (F : X → A → ℝ) (x : X) : ℝ :=
  sSup (F x '' Γ x)

/-- Pointwise evaluation formula for `MeasureTheory.correspondenceSup` as the supremum of
$F(x, \cdot)$ over $\Gamma(x)$. -/
@[simp, grind =]
lemma correspondenceSup_apply (Γ : X → Set A) (F : X → A → ℝ) (x : X) :
    correspondenceSup Γ F x = sSup (F x '' Γ x) :=
  rfl

/-- Definitional formula for `MeasureTheory.correspondenceSup`. -/
lemma correspondenceSup_def (Γ : X → Set A) (F : X → A → ℝ) :
    correspondenceSup Γ F = fun x ↦ sSup (F x '' Γ x) :=
  rfl

/-- Let $X$ and $A$ be types, let $\Gamma : X \to \mathcal{P}(A)$ be a set-valued map, and let
$F : X \to A \to \mathbb{R}$ be a real-valued objective. The argmax correspondence $\Gamma^*(x)$
is the set $\{a \in \Gamma(x) \mid \forall b \in \Gamma(x),\ F(x, b) \le F(x, a)\}$ of maximizers
of $F(x, \cdot)$ on $\Gamma(x)$. -/
def argmaxCorrespondence (Γ : X → Set A) (F : X → A → ℝ) (x : X) : Set A :=
  {a : A | a ∈ Γ x ∧ IsMaxOn (F x) (Γ x) a}

/-- Definitional formula for `MeasureTheory.argmaxCorrespondence`. -/
lemma argmaxCorrespondence_def (Γ : X → Set A) (F : X → A → ℝ) (x : X) :
    argmaxCorrespondence Γ F x = {a : A | a ∈ Γ x ∧ IsMaxOn (F x) (Γ x) a} :=
  rfl

/-- A point $a \in A$ belongs to `argmaxCorrespondence Γ F x` if and only if $a \in \Gamma(x)$
and $a$ maximizes $F(x, \cdot)$ on $\Gamma(x)$. -/
@[simp, grind =]
lemma mem_argmaxCorrespondence_iff {Γ : X → Set A} {F : X → A → ℝ} {x : X} {a : A} :
    a ∈ argmaxCorrespondence Γ F x ↔ a ∈ Γ x ∧ IsMaxOn (F x) (Γ x) a :=
  Iff.rfl

/-- For every $x \in X$, the argmax set $\Gamma^*(x)$ is contained in $\Gamma(x)$. -/
lemma argmaxCorrespondence_subset {Γ : X → Set A} {F : X → A → ℝ} {x : X} :
    argmaxCorrespondence Γ F x ⊆ Γ x :=
  fun _ ha ↦ ha.1

/-- If $\Gamma(x)$ is nonempty and $F(x, a) \le c$ for all $a \in \Gamma(x)$, then
$F^*(x) \le c$. -/
lemma correspondenceSup_le_of_forall_le {Γ : X → Set A} {F : X → A → ℝ} {x : X} {c : ℝ}
    (hne : (Γ x).Nonempty) (h : ∀ a ∈ Γ x, F x a ≤ c) :
    correspondenceSup Γ F x ≤ c :=
  csSup_le (hne.image (F x)) (forall_mem_image.mpr h)

/-- If $F(x, \cdot)$ is bounded above on $\Gamma(x)$ and $a \in \Gamma(x)$, then
$F(x, a) \le F^*(x)$. -/
lemma le_correspondenceSup_of_mem_of_bddAbove {Γ : X → Set A} {F : X → A → ℝ} {x : X} {a : A}
    (hbdd : BddAbove (F x '' Γ x)) (ha : a ∈ Γ x) :
    F x a ≤ correspondenceSup Γ F x :=
  le_csSup hbdd (mem_image_of_mem (F x) ha)

end MeasureTheory

end CorrespondenceSup

section CompactSlice

open Set

namespace MeasureTheory

variable {X A : Type*} [TopologicalSpace A]

/-- If $\Gamma(x)$ is compact, $F(x, \cdot)$ is continuous on $\Gamma(x)$, and $a \in \Gamma(x)$,
then $F(x, a) \le F^*(x)$. -/
lemma le_correspondenceSup_of_mem {Γ : X → Set A} {F : X → A → ℝ} {x : X} {a : A}
    (hcomp : IsCompact (Γ x)) (hF : ContinuousOn (F x) (Γ x)) (ha : a ∈ Γ x) :
    F x a ≤ correspondenceSup Γ F x :=
  le_correspondenceSup_of_mem_of_bddAbove (hcomp.bddAbove_image hF) ha

/-- If $\Gamma(x)$ is compact, $F(x, \cdot)$ is continuous on $\Gamma(x)$, and
$a \in \Gamma^*(x)$, then $F(x, a) = F^*(x)$. -/
lemma eq_correspondenceSup_of_mem_argmaxCorrespondence {Γ : X → Set A} {F : X → A → ℝ}
    {x : X} {a : A} (hcomp : IsCompact (Γ x)) (hF : ContinuousOn (F x) (Γ x))
    (ha : a ∈ argmaxCorrespondence Γ F x) :
    F x a = correspondenceSup Γ F x :=
  le_antisymm (le_correspondenceSup_of_mem hcomp hF ha.1)
    (correspondenceSup_le_of_forall_le ⟨a, ha.1⟩ ha.2)

/-- If $\Gamma(x)$ is compact and $F(x, \cdot)$ is continuous on $\Gamma(x)$, then
$a \in \Gamma^*(x)$ if and only if $a \in \Gamma(x)$ and $F(x, a) = F^*(x)$. -/
lemma mem_argmaxCorrespondence_iff_eq_correspondenceSup {Γ : X → Set A} {F : X → A → ℝ}
    {x : X} {a : A} (hcomp : IsCompact (Γ x)) (hF : ContinuousOn (F x) (Γ x)) :
    a ∈ argmaxCorrespondence Γ F x ↔ a ∈ Γ x ∧ F x a = correspondenceSup Γ F x := by
  refine ⟨fun ha ↦ ⟨ha.1, eq_correspondenceSup_of_mem_argmaxCorrespondence hcomp hF ha⟩, ?_⟩
  rintro ⟨ha, heq⟩
  refine ⟨ha, isMaxOn_iff.mpr fun b hb ↦ ?_⟩
  rw [heq]
  exact le_correspondenceSup_of_mem hcomp hF hb

end MeasureTheory

end CompactSlice

section CorrespondenceHemicontinuity

open Filter Set Topology

namespace MeasureTheory

variable {X A : Type*} [TopologicalSpace X] [TopologicalSpace A]

/-- Let $X$ and $A$ be topological spaces. A correspondence $\Gamma : X \to \mathcal{P}(A)$ is a
*continuous correspondence* if $\Gamma(x)$ is nonempty and compact for every $x \in X$ and $\Gamma$
is both upper hemicontinuous and lower hemicontinuous. -/
def IsContinuousCorrespondence (Γ : X → Set A) : Prop :=
  (∀ x, (Γ x).Nonempty) ∧ (∀ x, IsCompact (Γ x)) ∧
    UpperHemicontinuous Γ ∧ LowerHemicontinuous Γ

/-- Definitional formula for `MeasureTheory.IsContinuousCorrespondence`. -/
lemma isContinuousCorrespondence_def (Γ : X → Set A) :
    IsContinuousCorrespondence Γ =
      ((∀ x, (Γ x).Nonempty) ∧ (∀ x, IsCompact (Γ x)) ∧
        UpperHemicontinuous Γ ∧ LowerHemicontinuous Γ) :=
  rfl

/-- A correspondence $\Gamma$ is continuous if and only if it has nonempty compact fibers and is
both upper and lower hemicontinuous. -/
@[simp, grind =]
lemma isContinuousCorrespondence_iff {Γ : X → Set A} :
    IsContinuousCorrespondence Γ ↔
      (∀ x, (Γ x).Nonempty) ∧ (∀ x, IsCompact (Γ x)) ∧
        UpperHemicontinuous Γ ∧ LowerHemicontinuous Γ :=
  Iff.rfl

/-- Every continuous correspondence $\Gamma$ has nonempty fibers $\Gamma(x)$. -/
lemma IsContinuousCorrespondence.nonempty {Γ : X → Set A}
    (hΓ : IsContinuousCorrespondence Γ) (x : X) : (Γ x).Nonempty :=
  hΓ.1 x

/-- Every continuous correspondence $\Gamma$ has compact fibers $\Gamma(x)$. -/
lemma IsContinuousCorrespondence.isCompact {Γ : X → Set A}
    (hΓ : IsContinuousCorrespondence Γ) (x : X) : IsCompact (Γ x) :=
  hΓ.2.1 x

/-- Every continuous correspondence $\Gamma$ is upper hemicontinuous. -/
lemma IsContinuousCorrespondence.upperHemicontinuous {Γ : X → Set A}
    (hΓ : IsContinuousCorrespondence Γ) : UpperHemicontinuous Γ :=
  hΓ.2.2.1

/-- Every continuous correspondence $\Gamma$ is lower hemicontinuous. -/
lemma IsContinuousCorrespondence.lowerHemicontinuous {Γ : X → Set A}
    (hΓ : IsContinuousCorrespondence Γ) : LowerHemicontinuous Γ :=
  hΓ.2.2.2

end MeasureTheory

end CorrespondenceHemicontinuity

section CorrespondenceHemicontinuityExamples

open Filter Metric Set Topology

namespace MeasureTheory

/-- Let $X$ be a topological space and let $f : X \to \mathbb{R}$ be a continuous function
satisfying $0 \le f(x)$ for all $x \in X$. Then the interval correspondence $x \mapsto [0, f(x)]$
is a continuous correspondence. -/
theorem isContinuousCorrespondence_Icc_of_continuous {X : Type*} [TopologicalSpace X] {f : X → ℝ}
    (hf : Continuous f) (hf0 : ∀ x, 0 ≤ f x) :
    IsContinuousCorrespondence (fun x ↦ Icc (0 : ℝ) (f x)) := by
  refine ⟨fun x ↦ nonempty_Icc.mpr (hf0 x), fun _ ↦ isCompact_Icc,
    UpperHemicontinuous.of_forall_isOpen fun x U hU hsub ↦ ?_,
    lowerHemicontinuous_iff.mpr fun x ↦
      lowerHemicontinuousAt_iff.mpr fun U hU ⟨a, ⟨ha0, haf⟩, haU⟩ ↦ ?_⟩
  · obtain ⟨ε, hε, hball⟩ := Metric.isOpen_iff.mp hU (f x) (hsub (right_mem_Icc.mpr (hf0 x)))
    filter_upwards [(isOpen_Iio.preimage hf).mem_nhds (lt_add_of_pos_right (f x) (half_pos hε))]
      with x' hx' a ha
    rcases le_or_gt a (f x) with hle | hgt
    · exact hsub ⟨ha.1, hle⟩
    · apply hball
      rw [mem_ball, Real.dist_eq, abs_lt]
      have hx'_lt : f x' < f x + ε / 2 := hx'
      exact ⟨by linarith [ha.2], by linarith [ha.2]⟩
  · rcases lt_or_eq_of_le haf with hlt | rfl
    · filter_upwards [(isOpen_Ioi.preimage hf).mem_nhds hlt] with x' hx'
      exact ⟨a, ⟨ha0, le_of_lt hx'⟩, haU⟩
    · obtain ⟨ε, hε, hball⟩ := Metric.isOpen_iff.mp hU (f x) haU
      filter_upwards [(isOpen_ball.preimage hf).mem_nhds (mem_ball_self hε)] with x' hx'
      exact ⟨f x', ⟨hf0 x', le_rfl⟩, hball hx'⟩

/-- On $\mathbb{R}$ equipped with its standard Euclidean topology, the interval correspondence
$x \mapsto [0, \lvert x \rvert + 1]$ is a continuous correspondence. -/
theorem isContinuousCorrespondence_Icc_abs_add_one :
    IsContinuousCorrespondence (fun x : ℝ ↦ Icc (0 : ℝ) (|x| + 1)) :=
  isContinuousCorrespondence_Icc_of_continuous (continuous_abs.add continuous_const)
    fun _ ↦ by positivity

/-- On $\mathbb{R}$ equipped with its standard Euclidean topology, the interval correspondence
$x \mapsto [0, \lvert x \rvert + 1]$ is upper hemicontinuous. -/
theorem upperHemicontinuous_Icc_abs_add_one :
    UpperHemicontinuous (fun x : ℝ ↦ Icc (0 : ℝ) (|x| + 1)) :=
  isContinuousCorrespondence_Icc_abs_add_one.upperHemicontinuous

/-- On $\mathbb{R}$ equipped with its standard Euclidean topology, the interval correspondence
$x \mapsto [0, \lvert x \rvert + 1]$ is lower hemicontinuous. -/
theorem lowerHemicontinuous_Icc_abs_add_one :
    LowerHemicontinuous (fun x : ℝ ↦ Icc (0 : ℝ) (|x| + 1)) :=
  isContinuousCorrespondence_Icc_abs_add_one.lowerHemicontinuous

private lemma exists_pos_mem_of_mem_nhds_zero {V : Set ℝ} (hV : V ∈ 𝓝 (0 : ℝ)) :
    ∃ x ∈ V, ¬ x ≤ 0 := by
  obtain ⟨δ, hδ, hball⟩ := Metric.mem_nhds_iff.mp hV
  refine ⟨δ / 2, hball ?_, not_le.mpr (half_pos hδ)⟩
  rw [mem_ball, Real.dist_eq, sub_zero, abs_of_pos (half_pos hδ)]
  exact half_lt_self hδ

/-- On $\mathbb{R}$ equipped with its standard Euclidean topology, the nonempty compact-valued step
correspondence taking value $\{0\}$ on $(-\infty, 0]$ and $\{1\}$ on $(0, \infty)$ is not upper
hemicontinuous. -/
theorem not_upperHemicontinuous_step :
    ¬ UpperHemicontinuous (fun x : ℝ ↦ if x ≤ 0 then ({0} : Set ℝ) else {1}) := by
  intro h
  have hev := h.forall_isOpen 0 (Ioo (-1 : ℝ) (1 / 2)) isOpen_Ioo (by simp)
  obtain ⟨x, hx_sub, hx_pos⟩ := exists_pos_mem_of_mem_nhds_zero hev
  simp only [mem_ofPred_eq, hx_pos, ↓reduceIte, singleton_subset_iff] at hx_sub
  linarith [hx_sub.2]

/-- On $\mathbb{R}$ equipped with its standard Euclidean topology, the nonempty compact-valued step
correspondence taking value $\{0\}$ on $(-\infty, 0]$ and $\{1\}$ on $(0, \infty)$ is not lower
hemicontinuous. -/
theorem not_lowerHemicontinuous_step :
    ¬ LowerHemicontinuous (fun x : ℝ ↦ if x ≤ 0 then ({0} : Set ℝ) else {1}) := by
  intro h
  have hev := (lowerHemicontinuousAt_iff.mp (h 0)) (Ioo (-1 : ℝ) (1 / 2)) isOpen_Ioo ⟨0, by simp⟩
  obtain ⟨x, ⟨y, hy1, hy2⟩, hx_pos⟩ := exists_pos_mem_of_mem_nhds_zero hev
  simp only [hx_pos, ↓reduceIte, mem_singleton_iff] at hy1
  subst hy1
  linarith [hy2.2]

/-- On $\mathbb{R}$ equipped with its standard Euclidean topology, the nonempty compact-valued step
correspondence taking value $\{0\}$ on $(-\infty, 0]$ and $\{1\}$ on $(0, \infty)$ is not a
continuous correspondence. -/
theorem not_isContinuousCorrespondence_step :
    ¬ IsContinuousCorrespondence (fun x : ℝ ↦ if x ≤ 0 then ({0} : Set ℝ) else {1}) :=
  fun h ↦ not_upperHemicontinuous_step h.upperHemicontinuous

end MeasureTheory

end CorrespondenceHemicontinuityExamples

section BergeMaximumTheorem

open Filter Set Topology

section UpperHemicontinuousPreimage

variable {X A : Type*} [TopologicalSpace X] [TopologicalSpace A]

/-- For an upper hemicontinuous correspondence $\Phi : X \to \mathcal{P}(A)$ and any open set
$U \subseteq A$, the upper inverse $\{x \in X \mid \Phi(x) \subseteq U\}$ is open in $X$. -/
lemma _root_.UpperHemicontinuous.isOpen_subset_of_isOpen {Φ : X → Set A}
    (hΦ : UpperHemicontinuous Φ) {U : Set A} (hU : IsOpen U) :
    IsOpen {x : X | Φ x ⊆ U} :=
  upperHemicontinuous_iff_isOpen_preimage_Iic.mp hΦ U hU

/-- For an upper hemicontinuous correspondence $\Phi : X \to \mathcal{P}(A)$ and any closed set
$K \subseteq A$, the lower inverse $\Phi^{-1}(K) = \{x \in X \mid \Phi(x) \cap K \neq \emptyset\}$
is closed in $X$. -/
theorem _root_.UpperHemicontinuous.isClosed_preimage_of_isClosed {Φ : X → Set A}
    (hΦ : UpperHemicontinuous Φ) {K : Set A} (hK : IsClosed K) :
    IsClosed (SetValuedMap.preimage Φ K) := by
  rw [← isOpen_compl_iff]
  have h_compl : (SetValuedMap.preimage Φ K)ᶜ = {x : X | Φ x ⊆ Kᶜ} := by
    ext x
    simp [SetValuedMap.mem_preimage_iff, not_nonempty_iff_eq_empty, subset_compl_iff_disjoint_right,
      disjoint_iff_inter_eq_empty]
  rw [h_compl]
  exact hΦ.isOpen_subset_of_isOpen hK.isOpen_compl

end UpperHemicontinuousPreimage

namespace MeasureTheory

variable {X A : Type*} [TopologicalSpace X] [TopologicalSpace A]

/-- If $F$ is continuous on $\mathrm{graph}(\Gamma)$, then for every $x \in X$ the slice
$F(x, \cdot)$ is continuous on $\Gamma(x)$. -/
lemma continuousOn_slice_of_continuousOn_graph {Γ : X → Set A} {F : X → A → ℝ}
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    ContinuousOn (F x) (Γ x) :=
  hF.comp (continuous_const.prodMk continuous_id).continuousOn fun _ ha ↦
    SetValuedMap.mem_graph_iff.mpr ha

/-- **Berge's maximum theorem (nonemptiness)**: for a continuous correspondence
$\Gamma : X \to \mathcal{P}(A)$ and $F : X \to A \to \mathbb{R}$ continuous on
$\mathrm{graph}(\Gamma)$, the argmax set $\Gamma^*(x)$ is nonempty for every $x \in X$. -/
theorem argmaxCorrespondence_nonempty {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    (argmaxCorrespondence Γ F x).Nonempty :=
  ((hΓ.isCompact x).exists_isMaxOn (hΓ.nonempty x)
    (continuousOn_slice_of_continuousOn_graph hF x)).imp fun _ ha ↦ ha

/-- **Berge's maximum theorem (compactness)**: for a continuous correspondence
$\Gamma : X \to \mathcal{P}(A)$ and $F : X \to A \to \mathbb{R}$ continuous on
$\mathrm{graph}(\Gamma)$, the argmax set $\Gamma^*(x)$ is compact for every $x \in X$. -/
theorem isCompact_argmaxCorrespondence {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    IsCompact (argmaxCorrespondence Γ F x) := by
  have hcomp := hΓ.isCompact x
  have hFs := continuousOn_slice_of_continuousOn_graph hF x
  have h_closed_sub : IsClosed {a : ↥(Γ x) | correspondenceSup Γ F x ≤ F x a.1} :=
    isClosed_Ici.preimage (continuousOn_iff_continuous_domRestrict.mp hFs)
  have : CompactSpace ↥(Γ x) := isCompact_iff_compactSpace.mp hcomp
  have h_eq : Subtype.val '' {a : ↥(Γ x) | correspondenceSup Γ F x ≤ F x a.1} =
      argmaxCorrespondence Γ F x := by
    ext a
    rw [mem_image]
    refine ⟨?_, fun ha ↦ ⟨⟨a, ha.1⟩,
      (eq_correspondenceSup_of_mem_argmaxCorrespondence hcomp hFs ha).symm.le, rfl⟩⟩
    rintro ⟨⟨a, haΓ⟩, hle, rfl⟩
    rw [mem_argmaxCorrespondence_iff_eq_correspondenceSup hcomp hFs]
    exact ⟨haΓ, le_antisymm (le_correspondenceSup_of_mem hcomp hFs haΓ) hle⟩
  rw [← h_eq]
  exact h_closed_sub.isCompact.image continuous_subtype_val

private lemma exists_open_prod_of_continuousOn_graph {Γ : X → Set A} {g : X × A → ℝ}
    (hg : ContinuousOn g (SetValuedMap.graph Γ)) {x : X} {a : A} (ha : a ∈ Γ x)
    {W : Set ℝ} (hW : W ∈ 𝓝 (g (x, a))) :
    ∃ (Vx : Set X) (Ua : Set A), IsOpen Vx ∧ x ∈ Vx ∧ IsOpen Ua ∧ a ∈ Ua ∧
      ∀ x' ∈ Vx, ∀ a' ∈ Γ x' ∩ Ua, g (x', a') ∈ W := by
  obtain ⟨O, hO, hO_sub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp
    (hg (x, a) (SetValuedMap.mem_graph_iff.mpr ha) hW)
  obtain ⟨Vx, Ua, hVx_open, hxVx, hUa_open, haUa, hprod⟩ := mem_nhds_prod_iff'.mp hO
  exact ⟨Vx, Ua, hVx_open, hxVx, hUa_open, haUa, fun _ hx' _ ha' ↦
    hO_sub ⟨hprod ⟨hx', ha'.2⟩, SetValuedMap.mem_graph_iff.mpr ha'.1⟩⟩

/-- **Berge's maximum theorem (value continuity)**: for a continuous correspondence
$\Gamma : X \to \mathcal{P}(A)$ and $F : X \to A \to \mathbb{R}$ continuous on
$\mathrm{graph}(\Gamma)$, the supremum value function $F^* : X \to \mathbb{R}$ is continuous on
$X$. -/
theorem continuous_correspondenceSup_of_continuousOn_graph {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    Continuous (correspondenceSup Γ F) := by
  refine continuous_iff_continuousAt.mpr fun x ↦ Metric.continuousAt_iff'.mpr fun ε hε ↦ ?_
  have h_up : ∀ᶠ x' in 𝓝 x, correspondenceSup Γ F x' < correspondenceSup Γ F x + ε := by
    have h_local : ∀ a : A, ∃ (Vx : Set X) (Ua : Set A), IsOpen Vx ∧ x ∈ Vx ∧ IsOpen Ua ∧
          (a ∈ Γ x → a ∈ Ua ∧ ∀ x' ∈ Vx, ∀ a' ∈ Γ x' ∩ Ua,
            F x' a' ≤ correspondenceSup Γ F x + ε / 2) := fun a ↦ by
      by_cases ha : a ∈ Γ x
      · have hle := le_correspondenceSup_of_mem (hΓ.isCompact x)
          (continuousOn_slice_of_continuousOn_graph hF x) ha
        have hlt : Function.uncurry F (x, a) < correspondenceSup Γ F x + ε / 2 := by
          simpa using lt_of_le_of_lt hle (lt_add_of_pos_right _ (half_pos hε))
        obtain ⟨Vx, Ua, hVx, hx, hUa, haUa, hsub⟩ :=
          exists_open_prod_of_continuousOn_graph hF ha (isOpen_Iio.mem_nhds hlt)
        exact ⟨Vx, Ua, hVx, hx, hUa, fun _ ↦ ⟨haUa, fun x' hx' a' ha' ↦ (hsub x' hx' a' ha').le⟩⟩
      · exact ⟨univ, univ, isOpen_univ, mem_univ x, isOpen_univ, fun h ↦ (ha h).elim⟩
    choose Vx Ua hVx_open hxVx hUa_open h_bound using h_local
    obtain ⟨b, hb_sub, hb_fin, hb_cover⟩ := (hΓ.isCompact x).elim_finite_subcover_image
      (fun a _ ↦ hUa_open a) (fun a ha ↦ mem_biUnion ha (h_bound a ha).1)
    have hV₀ := hΓ.upperHemicontinuous.forall_isOpen x (⋃ a ∈ b, Ua a)
      (_root_.isOpen_biUnion fun a _ ↦ hUa_open a) hb_cover
    have hV_inter : (⋂ a ∈ b, Vx a) ∈ 𝓝 x :=
      (biInter_mem hb_fin).mpr fun a _ ↦ (hVx_open a).mem_nhds (hxVx a)
    filter_upwards [hV₀, hV_inter] with x' hx'₀ hx'₁
    have hle_r : correspondenceSup Γ F x' ≤ correspondenceSup Γ F x + ε / 2 := by
      refine correspondenceSup_le_of_forall_le (hΓ.nonempty x') fun a' ha' ↦ ?_
      obtain ⟨a, hab, ha'Ua⟩ := mem_iUnion₂.mp (hx'₀ ha')
      exact (h_bound a (hb_sub hab)).2 x' (mem_iInter₂.mp hx'₁ a hab) a' ⟨ha', ha'Ua⟩
    linarith
  have h_low : ∀ᶠ x' in 𝓝 x, correspondenceSup Γ F x - ε < correspondenceSup Γ F x' := by
    obtain ⟨a₀, ha₀⟩ := argmaxCorrespondence_nonempty hΓ hF x
    have ha₀_eq := eq_correspondenceSup_of_mem_argmaxCorrespondence (hΓ.isCompact x)
      (continuousOn_slice_of_continuousOn_graph hF x) ha₀
    have hlt : correspondenceSup Γ F x - ε < Function.uncurry F (x, a₀) := by
      simpa [ha₀_eq] using sub_lt_self (correspondenceSup Γ F x) hε
    obtain ⟨Vx, Ua, hVx_open, hxVx, hUa_open, ha₀Ua, hsub⟩ :=
      exists_open_prod_of_continuousOn_graph hF ha₀.1 (isOpen_Ioi.mem_nhds hlt)
    have hV₁ := (lowerHemicontinuousAt_iff.mp (hΓ.lowerHemicontinuous x)) Ua hUa_open
      ⟨a₀, ha₀.1, ha₀Ua⟩
    filter_upwards [hVx_open.mem_nhds hxVx, hV₁] with x' hx'Vx hx'V₁
    obtain ⟨a', ha'Γ, ha'Ua⟩ := hx'V₁
    exact (hsub x' hx'Vx a' ⟨ha'Γ, ha'Ua⟩).trans_le (le_correspondenceSup_of_mem (hΓ.isCompact x')
      (continuousOn_slice_of_continuousOn_graph hF x') ha'Γ)
  filter_upwards [h_up, h_low] with x' h1 h2
  rw [Real.dist_eq, abs_lt]
  exact ⟨by linarith, by linarith⟩

/-- **Berge's maximum theorem (value continuity, joint continuity)**: for a continuous
correspondence $\Gamma : X \to \mathcal{P}(A)$ and jointly continuous $F : X \to A \to \mathbb{R}$,
the supremum value function $F^* : X \to \mathbb{R}$ is continuous on $X$. -/
theorem continuous_correspondenceSup {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ) (hF : Continuous (Function.uncurry F)) :
    Continuous (correspondenceSup Γ F) :=
  continuous_correspondenceSup_of_continuousOn_graph hΓ hF.continuousOn

/-- **Berge's maximum theorem (argmax upper hemicontinuity)**: for a continuous correspondence
$\Gamma : X \to \mathcal{P}(A)$ and $F : X \to A \to \mathbb{R}$ continuous on
$\mathrm{graph}(\Gamma)$, the argmax correspondence $\Gamma^* : X \to \mathcal{P}(A)$ is upper
hemicontinuous. -/
theorem upperHemicontinuous_argmaxCorrespondence_of_continuousOn_graph {Γ : X → Set A}
    {F : X → A → ℝ} (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    UpperHemicontinuous (argmaxCorrespondence Γ F) := by
  refine UpperHemicontinuous.of_forall_isOpen fun x U hU h_sub ↦ ?_
  let g : X × A → ℝ := fun p ↦ correspondenceSup Γ F p.1 - Function.uncurry F p
  have hg_cont : ContinuousOn g (SetValuedMap.graph Γ) :=
    ((continuous_correspondenceSup_of_continuousOn_graph hΓ hF).comp
      continuous_fst).continuousOn.sub hF
  have h_local : ∀ a : A, ∃ (Vx : Set X) (Ua : Set A), IsOpen Vx ∧ x ∈ Vx ∧ IsOpen Ua ∧
        (a ∈ Γ x ∩ Uᶜ → a ∈ Ua ∧ ∀ x' ∈ Vx, ∀ a' ∈ Γ x' ∩ Ua, 0 < g (x', a')) := fun a ↦ by
    by_cases ha : a ∈ Γ x ∩ Uᶜ
    · have ha_not_max : a ∉ argmaxCorrespondence Γ F x := fun hmax ↦ ha.2 (h_sub hmax)
      rw [mem_argmaxCorrespondence_iff_eq_correspondenceSup (hΓ.isCompact x)
        (continuousOn_slice_of_continuousOn_graph hF x), not_and] at ha_not_max
      have hle := le_correspondenceSup_of_mem (hΓ.isCompact x)
        (continuousOn_slice_of_continuousOn_graph hF x) ha.1
      obtain ⟨Vx, Ua, hVx, hx, hUa, haUa, hsub_g⟩ :=
        exists_open_prod_of_continuousOn_graph hg_cont ha.1
          (isOpen_Ioi.mem_nhds (sub_pos.mpr (lt_of_le_of_ne hle (ha_not_max ha.1))))
      exact ⟨Vx, Ua, hVx, hx, hUa, fun _ ↦ ⟨haUa, hsub_g⟩⟩
    · exact ⟨univ, univ, isOpen_univ, mem_univ x, isOpen_univ, fun h ↦ (ha h).elim⟩
  choose Vx Ua hVx_open hxVx hUa_open h_pos using h_local
  obtain ⟨b, hb_sub, hb_fin, hb_cover⟩ :=
    ((hΓ.isCompact x).inter_right hU.isClosed_compl).elim_finite_subcover_image
      (fun a _ ↦ hUa_open a) (fun a ha ↦ mem_biUnion ha (h_pos a ha).1)
  have hΓ_cover : Γ x ⊆ U ∪ ⋃ a ∈ b, Ua a := fun a haΓ ↦ by
    by_cases haU : a ∈ U
    · exact Or.inl haU
    · exact Or.inr (hb_cover ⟨haΓ, haU⟩)
  have hV₀ := hΓ.upperHemicontinuous.forall_isOpen x (U ∪ ⋃ a ∈ b, Ua a)
    (hU.union (_root_.isOpen_biUnion fun a _ ↦ hUa_open a)) hΓ_cover
  have hV_inter : (⋂ a ∈ b, Vx a) ∈ 𝓝 x :=
    (biInter_mem hb_fin).mpr fun a _ ↦ (hVx_open a).mem_nhds (hxVx a)
  filter_upwards [hV₀, hV_inter] with x' hx'₀ hx'₁ a' ha'max
  have ha'_eq := eq_correspondenceSup_of_mem_argmaxCorrespondence (hΓ.isCompact x')
    (continuousOn_slice_of_continuousOn_graph hF x') ha'max
  rcases hx'₀ ha'max.1 with ha'U | ha'Union
  · exact ha'U
  · obtain ⟨a, hab, ha'Ua⟩ := mem_iUnion₂.mp ha'Union
    have h_gt : 0 < correspondenceSup Γ F x' - F x' a' :=
      (h_pos a (hb_sub hab)).2 x' (mem_iInter₂.mp hx'₁ a hab) a' ⟨ha'max.1, ha'Ua⟩
    linarith

/-- **Berge's maximum theorem (argmax upper hemicontinuity, joint continuity)**: for a continuous
correspondence $\Gamma : X \to \mathcal{P}(A)$ and jointly continuous $F : X \to A \to \mathbb{R}$,
the argmax correspondence $\Gamma^* : X \to \mathcal{P}(A)$ is upper hemicontinuous. -/
theorem upperHemicontinuous_argmaxCorrespondence {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ) (hF : Continuous (Function.uncurry F)) :
    UpperHemicontinuous (argmaxCorrespondence Γ F) :=
  upperHemicontinuous_argmaxCorrespondence_of_continuousOn_graph hΓ hF.continuousOn

/-- If $\Gamma$ is a continuous correspondence, $F$ is continuous on $\mathrm{graph}(\Gamma)$, and
$\Gamma^*(x) = \{\sigma(x)\}$ is a singleton for every $x \in X$, then $\sigma : X \to A$ is
continuous. -/
theorem continuous_of_argmaxCorrespondence_eq_singleton_of_continuousOn_graph
    {Γ : X → Set A} {F : X → A → ℝ} {σ : X → A} (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ))
    (hσ : ∀ x, argmaxCorrespondence Γ F x = {σ x}) :
    Continuous σ := by
  rw [← upperHemicontinuous_singleton_iff]
  have h_eq : ({σ ·}) = argmaxCorrespondence Γ F := funext fun x ↦ (hσ x).symm
  rw [h_eq]
  exact upperHemicontinuous_argmaxCorrespondence_of_continuousOn_graph hΓ hF

/-- If $\Gamma$ is a continuous correspondence, $F$ is jointly continuous on $X \times A$, and
$\Gamma^*(x) = \{\sigma(x)\}$ is a singleton for every $x \in X$, then $\sigma : X \to A$ is
continuous. -/
theorem continuous_of_argmaxCorrespondence_eq_singleton
    {Γ : X → Set A} {F : X → A → ℝ} {σ : X → A} (hΓ : IsContinuousCorrespondence Γ)
    (hF : Continuous (Function.uncurry F))
    (hσ : ∀ x, argmaxCorrespondence Γ F x = {σ x}) :
    Continuous σ :=
  continuous_of_argmaxCorrespondence_eq_singleton_of_continuousOn_graph hΓ hF.continuousOn hσ

end MeasureTheory

end BergeMaximumTheorem

section UpperHemicontinuousEffros

open Set TopologicalSpace

/-- Let $X$ be a topological measurable space whose open sets are measurable, and let $A$ be a
pseudo-metrizable topological space (including any metric space). Every upper hemicontinuous
correspondence $\Phi : X \to \mathcal{P}(A)$ is Effros measurable. -/
theorem _root_.UpperHemicontinuous.isEffrosMeasurable {X A : Type*} [TopologicalSpace X]
    [MeasurableSpace X] [OpensMeasurableSpace X] [TopologicalSpace A] [PseudoMetrizableSpace A]
    {Φ : X → Set A} (hΦ : UpperHemicontinuous Φ) : MeasureTheory.IsEffrosMeasurable Φ := by
  let _ : PseudoMetricSpace A := pseudoMetrizableSpacePseudoMetric A
  rw [MeasureTheory.isEffrosMeasurable_iff]
  intro U hU
  obtain ⟨C, hC_closed, -, hCU, -⟩ := hU.exists_iUnion_isClosed
  rw [← hCU, SetValuedMap.preimage_iUnion]
  exact MeasurableSet.iUnion fun n ↦ (hΦ.isClosed_preimage_of_isClosed (hC_closed n)).measurableSet

end UpperHemicontinuousEffros

section MeasurableArgmaxSelection

namespace MeasureTheory

variable {X A : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
  [TopologicalSpace A] [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

/-- **Measurable argmax selection**: let $X$ be a topological measurable space whose open sets are
measurable, let $A$ be a Polish space equipped with its Borel $\sigma$-field (including any
complete separable metric space), let $\Gamma : X \to \mathcal{P}(A)$ be a continuous
correspondence, and let $F : X \to A \to \mathbb{R}$ be continuous on $\mathrm{graph}(\Gamma)$.
Then there exists a Borel measurable map $\sigma : X \to A$ such that $\sigma(x) \in \Gamma^*(x)$,
$\sigma(x) \in \Gamma(x)$, and $F(x, \sigma(x)) = F^*(x)$ for every $x \in X$. -/
theorem exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph
    {Γ : X → Set A} {F : X → A → ℝ} (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    ∃ σ : X → A, Measurable σ ∧ (∀ x, σ x ∈ argmaxCorrespondence Γ F x) ∧
      (∀ x, σ x ∈ Γ x) ∧ ∀ x, F x (σ x) = correspondenceSup Γ F x := by
  obtain ⟨σ, hσ⟩ :=
    exists_everywhereMeasurableSelection_of_isEffrosMeasurable (argmaxCorrespondence_nonempty hΓ hF)
      (fun x ↦ (isCompact_argmaxCorrespondence hΓ hF x).isClosed)
      (upperHemicontinuous_argmaxCorrespondence_of_continuousOn_graph hΓ hF).isEffrosMeasurable
  rw [isEverywhereMeasurableSelection_iff] at hσ
  exact ⟨σ, hσ.1, hσ.2, fun x ↦ (hσ.2 x).1, fun x ↦
    eq_correspondenceSup_of_mem_argmaxCorrespondence (hΓ.isCompact x)
      (continuousOn_slice_of_continuousOn_graph hF x) (hσ.2 x)⟩

/-- **Measurable argmax selection (joint continuity)**: let $X$ be a topological measurable space
whose open sets are measurable, let $A$ be a Polish space equipped with its Borel $\sigma$-field,
let $\Gamma : X \to \mathcal{P}(A)$ be a continuous correspondence, and let
$F : X \to A \to \mathbb{R}$ be jointly continuous on $X \times A$. Then there exists a Borel
measurable map $\sigma : X \to A$ such that $\sigma(x) \in \Gamma^*(x)$, $\sigma(x) \in \Gamma(x)$,
and $F(x, \sigma(x)) = F^*(x)$ for every $x \in X$. -/
theorem exists_measurable_mem_argmaxCorrespondence
    {Γ : X → Set A} {F : X → A → ℝ} (hΓ : IsContinuousCorrespondence Γ)
    (hF : Continuous (Function.uncurry F)) :
    ∃ σ : X → A, Measurable σ ∧ (∀ x, σ x ∈ argmaxCorrespondence Γ F x) ∧
      (∀ x, σ x ∈ Γ x) ∧ ∀ x, F x (σ x) = correspondenceSup Γ F x :=
  exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF.continuousOn

/-- Given a continuous correspondence $\Gamma : X \to \mathcal{P}(A)$ into a Polish Borel space $A$
and an objective $F : X \to A \to \mathbb{R}$ continuous on $\mathrm{graph}(\Gamma)$,
`MeasureTheory.measurableArgmaxSelector` extracts a Borel measurable maximizer selector
$\sigma : X \to A$ satisfying $\sigma(x) \in \Gamma^*(x)$ for all $x \in X$. -/
noncomputable def measurableArgmaxSelector {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) : X → A :=
  (exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF).choose

/-- Definitional formula for `MeasureTheory.measurableArgmaxSelector`. -/
lemma measurableArgmaxSelector_def {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    measurableArgmaxSelector hΓ hF =
      (exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF).choose :=
  rfl

/-- The extracted optimal selector `MeasureTheory.measurableArgmaxSelector` is Borel measurable. -/
lemma measurable_measurableArgmaxSelector {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) :
    Measurable (measurableArgmaxSelector hΓ hF) :=
  (exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF).choose_spec.1

/-- For every $x \in X$, `MeasureTheory.measurableArgmaxSelector` belongs to $\Gamma^*(x)$. -/
lemma measurableArgmaxSelector_mem_argmaxCorrespondence {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    measurableArgmaxSelector hΓ hF x ∈ argmaxCorrespondence Γ F x :=
  (exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF).choose_spec.2.1 x

/-- For every $x \in X$, `MeasureTheory.measurableArgmaxSelector` belongs to $\Gamma(x)$. -/
lemma measurableArgmaxSelector_mem {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    measurableArgmaxSelector hΓ hF x ∈ Γ x :=
  (exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF).choose_spec.2.2.1 x

/-- For every $x \in X$, evaluating $F(x, \cdot)$ at `MeasureTheory.measurableArgmaxSelector`
attains $F^*(x)$. -/
lemma measurableArgmaxSelector_apply_eq_correspondenceSup {Γ : X → Set A} {F : X → A → ℝ}
    (hΓ : IsContinuousCorrespondence Γ)
    (hF : ContinuousOn (Function.uncurry F) (SetValuedMap.graph Γ)) (x : X) :
    F x (measurableArgmaxSelector hΓ hF x) = correspondenceSup Γ F x :=
  (exists_measurable_mem_argmaxCorrespondence_of_continuousOn_graph hΓ hF).choose_spec.2.2.2 x

end MeasureTheory

end MeasurableArgmaxSelection
