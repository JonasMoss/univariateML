module

public import Mathlib.MeasureTheory.Constructions.BorelSpace.Metrizable
public import Mathlib.Topology.MetricSpace.Polish

import TauCeti.MeasureTheory.MeasurableSpace.Selection

/-!
# Measurable Set-Valued Maps, Castaing Representations, and Kuratowski–Ryll-Nardzewski Selection

This module develops measurable set-valued maps (correspondences), their graphs, effective domains,
and lower-inverse preimages, strong (Borel) and Effros (weak) measurability, $\mu$-measurable and
everywhere measurable selections, the Kuratowski–Ryll-Nardzewski measurable selection theorem on
Polish spaces (bridging directly to `TauCeti.exists_measurable_forall_mem`), and the Castaing
representation theorem characterizing Effros measurability of nonempty closed-valued correspondences
into Polish Borel spaces.

## Main declarations

- `SetValuedMap.dom`, `SetValuedMap.preimage`, `SetValuedMap.graph`: effective domain,
  lower-inverse preimage, and graph of a set-valued map, together with projection identities
  `SetValuedMap.dom_eq_fst_image_graph` and `SetValuedMap.preimage_eq_fst_image_graph_inter`.
- `MeasureTheory.IsMeasurableSetValuedMap`, `MeasureTheory.IsEffrosMeasurable`,
  `MeasureTheory.IsMeasurableSelection`, `MeasureTheory.IsEverywhereMeasurableSelection`: strong
  (Borel) and Effros measurability, $\mu$-almost-everywhere measurable selections, and everywhere
  measurable selections for set-valued maps.
- `MeasureTheory.exists_everywhereMeasurableSelection_of_isEffrosMeasurable`,
  `MeasureTheory.exists_everywhereMeasurableSelection`, `MeasureTheory.exists_measurableSelection`,
  `MeasureTheory.measurableSelection`: the Kuratowski–Ryll-Nardzewski measurable selection theorem
  and extracted measurable selector on Polish Borel spaces (including all complete separable metric
  spaces).
- `MeasureTheory.exists_castaing_seq`, `MeasureTheory.castaingSeq`,
  `MeasureTheory.isEffrosMeasurable_iff_exists_castaing_seq`: the Castaing representation theorem
  and extracted sequence of measurable selections for closed-valued correspondences into Polish
  Borel spaces.
-/

@[expose] public section

namespace SetValuedMap

variable {X Y : Type*}

/-- Let $X$ and $Y$ be types and let $\Phi : X \to \mathcal{P}(Y)$ be a set-valued map. The
effective domain $\mathrm{dom}(\Phi)$ is the set $\{x \in X \mid \Phi(x) \neq \emptyset\}$ of
points whose fiber is nonempty. -/
def dom (Φ : X → Set Y) : Set X :=
  {x : X | (Φ x).Nonempty}

/-- Definitional unfolding of `SetValuedMap.dom`. -/
lemma dom_def (Φ : X → Set Y) :
    dom Φ = {x : X | (Φ x).Nonempty} :=
  rfl

/-- Membership characterization for `SetValuedMap.dom`. -/
@[simp, grind =]
lemma mem_dom_iff {Φ : X → Set Y} {x : X} :
    x ∈ dom Φ ↔ (Φ x).Nonempty :=
  Iff.rfl

/-- If $\Phi(x)$ is nonempty for every $x \in X$, then $\mathrm{dom}(\Phi) = X$. -/
lemma dom_eq_univ_of_nonempty {Φ : X → Set Y} (hΦ : ∀ x, (Φ x).Nonempty) :
    dom Φ = Set.univ :=
  Set.eq_univ_of_forall hΦ

/-- Let $X$ and $Y$ be types and let $\Phi : X \to \mathcal{P}(Y)$ be a set-valued map. The
set-valued preimage (or lower inverse) $\Phi^{-1}(A)$ of a subset $A \subseteq Y$ is the set
$\{x \in X \mid \Phi(x) \cap A \neq \emptyset\}$. -/
def preimage (Φ : X → Set Y) (A : Set Y) : Set X :=
  {x : X | (Φ x ∩ A).Nonempty}

/-- Definitional unfolding of `SetValuedMap.preimage`. -/
lemma preimage_def (Φ : X → Set Y) (A : Set Y) :
    preimage Φ A = {x : X | (Φ x ∩ A).Nonempty} :=
  rfl

/-- Membership characterization for `SetValuedMap.preimage`. -/
@[simp, grind =]
lemma mem_preimage_iff {Φ : X → Set Y} {A : Set Y} {x : X} :
    x ∈ preimage Φ A ↔ (Φ x ∩ A).Nonempty :=
  Iff.rfl

/-- The set-valued preimage of the whole space $Y$ equals the effective domain
$\mathrm{dom}(\Phi)$. -/
@[simp, grind =]
lemma preimage_univ (Φ : X → Set Y) :
    preimage Φ Set.univ = dom Φ := by
  ext x
  simp

/-- The set-valued preimage of the empty set is empty. -/
@[simp, grind =]
lemma preimage_empty (Φ : X → Set Y) :
    preimage Φ ∅ = ∅ := by
  ext x
  simp

/-- Set-valued preimages are monotone: if $A \subseteq B \subseteq Y$, then
$\Phi^{-1}(A) \subseteq \Phi^{-1}(B)$. -/
lemma preimage_mono {Φ : X → Set Y} {A B : Set Y} (hAB : A ⊆ B) :
    preimage Φ A ⊆ preimage Φ B :=
  fun _ hx ↦ hx.mono (Set.inter_subset_inter_right _ hAB)

/-- Set-valued preimages commute with arbitrary unions:
$\Phi^{-1}(\bigcup_i A_i) = \bigcup_i \Phi^{-1}(A_i)$. -/
lemma preimage_iUnion {ι : Sort*} (Φ : X → Set Y) (A : ι → Set Y) :
    preimage Φ (⋃ i, A i) = ⋃ i, preimage Φ (A i) := by
  ext x
  simp only [mem_preimage_iff, Set.inter_iUnion, Set.nonempty_iUnion, Set.mem_iUnion]

/-- The set-valued preimage of $A$ under the singleton correspondence $x \mapsto \{f(x)\}$ equals
the ordinary preimage $f^{-1}(A)$. -/
@[simp]
lemma preimage_singleton (f : X → Y) (A : Set Y) :
    preimage (fun x ↦ {f x}) A = f ⁻¹' A := by
  ext x
  simp

/-- Let $X$ and $Y$ be types and let $\Phi : X \to \mathcal{P}(Y)$ be a set-valued map. The graph
$\mathrm{graph}(\Phi)$ is the subset $\{(x, y) \in X \times Y \mid y \in \Phi(x)\}$. -/
def graph (Φ : X → Set Y) : Set (X × Y) :=
  {p : X × Y | p.2 ∈ Φ p.1}

/-- Definitional unfolding of `SetValuedMap.graph`. -/
lemma graph_def (Φ : X → Set Y) :
    graph Φ = {p : X × Y | p.2 ∈ Φ p.1} :=
  rfl

/-- Membership characterization for `SetValuedMap.graph`. -/
@[simp, grind =]
lemma mem_graph_iff {Φ : X → Set Y} {p : X × Y} :
    p ∈ graph Φ ↔ p.2 ∈ Φ p.1 :=
  Iff.rfl

/-- The effective domain $\mathrm{dom}(\Phi)$ of $\Phi : X \to \mathcal{P}(Y)$ equals the first
coordinate projection of $\mathrm{graph}(\Phi)$. -/
lemma dom_eq_fst_image_graph (Φ : X → Set Y) :
    dom Φ = Prod.fst '' graph Φ := by
  ext x
  simp [Set.Nonempty]

/-- For any set-valued map $\Phi : X \to \mathcal{P}(Y)$ and subset $A \subseteq Y$, the lower
inverse $\Phi^{-1}(A)$ equals $\mathrm{proj}_X(\mathrm{graph}(\Phi) \cap (X \times A))$. -/
lemma preimage_eq_fst_image_graph_inter (Φ : X → Set Y) (A : Set Y) :
    preimage Φ A = Prod.fst '' (graph Φ ∩ (Set.univ ×ˢ A)) := by
  ext x
  simp [Set.Nonempty]

end SetValuedMap

namespace MeasureTheory

variable {X Y : Type*}

/-- Let $X$ and $Y$ be measurable spaces. A set-valued map $\Phi : X \to \mathcal{P}(Y)$ is
strongly (or Borel) measurable if $\Phi^{-1}(A)$ is measurable in $X$ for every measurable set
$A \subseteq Y$. -/
def IsMeasurableSetValuedMap [MeasurableSpace X] [MeasurableSpace Y] (Φ : X → Set Y) : Prop :=
  ∀ A : Set Y, MeasurableSet A → MeasurableSet (SetValuedMap.preimage Φ A)

/-- Equivalence characterization of `MeasureTheory.IsMeasurableSetValuedMap`. -/
@[simp, grind =]
lemma isMeasurableSetValuedMap_iff [MeasurableSpace X] [MeasurableSpace Y] {Φ : X → Set Y} :
    IsMeasurableSetValuedMap Φ ↔
      ∀ A : Set Y, MeasurableSet A → MeasurableSet (SetValuedMap.preimage Φ A) :=
  Iff.rfl

/-- Let $X$ be a measurable space and let $Y$ be a topological space. A set-valued map
$\Phi : X \to \mathcal{P}(Y)$ is Effros measurable (weakly measurable) if $\Phi^{-1}(U)$ is
measurable in $X$ for every open set $U \subseteq Y$. -/
def IsEffrosMeasurable [MeasurableSpace X] [TopologicalSpace Y] (Φ : X → Set Y) : Prop :=
  ∀ U : Set Y, IsOpen U → MeasurableSet (SetValuedMap.preimage Φ U)

/-- Equivalence characterization of `MeasureTheory.IsEffrosMeasurable`. -/
@[simp, grind =]
lemma isEffrosMeasurable_iff [MeasurableSpace X] [TopologicalSpace Y] {Φ : X → Set Y} :
    IsEffrosMeasurable Φ ↔
      ∀ U : Set Y, IsOpen U → MeasurableSet (SetValuedMap.preimage Φ U) :=
  Iff.rfl

/-- When $Y$ has measurable open sets, every strongly measurable set-valued map
$\Phi : X \to \mathcal{P}(Y)$ is Effros measurable. -/
lemma IsMeasurableSetValuedMap.isEffrosMeasurable [MeasurableSpace X] [TopologicalSpace Y]
    [MeasurableSpace Y] [OpensMeasurableSpace Y] {Φ : X → Set Y}
    (hΦ : IsMeasurableSetValuedMap Φ) : IsEffrosMeasurable Φ :=
  fun U hU ↦ hΦ U hU.measurableSet

/-- For any measurable spaces $X, Y$ and subset $S \subseteq Y$, the constant set-valued map
$x \mapsto S$ is strongly measurable. -/
lemma isMeasurableSetValuedMap_const [MeasurableSpace X] [MeasurableSpace Y] (S : Set Y) :
    IsMeasurableSetValuedMap (fun _ : X ↦ S) := by
  intro A _
  by_cases h : (S ∩ A).Nonempty
  · convert MeasurableSet.univ
    exact Set.eq_univ_of_forall fun _ ↦ h
  · convert MeasurableSet.empty
    ext x
    simp [h]

/-- For any measurable space $X$, topological space $Y$, and subset $S \subseteq Y$, the constant
set-valued map $x \mapsto S$ is Effros measurable. -/
lemma isEffrosMeasurable_const [MeasurableSpace X] [TopologicalSpace Y] (S : Set Y) :
    IsEffrosMeasurable (fun _ : X ↦ S) := by
  intro U _
  by_cases h : (S ∩ U).Nonempty
  · convert MeasurableSet.univ
    exact Set.eq_univ_of_forall fun _ ↦ h
  · convert MeasurableSet.empty
    ext x
    simp [h]

/-- For any measurable map $f : X \to Y$, the singleton correspondence $x \mapsto \{f(x)\}$ is
strongly measurable. -/
lemma isMeasurableSetValuedMap_singleton [MeasurableSpace X] [MeasurableSpace Y]
    {f : X → Y} (hf : Measurable f) :
    IsMeasurableSetValuedMap (fun x ↦ {f x}) := by
  intro A hA
  rw [SetValuedMap.preimage_singleton]
  exact hf hA

/-- For any measurable map $f : X \to Y$ into a topological space whose open sets are measurable,
the singleton correspondence $x \mapsto \{f(x)\}$ is Effros measurable. -/
lemma isEffrosMeasurable_singleton [MeasurableSpace X] [TopologicalSpace Y] [MeasurableSpace Y]
    [OpensMeasurableSpace Y] {f : X → Y} (hf : Measurable f) :
    IsEffrosMeasurable (fun x ↦ {f x}) :=
  (isMeasurableSetValuedMap_singleton hf).isEffrosMeasurable

/-- On $\mathbb{R}$ equipped with its Borel $\sigma$-field, the non-constant singleton
correspondence $x \mapsto \{\lvert x \rvert\}$ is strongly measurable. -/
lemma isMeasurableSetValuedMap_singleton_abs :
    IsMeasurableSetValuedMap (fun x : ℝ ↦ {|x|}) :=
  isMeasurableSetValuedMap_singleton continuous_abs.measurable

/-- On $\mathbb{R}$ equipped with its Euclidean topology and Borel $\sigma$-field, the non-constant
singleton correspondence $x \mapsto \{\lvert x \rvert\}$ is Effros measurable. -/
lemma isEffrosMeasurable_singleton_abs :
    IsEffrosMeasurable (fun x : ℝ ↦ {|x|}) :=
  isEffrosMeasurable_singleton continuous_abs.measurable

/-- When the domain $\mathbb{R}$ carries the pullback $\sigma$-field of Borel sets under
$x \mapsto x^2$ and the codomain $\mathbb{R}$ carries its Euclidean topology, the singleton
correspondence $x \mapsto \{x\}$ is not Effros measurable. -/
lemma not_isEffrosMeasurable_singleton_comap_sq :
    ¬ @IsEffrosMeasurable ℝ ℝ
      (MeasurableSpace.comap (fun x : ℝ ↦ x ^ 2) inferInstance) inferInstance (fun x ↦ {x}) := by
  intro h
  have h_meas := h (Set.Iio (0 : ℝ)) isOpen_Iio
  rw [SetValuedMap.preimage_singleton] at h_meas
  rcases h_meas with ⟨t, _, ht⟩
  have h_neg : (-1 : ℝ) ∈ (fun x : ℝ ↦ x ^ 2) ⁻¹' t := by
    rw [ht]
    exact neg_one_lt_zero
  have h_pos : (1 : ℝ) ∈ (fun x : ℝ ↦ x ^ 2) ⁻¹' t := by
    simpa using h_neg
  rw [ht] at h_pos
  exact not_lt.mpr zero_le_one h_pos

/-- When the domain $\mathbb{R}$ carries the pullback $\sigma$-field of Borel sets under
$x \mapsto x^2$ and the codomain $\mathbb{R}$ carries its Borel $\sigma$-field, the singleton
correspondence $x \mapsto \{x\}$ is not strongly measurable. -/
lemma not_isMeasurableSetValuedMap_singleton_comap_sq :
    ¬ @IsMeasurableSetValuedMap ℝ ℝ
      (MeasurableSpace.comap (fun x : ℝ ↦ x ^ 2) inferInstance) inferInstance (fun x ↦ {x}) :=
  fun h ↦ not_isEffrosMeasurable_singleton_comap_sq
    (@IsMeasurableSetValuedMap.isEffrosMeasurable ℝ ℝ
      (MeasurableSpace.comap (fun x : ℝ ↦ x ^ 2) inferInstance) _ _ _ _ h)

/-- Let $X$ and $Y$ be measurable spaces, let $\mu$ be a measure on $X$, and let
$\Phi : X \to \mathcal{P}(Y)$ be a set-valued map. A map $\varphi : X \to Y$ is a $\mu$-measurable
selection of $\Phi$ if $\varphi$ is measurable and $\varphi(x) \in \Phi(x)$ for $\mu$-almost every
$x \in X$. -/
def IsMeasurableSelection [MeasurableSpace X] [MeasurableSpace Y]
    (Φ : X → Set Y) (μ : Measure X) (φ : X → Y) : Prop :=
  Measurable φ ∧ ∀ᵐ x ∂μ, φ x ∈ Φ x

/-- Equivalence characterization of `MeasureTheory.IsMeasurableSelection`. -/
@[simp, grind =]
lemma isMeasurableSelection_iff [MeasurableSpace X] [MeasurableSpace Y]
    {Φ : X → Set Y} {μ : Measure X} {φ : X → Y} :
    IsMeasurableSelection Φ μ φ ↔ Measurable φ ∧ ∀ᵐ x ∂μ, φ x ∈ Φ x :=
  Iff.rfl

/-- Let $X$ and $Y$ be measurable spaces and let $\Phi : X \to \mathcal{P}(Y)$ be a set-valued
map. A map $\varphi : X \to Y$ is an everywhere measurable selection of $\Phi$ if $\varphi$ is
measurable and $\varphi(x) \in \Phi(x)$ for all $x \in X$. -/
def IsEverywhereMeasurableSelection [MeasurableSpace X] [MeasurableSpace Y]
    (Φ : X → Set Y) (φ : X → Y) : Prop :=
  Measurable φ ∧ ∀ x, φ x ∈ Φ x

/-- Equivalence characterization of `MeasureTheory.IsEverywhereMeasurableSelection`. -/
@[simp, grind =]
lemma isEverywhereMeasurableSelection_iff [MeasurableSpace X] [MeasurableSpace Y]
    {Φ : X → Set Y} {φ : X → Y} :
    IsEverywhereMeasurableSelection Φ φ ↔ Measurable φ ∧ ∀ x, φ x ∈ Φ x :=
  Iff.rfl

/-- Every everywhere measurable selection of $\Phi$ is a $\mu$-measurable selection of $\Phi$ for
every measure $\mu$ on $X$. -/
lemma IsEverywhereMeasurableSelection.isMeasurableSelection [MeasurableSpace X] [MeasurableSpace Y]
    {Φ : X → Set Y} {φ : X → Y} (h : IsEverywhereMeasurableSelection Φ φ) (μ : Measure X) :
    IsMeasurableSelection Φ μ φ :=
  ⟨h.1, Filter.Eventually.of_forall h.2⟩

/-- On $\mathbb{R}$ equipped with its Borel $\sigma$-field, $x \mapsto \lvert x \rvert$ is an
everywhere measurable selection of $x \mapsto [0, \lvert x \rvert + 1]$. -/
lemma isEverywhereMeasurableSelection_abs_Icc :
    IsEverywhereMeasurableSelection
      (fun x : ℝ ↦ Set.Icc (0 : ℝ) (|x| + 1)) (fun x : ℝ ↦ |x|) :=
  ⟨continuous_abs.measurable, fun x ↦ ⟨abs_nonneg x, le_add_of_nonneg_right zero_le_one⟩⟩

/-- On $\mathbb{R}$ equipped with its Borel $\sigma$-field, $x \mapsto \lvert x \rvert$ is a
$\mu$-measurable selection of $x \mapsto [0, \lvert x \rvert + 1]$ for every measure $\mu$ on
$\mathbb{R}$. -/
lemma isMeasurableSelection_abs_Icc (μ : Measure ℝ) :
    IsMeasurableSelection
      (fun x : ℝ ↦ Set.Icc (0 : ℝ) (|x| + 1)) μ (fun x : ℝ ↦ |x|) :=
  isEverywhereMeasurableSelection_abs_Icc.isMeasurableSelection μ

/-- On $\mathbb{R}$ equipped with its Borel $\sigma$-field, the constant map $x \mapsto -1$ is not
an everywhere measurable selection of $x \mapsto [0, \infty)$. -/
lemma not_isEverywhereMeasurableSelection_neg_one_Ici :
    ¬ IsEverywhereMeasurableSelection (fun _ : ℝ ↦ Set.Ici (0 : ℝ)) (fun _ : ℝ ↦ (-1 : ℝ)) := by
  intro ⟨_, h⟩
  have h0 : (0 : ℝ) ≤ -1 := h 0
  linarith

/-- On $\mathbb{R}$ equipped with its Borel $\sigma$-field and any nonzero measure $\mu$, the
constant map $x \mapsto -1$ is not a $\mu$-measurable selection of $x \mapsto [0, \infty)$. -/
lemma not_isMeasurableSelection_neg_one_Ici (μ : Measure ℝ) [NeZero μ] :
    ¬ IsMeasurableSelection (fun _ : ℝ ↦ Set.Ici (0 : ℝ)) μ (fun _ : ℝ ↦ (-1 : ℝ)) := by
  rintro ⟨_, h_ae⟩
  have h_bot : ∀ᵐ _ ∂μ, False := h_ae.mono fun _ h ↦ by linarith [Set.mem_Ici.mp h]
  have h0 : μ Set.univ = 0 := by simpa [ae_iff] using h_bot
  exact NeZero.ne μ (Measure.measure_univ_eq_zero.mp h0)

end MeasureTheory

section KuratowskiRyllNardzewski

namespace MeasureTheory

variable {X Y : Type*} [MeasurableSpace X] [TopologicalSpace Y] [PolishSpace Y]
  [MeasurableSpace Y] [BorelSpace Y]

/-- **Kuratowski–Ryll-Nardzewski measurable selection theorem**: let $X$ be a measurable space and
let $Y$ be a Polish space equipped with its Borel $\sigma$-field (including any complete separable
metric space). Every Effros-measurable set-valued map $\Phi : X \to \mathcal{P}(Y)$ with nonempty
closed values admits an everywhere measurable selection $\varphi : X \to Y$. -/
theorem exists_everywhereMeasurableSelection_of_isEffrosMeasurable
    {Φ : X → Set Y} (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) :
    ∃ φ : X → Y, IsEverywhereMeasurableSelection Φ φ :=
  TauCeti.exists_measurable_forall_mem h_closed h_ne h_meas

/-- Let $X$ be a measurable space and let $Y$ be a Polish space equipped with its Borel
$\sigma$-field. Every strongly measurable set-valued map $\Phi : X \to \mathcal{P}(Y)$ with
nonempty closed values admits an everywhere measurable selection $\varphi : X \to Y$. -/
theorem exists_everywhereMeasurableSelection
    {Φ : X → Set Y} (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsMeasurableSetValuedMap Φ) :
    ∃ φ : X → Y, IsEverywhereMeasurableSelection Φ φ :=
  exists_everywhereMeasurableSelection_of_isEffrosMeasurable h_ne h_closed h_meas.isEffrosMeasurable

/-- Let $X$ be a measurable space equipped with a measure $\mu$, and let $Y$ be a Polish space
equipped with its Borel $\sigma$-field. Every strongly measurable set-valued map
$\Phi : X \to \mathcal{P}(Y)$ with nonempty closed values admits a $\mu$-measurable selection
$\varphi : X \to Y$. -/
theorem exists_measurableSelection
    {Φ : X → Set Y} (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsMeasurableSetValuedMap Φ) (μ : Measure X) :
    ∃ φ : X → Y, IsMeasurableSelection Φ μ φ := by
  obtain ⟨φ, hφ⟩ := exists_everywhereMeasurableSelection h_ne h_closed h_meas
  exact ⟨φ, hφ.isMeasurableSelection μ⟩

/-- Given an Effros-measurable set-valued map $\Phi : X \to \mathcal{P}(Y)$ into a Polish Borel
space $Y$ with nonempty closed values, `MeasureTheory.measurableSelection` extracts an everywhere
measurable selection of $\Phi$. -/
noncomputable def measurableSelection {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) : X → Y :=
  (exists_everywhereMeasurableSelection_of_isEffrosMeasurable h_ne h_closed h_meas).choose

/-- Definitional unfolding of `MeasureTheory.measurableSelection`. -/
lemma measurableSelection_def {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) :
    measurableSelection h_ne h_closed h_meas =
      (exists_everywhereMeasurableSelection_of_isEffrosMeasurable h_ne h_closed h_meas).choose :=
  rfl

/-- The extracted map `MeasureTheory.measurableSelection` is an everywhere measurable selection of
$\Phi$. -/
lemma isEverywhereMeasurableSelection_measurableSelection {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) :
    IsEverywhereMeasurableSelection Φ (measurableSelection h_ne h_closed h_meas) :=
  (exists_everywhereMeasurableSelection_of_isEffrosMeasurable h_ne h_closed h_meas).choose_spec

/-- For every measure $\mu$ on $X$, `MeasureTheory.measurableSelection` is a $\mu$-measurable
selection of $\Phi$. -/
lemma isMeasurableSelection_measurableSelection {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) (μ : Measure X) :
    IsMeasurableSelection Φ μ (measurableSelection h_ne h_closed h_meas) :=
  (isEverywhereMeasurableSelection_measurableSelection h_ne h_closed h_meas).isMeasurableSelection μ

/-- The extracted selector `MeasureTheory.measurableSelection` is measurable. -/
lemma measurable_measurableSelection {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) :
    Measurable (measurableSelection h_ne h_closed h_meas) :=
  (isEverywhereMeasurableSelection_measurableSelection h_ne h_closed h_meas).1

/-- For every $x \in X$, `MeasureTheory.measurableSelection` belongs to $\Phi(x)$. -/
lemma measurableSelection_mem {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) (x : X) :
    measurableSelection h_ne h_closed h_meas x ∈ Φ x :=
  (isEverywhereMeasurableSelection_measurableSelection h_ne h_closed h_meas).2 x

end MeasureTheory

end KuratowskiRyllNardzewski

section CastaingRepresentation

open Metric Set TopologicalSpace

namespace MeasureTheory

section CastaingAux

variable {X Y : Type*} [TopologicalSpace Y]

private noncomputable def castaingAuxMap (Φ : X → Set Y) (B : Set Y) (x : X) : Set Y := by
  classical
  exact if (Φ x ∩ B).Nonempty then closure (Φ x ∩ B) else Φ x

private lemma castaingAuxMap_of_nonempty {Φ : X → Set Y} {B : Set Y} {x : X}
    (h : (Φ x ∩ B).Nonempty) :
    castaingAuxMap Φ B x = closure (Φ x ∩ B) := by
  dsimp only [castaingAuxMap]
  split_ifs
  rfl

private lemma castaingAuxMap_of_not_nonempty {Φ : X → Set Y} {B : Set Y} {x : X}
    (h : ¬ (Φ x ∩ B).Nonempty) :
    castaingAuxMap Φ B x = Φ x := by
  dsimp only [castaingAuxMap]
  split_ifs
  rfl

private lemma castaingAuxMap_nonempty {Φ : X → Set Y} (h_ne : ∀ x, (Φ x).Nonempty)
    (B : Set Y) (x : X) : (castaingAuxMap Φ B x).Nonempty := by
  by_cases h : (Φ x ∩ B).Nonempty
  · rw [castaingAuxMap_of_nonempty h]
    exact h.closure
  · rw [castaingAuxMap_of_not_nonempty h]
    exact h_ne x

private lemma isClosed_castaingAuxMap {Φ : X → Set Y} (h_closed : ∀ x, IsClosed (Φ x))
    (B : Set Y) (x : X) : IsClosed (castaingAuxMap Φ B x) := by
  by_cases h : (Φ x ∩ B).Nonempty
  · rw [castaingAuxMap_of_nonempty h]
    exact isClosed_closure
  · rw [castaingAuxMap_of_not_nonempty h]
    exact h_closed x

private lemma castaingAuxMap_subset {Φ : X → Set Y} (h_closed : ∀ x, IsClosed (Φ x))
    (B : Set Y) (x : X) : castaingAuxMap Φ B x ⊆ Φ x := by
  by_cases h : (Φ x ∩ B).Nonempty
  · rw [castaingAuxMap_of_nonempty h]
    exact (h_closed x).closure_subset_iff.mpr inter_subset_left
  · rw [castaingAuxMap_of_not_nonempty h]

private lemma isEffrosMeasurable_castaingAuxMap [MeasurableSpace X] {Φ : X → Set Y}
    (h_meas : IsEffrosMeasurable Φ) {B : Set Y} (hB : IsOpen B) :
    IsEffrosMeasurable (castaingAuxMap Φ B) := by
  intro U hU
  have h_eq : SetValuedMap.preimage (castaingAuxMap Φ B) U =
      (SetValuedMap.preimage Φ B ∩ SetValuedMap.preimage Φ (B ∩ U)) ∪
        ((SetValuedMap.preimage Φ B)ᶜ ∩ SetValuedMap.preimage Φ U) := by
    ext x
    simp only [SetValuedMap.mem_preimage_iff, mem_union, mem_inter_iff, mem_compl_iff]
    by_cases h : (Φ x ∩ B).Nonempty
    · rw [castaingAuxMap_of_nonempty h, closure_inter_open_nonempty_iff hU, inter_assoc]
      exact ⟨fun hBU ↦ Or.inl ⟨h, hBU⟩, fun h_or ↦ h_or.elim And.right fun hc ↦ absurd h hc.1⟩
    · rw [castaingAuxMap_of_not_nonempty h]
      exact ⟨fun hU' ↦ Or.inr ⟨h, hU'⟩, fun h_or ↦ h_or.elim (fun hc ↦ absurd hc.1 h) And.right⟩
  rw [h_eq]
  exact ((h_meas B hB).inter (h_meas (B ∩ U) (hB.inter hU))).union
    ((h_meas B hB).compl.inter (h_meas U hU))

end CastaingAux

variable {X Y : Type*} [MeasurableSpace X] [TopologicalSpace Y] [PolishSpace Y]
  [MeasurableSpace Y] [BorelSpace Y]

/-- Let $X$ be a measurable space and let $Y$ be a Polish space equipped with its Borel
$\sigma$-field. Every Effros-measurable set-valued map $\Phi : X \to \mathcal{P}(Y)$ with nonempty
closed values admits a sequence of measurable selections $\sigma_k : X \to Y$ such that
$\Phi(x) = \overline{\{\sigma_k(x) \mid k \in \mathbb{N}\}}$ for every $x \in X$. -/
theorem exists_castaing_seq {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) :
    ∃ σ : ℕ → X → Y, (∀ k, Measurable (σ k)) ∧ (∀ k x, σ k x ∈ Φ x) ∧
      ∀ x, Φ x = closure (Set.range (fun k ↦ σ k x)) := by
  let := upgradeIsCompletelyMetrizable Y
  rcases isEmpty_or_nonempty X with _ | ⟨⟨x₀⟩⟩
  · exact ⟨fun _ ↦ isEmptyElim, fun _ ↦ measurable_of_empty _, fun _ x ↦ isEmptyElim x,
      fun x ↦ isEmptyElim x⟩
  · have : Nonempty Y := (h_ne x₀).nonempty
    obtain ⟨y, hy⟩ := exists_dense_seq Y
    let B : ℕ → Set Y := fun k ↦ ball (y k.unpair.1) ((1 / 2 : ℝ) ^ k.unpair.2)
    let σ : ℕ → X → Y := fun k ↦ measurableSelection (castaingAuxMap_nonempty h_ne (B k))
      (isClosed_castaingAuxMap h_closed (B k))
      (isEffrosMeasurable_castaingAuxMap h_meas isOpen_ball)
    refine ⟨σ, fun k ↦ measurable_measurableSelection _ _ _, fun k x ↦ ?_, fun x ↦ ?_⟩
    · exact castaingAuxMap_subset h_closed (B k) x (measurableSelection_mem _ _ _ x)
    · refine Subset.antisymm (fun z hz ↦ Metric.mem_closure_iff.mpr fun ε hε ↦ ?_)
        ((h_closed x).closure_subset_iff.mpr (range_subset_iff.mpr fun k ↦
          castaingAuxMap_subset h_closed (B k) x (measurableSelection_mem _ _ _ x)))
      obtain ⟨j, hj⟩ := exists_pow_lt_of_lt_one (half_pos hε) one_half_lt_one
      have h_pos : (0 : ℝ) < (1 / 2 : ℝ) ^ j := by positivity
      obtain ⟨m, hm⟩ := Metric.mem_closure_range_iff.mp (hy z) ((1 / 2 : ℝ) ^ j) h_pos
      let k := Nat.pair m j
      have hBk : B k = ball (y m) ((1 / 2 : ℝ) ^ j) := by simp [B, k]
      have hne_k : (Φ x ∩ B k).Nonempty :=
        ⟨z, hz, by simpa [hBk, mem_ball, dist_comm] using hm⟩
      have hmem_k : σ k x ∈ closure (Φ x ∩ B k) := by
        have h := measurableSelection_mem (castaingAuxMap_nonempty h_ne (B k))
          (isClosed_castaingAuxMap h_closed (B k))
          (isEffrosMeasurable_castaingAuxMap h_meas isOpen_ball) x
        rwa [castaingAuxMap_of_nonempty hne_k] at h
      have h_ball : σ k x ∈ closedBall (y m) ((1 / 2 : ℝ) ^ j) := by
        rw [hBk] at hmem_k
        exact closure_ball_subset_closedBall (closure_mono inter_subset_right hmem_k)
      refine ⟨σ k x, mem_range_self k, ?_⟩
      have h_tri : dist z (σ k x) ≤ dist z (y m) + dist (y m) (σ k x) := dist_triangle _ _ _
      have h_ym : dist (y m) (σ k x) ≤ (1 / 2 : ℝ) ^ j := by
        simpa [mem_closedBall, dist_comm] using h_ball
      linarith

/-- Given an Effros-measurable set-valued map $\Phi : X \to \mathcal{P}(Y)$ into a Polish Borel
space $Y$ with nonempty closed values, `MeasureTheory.castaingSeq` extracts a Castaing
representation sequence $\sigma : \mathbb{N} \to X \to Y$ of measurable selections of $\Phi$. -/
noncomputable def castaingSeq {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) : ℕ → X → Y :=
  (exists_castaing_seq h_ne h_closed h_meas).choose

/-- Definitional unfolding of `MeasureTheory.castaingSeq`. -/
lemma castaingSeq_def {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) :
    castaingSeq h_ne h_closed h_meas = (exists_castaing_seq h_ne h_closed h_meas).choose :=
  rfl

/-- Each map in `MeasureTheory.castaingSeq` is measurable. -/
lemma measurable_castaingSeq {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) (k : ℕ) :
    Measurable (castaingSeq h_ne h_closed h_meas k) :=
  (exists_castaing_seq h_ne h_closed h_meas).choose_spec.1 k

/-- Every map in `MeasureTheory.castaingSeq` takes values in $\Phi(x)$ at every $x \in X$. -/
lemma castaingSeq_mem {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) (k : ℕ) (x : X) :
    castaingSeq h_ne h_closed h_meas k x ∈ Φ x :=
  (exists_castaing_seq h_ne h_closed h_meas).choose_spec.2.1 k x

/-- Each map in `MeasureTheory.castaingSeq` is an everywhere measurable selection of $\Phi$. -/
lemma isEverywhereMeasurableSelection_castaingSeq {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) (k : ℕ) :
    IsEverywhereMeasurableSelection Φ (castaingSeq h_ne h_closed h_meas k) :=
  ⟨measurable_castaingSeq h_ne h_closed h_meas k, castaingSeq_mem h_ne h_closed h_meas k⟩

/-- For every $x \in X$, the closure of the range of $k \mapsto \sigma_k(x)$ given by
`MeasureTheory.castaingSeq` equals $\Phi(x)$. -/
lemma closure_range_castaingSeq_eq {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x))
    (h_meas : IsEffrosMeasurable Φ) (x : X) :
    closure (Set.range (fun k ↦ castaingSeq h_ne h_closed h_meas k x)) = Φ x :=
  ((exists_castaing_seq h_ne h_closed h_meas).choose_spec.2.2 x).symm

/-- **Castaing representation theorem**: let $X$ be a measurable space, let $Y$ be a Polish space
equipped with its Borel $\sigma$-field (including any complete separable metric space), and let
$\Phi : X \to \mathcal{P}(Y)$ be a set-valued map with nonempty closed values. Then $\Phi$ is Effros
measurable if and only if there exists a sequence of measurable selections $\sigma_k : X \to Y$ of
$\Phi$ with $\Phi(x) = \overline{\{\sigma_k(x) \mid k \in \mathbb{N}\}}$ for all $x \in X$. -/
theorem isEffrosMeasurable_iff_exists_castaing_seq {Φ : X → Set Y}
    (h_ne : ∀ x, (Φ x).Nonempty) (h_closed : ∀ x, IsClosed (Φ x)) :
    IsEffrosMeasurable Φ ↔
      ∃ σ : ℕ → X → Y, (∀ k, Measurable (σ k)) ∧ (∀ k x, σ k x ∈ Φ x) ∧
        ∀ x, Φ x = closure (Set.range (fun k ↦ σ k x)) := by
  refine ⟨exists_castaing_seq h_ne h_closed, ?_⟩
  rintro ⟨σ, hσ_meas, _, hσ_dense⟩ U hU
  have h_eq : SetValuedMap.preimage Φ U = ⋃ k : ℕ, (σ k) ⁻¹' U := by
    ext x
    simp only [SetValuedMap.mem_preimage_iff, mem_iUnion, mem_preimage]
    rw [hσ_dense x, closure_inter_open_nonempty_iff hU]
    exact ⟨fun ⟨_, ⟨k, rfl⟩, hkU⟩ ↦ ⟨k, hkU⟩, fun ⟨k, hkU⟩ ↦ ⟨σ k x, ⟨k, rfl⟩, hkU⟩⟩
  rw [h_eq]
  exact MeasurableSet.iUnion fun k ↦ hσ_meas k hU.measurableSet

end MeasureTheory

end CastaingRepresentation
