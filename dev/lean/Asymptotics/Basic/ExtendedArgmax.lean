module

public import Asymptotics.ExpFamily.DataTransform
public import Mathlib.Topology.Compactness.SigmaCompact
public import PaperLib.MeasureTheory.Constructions.UscMaximumSelection
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-!
# Measurable selection for extended likelihoods

The criterion may vary discontinuously at a moving support. The
upper semicontinuity assumption is joint in data and parameter on
the feasible graph. No uniqueness or interior assumption is needed.

## Deviations

A compact selector is defined even on samples of zero likelihood
everywhere. Feasibility and confinement of global fits are separate
claims. No measurable choice on an arbitrary noncompact set is assumed.
-/

public section

open Set MeasureTheory Filter Topology

namespace Asymptotics

section Selection

variable {D A : Type*} [TopologicalSpace D] [MeasurableSpace D] [OpensMeasurableSpace D]
  [TopologicalSpace A] [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

/-- A measurable maximizer, including membership in the feasible set. -/
theorem exists_measurable_extended_argmax {K : Set A} (hc : IsCompact K)
    (hne : K.Nonempty) {F : D → A → EReal}
    (hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ K)) :
    ∃ a : D → A, Measurable a ∧ ∀ x, a x ∈ K ∧ IsMaxOn (F x) K (a x) := by
  obtain ⟨a, ha, hmax, _⟩ :=
    exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
      (Γ := fun _ : D ↦ K) (F := F) (fun _ ↦ hne) (fun _ ↦ hc)
      UpperHemicontinuous.const (hu.mono fun z hz ↦ ⟨mem_univ _, hz⟩)
  exact ⟨a, ha, hmax⟩

/-- Select a global maximizer whenever one exists, using only the
criterion and a sigma-compact parameter set. Among a countable compact
cover take the first piece whose optimum dominates all the others.
If the supremum is unattained the rule falls back to the first piece. -/
theorem exists_measurable_argmax_when_attained {S : Set A} (hs : IsSigmaCompact S)
    (hne : S.Nonempty) {F : D → A → EReal}
    (hu : ∀ K ⊆ S, IsCompact K → K.Nonempty →
      UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ K)) :
    ∃ a : D → A, Measurable a ∧ ∀ x, a x ∈ S ∧
      ((∃ q ∈ S, IsMaxOn (F x) S q) → IsMaxOn (F x) S (a x)) := by
  classical
  obtain ⟨c,hc⟩ := hne
  obtain ⟨B,hB,hU⟩ := hs
  let K (n : ℕ) := insert c (B n)
  have hk (n) : IsCompact (K n) := (hB n).insert c
  have hn (n) : (K n).Nonempty := ⟨c,mem_insert _ _⟩
  have hks (n) : K n ⊆ S :=
    insert_subset hc ((subset_iUnion B n).trans_eq hU)
  have hcover (q) (hq : q ∈ S) : ∃ n, q ∈ K n := by
    rw [← hU,mem_iUnion] at hq
    obtain ⟨n,hq⟩ := hq
    exact ⟨n,mem_insert_of_mem _ hq⟩
  have hex (n) : ∃ a : D → A, Measurable a ∧
      (∀ x, a x ∈ K n ∧ IsMaxOn (F x) (K n) (a x)) ∧
      Measurable (fun x ↦ F x (a x)) := by
    have h := (hu _ (hks n) (hk n) (hn n)).mono
      (show SetValuedMap.graph (fun _ : D ↦ K n) ⊆ univ ×ˢ K n from
        fun _ hz ↦ ⟨trivial,hz⟩)
    obtain ⟨a,ha,hm,_,he⟩ :=
      exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
        (Γ:=fun _ : D ↦ K n) (F:=F) (fun _ ↦ hn n) (fun _ ↦ hk n)
        UpperHemicontinuous.const h
    refine ⟨a,ha,hm,?_⟩
    simp_rw [he]
    exact (upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn
      (Γ:=fun _ : D ↦ K n) (F:=F) (fun _ ↦ hk n) UpperHemicontinuous.const h).measurable
  choose a ha hm hv using hex
  let win (n : ℕ) (x : D) := ∀ m, F x (a m x) ≤ F x (a n x)
  have hw (n) : MeasurableSet {x | win n x} := by
    unfold win
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun m ↦ measurableSet_le (hv m) (hv n)
  let ok (n : ℕ) (x : D) := win n x ∨ ¬ ∃ m, win m x
  have hok (n) : MeasurableSet {x | ok n x} := by
    change MeasurableSet ({x | win n x} ∪ {x | ∃ m, win m x}ᶜ)
    apply (hw n).union
    apply MeasurableSet.compl
    rw [ofPred_exists]
    exact MeasurableSet.iUnion hw
  have hfind (x) : ∃ n, ok n x := by
    by_cases h : ∃ m, win m x
    · exact h.imp fun _ ht ↦ Or.inl ht
    · exact ⟨0,Or.inr h⟩
  refine ⟨_,Measurable.find ha hok hfind,?_⟩
  intro x
  let n := Nat.find (hfind x)
  refine ⟨hks n (hm n x).1,?_⟩
  rintro ⟨q,hq,hmax⟩
  obtain ⟨j,hj⟩ := hcover q hq
  have hwj : win j x := fun m ↦ (hmax (hks m (hm m x).1)).trans ((hm j x).2 hj)
  have hwn : win n x := (Nat.find_spec (hfind x)).resolve_right (not_not.mpr ⟨j,hwj⟩)
  exact isMaxOn_iff.mpr fun _ hy ↦ (hmax hy).trans (((hm j x).2 hj).trans (hwn j))

/-- An optimizer on the compact part remains global if every exterior
trial loses to some trial inside. The witness need not be the same for
different exterior trials. -/
theorem isMaxOn_iff_of_exterior {Θ R : Type*} [Preorder R] {K S : Set Θ}
    {f : Θ → R} (hKS : K ⊆ S) (he : ∀ x ∈ S \ K, ∃ y ∈ K, f x < f y) (a : Θ) :
    (a ∈ S ∧ IsMaxOn f S a) ↔ (a ∈ K ∧ IsMaxOn f K a) := by
  constructor
  · rintro ⟨ha, hm⟩
    refine ⟨?_, isMaxOn_iff.mpr fun x hx ↦ hm (hKS hx)⟩
    by_contra h
    obtain ⟨y, hy, hlt⟩ := he a ⟨ha,h⟩
    exact hlt.not_ge (hm (hKS hy))
  · rintro ⟨ha, hm⟩
    refine ⟨hKS ha, isMaxOn_iff.mpr fun x hx ↦ ?_⟩
    by_cases h : x ∈ K
    · exact hm h
    obtain ⟨y, hy, hlt⟩ := he x ⟨hx,h⟩
    exact hlt.le.trans (hm hy)

/-- One ambient upper bound can be used for every held slice whose
supremum reaches the benchmark. The benchmark need not be attained. -/
theorem restrict_exterior {Θ : Type*} {K S B : Set Θ} {f : Θ → EReal}
    {b : EReal} (hS : S ⊆ B) (he : (⨆ y : (B \ K : Set Θ), f y) < b)
    (hb : b ≤ ⨆ y : S, f y) {e : EReal}
    (hgap : ∀ x ∈ B \ K, f x + e < b) :
    ∀ x ∈ S \ (K ∩ S), ∃ y ∈ K ∩ S, f x + e < f y := by
  intro x hx
  have h : f x + e < b := hgap x ⟨hS hx.1, fun hk ↦ hx.2 ⟨hk,hx.1⟩⟩
  by_contra! hbad
  have hsup : (⨆ y : S, f y) ≤ max (f x + e) (⨆ y : (B \ K : Set Θ), f y) := by
    apply iSup_le
    intro y
    by_cases hy : y.val ∈ K
    · exact le_max_of_le_left (hbad y.val ⟨hy,y.prop⟩)
    · exact le_max_of_le_right (le_iSup (fun t : (B \ K : Set Θ) ↦ f t) ⟨y,hS y.prop,hy⟩)
  exact (not_lt_of_ge (hb.trans hsup)) (max_lt h he)

end Selection

variable {A Ω X : Type*} [MeasurableSpace A] [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X}

/-- The extended log likelihood, with bottom for support violations. -/
@[expose] noncomputable def extendedTotal (s : IIDSample P ν) (L : X → A → EReal)
    (n : ℕ) (ω : Ω) (q : A) : EReal :=
  ∑ i ∈ Finset.range n, L (s.obs i ω) q

/-- Lift a data selector without assuming that the observations are
everywhere measurable. -/
theorem IIDSample.exists_extended_compact_fit (s : IIDSample P ν)
    {K : Set A} {L : X → A → EReal}
    (h : ∀ n, ∃ a : (Fin n → X) → A, Measurable a ∧ ∀ data, a data ∈ K ∧
      IsMaxOn (fun q ↦ ∑ i, L (data i) q) K (a data)) :
    ∃ m : EstimatorSequence Ω A, ∀ n, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ K ∧ IsMaxOn (extendedTotal s L n ω) K (m.estimate n ω) := by
  choose a ha hmax using h
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, ?_⟩
  intro n
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω
  have hl : extendedTotal s L n ω =
      fun q ↦ ∑ i : Fin n, L (obs i ω) q := by
    funext q
    simp only [extendedTotal, hω]
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ L (obs i ω) q) n).symm
  rw [hl]
  exact hmax n (fun i ↦ obs i ω)

/-- Pull a physical sample back along an injective observation map with
a measurable left inverse. The inverse may be arbitrary off the image.
The simultaneous identity lets one compare even uncountable families
of criteria on a common probability-one event. -/
theorem IIDSample.lift_map {Y : Type*} [MeasurableSpace Y] [MeasurableEq Y] {μ : Measure Y}
    {f : X → Y} {g : Y → X} (hf : Measurable f) (hg : Measurable g)
    (hl : Function.LeftInverse g f) (he : μ = ν.map f) (s : IIDSample P μ) :
    ∃ r : IIDSample P ν, ∀ᵐ ω ∂P, ∀ i, f (r.obs i ω) = s.obs i ω := by
  have hm : μ.map g = ν := by
    rw [he,Measure.map_map hg hf,show g ∘ f = id from funext hl,Measure.map_id]
  let r := s.mapObservations hg
  refine ⟨⟨r.obs,r.independent,fun i ↦ hm ▸ r.law i⟩,ae_all_iff.mpr fun i ↦ ?_⟩
  have ha : ∀ᵐ y ∂μ, f (g y) = y := by
    rw [he]
    apply (ae_map_iff hf.aemeasurable (measurableSet_eq_fun (hf.comp hg) measurable_id)).mpr
    exact ae_of_all _ fun x ↦ congrArg f (hl x)
  rw [← (s.law i).map_eq] at ha
  exact ae_of_ae_map (s.law i).aemeasurable ha

end Asymptotics

end
