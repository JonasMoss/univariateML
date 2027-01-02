module

public import Mathlib.MeasureTheory.Constructions.BorelSpace.Real
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.Topology.Semicontinuity.Basic
public import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.MeasureTheory.Order.UpperLower
import Mathlib.Tactic

set_option linter.style.header false

/-! # Visible sets of parameters

A set `F` is visible to a random function `ℓ : Ω → H → [-∞, ∞]` if a countable subset of `F` that
is not random has almost surely the same supremum of `ℓ` as `F`.

* `volume_eq_zero_of_strict_antichain`: a set in `ℝⁿ`, `n ≥ 1`, without two points that are strictly
  ordered in every coordinate has Lebesgue measure zero.
* `visible_of_lowerSemicontinuousOn`, `visible_of_continuousOn`: every set is visible to a
  continuous limit.
* `visible_of_walls`: **Lemma 2** of `dev/research/uniform-wilks/interest.md`. Every set is visible
  if the space is a countable union of strata, and on each stratum `ℓ` is a continuous random
  function minus a locally finite sum of jumps `κ j` at the walls `s j t > U j`, where
  each finite set of the `U j` has a joint density.
* `visible_of_finite_walls`: finitely many walls on the whole space.

## Deviations

All are generalizations of the written lemma.

* The strata are arbitrary sets. They are not assumed to be σ-compact, and `F` need not be closed.
  The written proof uses this to show that a set is Borel. Here the set is null whether it is
  Borel or not, because it lies in the frontier of an upper set.
* The drift `C` need only be lower semicontinuous on each stratum. The jumps `κ j` may be
  random, and zero.
* The space is any second countable topological space.
-/

public section

open Filter Set Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Uniform

/-- **The antichain lemma.** No measurability is needed. -/
theorem volume_eq_zero_of_strict_antichain {ι : Type*} [Fintype ι] [Nonempty ι]
    {A : Set (ι → ℝ)} (hA : ∀ x ∈ A, ∀ y ∈ A, ¬ ∀ i, x i < y i) : volume A = 0 := by
  refine measure_mono_null (fun x hx ↦ ?_) (upperClosure A).upper.null_frontier
  refine ⟨subset_closure (subset_upperClosure hx), fun hi ↦ ?_⟩
  have hc : Tendsto (fun ε : ℝ ↦ fun i ↦ x i - ε) (𝓝[>] 0) (𝓝 x) := by
    have : Continuous fun ε : ℝ ↦ fun i ↦ x i - ε := by fun_prop
    simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
  obtain ⟨ε, hε, hp⟩ := ((hc.eventually (mem_interior_iff_mem_nhds.mp hi)).and
    self_mem_nhdsWithin).exists
  obtain ⟨a, ha, hle⟩ := mem_upperClosure.mp hε
  exact hA a ha x hx fun i ↦ (hle i).trans_lt (sub_lt_self _ hp)

variable {Ω H : Type*} [MeasurableSpace Ω] {μ : Measure Ω}

/-- A set is visible to a random function if a countable subset, not random, has almost surely
the same supremum. -/
@[expose] def Visible (μ : Measure Ω) (ℓ : Ω → H → EReal) (F : Set H) : Prop :=
  ∃ F' ⊆ F, F'.Countable ∧ ∀ᵐ ω ∂μ, (⨆ t ∈ F', ℓ ω t) = ⨆ t ∈ F, ℓ ω t

/-- A countable set is visible. -/
theorem visible_of_countable {ℓ : Ω → H → EReal} {F : Set H} (hF : F.Countable) :
    Visible μ ℓ F := ⟨F, Subset.rfl, hF, .of_forall fun _ ↦ rfl⟩

private theorem biSup_eq_of_approx {f : H → EReal} {F F' : Set H} (hF : F' ⊆ F)
    (h : ∀ t ∈ F, ∀ c < f t, ∃ x ∈ F', c < f x) : (⨆ t ∈ F', f t) = ⨆ t ∈ F, f t := by
  refine (biSup_mono hF).antisymm (iSup₂_le fun t ht ↦ le_of_forall_lt fun c hc ↦ ?_)
  obtain ⟨x, hx, hcx⟩ := h t ht c hc
  exact hcx.trans_le (le_biSup f hx)

variable [TopologicalSpace H]

private theorem exists_mem_of_nhdsWithin {G F' A : Set H} {t : H} (hsub : F' ⊆ G)
    (hd : G ⊆ closure F') (ht : t ∈ G) (hA : A ∈ 𝓝[G] t) : ∃ x ∈ F', x ∈ A := by
  have := mem_closure_iff_nhdsWithin_neBot.mp (hd ht)
  obtain ⟨x, hx, hxF⟩ := ((nhdsWithin_mono t hsub hA : A ∈ 𝓝[F'] t) |> fun h ↦
    (eventually_mem_set.mpr h).and self_mem_nhdsWithin).exists
  exact ⟨x, hxF, hx⟩

section Walls

variable {J : Type*}

/-- A drift minus the jumps `κ j` at the walls `s j t > U j`. -/
@[expose] noncomputable def wallFn (C : H → EReal) (κ : J → ℝ≥0∞) (s : J → H → ℝ) (U : J → ℝ)
    (t : H) : EReal := by
  classical exact C t - ((∑' j, if U j < s j t then κ j else 0 : ℝ≥0∞) : EReal)

/-- The deterministic part of Lemma 2. Near `t` there are points of a dense subset with almost
the value at `t`, unless the wall positions are a minimal point of an image of a basic set. -/
private theorem exists_approx_wallFn {C : H → EReal} {κ : J → ℝ≥0∞} {s : J → H → ℝ} {U : J → ℝ}
    {G F' : Set H} {B : Set (Set H)} (hB : TopologicalSpace.IsTopologicalBasis B)
    (hsub : F' ⊆ G) (hd : G ⊆ closure F')
    (hC : LowerSemicontinuousOn C G) (hs : ∀ j, ContinuousOn (s j) G) {t : H} (ht : t ∈ G)
    (hfin : ∃ V ∈ 𝓝[G] t, {j | ¬ ∀ x ∈ V, (U j < s j x ↔ U j < s j t)}.Finite)
    (hgen : ∀ I : Finset J, I.Nonempty → ∀ b ∈ B, (∃ x ∈ G ∩ b, ∀ j ∈ I, s j x = U j) →
      ∃ x ∈ G ∩ b, ∀ j ∈ I, s j x < U j)
    {c : EReal} (hc : c < wallFn C κ s U t) : ∃ x ∈ F', c < wallFn C κ s U x := by
  classical
  obtain ⟨V, hV, hfin⟩ := hfin
  set S : ℝ≥0∞ := ∑' j, if U j < s j t then κ j else 0 with hS
  have hc' : c < C t - (S : EReal) := by simpa only [wallFn, hS] using hc
  have hSt : (S : EReal) ≠ ⊤ := by
    intro h
    rw [h, EReal.sub_top] at hc'
    exact not_lt_bot hc'
  have hSb : (S : EReal) ≠ ⊥ := EReal.coe_ennreal_ne_bot S
  have hlt {y : EReal} : c < y - S ↔ c + S < y :=
    EReal.lt_sub_iff_add_lt (.inl hSb) (.inl hSt)
  have hN : ∀ᶠ x in 𝓝[G] t, x ∈ V ∧ c + S < C x ∧
      ∀ j ∈ hfin.toFinset, s j t ≠ U j → (U j < s j x ↔ U j < s j t) := by
    refine (eventually_mem_set.mpr hV).and ((hC t ht _ (hlt.mp hc')).and ?_)
    rw [eventually_all_finset]
    intro j _
    rcases lt_trichotomy (s j t) (U j) with h | h | h
    · filter_upwards [(hs j t ht).eventually_lt_const h] with x hx _
      exact iff_of_false hx.not_gt h.not_gt
    · exact .of_forall fun _ hne ↦ absurd h hne
    · filter_upwards [(hs j t ht).eventually_const_lt h] with x hx _
      exact iff_of_true hx h
  obtain ⟨O, hO, htO, hON⟩ := mem_nhdsWithin.mp hN
  obtain ⟨b, hb, htb, hbO⟩ := hB.mem_nhds_iff.mp (hO.mem_nhds htO)
  let I := hfin.toFinset.filter fun j ↦ s j t = U j
  have hex : ∃ x ∈ G ∩ b, ∀ j ∈ I, s j x < U j := by
    rcases I.eq_empty_or_nonempty with hI | hI
    · exact ⟨t, ⟨ht, htb⟩, by simp [hI]⟩
    · exact hgen I hI b hb ⟨t, ⟨ht, htb⟩, fun j hj ↦ (Finset.mem_filter.mp hj).2⟩
  obtain ⟨y, ⟨hyG, hyb⟩, hy⟩ := hex
  have hA : ∀ᶠ x in 𝓝[G] y, x ∈ G ∧ x ∈ b ∧ ∀ j ∈ I, s j x < U j := by
    refine (eventually_mem_set.mpr self_mem_nhdsWithin).and (Eventually.and ?_ ?_)
    · exact mem_nhdsWithin_of_mem_nhds ((hB.isOpen hb).mem_nhds hyb)
    · rw [eventually_all_finset]
      exact fun j hj ↦ (hs j y hyG).eventually_lt_const (hy j hj)
  obtain ⟨x, hxF, hxG, hxb, hx⟩ := exists_mem_of_nhdsWithin hsub hd hyG hA
  refine ⟨x, hxF, ?_⟩
  obtain ⟨hxV, hxC, hxI⟩ := hON ⟨hbO hxb, hxG⟩
  have hiff (j : J) : U j < s j x ↔ U j < s j t := by
    by_cases hj : j ∈ hfin.toFinset
    · by_cases hjt : s j t = U j
      · exact iff_of_false (hx j (Finset.mem_filter.mpr ⟨hj, hjt⟩)).not_gt hjt.not_gt
      · exact hxI j hj hjt
    · simp only [Finite.mem_toFinset, mem_ofPred_eq, not_not] at hj
      exact hj x hxV
  simp only [wallFn, hiff]
  exact hlt.mpr hxC

/-- On the set `S` the random function `ℓ` is a lower semicontinuous drift minus jumps at walls
whose positions have joint densities. Near each point of `S` all but finitely many of the
indicators are constant. -/
structure HasWallsOn (μ : Measure Ω) (ℓ : Ω → H → EReal) (S : Set H) (C : Ω → H → EReal)
    (κ : Ω → J → ℝ≥0∞) (s : J → H → ℝ) (U : Ω → J → ℝ) : Prop where
  eq_wallFn : ∀ᵐ ω ∂μ, ∀ t ∈ S, ℓ ω t = wallFn (C ω) (κ ω) s (U ω) t
  drift : ∀ᵐ ω ∂μ, LowerSemicontinuousOn (C ω) S
  wall : ∀ j, ContinuousOn (s j) S
  locallyFinite : ∀ᵐ ω ∂μ, ∀ t ∈ S, ∃ V ∈ 𝓝[S] t,
    {j | ¬ ∀ x ∈ V, (U ω j < s j x ↔ U ω j < s j t)}.Finite
  aemeasurable : ∀ j, AEMeasurable (fun ω ↦ U ω j) μ
  density : ∀ I : Finset J, I.Nonempty → μ.map (fun ω (i : I) ↦ U ω i) ≪ volume

variable [SecondCountableTopology H] {ℓ : Ω → H → EReal}

private theorem HasWallsOn.visible_inter [Countable J] {S : Set H} {C : Ω → H → EReal}
    {κ : Ω → J → ℝ≥0∞} {s : J → H → ℝ} {U : Ω → J → ℝ} (h : HasWallsOn μ ℓ S C κ s U)
    (F : Set H) : Visible μ ℓ (F ∩ S) := by
  classical
  obtain ⟨F', hcount, hsub, hd⟩ := TopologicalSpace.exists_countable_dense_subset (F ∩ S)
  refine ⟨F', hsub, hcount, ?_⟩
  let B := TopologicalSpace.countableBasis H
  have hB := TopologicalSpace.isBasis_countableBasis H
  have hgen : ∀ᵐ ω ∂μ, ∀ I : Finset J, I.Nonempty → ∀ b ∈ B,
      (∃ x ∈ (F ∩ S) ∩ b, ∀ j ∈ I, s j x = U ω j) →
      ∃ x ∈ (F ∩ S) ∩ b, ∀ j ∈ I, s j x < U ω j := by
    rw [ae_all_iff]
    intro I
    by_cases hI : I.Nonempty
    swap
    · exact .of_forall fun _ h ↦ absurd h hI
    have := hI.to_subtype
    have hc : B.Countable := TopologicalSpace.countable_countableBasis H
    suffices ∀ᵐ ω ∂μ, ∀ b ∈ B, (∃ x ∈ (F ∩ S) ∩ b, ∀ j ∈ I, s j x = U ω j) →
        ∃ x ∈ (F ∩ S) ∩ b, ∀ j ∈ I, s j x < U ω j from this.mono fun _ h _ ↦ h
    rw [ae_ball_iff hc]
    intro b _
    let A : Set (I → ℝ) := {v | (∃ x ∈ (F ∩ S) ∩ b, ∀ j : I, s j x = v j) ∧
      ¬ ∃ x ∈ (F ∩ S) ∩ b, ∀ j : I, s j x < v j}
    have hA : volume A = 0 := by
      refine volume_eq_zero_of_strict_antichain ?_
      rintro v ⟨⟨x, hx, hxv⟩, -⟩ w ⟨-, hw⟩ hvw
      exact hw ⟨x, hx, fun j ↦ (hxv j).trans_lt (hvw j)⟩
    have hmap : AEMeasurable (fun ω (i : I) ↦ U ω i) μ := AEMeasurable.of_eval
      fun i ↦ h.aemeasurable i
    have hz := ae_of_ae_map hmap (compl_mem_ae_iff.mpr (h.density I hI hA))
    filter_upwards [hz] with ω hω hex
    by_contra hn
    refine hω ⟨?_, ?_⟩
    · obtain ⟨x, hx, hj⟩ := hex
      exact ⟨x, hx, fun j ↦ hj j j.2⟩
    · rintro ⟨x, hx, hj⟩
      exact hn ⟨x, hx, fun j hjI ↦ hj ⟨j, hjI⟩⟩
  filter_upwards [h.eq_wallFn, h.drift, h.locallyFinite, hgen] with ω heq hC hfin hgen
  refine biSup_eq_of_approx hsub fun t ht c hc ↦ ?_
  rw [heq t ht.2] at hc
  have hfin' : ∃ V ∈ 𝓝[F ∩ S] t, {j | ¬ ∀ x ∈ V, (U ω j < s j x ↔ U ω j < s j t)}.Finite := by
    obtain ⟨V, hV, hf⟩ := hfin t ht.2
    exact ⟨V, nhdsWithin_mono t inter_subset_right hV, hf⟩
  obtain ⟨x, hx, hcx⟩ := exists_approx_wallFn hB hsub hd (hC.mono inter_subset_right)
    (fun j ↦ (h.wall j).mono inter_subset_right) ht hfin' hgen hc
  exact ⟨x, hx, by rwa [heq x (hsub hx).2]⟩

omit [TopologicalSpace H] [SecondCountableTopology H] in
/-- Visibility of countably many pieces gives visibility of the union. -/
theorem visible_iUnion {K : Type*} [Countable K] {F : K → Set H}
    (h : ∀ k, Visible μ ℓ (F k)) : Visible μ ℓ (⋃ k, F k) := by
  choose F' hsub hcount hae using h
  refine ⟨⋃ k, F' k, iUnion_mono hsub, countable_iUnion hcount, ?_⟩
  filter_upwards [ae_all_iff.mpr hae] with ω hω
  simp only [iSup_iUnion, hω]

/-- **Lemma 2.** If the space is a countable union of strata, and on each of them `ℓ` has walls
with joint densities, then every set is visible to `ℓ`. -/
theorem visible_of_walls {K : Type*} [Countable K] {S : K → Set H} (hS : ⋃ k, S k = univ)
    {J : K → Type*} [∀ k, Countable (J k)] {C : K → Ω → H → EReal} {κ : ∀ k, Ω → J k → ℝ≥0∞}
    {s : ∀ k, J k → H → ℝ} {U : ∀ k, Ω → J k → ℝ}
    (h : ∀ k, HasWallsOn μ ℓ (S k) (C k) (κ k) (s k) (U k)) (F : Set H) : Visible μ ℓ F := by
  rw [← inter_univ F, ← hS, inter_iUnion]
  exact visible_iUnion fun k ↦ (h k).visible_inter F

/-- **Lemma 2 for finitely many walls** on the whole space. -/
theorem visible_of_finite_walls [Finite J] {C : Ω → H → EReal} {κ : J → ℝ≥0∞} {s : J → H → ℝ}
    {U : Ω → J → ℝ} (heq : ∀ᵐ ω ∂μ, ∀ t, ℓ ω t = wallFn (C ω) κ s (U ω) t)
    (hC : ∀ᵐ ω ∂μ, Continuous (C ω)) (hs : ∀ j, Continuous (s j))
    (hU : ∀ j, AEMeasurable (fun ω ↦ U ω j) μ)
    (hd : ∀ I : Finset J, I.Nonempty → μ.map (fun ω (i : I) ↦ U ω i) ≪ volume)
    (F : Set H) : Visible μ ℓ F := by
  have h : HasWallsOn μ ℓ univ C (fun _ ↦ κ) s U := {
    eq_wallFn := heq.mono fun _ h t _ ↦ h t
    drift := hC.mono fun _ h ↦ h.lowerSemicontinuous.lowerSemicontinuousOn _
    wall := fun j ↦ (hs j).continuousOn
    locallyFinite := .of_forall fun _ _ _ ↦ ⟨univ, univ_mem, toFinite _⟩
    aemeasurable := hU
    density := hd }
  simpa using h.visible_inter F

/-- A set on which `ℓ` is almost surely lower semicontinuous is visible. -/
theorem visible_of_lowerSemicontinuousOn {F : Set H}
    (h : ∀ᵐ ω ∂μ, LowerSemicontinuousOn (ℓ ω) F) : Visible μ ℓ F := by
  obtain ⟨F', hcount, hsub, hd⟩ := TopologicalSpace.exists_countable_dense_subset F
  refine ⟨F', hsub, hcount, h.mono fun ω hω ↦ biSup_eq_of_approx hsub fun t ht c hc ↦ ?_⟩
  exact exists_mem_of_nhdsWithin hsub hd ht (hω t ht c hc)

/-- Every set is visible to a continuous limit. -/
theorem visible_of_continuousOn {F : Set H} (h : ∀ᵐ ω ∂μ, ContinuousOn (ℓ ω) F) :
    Visible μ ℓ F :=
  visible_of_lowerSemicontinuousOn (h.mono fun _ h ↦ h.lowerSemicontinuousOn)

end Walls

end Asymptotics.Uniform

end
