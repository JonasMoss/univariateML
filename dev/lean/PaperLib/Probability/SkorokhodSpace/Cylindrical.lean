module

public import PaperLib.Probability.SkorokhodSpace.HalfLine
public import PaperLib.Probability.SkorokhodSpace.UnitInterval

/-!
# Second-Countability, Cylindrical $\sigma$-Algebras, and Uniqueness of Laws on Skorokhod Spaces

This module establishes the separability, second-countability, coincidence of Borel and cylindrical
$\sigma$-algebras, and finite-dimensional uniqueness of probability laws for both the compact-time
Skorokhod space `ProbabilityTheory.SkorokhodD01` ($\mathcal{D}[0, 1]$) and the half-line Skorokhod
space `ProbabilityTheory.SkorokhodSpace ℝ` ($D([0, \infty), \mathbb{R})$).

## Main declarations

- **$\mathcal{D}[0, 1]$ separability & second-countability**:
  `ProbabilityTheory.SkorokhodD01.exists_osc_partition`,
  `ProbabilityTheory.SkorokhodD01.ratStepFun`, `ProbabilityTheory.SkorokhodD01.ratStepSet`,
  `ProbabilityTheory.SkorokhodD01.countable_ratStepSet`,
  `ProbabilityTheory.SkorokhodD01.dense_ratStepSet`,
  `ProbabilityTheory.SkorokhodD01.instSecondCountableTopology`.
- **$\mathcal{D}[0, 1]$ Borel/cylindrical $\sigma$-algebra & law uniqueness**:
  `ProbabilityTheory.SkorokhodD01.cylindricalMeasurableSpace`,
  `ProbabilityTheory.SkorokhodD01.measurable_eval`,
  `ProbabilityTheory.SkorokhodD01.borel_eq_cylindricalMeasurableSpace`,
  `ProbabilityTheory.SkorokhodD01.instMeasurableSpace_eq_cylindricalMeasurableSpace`,
  `ProbabilityTheory.SkorokhodD01.measure_eq_of_cylindrical`,
  `ProbabilityTheory.SkorokhodD01.measure_eq_of_fin_eval`,
  `ProbabilityTheory.SkorokhodD01.measure_eq_of_map_eval`.
- **$D([0, \infty), \mathbb{R})$ cutoff rescaling, second-countability, cylindrical
  $\sigma$-algebra, and law uniqueness**: `ProbabilityTheory.SkorokhodSpace.cutoffFn`,
  `ProbabilityTheory.SkorokhodSpace.cutoffRescale`,
  `ProbabilityTheory.SkorokhodSpace.continuous_cutoffRescale`,
  `ProbabilityTheory.SkorokhodSpace.isInducing_cutoffRescale`,
  `ProbabilityTheory.SkorokhodSpace.topology_eq_induced_cutoffRescale`,
  `ProbabilityTheory.SkorokhodSpace.instSecondCountableTopology`,
  `ProbabilityTheory.SkorokhodSpace.cylindricalMeasurableSpace`,
  `ProbabilityTheory.SkorokhodSpace.measurable_eval`,
  `ProbabilityTheory.SkorokhodSpace.borel_eq_cylindricalMeasurableSpace`,
  `ProbabilityTheory.SkorokhodSpace.instMeasurableSpace_eq_cylindricalMeasurableSpace`,
  `ProbabilityTheory.SkorokhodSpace.measure_eq_of_cylindrical`,
  `ProbabilityTheory.SkorokhodSpace.measure_eq_of_fin_eval`,
  `ProbabilityTheory.SkorokhodSpace.measure_eq_of_map_eval`.
-/

public section

namespace ProbabilityTheory

open Filter MeasureTheory Set TopologicalSpace Topology
open scoped ENNReal NNReal unitInterval

/-! ### Finite-dimensional cylinder $\pi$-system uniqueness helper -/

section CylinderPiSystem

private def finDimCylinderSets {T X : Type*} [LinearOrder T] (eval : X → T → ℝ) : Set (Set X) :=
  {S | ∃ (n : ℕ) (_ : 1 ≤ n) (t : Fin n → T) (_ : StrictMono t) (B : Set (Fin n → ℝ)),
    MeasurableSet B ∧ S = {x : X | (fun i ↦ eval x (t i)) ∈ B}}

private lemma isPiSystem_finDimCylinderSets {T X : Type*} [LinearOrder T] (eval : X → T → ℝ) :
    IsPiSystem (finDimCylinderSets eval) := by
  classical
  rintro S₁ ⟨n₁, hn₁, t₁, _, B₁, hB₁, rfl⟩ S₂ ⟨n₂, _, t₂, _, B₂, hB₂, rfl⟩ _
  let F : Finset T := Finset.univ.image t₁ ∪ Finset.univ.image t₂
  have hF_ne : F.Nonempty :=
    ⟨t₁ ⟨0, hn₁⟩, Finset.mem_union_left _ (Finset.mem_image_of_mem t₁ (Finset.mem_univ _))⟩
  let u : Fin F.card ≃o F := F.orderIsoOfFin rfl
  let idx₁ : Fin n₁ → Fin F.card := fun i ↦
    u.symm ⟨t₁ i, Finset.mem_union_left _ (Finset.mem_image_of_mem t₁ (Finset.mem_univ i))⟩
  let idx₂ : Fin n₂ → Fin F.card := fun j ↦
    u.symm ⟨t₂ j, Finset.mem_union_right _ (Finset.mem_image_of_mem t₂ (Finset.mem_univ j))⟩
  have hp₁ : Measurable (fun w : Fin F.card → ℝ ↦ fun i ↦ w (idx₁ i)) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply (idx₁ i)
  have hp₂ : Measurable (fun w : Fin F.card → ℝ ↦ fun j ↦ w (idx₂ j)) :=
    Measurable.of_eval fun j ↦ measurable_pi_apply (idx₂ j)
  refine ⟨F.card, Finset.Nonempty.card_pos hF_ne, fun k ↦ (u k).1, fun _ _ h ↦ u.strictMono h,
    (fun w i ↦ w (idx₁ i)) ⁻¹' B₁ ∩ (fun w j ↦ w (idx₂ j)) ⁻¹' B₂,
    (hp₁ hB₁).inter (hp₂ hB₂), ?_⟩
  have hidx₁ : ∀ i, (u (idx₁ i)).1 = t₁ i := fun i ↦ congrArg Subtype.val (u.apply_symm_apply _)
  have hidx₂ : ∀ j, (u (idx₂ j)).1 = t₂ j := fun j ↦ congrArg Subtype.val (u.apply_symm_apply _)
  ext x
  simp only [mem_inter_iff, mem_ofPred_eq, mem_preimage, hidx₁, hidx₂]

private lemma generateFrom_finDimCylinderSets_eq_iSup {T X : Type*} [LinearOrder T]
    (eval : X → T → ℝ) :
    MeasurableSpace.generateFrom (finDimCylinderSets eval) =
      ⨆ t : T, MeasurableSpace.comap (fun x : X ↦ eval x t) inferInstance := by
  let mC : MeasurableSpace X :=
    ⨆ t : T, MeasurableSpace.comap (fun x : X ↦ eval x t) inferInstance
  refine le_antisymm ?_ ?_
  · refine MeasurableSpace.generateFrom_le ?_
    rintro _ ⟨n, _, t, _, B, hB, rfl⟩
    have hm : @Measurable X (Fin n → ℝ) mC inferInstance (fun x i ↦ eval x (t i)) :=
      @Measurable.of_eval X (Fin n) (fun _ ↦ ℝ) mC _ _ fun i ↦ Measurable.of_comap_le
        (le_iSup (fun s : T ↦ MeasurableSpace.comap (fun x : X ↦ eval x s) inferInstance) (t i))
    exact hm hB
  · refine iSup_le fun t₀ ↦ ?_
    rintro _ ⟨A, hA, rfl⟩
    refine MeasurableSpace.measurableSet_generateFrom
      ⟨1, le_rfl, fun _ ↦ t₀, fun i j hij ↦ (lt_irrefl _ (Subsingleton.elim i j ▸ hij)).elim,
        (fun w : Fin 1 → ℝ ↦ w 0) ⁻¹' A, measurable_pi_apply 0 hA, by ext x; simp⟩

private lemma measure_eq_of_cylindrical_aux {T X : Type*} [LinearOrder T] [mX : MeasurableSpace X]
    {eval : X → T → ℝ}
    (hm : mX = ⨆ t : T, MeasurableSpace.comap (fun x : X ↦ eval x t) inferInstance)
    {μ ν : Measure X} [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ), 1 ≤ n → ∀ (t : Fin n → T), StrictMono t →
      ∀ (B : Set (Fin n → ℝ)), MeasurableSet B →
        μ {x : X | (fun i ↦ eval x (t i)) ∈ B} = ν {x : X | (fun i ↦ eval x (t i)) ∈ B}) :
    μ = ν := by
  refine ext_of_generate_finite (finDimCylinderSets eval)
    (hm.trans (generateFrom_finDimCylinderSets_eq_iSup eval).symm)
    (isPiSystem_finDimCylinderSets eval) ?_ (by simp)
  rintro _ ⟨n, hn, t, ht, B, hB, rfl⟩
  exact h n hn t ht B hB

private lemma measure_eq_of_map_eval_aux {T X : Type*} [LinearOrder T] [mX : MeasurableSpace X]
    {eval : X → T → ℝ}
    (hm : mX = ⨆ t : T, MeasurableSpace.comap (fun x : X ↦ eval x t) inferInstance)
    (heval : ∀ t : T, Measurable (fun x : X ↦ eval x t))
    {μ ν : Measure X} [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ) (t : Fin n → T),
      μ.map (fun x : X ↦ fun i ↦ eval x (t i)) = ν.map (fun x : X ↦ fun i ↦ eval x (t i))) :
    μ = ν := by
  refine measure_eq_of_cylindrical_aux hm fun n _ t _ B hB ↦ ?_
  have hmap : Measurable (fun x : X ↦ fun i ↦ eval x (t i)) :=
    Measurable.of_eval fun i ↦ heval (t i)
  simpa [Measure.map_apply hmap hB, Set.preimage] using congrArg (fun m ↦ m B) (h n t)

end CylinderPiSystem

/-! ### Part 1: Oscillation Partitions, Rational Step Functions, and Second-Countability of
$\mathcal{D}[0, 1]$ -/

namespace SkorokhodD01

section PartitionAndStep

private lemma exists_mem_Ico_of_partition {k : ℕ} {t : Fin (k + 2) → ℝ}
    (ht0 : t 0 = 0) (ht1 : t (Fin.last (k + 1)) = 1) {x : ℝ} (hx0 : 0 ≤ x) (hx1 : x < 1) :
    ∃ j : Fin (k + 1), t j.castSucc ≤ x ∧ x < t j.succ := by
  classical
  let S : Finset (Fin (k + 2)) := Finset.univ.filter fun i ↦ t i ≤ x
  have h0S : (0 : Fin (k + 2)) ∈ S := by simp [S, ht0, hx0]
  let m : Fin (k + 2) := S.max' ⟨0, h0S⟩
  have hm_le : t m ≤ x := (Finset.mem_filter.mp (Finset.max'_mem S ⟨0, h0S⟩)).2
  have hm_lt : m < Fin.last (k + 1) := by
    by_contra! hge
    rw [le_antisymm (Fin.le_last m) hge, ht1] at hm_le; linarith
  let j : Fin (k + 1) := ⟨m.1, hm_lt⟩
  have hj_cast : j.castSucc = m := Fin.ext rfl
  refine ⟨j, hj_cast.symm ▸ hm_le, ?_⟩
  by_contra! hle
  have hle_max : j.succ ≤ m :=
    Finset.le_max' S j.succ (Finset.mem_filter.mpr ⟨Finset.mem_univ _, hle⟩)
  exact not_lt_of_ge hle_max (hj_cast ▸ j.castSucc_lt_succ)

private lemma exists_rat_approx_partition {k : ℕ} {t : Fin (k + 2) → I}
    (ht0 : t 0 = 0) (ht1 : t (Fin.last (k + 1)) = 1) {δ : ℝ} (hδ : 0 < δ) :
    ∃ q : Fin (k + 2) → ℚ, q 0 = 0 ∧ q (Fin.last (k + 1)) = 1 ∧
      ∀ i : Fin (k + 2), |(q i : ℝ) - (t i : ℝ)| < δ := by
  have h0ne : (0 : Fin (k + 2)) ≠ Fin.last (k + 1) := by simp [Fin.ext_iff]
  have hex : ∀ i : Fin (k + 2), ∃ qi : ℚ,
      |(qi : ℝ) - (t i : ℝ)| < δ ∧ (i = 0 → qi = 0) ∧ (i = Fin.last (k + 1) → qi = 1) := fun i ↦ by
    by_cases h0 : i = 0
    · exact ⟨0, by simp [h0, ht0, hδ], fun _ ↦ rfl, fun h1 ↦ (h0ne (h0.symm.trans h1)).elim⟩
    · by_cases h1 : i = Fin.last (k + 1)
      · exact ⟨1, by simp [h1, ht1, hδ], fun h ↦ (h0 h).elim, fun _ ↦ rfl⟩
      · rcases exists_rat_btwn (sub_lt_self (t i : ℝ) hδ) with ⟨qi, _, _⟩
        exact ⟨qi, abs_lt.mpr ⟨by linarith, by linarith⟩, fun h ↦ (h0 h).elim, fun h ↦ (h1 h).elim⟩
  choose q hq_close hq0 hq1 using hex
  exact ⟨q, hq0 0 rfl, hq1 (Fin.last (k + 1)) rfl, hq_close⟩

private lemma exists_delta_right_of_isCadlag (f : SkorokhodD01) {t : I} (ht : t < 1)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ s : I, t ≤ s → (s : ℝ) < (t : ℝ) + δ → |f s - f t| < ε := by
  rcases Metric.tendsto_nhdsWithin_nhds.mp (f.isCadlag.tendsto_nhdsGT ht) ε hε with ⟨δ, hδ, hδ_lt⟩
  refine ⟨δ, hδ, fun s hts hs ↦ ?_⟩
  rcases eq_or_lt_of_le hts with rfl | hlt
  · simpa using hε
  · have hds : dist s t < δ := by
      change |(s : ℝ) - (t : ℝ)| < δ
      rw [abs_of_pos (sub_pos.mpr (show (t : ℝ) < (s : ℝ) from hlt))]; linarith
    simpa [Real.dist_eq] using hδ_lt hlt hds

private lemma exists_delta_left_of_isCadlag (f : SkorokhodD01) {t : I} (ht : 0 < t)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ L : ℝ, ∃ δ > 0, ∀ s : I, s < t → (t : ℝ) - δ < (s : ℝ) → |f s - L| < ε := by
  rcases f.isCadlag.exists_tendsto_nhdsLT ht with ⟨L, hL⟩
  rcases Metric.tendsto_nhdsWithin_nhds.mp hL ε hε with ⟨δ, hδ, hδ_lt⟩
  refine ⟨L, δ, hδ, fun s hst hs ↦ ?_⟩
  have hds : dist s t < δ := by
    change |(s : ℝ) - (t : ℝ)| < δ
    rw [abs_of_neg (sub_neg.mpr (show (s : ℝ) < (t : ℝ) from hst))]; linarith
  simpa [Real.dist_eq] using hδ_lt hst hds

private def IsOscPartition (f : SkorokhodD01) (ε b : ℝ) (k : ℕ) (t : Fin (k + 2) → I) : Prop :=
  t 0 = 0 ∧ (t (Fin.last (k + 1)) : ℝ) = b ∧ StrictMono t ∧
    ∀ (j : Fin (k + 1)) (u v : I),
      t j.castSucc ≤ u → u < t j.succ → t j.castSucc ≤ v → v < t j.succ → |f u - f v| < ε

private lemma snoc_isOscPartition {f : SkorokhodD01} {ε b₀ : ℝ} {k : ℕ} {t : Fin (k + 2) → I}
    (ht : IsOscPartition f ε b₀ k t) {b : I} (hb : t (Fin.last (k + 1)) < b)
    (hb_osc : ∀ u v : I, t (Fin.last (k + 1)) ≤ u → u < b →
      t (Fin.last (k + 1)) ≤ v → v < b → |f u - f v| < ε) :
    IsOscPartition f ε (b : ℝ) (k + 1) (Fin.snoc t b) := by
  have hcs : ∀ i : Fin (k + 2), (Fin.snoc t b : Fin (k + 3) → I) i.castSucc = t i :=
    fun i ↦ Fin.snoc_castSucc (α := fun _ ↦ I) b t i
  have hlast : (Fin.snoc t b : Fin (k + 3) → I) (Fin.last (k + 2)) = b :=
    Fin.snoc_last (α := fun _ ↦ I) b t
  refine ⟨by rw [← Fin.castSucc_zero, hcs, ht.1], congrArg Subtype.val hlast,
    Fin.strictMono_iff_lt_succ.mpr fun j ↦ Fin.lastCases
      (by rw [Fin.succ_last, hlast, hcs]; exact hb)
      (fun i ↦ by rw [Fin.succ_castSucc, hcs, hcs]; exact ht.2.2.1 i.castSucc_lt_succ) j,
    fun j ↦ Fin.lastCases
      (fun u v hu1 hu2 hv1 hv2 ↦ by
        rw [hcs] at hu1 hv1; rw [Fin.succ_last, hlast] at hu2 hv2
        exact hb_osc u v hu1 hu2 hv1 hv2)
      (fun i u v hu1 hu2 hv1 hv2 ↦ by
        rw [hcs] at hu1 hv1; rw [Fin.succ_castSucc, hcs] at hu2 hv2
        exact ht.2.2.2 i u v hu1 hu2 hv1 hv2)
      j⟩

/-- Every càdlàg function on `[0, 1]` admits a finite strictly increasing partition
`0 = t₀ < t₁ < ⋯ < t_{k+1} = 1` on whose half-open subintervals `[t_j, t_{j+1})` the oscillation
of `f` is strictly smaller than `ε`. -/
theorem exists_osc_partition (f : SkorokhodD01) {ε : ℝ} (hε : 0 < ε) :
    ∃ (k : ℕ) (t : Fin (k + 2) → I),
      t 0 = 0 ∧ t (Fin.last (k + 1)) = 1 ∧ StrictMono t ∧
      ∀ (j : Fin (k + 1)) (u v : I),
        t j.castSucc ≤ u → u < t j.succ → t j.castSucc ≤ v → v < t j.succ →
          |f u - f v| < ε := by
  let A : Set ℝ := {b | 0 < b ∧ b ≤ 1 ∧ ∃ k t, IsOscPartition f ε b k t}
  have hA_ne : A.Nonempty := by
    rcases exists_delta_right_of_isCadlag f (by norm_num : (0 : I) < 1) (half_pos hε) with
      ⟨δ, hδ, hδ_lt⟩
    let d : ℝ := min δ 1
    have hd_pos : 0 < d := lt_min hδ zero_lt_one
    refine ⟨d, hd_pos, min_le_right δ 1, 0, ![0, ⟨d, hd_pos.le, min_le_right δ 1⟩], rfl, rfl,
      Fin.strictMono_iff_lt_succ.mpr fun j ↦ by fin_cases j; exact hd_pos,
      fun j u v _ hu2 _ hv2 ↦ by
        fin_cases j
        have h0 : ((0 : I) : ℝ) = 0 := rfl
        have hu := hδ_lt u unitInterval.nonneg'
          (by linarith [show (u : ℝ) < d from hu2, min_le_left δ 1])
        have hv := hδ_lt v unitInterval.nonneg'
          (by linarith [show (v : ℝ) < d from hv2, min_le_left δ 1])
        linarith [abs_sub_le (f u) (f 0) (f v), abs_sub_comm (f v) (f 0)]⟩
  have hA_bdd : BddAbove A := ⟨1, fun _ hb ↦ hb.2.1⟩
  let tStar : ℝ := sSup A
  have htStar_pos : 0 < tStar := by
    rcases hA_ne with ⟨b₀, hb₀⟩; exact hb₀.1.trans_le (le_csSup hA_bdd hb₀)
  have htStar_le : tStar ≤ 1 := csSup_le hA_ne fun _ hb ↦ hb.2.1
  let tStarI : I := ⟨tStar, htStar_pos.le, htStar_le⟩
  have htStar_mem : tStar ∈ A := by
    rcases exists_delta_left_of_isCadlag f (show (0 : I) < tStarI from htStar_pos) (half_pos hε)
      with ⟨L, δ₁, hδ₁, hδ₁_lt⟩
    rcases exists_lt_of_lt_csSup hA_ne (sub_lt_self tStar hδ₁) with ⟨b, hbA, hb_gt⟩
    rcases eq_or_lt_of_le (le_csSup hA_bdd hbA) with rfl | hb_lt
    · exact hbA
    · rcases hbA with ⟨_, _, k, t, ht⟩
      refine ⟨htStar_pos, htStar_le, k + 1, Fin.snoc t tStarI, snoc_isOscPartition ht
        (by rw [← Subtype.coe_lt_coe, ht.2.1]; exact hb_lt) fun u v hu1 hu2 hv1 hv2 ↦ by
          have hu := hδ₁_lt u hu2 (by linarith [show b ≤ (u : ℝ) from ht.2.1 ▸ hu1])
          have hv := hδ₁_lt v hv2 (by linarith [show b ≤ (v : ℝ) from ht.2.1 ▸ hv1])
          linarith [abs_sub_le (f u) L (f v), abs_sub_comm (f v) L]⟩
  have htStar_eq_one : tStar = 1 := by
    by_contra hne
    have htStar_lt : tStarI < 1 := lt_of_le_of_ne htStar_le (fun h ↦ hne (congrArg Subtype.val h))
    rcases exists_delta_right_of_isCadlag f htStar_lt (half_pos hε) with ⟨δ₂, hδ₂, hδ₂_lt⟩
    let d₂ : ℝ := min δ₂ (1 - tStar)
    have hd₂_pos : 0 < d₂ := lt_min hδ₂ (sub_pos.mpr htStar_lt)
    have hnext_le : tStar + d₂ ≤ 1 := by linarith [min_le_right δ₂ (1 - tStar)]
    rcases htStar_mem with ⟨_, _, k, t, ht⟩
    have hmem : tStar + d₂ ∈ A :=
      ⟨by linarith, hnext_le, k + 1, Fin.snoc t ⟨tStar + d₂, by linarith, hnext_le⟩,
        snoc_isOscPartition ht
          (by rw [← Subtype.coe_lt_coe, ht.2.1]; change tStar < tStar + d₂; linarith)
          fun u v hu1 hu2 hv1 hv2 ↦ by
            have hu := hδ₂_lt u (by change tStar ≤ (u : ℝ); rw [← ht.2.1]; exact hu1)
              (by linarith [show (u : ℝ) < tStar + d₂ from hu2, min_le_left δ₂ (1 - tStar)])
            have hv := hδ₂_lt v (by change tStar ≤ (v : ℝ); rw [← ht.2.1]; exact hv1)
              (by linarith [show (v : ℝ) < tStar + d₂ from hv2, min_le_left δ₂ (1 - tStar)])
            linarith [abs_sub_le (f u) (f tStarI) (f v), abs_sub_comm (f v) (f tStarI)]⟩
    linarith [le_csSup hA_bdd hmem]
  rcases htStar_mem with ⟨_, _, k, t, ht⟩
  exact ⟨k, t, ht.1, Subtype.ext (ht.2.1.trans htStar_eq_one), ht.2.2.1, ht.2.2.2⟩

private noncomputable def indicatorIci01 (c d : ℝ) (t : I) : ℝ :=
  if c ≤ (t : ℝ) then d else 0

private lemma isCadlagOnIcc_indicatorIci01 (c d : ℝ) : IsCadlagOnIcc (indicatorIci01 c d) := by
  refine ⟨fun t _ ↦ ?_, fun t _ ↦ ?_⟩
  · by_cases ht : c ≤ (t : ℝ)
    · simp only [indicatorIci01, ht, ↓reduceIte]
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [self_mem_nhdsWithin] with s hs
      simp only [indicatorIci01, ht.trans (show (t : ℝ) < (s : ℝ) from hs).le, ↓reduceIte]
    · simp only [indicatorIci01, ht, ↓reduceIte]
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [nhdsWithin_le_nhds
        ((isOpen_lt continuous_subtype_val continuous_const).mem_nhds (not_le.mp ht))] with s hs
      simp only [indicatorIci01, not_le_of_gt hs, ↓reduceIte]
  · by_cases ht : c < (t : ℝ)
    · refine ⟨d, tendsto_const_nhds.congr' ?_⟩
      filter_upwards [nhdsWithin_le_nhds
        ((isOpen_lt continuous_const continuous_subtype_val).mem_nhds ht)] with s hs
      simp only [indicatorIci01, le_of_lt hs, ↓reduceIte]
    · refine ⟨0, tendsto_const_nhds.congr' ?_⟩
      filter_upwards [self_mem_nhdsWithin] with s hs
      simp only [indicatorIci01,
        not_le_of_gt ((show (s : ℝ) < (t : ℝ) from hs).trans_le (not_lt.mp ht)), ↓reduceIte]

private lemma isCadlagOnIcc_sum {ι : Type*} (s : Finset ι) {g : ι → I → ℝ}
    (hg : ∀ i ∈ s, IsCadlagOnIcc (g i)) :
    IsCadlagOnIcc (fun t : I ↦ ∑ i ∈ s, g i t) := by
  classical
  induction s using Finset.induction_on with
  | empty => simpa using isCadlagOnIcc_const 0
  | @insert a s ha ih =>
    have heq : (fun t : I ↦ ∑ i ∈ insert a s, g i t) = g a + (fun t : I ↦ ∑ i ∈ s, g i t) := by
      ext t; exact Finset.sum_insert ha
    rw [heq]
    exact (hg a (Finset.mem_insert_self a s)).add (ih fun i hi ↦ hg i (Finset.mem_insert_of_mem hi))

/-- Rational right-continuous step function on `[0, 1]` with partition knots `q` and values `v`.
When `0 = q 0 < q 1 < ⋯ < q (k + 1) = 1`, it takes value `v j` on `[q j, q (j + 1))` for
`0 ≤ j ≤ k` and value `v (k + 1)` at `t = 1`. -/
noncomputable def ratStepFun (k : ℕ) (q v : Fin (k + 2) → ℚ) : SkorokhodD01 :=
  ⟨fun t ↦
    (∑ j : Fin (k + 1),
      (indicatorIci01 (q j.castSucc : ℝ) (v j.castSucc : ℝ) t -
        indicatorIci01 (q j.succ : ℝ) (v j.castSucc : ℝ) t)) +
      indicatorIci01 1 (v (Fin.last (k + 1)) : ℝ) t,
    (isCadlagOnIcc_sum Finset.univ fun _ _ ↦
      (isCadlagOnIcc_indicatorIci01 _ _).sub (isCadlagOnIcc_indicatorIci01 _ _)).add
      (isCadlagOnIcc_indicatorIci01 _ _)⟩

lemma ratStepFun_apply_of_mem_Ico {k : ℕ} {q v : Fin (k + 2) → ℚ}
    (hq1 : q (Fin.last (k + 1)) = 1) (hq : StrictMono q) (j : Fin (k + 1)) {t : I}
    (ht_ge : (q j.castSucc : ℝ) ≤ (t : ℝ)) (ht_lt : (t : ℝ) < (q j.succ : ℝ)) :
    ratStepFun k q v t = (v j.castSucc : ℝ) := by
  have ht_lt_one : (t : ℝ) < 1 := ht_lt.trans_le (by
    have := hq.monotone (Fin.le_last j.succ); rw [hq1] at this; exact_mod_cast this)
  change (∑ i : Fin (k + 1), _) + indicatorIci01 1 _ t = (v j.castSucc : ℝ)
  have h1 : indicatorIci01 1 (v (Fin.last (k + 1)) : ℝ) t = 0 :=
    ite_eq_right_iff.mpr fun h ↦ (not_le.mpr ht_lt_one h).elim
  rw [h1, add_zero, Finset.sum_eq_single j]
  · simp [indicatorIci01, ht_ge, not_le.mpr ht_lt]
  · intro i _ hij
    have hi_le : (q i.castSucc : ℝ) ≤ (q i.succ : ℝ) := by
      exact_mod_cast hq.monotone (Fin.castSucc_le_succ i)
    rcases lt_or_gt_of_ne hij with hlt | hgt
    · have hle : (q i.succ : ℝ) ≤ (q j.castSucc : ℝ) := by
        exact_mod_cast hq.monotone (Fin.succ_le_castSucc_iff.mpr hlt)
      simp [indicatorIci01, (hi_le.trans hle).trans ht_ge, hle.trans ht_ge]
    · have hle : (q j.succ : ℝ) ≤ (q i.castSucc : ℝ) := by
        exact_mod_cast hq.monotone (Fin.succ_le_castSucc_iff.mpr hgt)
      simp [indicatorIci01, not_le.mpr (ht_lt.trans_le hle),
        not_le.mpr (ht_lt.trans_le (hle.trans hi_le))]
  · intro hj; exact (hj (Finset.mem_univ j)).elim

@[simp]
lemma ratStepFun_apply_one {k : ℕ} {q v : Fin (k + 2) → ℚ}
    (hq1 : q (Fin.last (k + 1)) = 1) (hq : StrictMono q) :
    ratStepFun k q v 1 = (v (Fin.last (k + 1)) : ℝ) := by
  change (∑ i : Fin (k + 1), _) + indicatorIci01 1 _ 1 = (v (Fin.last (k + 1)) : ℝ)
  have hsum : (∑ i : Fin (k + 1),
      (indicatorIci01 (q i.castSucc : ℝ) (v i.castSucc : ℝ) 1 -
        indicatorIci01 (q i.succ : ℝ) (v i.castSucc : ℝ) 1)) = 0 :=
    Finset.sum_eq_zero fun i _ ↦ by
      have h1 : (q i.succ : ℝ) ≤ 1 := by
        have := hq.monotone (Fin.le_last i.succ); rw [hq1] at this; exact_mod_cast this
      have h2 : (q i.castSucc : ℝ) ≤ (q i.succ : ℝ) := by
        exact_mod_cast hq.monotone (Fin.castSucc_le_succ i)
      simp [indicatorIci01, h2.trans h1, h1]
  rw [hsum, zero_add]; simp [indicatorIci01]

/-- The countable family of all rational right-continuous step functions in `SkorokhodD01`. -/
def ratStepSet : Set SkorokhodD01 :=
  {h | ∃ (k : ℕ) (q v : Fin (k + 2) → ℚ),
    q 0 = 0 ∧ q (Fin.last (k + 1)) = 1 ∧ StrictMono q ∧ h = ratStepFun k q v}

lemma ratStepSet_def :
    ratStepSet = {h | ∃ (k : ℕ) (q v : Fin (k + 2) → ℚ),
      q 0 = 0 ∧ q (Fin.last (k + 1)) = 1 ∧ StrictMono q ∧ h = ratStepFun k q v} := by rfl

lemma ratStepFun_mem_ratStepSet {k : ℕ} {q v : Fin (k + 2) → ℚ}
    (hq0 : q 0 = 0) (hq1 : q (Fin.last (k + 1)) = 1) (hq : StrictMono q) :
    ratStepFun k q v ∈ ratStepSet :=
  ⟨k, q, v, hq0, hq1, hq, rfl⟩

/-- The family `SkorokhodD01.ratStepSet` of rational step functions is countable. -/
theorem countable_ratStepSet : ratStepSet.Countable := by
  refine (Set.countable_range
    (fun p : (k : ℕ) × (Fin (k + 2) → ℚ) × (Fin (k + 2) → ℚ) ↦ ratStepFun p.1 p.2.1 p.2.2)).mono ?_
  rintro _ ⟨k, q, v, _, _, _, rfl⟩
  exact ⟨⟨k, q, v⟩, rfl⟩

private lemma fin_sum_succ_sub_castSucc {k : ℕ} (F : Fin (k + 2) → ℝ) :
    ∑ j : Fin (k + 1), (F j.succ - F j.castSucc) = F (Fin.last (k + 1)) - F 0 := by
  induction k with
  | zero => simp [Fin.last]
  | succ k ih =>
    rw [Fin.sum_univ_castSucc]
    simp_rw [Fin.succ_castSucc]
    rw [ih (fun i ↦ F i.castSucc)]
    simp [Fin.last]

private noncomputable def pwLinear01 (k : ℕ) (t s : Fin (k + 2) → ℝ) (x : ℝ) : ℝ :=
  ∑ j : Fin (k + 1),
    (s j.succ - s j.castSucc) / (t j.succ - t j.castSucc) *
      (max (t j.castSucc) (min (t j.succ) x) - t j.castSucc)

private lemma monotone_pwLinear01 (k : ℕ) {t s : Fin (k + 2) → ℝ}
    (ht : StrictMono t) (hs : StrictMono s) : Monotone (pwLinear01 k t s) := fun _ _ hxy ↦
  Finset.sum_le_sum fun j _ ↦ mul_le_mul_of_nonneg_left
    (sub_le_sub_right (max_le_max le_rfl (min_le_min le_rfl hxy)) _)
    (div_nonneg (sub_nonneg.mpr (hs.monotone (Fin.castSucc_le_succ j)))
      (sub_nonneg.mpr (ht.monotone (Fin.castSucc_le_succ j))))

private lemma pwLinear01_eq_on_Icc {k : ℕ} {t s : Fin (k + 2) → ℝ}
    (ht : StrictMono t) (hs0 : s 0 = 0) (m : Fin (k + 1)) {x : ℝ}
    (hx_ge : t m.castSucc ≤ x) (hx_le : x ≤ t m.succ) :
    pwLinear01 k t s x =
      s m.castSucc +
        (s m.succ - s m.castSucc) / (t m.succ - t m.castSucc) * (x - t m.castSucc) := by
  let val : ℝ :=
    s m.castSucc + (s m.succ - s m.castSucc) / (t m.succ - t m.castSucc) * (x - t m.castSucc)
  let F : Fin (k + 2) → ℝ := fun i ↦ if i ≤ m.castSucc then s i else val
  have hterms : ∀ j : Fin (k + 1),
      (s j.succ - s j.castSucc) / (t j.succ - t j.castSucc) *
        (max (t j.castSucc) (min (t j.succ) x) - t j.castSucc) = F j.succ - F j.castSucc := by
    intro j; dsimp only [F]
    rcases lt_trichotomy j m with hlt | rfl | hgt
    · have hj_succ : j.succ ≤ m.castSucc := Fin.succ_le_castSucc_iff.mpr hlt
      simp only [hj_succ, (Fin.castSucc_le_succ j).trans hj_succ, ↓reduceIte,
        min_eq_left ((ht.monotone hj_succ).trans hx_ge),
        max_eq_right (ht.monotone (Fin.castSucc_le_succ j)),
        div_mul_cancel₀ _ (sub_ne_zero.mpr (ht j.castSucc_lt_succ).ne')]
    · simp only [not_le.mpr j.castSucc_lt_succ, le_rfl, ↓reduceIte, min_eq_right hx_le,
        max_eq_right hx_ge, val]; ring
    · have hx_cs : x ≤ t j.castSucc :=
        hx_le.trans (ht.monotone (Fin.succ_le_castSucc_iff.mpr hgt))
      simp only [not_le.mpr (Fin.castSucc_lt_castSucc_iff.mpr hgt),
        not_le.mpr ((Fin.castSucc_lt_castSucc_iff.mpr hgt).trans j.castSucc_lt_succ), ↓reduceIte,
        min_eq_right (hx_cs.trans (ht.monotone (Fin.castSucc_le_succ j))),
        max_eq_left hx_cs, sub_self, mul_zero]
  change (∑ j : Fin (k + 1), _) = val
  rw [Finset.sum_congr rfl fun j _ ↦ hterms j, fin_sum_succ_sub_castSucc F]
  simp [F, hs0, not_le.mpr (Fin.castSucc_lt_last m)]

private lemma pwLinear01_apply_node {k : ℕ} {t s : Fin (k + 2) → ℝ}
    (ht : StrictMono t) (hs0 : s 0 = 0) (i : Fin (k + 2)) : pwLinear01 k t s (t i) = s i := by
  refine Fin.lastCases ?_ (fun j ↦ ?_) i
  · have h_eq := pwLinear01_eq_on_Icc ht hs0 (Fin.last k)
      (ht.monotone (Fin.castSucc_le_succ (Fin.last k))) le_rfl
    rw [div_mul_cancel₀ _ (sub_ne_zero.mpr (ht (Fin.last k).castSucc_lt_succ).ne')] at h_eq
    simpa [Fin.succ_last] using h_eq
  · rw [pwLinear01_eq_on_Icc ht hs0 j le_rfl (ht.monotone (Fin.castSucc_le_succ j)),
      sub_self, mul_zero, add_zero]

private lemma pwLinear01_maps_Ico {k : ℕ} {t s : Fin (k + 2) → ℝ}
    (ht : StrictMono t) (hs : StrictMono s) (hs0 : s 0 = 0) (m : Fin (k + 1)) {x : ℝ}
    (hx_ge : t m.castSucc ≤ x) (hx_lt : x < t m.succ) :
    s m.castSucc ≤ pwLinear01 k t s x ∧ pwLinear01 k t s x < s m.succ := by
  refine ⟨by
      rw [← pwLinear01_apply_node ht hs0 m.castSucc]
      exact monotone_pwLinear01 k ht hs hx_ge,
    ?_⟩
  rw [pwLinear01_eq_on_Icc ht hs0 m hx_ge hx_lt.le]
  have hden : 0 < t m.succ - t m.castSucc := sub_pos.mpr (ht m.castSucc_lt_succ)
  have hmul := mul_lt_mul_of_pos_left (sub_lt_sub_right hx_lt (t m.castSucc))
    (div_pos (sub_pos.mpr (hs m.castSucc_lt_succ)) hden)
  rw [div_mul_cancel₀ _ hden.ne'] at hmul; linarith

private lemma pwLinear01_left_inv {k : ℕ} {t s : Fin (k + 2) → ℝ}
    (ht0 : t 0 = 0) (ht1 : t (Fin.last (k + 1)) = 1) (ht : StrictMono t)
    (hs0 : s 0 = 0) (hs1 : s (Fin.last (k + 1)) = 1) (hs : StrictMono s)
    {x : ℝ} (hx0 : 0 ≤ x) (hx1 : x ≤ 1) : pwLinear01 k s t (pwLinear01 k t s x) = x := by
  rcases eq_or_lt_of_le hx1 with rfl | hx_lt
  · rw [show pwLinear01 k t s 1 = 1 by
      simpa [ht1, hs1] using pwLinear01_apply_node ht hs0 (Fin.last (k + 1))]
    simpa [hs1, ht1] using pwLinear01_apply_node hs ht0 (Fin.last (k + 1))
  · rcases exists_mem_Ico_of_partition ht0 ht1 hx0 hx_lt with ⟨m, hm_ge, hm_lt⟩
    have hm_maps := pwLinear01_maps_Ico ht hs hs0 m hm_ge hm_lt
    rw [pwLinear01_eq_on_Icc hs ht0 m hm_maps.1 hm_maps.2.le,
      pwLinear01_eq_on_Icc ht hs0 m hm_ge hm_lt.le]
    have ht_ne : t m.succ - t m.castSucc ≠ 0 := sub_ne_zero.mpr (ht m.castSucc_lt_succ).ne'
    have hs_ne : s m.succ - s m.castSucc ≠ 0 := sub_ne_zero.mpr (hs m.castSucc_lt_succ).ne'
    field_simp [ht_ne, hs_ne]; ring

private lemma pwLinear01_sub_self_abs_le {k : ℕ} {t s : Fin (k + 2) → ℝ}
    (ht0 : t 0 = 0) (ht1 : t (Fin.last (k + 1)) = 1) (ht : StrictMono t)
    (hs0 : s 0 = 0) (hs1 : s (Fin.last (k + 1)) = 1)
    {ε : ℝ} (h_close : ∀ i : Fin (k + 2), |s i - t i| ≤ ε)
    {x : ℝ} (hx0 : 0 ≤ x) (hx1 : x ≤ 1) : |pwLinear01 k t s x - x| ≤ ε := by
  rcases eq_or_lt_of_le hx1 with rfl | hx_lt
  · rw [show pwLinear01 k t s 1 = 1 by
      simpa [ht1, hs1] using pwLinear01_apply_node ht hs0 (Fin.last (k + 1))]
    simpa using (abs_nonneg _).trans (h_close 0)
  · rcases exists_mem_Ico_of_partition ht0 ht1 hx0 hx_lt with ⟨m, hm_ge, hm_lt⟩
    rw [pwLinear01_eq_on_Icc ht hs0 m hm_ge hm_lt.le]
    let α : ℝ := (x - t m.castSucc) / (t m.succ - t m.castSucc)
    have hden : 0 < t m.succ - t m.castSucc := sub_pos.mpr (ht m.castSucc_lt_succ)
    have hα0 : 0 ≤ α := div_nonneg (sub_nonneg.mpr hm_ge) hden.le
    have hα1 : α ≤ 1 := (div_le_one hden).mpr (sub_le_sub_right hm_lt.le _)
    have hid : s m.castSucc +
        (s m.succ - s m.castSucc) / (t m.succ - t m.castSucc) * (x - t m.castSucc) - x =
        (1 - α) * (s m.castSucc - t m.castSucc) + α * (s m.succ - t m.succ) := by
      dsimp only [α]; have hne := hden.ne'; field_simp [hne]; ring
    rw [hid]
    calc |(1 - α) * (s m.castSucc - t m.castSucc) + α * (s m.succ - t m.succ)|
      _ ≤ (1 - α) * |s m.castSucc - t m.castSucc| + α * |s m.succ - t m.succ| :=
        (abs_add_le _ _).trans_eq (by
          rw [abs_mul, abs_mul, abs_of_nonneg (sub_nonneg.mpr hα1), abs_of_nonneg hα0])
      _ ≤ (1 - α) * ε + α * ε := add_le_add
        (mul_le_mul_of_nonneg_left (h_close m.castSucc) (sub_nonneg.mpr hα1))
        (mul_le_mul_of_nonneg_left (h_close m.succ) hα0)
      _ = ε := by ring

private noncomputable def mkTimeChange01 (f g : I → I) (hf : Monotone f) (hg : Monotone g)
    (hfg : ∀ x, g (f x) = x) (hgf : ∀ y, f (g y) = y) : TimeChange01 :=
  let e : I ≃o I :=
    { toFun := f, invFun := g, left_inv := hfg, right_inv := hgf
      map_rel_iff' := fun {x y} ↦
        ⟨fun h ↦ by simpa only [Equiv.coe_fn_mk, hfg x, hfg y] using hg h, fun h ↦ hf h⟩ }
  ⟨e.toHomeomorph, e.strictMono⟩

private noncomputable def pwLinearTimeChange01 {k : ℕ} {t s : Fin (k + 2) → ℝ}
    (ht0 : t 0 = 0) (ht1 : t (Fin.last (k + 1)) = 1) (ht : StrictMono t)
    (hs0 : s 0 = 0) (hs1 : s (Fin.last (k + 1)) = 1) (hs : StrictMono s) : TimeChange01 := by
  have hmem : ∀ {a b : Fin (k + 2) → ℝ}, a 0 = 0 → a (Fin.last (k + 1)) = 1 → StrictMono a →
      b 0 = 0 → b (Fin.last (k + 1)) = 1 → StrictMono b →
      ∀ x : I, pwLinear01 k a b x.1 ∈ I := fun {a b} ha0 ha1 ha hb0 hb1 hb x ↦ by
    have h0 : pwLinear01 k a b 0 = 0 := by simpa [ha0, hb0] using pwLinear01_apply_node ha hb0 0
    have h1 : pwLinear01 k a b 1 = 1 := by
      simpa [ha1, hb1] using pwLinear01_apply_node ha hb0 (Fin.last (k + 1))
    exact ⟨h0.symm.trans_le (monotone_pwLinear01 k ha hb x.2.1),
      (monotone_pwLinear01 k ha hb x.2.2).trans_eq h1⟩
  exact mkTimeChange01
    (fun x ↦ ⟨pwLinear01 k t s x.1, hmem ht0 ht1 ht hs0 hs1 hs x⟩)
    (fun y ↦ ⟨pwLinear01 k s t y.1, hmem hs0 hs1 hs ht0 ht1 ht y⟩)
    (fun _ _ h ↦ monotone_pwLinear01 k ht hs h) (fun _ _ h ↦ monotone_pwLinear01 k hs ht h)
    (fun x ↦ Subtype.ext (pwLinear01_left_inv ht0 ht1 ht hs0 hs1 hs x.2.1 x.2.2))
    (fun y ↦ Subtype.ext (pwLinear01_left_inv hs0 hs1 hs ht0 ht1 ht y.2.1 y.2.2))

/-- The countable family of rational right-continuous step functions is dense in
`(SkorokhodD01, d_{J_1})`. -/
theorem dense_ratStepSet : Dense ratStepSet := by
  rw [Metric.dense_iff]
  intro f ε hε
  rcases exists_osc_partition f (by linarith : 0 < ε / 4) with ⟨k, t, ht0, ht1, ht_mono, ht_osc⟩
  let gap : ℝ :=
    Finset.univ.inf' Finset.univ_nonempty fun j : Fin (k + 1) ↦ (t j.succ : ℝ) - (t j.castSucc : ℝ)
  have hgap_pos : 0 < gap :=
    (Finset.lt_inf'_iff Finset.univ_nonempty).mpr fun j _ ↦ sub_pos.mpr (ht_mono j.castSucc_lt_succ)
  let δ : ℝ := min (ε / 2) (gap / 3)
  rcases exists_rat_approx_partition ht0 ht1 (lt_min (half_pos hε) (by linarith) : 0 < δ) with
    ⟨q, hq0, hq1, hq_close⟩
  have hq_mono : StrictMono q := Fin.strictMono_iff_lt_succ.mpr fun j ↦ by
    have hgap_j : gap ≤ (t j.succ : ℝ) - (t j.castSucc : ℝ) :=
      Finset.inf'_le (fun j : Fin (k + 1) ↦ (t j.succ : ℝ) - (t j.castSucc : ℝ)) (Finset.mem_univ j)
    have hδ_le : δ ≤ gap / 3 := min_le_right _ _
    exact_mod_cast (by linarith [(abs_lt.mp (hq_close j.castSucc)).2,
      (abs_lt.mp (hq_close j.succ)).1] : (q j.castSucc : ℝ) < (q j.succ : ℝ))
  have hv_ex : ∀ i : Fin (k + 2), ∃ vi : ℚ, |(vi : ℝ) - f (t i)| < ε / 4 := fun i ↦ by
    rcases exists_rat_btwn (lt_add_of_pos_right (f (t i)) (by linarith : 0 < ε / 4)) with ⟨vi, _, _⟩
    exact ⟨vi, abs_lt.mpr ⟨by linarith, by linarith⟩⟩
  choose v hv_close using hv_ex
  have hq0_r : (q 0 : ℝ) = 0 := by exact_mod_cast hq0
  have hq1_r : (q (Fin.last (k + 1)) : ℝ) = 1 := by exact_mod_cast hq1
  have hq_mono_r : StrictMono (fun i ↦ (q i : ℝ)) := fun _ _ h ↦ Rat.cast_lt.mpr (hq_mono h)
  have ht0_r : (t 0 : ℝ) = 0 := congrArg Subtype.val ht0
  have ht1_r : (t (Fin.last (k + 1)) : ℝ) = 1 := congrArg Subtype.val ht1
  have ht_mono_r : StrictMono (fun i ↦ (t i : ℝ)) := fun _ _ h ↦ ht_mono h
  let lam : TimeChange01 := pwLinearTimeChange01 hq0_r hq1_r hq_mono_r ht0_r ht1_r ht_mono_r
  refine ⟨ratStepFun k q v, ⟨?_, ratStepFun_mem_ratStepSet hq0 hq1 hq_mono⟩⟩
  rw [Metric.mem_ball, dist_comm, SkorokhodD01.dist_eq]
  refine (skorokhodJ1Dist_le_cost f (ratStepFun k q v) lam).trans_lt
    ((skorokhodJ1Cost_le (fun s ↦ pwLinear01_sub_self_abs_le hq0_r hq1_r hq_mono_r ht0_r ht1_r
      (fun i ↦ by rw [abs_sub_comm]; exact (hq_close i).le.trans (min_le_left _ _)) s.2.1 s.2.2)
      (fun s ↦ ?_)).trans_lt (half_lt_self hε))
  rcases eq_or_lt_of_le s.2.2 with hs1 | hs_lt
  · rw [show s = 1 from Subtype.ext hs1, lam.map_one, ratStepFun_apply_one hq1 hq_mono, ← ht1,
      abs_sub_comm]
    exact (hv_close (Fin.last (k + 1))).le.trans (by linarith)
  · rcases exists_mem_Ico_of_partition (t := fun i ↦ (q i : ℝ)) hq0_r hq1_r s.2.1 hs_lt with
      ⟨j, hj1, hj2⟩
    have hmaps := pwLinear01_maps_Ico hq_mono_r ht_mono_r ht0_r j hj1 hj2
    rw [ratStepFun_apply_of_mem_Ico hq1 hq_mono j hj1 hj2]
    have hosc := ht_osc j (lam s) (t j.castSucc) hmaps.1 hmaps.2 le_rfl (ht_mono j.castSucc_lt_succ)
    linarith [abs_sub_le (f (lam s)) (f (t j.castSucc)) (v j.castSucc : ℝ),
      abs_sub_comm (v j.castSucc : ℝ) (f (t j.castSucc)), hv_close j.castSucc]

/-- The Skorokhod space `(SkorokhodD01, d_{J_1})` is second-countable (and hence separable). -/
instance instSecondCountableTopology : SecondCountableTopology SkorokhodD01 :=
  have : SeparableSpace SkorokhodD01 := ⟨⟨ratStepSet, countable_ratStepSet, dense_ratStepSet⟩⟩
  UniformSpace.secondCountable_of_separable SkorokhodD01

end PartitionAndStep

/-! ### Part 2: Coincidence of Borel and Cylindrical $\sigma$-Algebras on $\mathcal{D}[0, 1]$ -/

section BorelEqCylindrical

/-- The cylindrical $\sigma$-algebra on `SkorokhodD01`, generated by all coordinate evaluation
maps $f \mapsto f(t)$ for $t \in [0, 1]$. Declared as a `def` (never an `instance`) to avoid
typeclass diamonds with the canonical Borel measurable space `SkorokhodD01.instMeasurableSpace`. -/
@[instance_reducible]
def cylindricalMeasurableSpace : MeasurableSpace SkorokhodD01 :=
  ⨆ t : I, MeasurableSpace.comap (fun f : SkorokhodD01 ↦ f t) inferInstance

lemma cylindricalMeasurableSpace_def :
    cylindricalMeasurableSpace =
      ⨆ t : I, MeasurableSpace.comap (fun f : SkorokhodD01 ↦ f t) inferInstance := by rfl

private lemma measurable_eval_cylindrical (t : I) :
    @Measurable SkorokhodD01 ℝ cylindricalMeasurableSpace inferInstance
      (fun f : SkorokhodD01 ↦ f t) :=
  Measurable.of_comap_le
    (le_iSup (fun s : I ↦ MeasurableSpace.comap (fun f : SkorokhodD01 ↦ f s) inferInstance) t)

/-- Every coordinate evaluation functional $f \mapsto f(t)$ ($t \in [0, 1]$) is Borel measurable on
`SkorokhodD01`. -/
@[fun_prop]
theorem measurable_eval (t : I) : Measurable (fun f : SkorokhodD01 ↦ f t) := by
  rcases eq_or_lt_of_le (unitInterval.le_one' (t := t)) with rfl | ht
  · exact continuous_eval_one.measurable
  · refine measurable_of_Iic fun a ↦ ?_
    let A : ℕ → ℕ → Set SkorokhodD01 := fun k m ↦
      {g | ∀ s : I, t ≤ s → (s : ℝ) ≤ (t : ℝ) + 1 / ((k : ℝ) + 1) → g s ≤ a + 1 / ((m : ℝ) + 1)}
    let U : ℕ → ℕ → ℕ → Set SkorokhodD01 := fun k m n ↦
      ⋃ g ∈ A k m, Metric.ball g (1 / ((n : ℝ) + 1))
    have heq : (fun f : SkorokhodD01 ↦ f t) ⁻¹' Set.Iic a =
        ⋂ m : ℕ, ⋃ k : ℕ, ⋂ n : ℕ, U k m n := by
      ext f; simp only [mem_preimage, mem_Iic, mem_iInter, mem_iUnion, U, exists_prop]
      refine ⟨fun hft m ↦ ?_, fun hf ↦ le_of_forall_pos_le_add fun ε hε ↦ ?_⟩
      · rcases exists_delta_right_of_isCadlag f ht (by positivity : 0 < 1 / ((m : ℝ) + 1)) with
          ⟨δ, hδ, hδ_lt⟩
        rcases exists_nat_one_div_lt hδ with ⟨k, hk⟩
        refine ⟨k, fun n ↦ ⟨f, fun s hts hs ↦ ?_, Metric.mem_ball_self (by positivity)⟩⟩
        linarith [(abs_lt.mp (hδ_lt s hts (by linarith))).2]
      · rcases exists_nat_one_div_lt (half_pos hε) with ⟨m, hm⟩
        rcases hf m with ⟨k, hk⟩
        have hfm : f t ≤ a + 1 / ((m : ℝ) + 1) := le_of_forall_pos_le_add fun η hη ↦ by
          rcases exists_delta_right_of_isCadlag f ht (half_pos hη) with ⟨δ, hδ, hδ_lt⟩
          rcases exists_nat_one_div_lt (lt_min hδ (half_pos hη)) with ⟨n₀, hn₀⟩
          let n : ℕ := max (2 * k + 1) n₀
          have hn_lt : 1 / ((n : ℝ) + 1) < min δ (η / 2) :=
            (one_div_le_one_div_of_le (by positivity)
              (by gcongr; exact le_max_right _ _)).trans_lt hn₀
          have hn_k : 2 * (1 / ((n : ℝ) + 1)) ≤ 1 / ((k : ℝ) + 1) := by
            have hnk : (2 * k + 1 : ℝ) ≤ (n : ℝ) := by exact_mod_cast le_max_left (2 * k + 1) n₀
            rw [mul_one_div, div_le_div_iff₀ (by positivity) (by positivity)]; linarith
          rcases hk n with ⟨g, hgA, hfg⟩
          rw [Metric.mem_ball, dist_comm, SkorokhodD01.dist_eq] at hfg
          rcases exists_timeChange01_skorokhodJ1Cost_lt hfg with ⟨lam, hlam⟩
          let s : I := max t (lam⁻¹ t)
          have hs_le : (s : ℝ) < (t : ℝ) + 1 / ((n : ℝ) + 1) := by
            rcases max_choice t (lam⁻¹ t) with hs_eq | hs_eq
            · rw [show s = t from hs_eq]; linarith [show (0 : ℝ) < 1 / ((n : ℝ) + 1) by positivity]
            · rw [show s = lam⁻¹ t from hs_eq]
              have hinv : |(lam⁻¹ t : ℝ) - (t : ℝ)| < 1 / ((n : ℝ) + 1) :=
                ((abs_sub_le_timeChangeDist lam⁻¹ t).trans_eq (timeChangeDist_inv lam)).trans_lt
                  ((timeChangeDist_le_skorokhodJ1Cost g f lam).trans_lt hlam)
              linarith [(abs_lt.mp hinv).2]
          have hdl := (abs_timeChange_sub_le_skorokhodJ1Cost g f lam s).trans_lt hlam
          have hgl := hgA (lam s) (by simpa using lam.monotone (le_max_right t (lam⁻¹ t)))
            (by linarith [(abs_lt.mp hdl).2])
          have hval := (abs_apply_sub_le_skorokhodJ1Cost g f lam s).trans_lt hlam
          have hfs := hδ_lt s (le_max_left _ _)
            (hs_le.trans (by linarith [hn_lt.trans_le (min_le_left _ _)]))
          linarith [(abs_lt.mp hval).1, (abs_lt.mp hfs).1, hn_lt.trans_le (min_le_right _ _)]
        linarith
    rw [heq]
    exact MeasurableSet.iInter fun _ ↦ MeasurableSet.iUnion fun _ ↦ MeasurableSet.iInter fun _ ↦
      (isOpen_biUnion fun _ _ ↦ Metric.isOpen_ball).measurableSet

private def IsGoodKnotApprox {k : ℕ} (q : Fin (k + 2) → ℚ) (r δ : ℚ) (a : Fin (k + 2) → ℚ) : Prop :=
  a 0 = 0 ∧ a (Fin.last (k + 1)) = 1 ∧
    (∀ j : Fin (k + 1), (δ : ℝ) ≤ (a j.succ : ℝ) - (a j.castSucc : ℝ)) ∧
    (∀ i : Fin (k + 2), |(a i : ℝ) - (q i : ℝ)| ≤ (r : ℝ))

private def stepBallCylEvent {k : ℕ} (v : Fin (k + 2) → ℚ) (r : ℚ) (m : ℕ)
    (a : Fin (k + 2) → ℚ) : Set SkorokhodD01 :=
  {g | |g 1 - (v (Fin.last (k + 1)) : ℝ)| ≤ (r : ℝ)} ∩
    ⋂ (j : Fin (k + 1)) (u : {u : ℚ // (u : ℝ) ∈ I})
      (_ : (a j.castSucc : ℝ) + 1 / ((m : ℝ) + 1) < (u.1 : ℝ) ∧
        (u.1 : ℝ) < (a j.succ : ℝ) - 1 / ((m : ℝ) + 1)),
      {g | |g ⟨(u.1 : ℝ), u.2⟩ - (v j.castSucc : ℝ)| ≤ (r : ℝ)}

private lemma measurableSet_stepBallCylEvent {k : ℕ} (v : Fin (k + 2) → ℚ) (r : ℚ) (m : ℕ)
    (a : Fin (k + 2) → ℚ) :
    MeasurableSet[cylindricalMeasurableSpace] (stepBallCylEvent v r m a) := by
  have hball : ∀ (t : I) (c : ℝ),
      MeasurableSet[cylindricalMeasurableSpace] {g : SkorokhodD01 | |g t - c| ≤ (r : ℝ)} :=
    fun t c ↦ by
      rw [show {g : SkorokhodD01 | |g t - c| ≤ (r : ℝ)} =
        (fun g : SkorokhodD01 ↦ g t) ⁻¹' Metric.closedBall c (r : ℝ) by
        ext g; simp [Metric.mem_closedBall, Real.dist_eq]]
      exact measurable_eval_cylindrical t Metric.isClosed_closedBall.measurableSet
  exact (hball 1 _).inter <| MeasurableSet.iInter fun _ ↦ MeasurableSet.iInter fun u ↦
    MeasurableSet.iInter fun _ ↦ hball ⟨(u.1 : ℝ), u.2⟩ _

private lemma mem_ball_ratStepFun_imp {k : ℕ} {q v : Fin (k + 2) → ℚ}
    (hq0 : q 0 = 0) (hq1 : q (Fin.last (k + 1)) = 1) (hq : StrictMono q)
    {r₀ : ℝ} {g : SkorokhodD01} (hg : g ∈ Metric.ball (ratStepFun k q v) r₀) :
    ∃ (r : {r : ℚ // 0 < (r : ℝ) ∧ (r : ℝ) < r₀}) (δ : {δ : ℚ // 0 < (δ : ℝ)}),
      ∀ m : ℕ, ∃ a : {a : Fin (k + 2) → ℚ // IsGoodKnotApprox q r.1 δ.1 a},
        g ∈ stepBallCylEvent v r.1 m a.1 := by
  rw [Metric.mem_ball, dist_comm, SkorokhodD01.dist_eq] at hg
  let r' : ℝ := (skorokhodJ1Dist (ratStepFun k q v) g + r₀) / 2
  have hlt1 : skorokhodJ1Dist (ratStepFun k q v) g < r' := by dsimp only [r']; linarith
  rcases exists_rat_btwn (show r' < r₀ by dsimp only [r']; linarith) with ⟨r, hr1, hr2⟩
  rcases exists_timeChange01_skorokhodJ1Cost_lt hlt1 with ⟨lam, hlam⟩
  let qI : Fin (k + 2) → I := fun i ↦ ⟨(q i : ℝ),
    ⟨by have := hq.monotone (Fin.zero_le i); rw [hq0] at this; exact_mod_cast this,
     by have := hq.monotone (Fin.le_last i); rw [hq1] at this; exact_mod_cast this⟩⟩
  let s : Fin (k + 2) → I := fun i ↦ lam⁻¹ (qI i)
  have hs0 : s 0 = 0 := by
    have : qI 0 = 0 := Subtype.ext (show (q 0 : ℝ) = 0 by exact_mod_cast hq0)
    simp [s, this]
  have hs1 : s (Fin.last (k + 1)) = 1 := by
    have : qI (Fin.last (k + 1)) = 1 :=
      Subtype.ext (show (q (Fin.last (k + 1)) : ℝ) = 1 by exact_mod_cast hq1)
    simp [s, this]
  have hs_mono : StrictMono s := fun _ _ hab ↦ lam⁻¹.strictMono (Rat.cast_lt.mpr (hq hab))
  let gap : ℝ :=
    Finset.univ.inf' Finset.univ_nonempty fun j : Fin (k + 1) ↦ (s j.succ : ℝ) - (s j.castSucc : ℝ)
  have hgap_pos : 0 < gap :=
    (Finset.lt_inf'_iff Finset.univ_nonempty).mpr fun j _ ↦ sub_pos.mpr (hs_mono j.castSucc_lt_succ)
  rcases exists_rat_btwn (half_pos hgap_pos) with ⟨δ, hδ_pos, hδ_lt⟩
  refine ⟨⟨r, (skorokhodJ1Dist_nonneg _ _).trans_lt (hlt1.trans hr1), hr2⟩,
    ⟨δ, by exact_mod_cast hδ_pos⟩, fun m ↦ ?_⟩
  let η : ℝ := min (1 / ((m : ℝ) + 1)) (min (gap / 4) ((r : ℝ) - r'))
  rcases exists_rat_approx_partition hs0 hs1
      (lt_min (by positivity) (lt_min (by linarith) (sub_pos.mpr hr1)) : 0 < η) with
    ⟨a, ha0, ha1, ha_close⟩
  have ha_good : IsGoodKnotApprox q r δ a := ⟨ha0, ha1, fun j ↦ by
      have hgap_j : gap ≤ (s j.succ : ℝ) - (s j.castSucc : ℝ) :=
        Finset.inf'_le (fun j : Fin (k + 1) ↦ (s j.succ : ℝ) - (s j.castSucc : ℝ))
          (Finset.mem_univ j)
      have hη_gap : η ≤ gap / 4 := (min_le_right _ _).trans (min_le_left _ _)
      linarith [(abs_lt.mp (ha_close j.succ)).1, (abs_lt.mp (ha_close j.castSucc)).2],
    fun i ↦ by
      have hsq : |(s i : ℝ) - (q i : ℝ)| < r' := by
        have h1 := (abs_timeChange_sub_le_skorokhodJ1Cost (ratStepFun k q v) g lam (s i)).trans_lt
          hlam
        rwa [show (lam (s i) : ℝ) = (q i : ℝ) from congrArg Subtype.val (lam.apply_inv_apply _),
          abs_sub_comm] at h1
      have hη_r : η ≤ (r : ℝ) - r' := (min_le_right _ _).trans (min_le_right _ _)
      linarith [abs_sub_le (a i : ℝ) (s i : ℝ) (q i : ℝ), ha_close i]⟩
  refine ⟨⟨a, ha_good⟩, ?_, ?_⟩
  · have h1 := (abs_apply_sub_le_skorokhodJ1Cost (ratStepFun k q v) g lam 1).trans_lt hlam
    rw [lam.map_one, ratStepFun_apply_one hq1 hq, abs_sub_comm] at h1
    exact (h1.trans hr1).le
  · simp only [mem_iInter, mem_ofPred_eq]
    intro j u ⟨hu1, hu2⟩
    have hη_m : η ≤ 1 / ((m : ℝ) + 1) := min_le_left _ _
    let uI : I := ⟨(u.1 : ℝ), u.2⟩
    have hlam_ge : (q j.castSucc : ℝ) ≤ (lam uI : ℝ) := by
      simpa [s, qI] using Subtype.coe_le_coe.mpr (lam.monotone (show s j.castSucc ≤ uI by
        rw [← Subtype.coe_le_coe]; linarith [(abs_lt.mp (ha_close j.castSucc)).1]))
    have hlam_lt : (lam uI : ℝ) < (q j.succ : ℝ) := by
      simpa [s, qI] using Subtype.coe_lt_coe.mpr (lam.strictMono (show uI < s j.succ by
        rw [← Subtype.coe_lt_coe]; linarith [(abs_lt.mp (ha_close j.succ)).2]))
    have hval := (abs_apply_sub_le_skorokhodJ1Cost (ratStepFun k q v) g lam uI).trans_lt hlam
    rw [ratStepFun_apply_of_mem_Ico hq1 hq j hlam_ge hlam_lt, abs_sub_comm] at hval
    exact (hval.trans hr1).le

private lemma imp_mem_ball_ratStepFun {k : ℕ} {q v : Fin (k + 2) → ℚ}
    (hq0 : q 0 = 0) (hq1 : q (Fin.last (k + 1)) = 1) (hq : StrictMono q)
    {r₀ : ℝ} {g : SkorokhodD01}
    (r : {r : ℚ // 0 < (r : ℝ) ∧ (r : ℝ) < r₀}) (δ : {δ : ℚ // 0 < (δ : ℝ)})
    (h_approx : ∀ m : ℕ, ∃ a : {a : Fin (k + 2) → ℚ // IsGoodKnotApprox q r.1 δ.1 a},
      g ∈ stepBallCylEvent v r.1 m a.1) :
    g ∈ Metric.ball (ratStepFun k q v) r₀ := by
  choose a ha_mem using h_approx
  have ha_in_K : ∀ m : ℕ, (fun i : Fin (k + 2) ↦ ((a m).1 i : ℝ)) ∈
      Set.univ.pi fun _ : Fin (k + 2) ↦ I := fun m i _ ↦ by
    have hmono : Monotone (fun j : Fin (k + 2) ↦ ((a m).1 j : ℝ)) :=
      (Fin.strictMono_iff_lt_succ.mpr fun j ↦ by
        have := (a m).2.2.2.1 j; linarith [δ.2]).monotone
    exact ⟨by simpa [(a m).2.1] using hmono (Fin.zero_le i),
      by simpa [(a m).2.2.1] using hmono (Fin.le_last i)⟩
  rcases (isCompact_univ_pi fun _ ↦ isCompact_Icc).tendsto_subseq ha_in_K with
    ⟨s, _, φ, hφ_mono, hφ⟩
  have hφ_coord : ∀ i : Fin (k + 2), Tendsto (fun p ↦ ((a (φ p)).1 i : ℝ)) atTop (𝓝 (s i)) :=
    tendsto_pi_nhds.mp hφ
  have h_inv_zero : Tendsto (fun p ↦ 1 / ((φ p : ℝ) + 1)) atTop (𝓝 0) :=
    tendsto_one_div_add_atTop_nhds_zero_nat.comp hφ_mono.tendsto_atTop
  have hs0 : s 0 = 0 := tendsto_nhds_unique (hφ_coord 0) (by simp [fun p ↦ (a (φ p)).2.1])
  have hs1 : s (Fin.last (k + 1)) = 1 :=
    tendsto_nhds_unique (hφ_coord (Fin.last (k + 1))) (by simp [fun p ↦ (a (φ p)).2.2.1])
  have hs_mono : StrictMono s := Fin.strictMono_iff_lt_succ.mpr fun j ↦ by
    have := ge_of_tendsto ((hφ_coord j.succ).sub (hφ_coord j.castSucc))
      (Eventually.of_forall fun p ↦ (a (φ p)).2.2.2.1 j)
    linarith [δ.2]
  have hs_close : ∀ i : Fin (k + 2), |(q i : ℝ) - s i| ≤ (r.1 : ℝ) := fun i ↦ by
    rw [abs_sub_comm]
    exact le_of_tendsto ((hφ_coord i).sub tendsto_const_nhds).abs
      (Eventually.of_forall fun p ↦ (a (φ p)).2.2.2.2 i)
  have hg_Ico : ∀ (j : Fin (k + 1)) (t : I),
      s j.castSucc ≤ (t : ℝ) → (t : ℝ) < s j.succ →
      |g t - (v j.castSucc : ℝ)| ≤ (r.1 : ℝ) := fun j t ht1 ht2 ↦ by
    have hs_le1 : s j.succ ≤ 1 := hs1 ▸ hs_mono.monotone (Fin.le_last j.succ)
    refine le_of_forall_pos_le_add fun ε hε ↦ ?_
    rcases exists_delta_right_of_isCadlag g (ht2.trans_le hs_le1) hε with ⟨δ', hδ', hδ'_lt⟩
    rcases exists_rat_btwn (lt_min ht2 (lt_add_of_pos_right (t : ℝ) hδ')) with ⟨u, hu1, hu2⟩
    have hu_lt_s : (u : ℝ) < s j.succ := hu2.trans_le (min_le_left _ _)
    have hu_mem : (u : ℝ) ∈ I := ⟨t.2.1.trans hu1.le, hu_lt_s.le.trans hs_le1⟩
    have hleft : Tendsto (fun p ↦ ((a (φ p)).1 j.castSucc : ℝ) + 1 / ((φ p : ℝ) + 1))
        atTop (𝓝 (s j.castSucc)) := by simpa using (hφ_coord j.castSucc).add h_inv_zero
    have hright : Tendsto (fun p ↦ ((a (φ p)).1 j.succ : ℝ) - 1 / ((φ p : ℝ) + 1))
        atTop (𝓝 (s j.succ)) := by simpa using (hφ_coord j.succ).sub h_inv_zero
    rcases ((tendsto_order.mp hleft).2 _ (ht1.trans_lt hu1) |>.and
      ((tendsto_order.mp hright).1 _ hu_lt_s)).exists with ⟨p, hp1, hp2⟩
    have hmem := (ha_mem (φ p)).2
    simp only [mem_iInter, mem_ofPred_eq] at hmem
    have h1 := hmem j ⟨u, hu_mem⟩ ⟨hp1, hp2⟩
    have h2 := hδ'_lt ⟨(u : ℝ), hu_mem⟩ hu1.le (hu2.trans_le (min_le_right _ _))
    linarith [abs_sub_le (g t) (g ⟨(u : ℝ), hu_mem⟩) (v j.castSucc : ℝ),
      abs_sub_comm (g ⟨(u : ℝ), hu_mem⟩) (g t)]
  have hq0_r : (q 0 : ℝ) = 0 := by exact_mod_cast hq0
  have hq1_r : (q (Fin.last (k + 1)) : ℝ) = 1 := by exact_mod_cast hq1
  have hq_mono_r : StrictMono (fun i ↦ (q i : ℝ)) := fun _ _ h ↦ Rat.cast_lt.mpr (hq h)
  let lam : TimeChange01 := pwLinearTimeChange01 hs0 hs1 hs_mono hq0_r hq1_r hq_mono_r
  rw [Metric.mem_ball, dist_comm, SkorokhodD01.dist_eq]
  refine (skorokhodJ1Dist_le_cost (ratStepFun k q v) g lam).trans_lt
    ((skorokhodJ1Cost_le
      (fun t ↦ pwLinear01_sub_self_abs_le hs0 hs1 hs_mono hq0_r hq1_r hs_close t.2.1 t.2.2)
      fun t ↦ ?_).trans_lt r.2.2)
  rcases eq_or_lt_of_le t.2.2 with ht1 | ht_lt
  · rw [show t = 1 from Subtype.ext ht1, lam.map_one, ratStepFun_apply_one hq1 hq, abs_sub_comm]
    exact (ha_mem 0).1
  · rcases exists_mem_Ico_of_partition hs0 hs1 t.2.1 ht_lt with ⟨j, hj1, hj2⟩
    have hmaps := pwLinear01_maps_Ico hs_mono hq_mono_r hq0_r j hj1 hj2
    rw [ratStepFun_apply_of_mem_Ico hq1 hq j hmaps.1 hmaps.2, abs_sub_comm]
    exact hg_Ico j t hj1 hj2

private lemma measurableSet_ball_ratStepFun {k : ℕ} {q v : Fin (k + 2) → ℚ}
    (hq0 : q 0 = 0) (hq1 : q (Fin.last (k + 1)) = 1) (hq : StrictMono q) {r₀ : ℝ} :
    MeasurableSet[cylindricalMeasurableSpace] (Metric.ball (ratStepFun k q v) r₀) := by
  have heq : Metric.ball (ratStepFun k q v) r₀ =
      ⋃ (r : {r : ℚ // 0 < (r : ℝ) ∧ (r : ℝ) < r₀}) (δ : {δ : ℚ // 0 < (δ : ℝ)}),
        ⋂ m : ℕ, ⋃ a : {a : Fin (k + 2) → ℚ // IsGoodKnotApprox q r.1 δ.1 a},
          stepBallCylEvent v r.1 m a.1 := by
    ext g
    simp only [mem_iUnion, mem_iInter]
    exact ⟨mem_ball_ratStepFun_imp hq0 hq1 hq,
      fun ⟨r, δ, h⟩ ↦ imp_mem_ball_ratStepFun hq0 hq1 hq r δ h⟩
  rw [heq]
  exact MeasurableSet.iUnion fun r ↦ MeasurableSet.iUnion fun δ ↦
    MeasurableSet.iInter fun m ↦ MeasurableSet.iUnion fun a ↦
      measurableSet_stepBallCylEvent v r.1 m a.1

/-- On `(SkorokhodD01, d_{J_1})`, the Borel $\sigma$-algebra coincides with the cylindrical
$\sigma$-algebra generated by all coordinate evaluations. -/
theorem borel_eq_cylindricalMeasurableSpace :
    borel SkorokhodD01 = cylindricalMeasurableSpace := by
  refine le_antisymm ?_ ?_
  · let B : Set (Set SkorokhodD01) :=
      {U | ∃ h ∈ ratStepSet, ∃ r₀ : ℚ, 0 < r₀ ∧ U = Metric.ball h (r₀ : ℝ)}
    have hbasis : IsTopologicalBasis B := by
      refine isTopologicalBasis_of_isOpen_of_nhds
        (by rintro _ ⟨_, _, _, _, rfl⟩; exact Metric.isOpen_ball) fun f U hfU hU ↦ ?_
      rcases Metric.isOpen_iff.mp hU f hfU with ⟨ε, hε, hball⟩
      rcases dense_ratStepSet.exists_dist_lt f (show 0 < ε / 3 by linarith) with ⟨h, hh, hfh⟩
      rcases exists_rat_btwn (show ε / 3 < 2 * ε / 3 by linarith) with ⟨r₀, hr1, hr2⟩
      refine ⟨Metric.ball h (r₀ : ℝ),
        ⟨h, hh, r₀, by exact_mod_cast (by linarith : (0 : ℝ) < r₀), rfl⟩,
        by rw [Metric.mem_ball]; exact hfh.trans hr1, fun g hg ↦ hball ?_⟩
      rw [Metric.mem_ball] at hg ⊢
      calc dist g f ≤ dist g h + dist h f := dist_triangle g h f
        _ < (r₀ : ℝ) + ε / 3 := add_lt_add hg (dist_comm h f ▸ hfh)
        _ < ε := by linarith
    rw [borel_eq_generateFrom_of_subbasis hbasis.eq_generateFrom]
    refine MeasurableSpace.generateFrom_le ?_
    rintro _ ⟨_, ⟨k, q, v, hq0, hq1, hq, rfl⟩, r₀, _, rfl⟩
    exact measurableSet_ball_ratStepFun hq0 hq1 hq
  · exact iSup_le fun t ↦
      (measurable_iff_comap_le (m₁ := borel SkorokhodD01)).mp (measurable_eval t)

/-- The canonical `MeasurableSpace SkorokhodD01` instance coincides with
`SkorokhodD01.cylindricalMeasurableSpace`. -/
theorem instMeasurableSpace_eq_cylindricalMeasurableSpace :
    (inferInstance : MeasurableSpace SkorokhodD01) = cylindricalMeasurableSpace :=
  (BorelSpace.measurable_eq (α := SkorokhodD01)).trans borel_eq_cylindricalMeasurableSpace

/-- Uniqueness of Borel probability measures on `SkorokhodD01`: two probability measures agreeing
on all finite-dimensional cylinder sets over strictly increasing time grids `0 ≤ t₁ < ⋯ < t_n ≤ 1`
are equal. -/
theorem measure_eq_of_cylindrical {μ ν : Measure SkorokhodD01}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ), 1 ≤ n → ∀ (t : Fin n → I), StrictMono t →
      ∀ (B : Set (Fin n → ℝ)), MeasurableSet B →
        μ {f : SkorokhodD01 | (fun i ↦ f (t i)) ∈ B} =
          ν {f : SkorokhodD01 | (fun i ↦ f (t i)) ∈ B}) :
    μ = ν :=
  measure_eq_of_cylindrical_aux instMeasurableSpace_eq_cylindricalMeasurableSpace h

/-- Uniqueness of Borel probability measures on `SkorokhodD01` agreeing on all finite-dimensional
cylinder sets (without ordering restriction on the time tuple). -/
theorem measure_eq_of_fin_eval {μ ν : Measure SkorokhodD01}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ) (t : Fin n → I) (B : Set (Fin n → ℝ)), MeasurableSet B →
      μ {f : SkorokhodD01 | (fun i ↦ f (t i)) ∈ B} =
        ν {f : SkorokhodD01 | (fun i ↦ f (t i)) ∈ B}) :
    μ = ν :=
  measure_eq_of_cylindrical fun n _ t _ B hB ↦ h n t B hB

/-- Uniqueness of Borel probability measures on `SkorokhodD01` with identical finite-dimensional
pushforward distributions. -/
theorem measure_eq_of_map_eval {μ ν : Measure SkorokhodD01}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ) (t : Fin n → I),
      μ.map (fun f : SkorokhodD01 ↦ fun i ↦ f (t i)) =
        ν.map (fun f : SkorokhodD01 ↦ fun i ↦ f (t i))) :
    μ = ν :=
  measure_eq_of_map_eval_aux instMeasurableSpace_eq_cylindricalMeasurableSpace measurable_eval h

end BorelEqCylindrical

end SkorokhodD01

/-! ### Part 3: Cutoff Rescaling, Second-Countability, Cylindrical $\sigma$-Algebra, and Law
Uniqueness on $D([0, \infty), \mathbb{R})$ -/

namespace SkorokhodSpace

section CutoffRescaling

/-- Billingsley's 1-Lipschitz cutoff function $\psi_M(t) = \max(0, \min(1, M + 2 - t))$ on
$\mathbb{R}_{\ge 0}$, equal to `1` on $[0, M + 1]$ and `0` on $[M + 2, \infty)$. -/
noncomputable def cutoffFn (M : ℕ) (t : ℝ≥0) : ℝ :=
  max 0 (min 1 ((M : ℝ) + 2 - (t : ℝ)))

lemma cutoffFn_def (M : ℕ) (t : ℝ≥0) :
    cutoffFn M t = max 0 (min 1 ((M : ℝ) + 2 - (t : ℝ))) := by rfl

lemma cutoffFn_nonneg (M : ℕ) (t : ℝ≥0) : 0 ≤ cutoffFn M t := le_max_left _ _

lemma cutoffFn_le_one (M : ℕ) (t : ℝ≥0) : cutoffFn M t ≤ 1 := max_le zero_le_one (min_le_left _ _)

lemma cutoffFn_eq_one {M : ℕ} {t : ℝ≥0} (ht : (t : ℝ) ≤ (M : ℝ) + 1) : cutoffFn M t = 1 := by
  rw [cutoffFn_def, min_eq_left (by linarith), max_eq_right zero_le_one]

lemma cutoffFn_eq_zero {M : ℕ} {t : ℝ≥0} (ht : (M : ℝ) + 2 ≤ (t : ℝ)) : cutoffFn M t = 0 := by
  rw [cutoffFn_def, min_eq_right (by linarith), max_eq_left (by linarith)]

lemma abs_cutoffFn_sub_le (M : ℕ) (s t : ℝ≥0) :
    |cutoffFn M s - cutoffFn M t| ≤ |(s : ℝ) - (t : ℝ)| := by
  rw [cutoffFn_def, cutoffFn_def]
  set x : ℝ := (M : ℝ) + 2 - (s : ℝ)
  set y : ℝ := (M : ℝ) + 2 - (t : ℝ)
  have hmax : |max (0 : ℝ) (min 1 x) - max 0 (min 1 y)| ≤ |min 1 x - min 1 y| := by
    simpa [max_comm] using abs_max_sub_max_le_abs (min (1 : ℝ) x) (min 1 y) 0
  have hmin : |min (1 : ℝ) x - min 1 y| ≤ |x - y| := by
    simpa using abs_min_sub_min_le_max (1 : ℝ) x 1 y
  have hxy : |x - y| = |(s : ℝ) - (t : ℝ)| := by
    rw [show x - y = -((s : ℝ) - (t : ℝ)) by ring, abs_neg]
  exact (hmax.trans hmin).trans_eq hxy

@[continuity, fun_prop]
lemma continuous_cutoffFn (M : ℕ) : Continuous (cutoffFn M) := by
  unfold cutoffFn; fun_prop

private lemma isCadlagOnIcc_cutoffRescale (M : ℕ) (x : SkorokhodSpace ℝ) :
    IsCadlagOnIcc (fun u : I ↦
      (1 / ((M : ℝ) + 4)) * cutoffFn M (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))) *
        x (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ)))) := by
  let φ : I → ℝ≥0 := fun u ↦ Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))
  have hφ_cont : Continuous φ := by fun_prop
  have hφ_mono : StrictMono φ := fun u v huv ↦ by
    have hlt : ((M : ℝ) + 4) * (u : ℝ) < ((M : ℝ) + 4) * (v : ℝ) :=
      mul_lt_mul_of_pos_left huv (by positivity)
    exact (Real.toNNReal_lt_toNNReal_iff
      (lt_of_le_of_lt (mul_nonneg (by positivity) u.2.1) hlt)).mpr hlt
  have hxφ : IsCadlag (fun u : I ↦ x (φ u)) :=
    { isRightContinuous := fun u ↦ (x.isCadlag.isRightContinuous (φ u)).comp
        hφ_cont.continuousAt.continuousWithinAt fun _ hs ↦ hφ_mono hs
      tendsto_nhdsLT := fun u ↦ by
        rcases eq_or_lt_of_le (unitInterval.nonneg' (t := u)) with hu | _
        · refine ⟨x (φ 0), ?_⟩
          have hempty : Set.Iio (0 : I) = ∅ := by ext s; simp
          rw [← hu, nhdsWithin, hempty, Filter.principal_empty, inf_bot_eq]; exact tendsto_bot
        · rcases x.isCadlag.tendsto_nhdsLT (φ u) with ⟨L, hL⟩
          exact ⟨L, hL.comp (tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
            hφ_cont.continuousAt.continuousWithinAt
            (eventually_nhdsWithin_of_forall fun _ hs ↦ hφ_mono hs))⟩ }
  exact (isCadlagOnIcc_iff_isCadlag _).mpr
    ((show Continuous (fun u : I ↦ (1 / ((M : ℝ) + 4)) * cutoffFn M (φ u)) by fun_prop).isCadlag.mul
      hxφ)

/-- Billingsley's rescaled cutoff map $\rho_M : D([0, \infty), \mathbb{R}) \to \mathcal{D}[0, 1]$,
defined by $\rho_M(x)(u) = \frac{1}{M + 4} \psi_M((M + 4) u)\, x((M + 4) u)$. -/
noncomputable def cutoffRescale (M : ℕ) (x : SkorokhodSpace ℝ) : SkorokhodD01 :=
  ⟨fun u : I ↦
    (1 / ((M : ℝ) + 4)) * cutoffFn M (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))) *
      x (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))),
    isCadlagOnIcc_cutoffRescale M x⟩

@[simp, grind =]
lemma cutoffRescale_apply (M : ℕ) (x : SkorokhodSpace ℝ) (u : I) :
    cutoffRescale M x u =
      (1 / ((M : ℝ) + 4)) * cutoffFn M (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))) *
        x (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))) := by rfl

private noncomputable def restrictPiece (S a b : ℝ) (γ : TimeChange) (u : ℝ) : ℝ :=
  if u ≤ a then (γ (Real.toNNReal (S * u)) : ℝ) / S
  else b + (1 - b) / (1 - a) * (u - a)

private lemma restrictPiece_monotoneOn {S a b : ℝ} {γ : TimeChange} (hS : 0 < S)
    (ha1 : a < 1) (hb1 : b < 1) (hγa : (γ (Real.toNNReal (S * a)) : ℝ) = S * b) :
    MonotoneOn (restrictPiece S a b γ) (Set.Ici 0) := by
  intro u _ v _ huv; unfold restrictPiece
  have h1a : 0 < 1 - a := sub_pos.mpr ha1
  have h1b : 0 < 1 - b := sub_pos.mpr hb1
  split_ifs with h1 h2 h2
  · exact div_le_div_of_nonneg_right (NNReal.coe_le_coe.mpr
      (γ.monotone (Real.toNNReal_mono (mul_le_mul_of_nonneg_left huv hS.le)))) hS.le
  · have hle : (γ (Real.toNNReal (S * u)) : ℝ) / S ≤ b := (div_le_iff₀' hS).mpr
      ((NNReal.coe_le_coe.mpr
        (γ.monotone (Real.toNNReal_mono (mul_le_mul_of_nonneg_left h1 hS.le)))).trans_eq hγa)
    exact hle.trans (le_add_of_nonneg_right
      (mul_nonneg (div_nonneg h1b.le h1a.le) (sub_nonneg.mpr (le_of_not_ge h2))))
  · exact (h1 (huv.trans h2)).elim
  · gcongr

private lemma restrictPiece_mem_I {S a b : ℝ} {γ : TimeChange} (hS : 0 < S)
    (ha0 : 0 ≤ a) (ha1 : a < 1) (hb1 : b < 1)
    (hγa : (γ (Real.toNNReal (S * a)) : ℝ) = S * b) (u : I) :
    restrictPiece S a b γ u.1 ∈ I := by
  have hγ0 : γ 0 = 0 :=
    le_antisymm (by simpa using γ.monotone (zero_le : (0 : ℝ≥0) ≤ γ.symm 0)) zero_le
  have hmono := restrictPiece_monotoneOn hS ha1 hb1 hγa
  have h0 : restrictPiece S a b γ 0 = 0 := by simp [restrictPiece, ha0, hγ0]
  have h1 : restrictPiece S a b γ 1 = 1 := by
    simp only [restrictPiece, not_le.mpr ha1, ↓reduceIte,
      div_mul_cancel₀ _ (sub_pos.mpr ha1).ne']; ring
  exact ⟨h0.symm.trans_le (hmono le_rfl u.2.1 u.2.1), (hmono u.2.1 zero_le_one u.2.2).trans_eq h1⟩

private lemma restrictPiece_comp {S a b : ℝ} {γ : TimeChange} (hS : 0 < S)
    (ha1 : a < 1) (hb1 : b < 1) (hγa : (γ (Real.toNNReal (S * a)) : ℝ) = S * b) (u : I) :
    restrictPiece S b a γ.symm (restrictPiece S a b γ u.1) = u.1 := by
  unfold restrictPiece
  have h1a : 0 < 1 - a := sub_pos.mpr ha1
  have h1b : 0 < 1 - b := sub_pos.mpr hb1
  by_cases hu : u.1 ≤ a
  · have hfb : (γ (Real.toNNReal (S * u.1)) : ℝ) / S ≤ b := (div_le_iff₀' hS).mpr
      ((NNReal.coe_le_coe.mpr
        (γ.monotone (Real.toNNReal_mono (mul_le_mul_of_nonneg_left hu hS.le)))).trans_eq hγa)
    simp only [hu, hfb, ↓reduceIte]
    rw [show Real.toNNReal (S * ((γ (Real.toNNReal (S * u.1)) : ℝ) / S)) =
        γ (Real.toNNReal (S * u.1)) by rw [mul_div_cancel₀ _ hS.ne', Real.toNNReal_coe],
      γ.symm_apply_apply, Real.coe_toNNReal _ (mul_nonneg hS.le u.2.1),
      mul_div_cancel_left₀ _ hS.ne']
  · have hgt : b < b + (1 - b) / (1 - a) * (u.1 - a) :=
      lt_add_of_pos_right b (mul_pos (div_pos h1b h1a) (sub_pos.mpr (lt_of_not_ge hu)))
    simp only [hu, not_le.mpr hgt, ↓reduceIte]
    have h1a' := h1a.ne'; have h1b' := h1b.ne'; field_simp [h1a', h1b']; ring

private noncomputable def restrictTimeChange (M : ℕ) (γ : TimeChange)
    (hγ_lt : (γ ((M : ℝ≥0) + 3) : ℝ) < (M : ℝ) + 4) : TimeChange01 := by
  let S : ℝ := (M : ℝ) + 4; let T : ℝ≥0 := (M : ℝ≥0) + 3
  let a : ℝ := (T : ℝ) / S; let b : ℝ := (γ T : ℝ) / S
  have hS : 0 < S := by dsimp only [S]; positivity
  have ha0 : 0 ≤ a := div_nonneg (NNReal.coe_nonneg _) hS.le
  have ha1 : a < 1 := (div_lt_one hS).mpr (by dsimp only [S, T]; push_cast; linarith)
  have hb0 : 0 ≤ b := div_nonneg (NNReal.coe_nonneg _) hS.le
  have hb1 : b < 1 := (div_lt_one hS).mpr hγ_lt
  have hγa : (γ (Real.toNNReal (S * a)) : ℝ) = S * b := by
    rw [show Real.toNNReal (S * a) = T from NNReal.coe_injective (by
      rw [Real.coe_toNNReal _ (by positivity), mul_div_cancel₀ _ hS.ne'])]
    exact (mul_div_cancel₀ _ hS.ne').symm
  have hγsb : (γ.symm (Real.toNNReal (S * b)) : ℝ) = S * a := by
    rw [show Real.toNNReal (S * b) = γ T from NNReal.coe_injective (by
      rw [Real.coe_toNNReal _ (by positivity), mul_div_cancel₀ _ hS.ne']), γ.symm_apply_apply]
    exact (mul_div_cancel₀ _ hS.ne').symm
  exact SkorokhodD01.mkTimeChange01
    (fun u ↦ ⟨restrictPiece S a b γ u.1, restrictPiece_mem_I hS ha0 ha1 hb1 hγa u⟩)
    (fun v ↦ ⟨restrictPiece S b a γ.symm v.1, restrictPiece_mem_I hS hb0 hb1 ha1 hγsb v⟩)
    (fun u v h ↦ restrictPiece_monotoneOn hS ha1 hb1 hγa u.2.1 v.2.1 h)
    (fun u v h ↦ restrictPiece_monotoneOn hS hb1 ha1 hγsb u.2.1 v.2.1 h)
    (fun u ↦ Subtype.ext (restrictPiece_comp hS ha1 hb1 hγa u))
    (fun v ↦ Subtype.ext (restrictPiece_comp hS hb1 ha1 hγsb v))

/-- Each rescaled cutoff map `cutoffRescale M : SkorokhodSpace ℝ → SkorokhodD01` is continuous
with respect to the Skorokhod $J_1$ topologies. -/
@[continuity, fun_prop]
theorem continuous_cutoffRescale (M : ℕ) : Continuous (cutoffRescale M) := by
  rw [continuous_iff_continuousAt]
  intro x
  rw [ContinuousAt, Metric.tendsto_nhds]
  intro r₀ hr₀
  let S : ℝ := (M : ℝ) + 4; let T : ℝ≥0 := (M : ℝ≥0) + 3
  have hS : 0 < S := by dsimp only [S]; positivity
  let r : ℝ := S * r₀; have hr : 0 < r := mul_pos hS hr₀
  rcases (Metric.isBounded_iff_subset_closedBall (0 : ℝ)).mp
      (x.isBounded_image_Iic ((M : ℝ≥0) + 4)) with ⟨B₀, hB₀⟩
  let B : ℝ := max B₀ 0
  have hB : ∀ t ≤ (M : ℝ≥0) + 4, |x t| ≤ B := fun t ht ↦ by
    have h1 := Metric.mem_closedBall.mp (hB₀ ⟨t, ht, rfl⟩)
    rw [Real.dist_eq, sub_zero] at h1; exact h1.trans (le_max_left B₀ 0)
  let η : ℝ := min (r / (2 * (B + 1))) (1 / 2)
  have hη : 0 < η := lt_min (div_pos hr (by linarith [le_max_right B₀ 0])) (by norm_num)
  filter_upwards [(nhds_hasBasis x).mem_of_mem (i := (T, η)) hη] with y ⟨γ, hγ⟩
  have hdt_of : ∀ {t : ℝ≥0}, t ≤ T → |(γ t : ℝ) - (t : ℝ)| ≤ η := fun ht ↦
    ((abs_coe_sub_le_timeDistortion γ ht).trans (timeDistortion_le_skorokhodCostAt x y T γ)).trans
      hγ.le
  have hγT_dist : |(γ T : ℝ) - (T : ℝ)| < η :=
    (abs_coe_sub_le_timeDistortion γ le_rfl).trans_lt
      ((timeDistortion_le_skorokhodCostAt x y T γ).trans_lt hγ)
  have hT_coe : (T : ℝ) = (M : ℝ) + 3 := by dsimp only [T]; push_cast; rfl
  have hη_half : η ≤ 1 / 2 := min_le_right _ _
  have hγT_gt : (M : ℝ) + 2 < (γ T : ℝ) := by linarith [(abs_lt.mp hγT_dist).1]
  have hγT_lt : (γ T : ℝ) < S := by linarith [(abs_lt.mp hγT_dist).2]
  let lam : TimeChange01 := restrictTimeChange M γ hγT_lt
  have hlam_eq : ∀ u : I, (lam u : ℝ) = restrictPiece S ((T : ℝ) / S) ((γ T : ℝ) / S) γ u.1 :=
    fun _ ↦ rfl
  have hη_r : η ≤ r / (2 * (B + 1)) := min_le_left _ _
  have hη_r2 : η ≤ r / 2 :=
    hη_r.trans (div_le_div_of_nonneg_left hr.le (by positivity) (by linarith [le_max_right B₀ 0]))
  rw [dist_comm, SkorokhodD01.dist_eq]
  refine (skorokhodJ1Dist_le_cost (cutoffRescale M x) (cutoffRescale M y) lam).trans_lt
    ((skorokhodJ1Cost_le (fun u ↦ ?_) (fun u ↦ ?_)).trans_lt (half_lt_self hr₀))
  · rw [hlam_eq u, restrictPiece]
    split_ifs with hu
    · let t : ℝ≥0 := Real.toNNReal (S * (u : ℝ))
      have ht_coe : (t : ℝ) = S * (u : ℝ) := Real.coe_toNNReal _ (mul_nonneg hS.le u.2.1)
      have ht_le : t ≤ T := by rw [← NNReal.coe_le_coe, ht_coe]; exact (le_div_iff₀' hS).mp hu
      rw [show (γ t : ℝ) / S - (u : ℝ) = ((γ t : ℝ) - (t : ℝ)) / S by
          rw [ht_coe]; field_simp [hS.ne'], abs_div, abs_of_pos hS]
      exact (div_le_div_of_nonneg_right ((hdt_of ht_le).trans hη_r2) hS.le).trans_eq
        (by dsimp only [r]; field_simp [hS.ne'])
    · have ha1 : 1 - (T : ℝ) / S = 1 / S := by
        rw [hT_coe]; dsimp only [S]; field_simp [hS.ne']; ring
      rw [show (γ T : ℝ) / S + (1 - (γ T : ℝ) / S) / (1 - (T : ℝ) / S) *
            ((u : ℝ) - (T : ℝ) / S) - (u : ℝ) = (1 - (u : ℝ)) * ((γ T : ℝ) - (T : ℝ)) by
          rw [ha1]; field_simp [hS.ne']; rw [hT_coe]; dsimp only [S]; ring,
        abs_mul, abs_of_nonneg (sub_nonneg.mpr u.2.2)]
      exact (mul_le_mul (by linarith [lt_of_not_ge hu, ha1])
        (hγT_dist.le.trans hη_r2) (abs_nonneg _) (by positivity)).trans_eq
        (by dsimp only [r]; field_simp [hS.ne'])
  · let t : ℝ≥0 := Real.toNNReal (S * (u : ℝ))
    have ht_coe : (t : ℝ) = S * (u : ℝ) := Real.coe_toNNReal _ (mul_nonneg hS.le u.2.1)
    by_cases hu : (u : ℝ) ≤ (T : ℝ) / S
    · have ht_le : t ≤ T := by rw [← NNReal.coe_le_coe, ht_coe]; exact (le_div_iff₀' hS).mp hu
      have hlam_t : Real.toNNReal (S * (lam u : ℝ)) = γ t := NNReal.coe_injective (by
        simp only [hlam_eq u, restrictPiece, hu, ↓reduceIte, mul_div_cancel₀ _ hS.ne',
          Real.coe_toNNReal _ (NNReal.coe_nonneg _), t])
      simp only [cutoffRescale_apply, show (M : ℝ) + 4 = S from rfl, hlam_t]
      change |(1 / S) * cutoffFn M (γ t) * x (γ t) - (1 / S) * cutoffFn M t * y t| ≤ r₀ / 2
      rw [show (1 / S) * cutoffFn M (γ t) * x (γ t) - (1 / S) * cutoffFn M t * y t =
          (1 / S) * ((cutoffFn M (γ t) - cutoffFn M t) * x (γ t) +
            cutoffFn M t * (x (γ t) - y t)) by ring, abs_mul, abs_of_pos (one_div_pos.mpr hS)]
      have hγt_le : γ t ≤ (M : ℝ≥0) + 4 :=
        (γ.monotone ht_le).trans (NNReal.coe_le_coe.mp (by simpa [S] using hγT_lt.le))
      have hxy : |x (γ t) - y t| ≤ η := by
        simpa [Real.dist_eq] using ((dist_le_distSupAt x y γ ht_le).trans
          (distSupAt_le_skorokhodCostAt x y T γ)).trans hγ.le
      have hinner : |(cutoffFn M (γ t) - cutoffFn M t) * x (γ t) +
          cutoffFn M t * (x (γ t) - y t)| ≤ (B + 1) * η :=
        ((abs_add_le _ _).trans_eq (by rw [abs_mul, abs_mul])).trans <|
          (add_le_add
            (mul_le_mul ((abs_cutoffFn_sub_le M (γ t) t).trans (hdt_of ht_le)) (hB (γ t) hγt_le)
              (abs_nonneg _) hη.le)
            (mul_le_mul (by rw [abs_of_nonneg (cutoffFn_nonneg M t)]; exact cutoffFn_le_one M t)
              hxy (abs_nonneg _) zero_le_one)).trans_eq (by ring)
      have hBη : (B + 1) * η ≤ r / 2 :=
        (mul_le_mul_of_nonneg_left hη_r (by linarith [le_max_right B₀ 0])).trans_eq
          (by field_simp [show B + 1 ≠ 0 by linarith [le_max_right B₀ 0]])
      exact (mul_le_mul_of_nonneg_left (hinner.trans hBη) (by positivity)).trans_eq
        (by dsimp only [r]; field_simp [hS.ne'])
    · have ht_gt : (M : ℝ) + 2 ≤ (t : ℝ) := by
        have := (div_lt_iff₀' hS).mp (lt_of_not_ge hu); rw [ht_coe]; linarith
      have hlam_ge : (M : ℝ) + 2 ≤ (Real.toNNReal (S * (lam u : ℝ)) : ℝ) := by
        rw [Real.coe_toNNReal _ (mul_nonneg hS.le (lam u).2.1), hlam_eq u, restrictPiece]
        simp only [hu, ↓reduceIte]
        have hge : (γ T : ℝ) / S ≤ (γ T : ℝ) / S +
            (1 - (γ T : ℝ) / S) / (1 - (T : ℝ) / S) * ((u : ℝ) - (T : ℝ) / S) :=
          le_add_of_nonneg_right (mul_nonneg
            (div_nonneg (sub_nonneg.mpr ((div_le_one hS).mpr hγT_lt.le))
              (sub_nonneg.mpr ((div_le_one hS).mpr (by rw [hT_coe]; dsimp only [S]; linarith))))
            (sub_nonneg.mpr (le_of_not_ge hu)))
        exact hγT_gt.le.trans <| (mul_div_cancel₀ _ hS.ne').symm.trans_le
          (mul_le_mul_of_nonneg_left hge hS.le)
      simp only [cutoffRescale_apply, show (M : ℝ) + 4 = S from rfl]
      change |(1 / S) * cutoffFn M _ * x _ - (1 / S) * cutoffFn M t * y t| ≤ r₀ / 2
      rw [cutoffFn_eq_zero hlam_ge, cutoffFn_eq_zero ht_gt]; simpa using (half_pos hr₀).le

private noncomputable def extendTimeChange (M : ℕ) (lam : TimeChange01) : TimeChange := by
  let S : ℝ≥0 := (M : ℝ≥0) + 4
  have hS : (0 : ℝ) < (S : ℝ) := by dsimp only [S]; positivity
  let mkFun : TimeChange01 → ℝ≥0 → ℝ≥0 := fun mu t ↦
    if t ≤ S then S * Real.toNNReal (mu (Set.projIcc 0 1 zero_le_one ((t : ℝ) / (S : ℝ))) : ℝ)
    else t
  have hleS : ∀ (mu : TimeChange01) (t : ℝ≥0),
      S * Real.toNNReal (mu (Set.projIcc 0 1 zero_le_one ((t : ℝ) / (S : ℝ))) : ℝ) ≤ S :=
    fun mu _ ↦ by
      simpa using mul_le_mul_of_nonneg_left (Real.toNNReal_le_one.mpr (mu _).2.2)
        (zero_le : (0 : ℝ≥0) ≤ S)
  have hmono : ∀ mu : TimeChange01, Monotone (mkFun mu) := fun mu s t hst ↦ by
    dsimp only [mkFun]; split_ifs with h1 h2 h2
    · exact mul_le_mul_of_nonneg_left (Real.toNNReal_mono (Subtype.coe_le_coe.mpr
        (mu.monotone (Set.monotone_projIcc zero_le_one
          (div_le_div_of_nonneg_right (NNReal.coe_le_coe.mpr hst) hS.le))))) zero_le
    · exact (hleS mu s).trans (le_of_not_ge h2)
    · exact (h1 (hst.trans h2)).elim
    · exact hst
  have hinv : ∀ mu : TimeChange01, ∀ t : ℝ≥0, mkFun mu⁻¹ (mkFun mu t) = t := fun mu t ↦ by
    dsimp only [mkFun]
    by_cases ht : t ≤ S
    · simp only [ht, hleS mu t, ↓reduceIte]
      have ht_mem : (t : ℝ) / (S : ℝ) ∈ I :=
        ⟨div_nonneg (NNReal.coe_nonneg t) hS.le, (div_le_one hS).mpr (NNReal.coe_le_coe.mpr ht)⟩
      let u : I := Set.projIcc 0 1 zero_le_one ((t : ℝ) / (S : ℝ))
      have hdiv : ((S * Real.toNNReal (mu u : ℝ) : ℝ≥0) : ℝ) / (S : ℝ) = (mu u : ℝ) := by
        rw [NNReal.coe_mul, Real.coe_toNNReal _ (mu u).2.1, mul_div_cancel_left₀ _ hS.ne']
      apply NNReal.coe_injective
      change ((S * Real.toNNReal (mu⁻¹ (Set.projIcc 0 1 zero_le_one
        (((S * Real.toNNReal (mu u : ℝ) : ℝ≥0) : ℝ) / (S : ℝ))) : ℝ) : ℝ≥0) : ℝ) = (t : ℝ)
      rw [hdiv, Set.projIcc_of_mem zero_le_one (mu u).2, Subtype.coe_eta,
        TimeChange01.inv_apply_apply]
      dsimp only [u]
      rw [Set.projIcc_of_mem zero_le_one ht_mem, NNReal.coe_mul, Real.coe_toNNReal _ ht_mem.1,
        mul_div_cancel₀ _ hS.ne']
    · simp only [ht, ↓reduceIte]
  exact
    { toFun := mkFun lam, invFun := mkFun lam⁻¹, left_inv := hinv lam
      right_inv := fun t ↦ by simpa using hinv lam⁻¹ t
      map_rel_iff' := fun {s t} ↦
        ⟨fun h ↦ by simpa [hinv lam s, hinv lam t] using hmono lam⁻¹ h, fun h ↦ hmono lam h⟩ }

/-- The Skorokhod $J_1$ topology on `SkorokhodSpace ℝ` is induced by the countable family of
rescaled cutoff maps `fun x M ↦ cutoffRescale M x : SkorokhodSpace ℝ → (ℕ → SkorokhodD01)`. -/
theorem isInducing_cutoffRescale :
    Topology.IsInducing (fun (x : SkorokhodSpace ℝ) (M : ℕ) ↦ cutoffRescale M x) := by
  rw [Topology.isInducing_iff_nhds]
  intro x
  refine le_antisymm (continuous_pi continuous_cutoffRescale).continuousAt.tendsto.le_comap ?_
  rw [(nhds_hasBasis x).ge_iff]
  rintro ⟨T, ε⟩ hε
  rcases exists_nat_ge T with ⟨M, hM⟩
  let S : ℝ := (M : ℝ) + 4; have hS : 0 < S := by dsimp only [S]; positivity
  let r : ℝ := min ε 1; have hr : 0 < r := lt_min hε zero_lt_one
  refine Filter.mem_comap.mpr ⟨(Function.eval M) ⁻¹' Metric.ball (cutoffRescale M x) (r / S),
    (continuous_apply M).continuousAt.preimage_mem_nhds (Metric.ball_mem_nhds _ (div_pos hr hS)),
    fun y hy ↦ ?_⟩
  have hdist : skorokhodJ1Dist (cutoffRescale M x) (cutoffRescale M y) < r / S := by
    simpa [mem_preimage, Function.eval, Metric.mem_ball, dist_comm, SkorokhodD01.dist_eq] using hy
  let c : ℝ := (S * skorokhodJ1Dist (cutoffRescale M x) (cutoffRescale M y) + r) / 2
  have hSr : S * skorokhodJ1Dist (cutoffRescale M x) (cutoffRescale M y) < r :=
    (lt_div_iff₀' hS).mp hdist
  have hc_lt : c < r := by dsimp only [c]; linarith
  rcases exists_timeChange01_skorokhodJ1Cost_lt
      (show skorokhodJ1Dist (cutoffRescale M x) (cutoffRescale M y) < c / S by
        rw [lt_div_iff₀' hS]; dsimp only [c]; linarith) with ⟨lam, hlam⟩
  let γ : TimeChange := extendTimeChange M lam
  have hstep : ∀ t ≤ T, |(γ t : ℝ) - (t : ℝ)| ≤ c ∧ dist (x (γ t)) (y t) ≤ c := fun t ht ↦ by
    have htM : (t : ℝ) ≤ (M : ℝ) := by exact_mod_cast ht.trans hM
    have htS : t ≤ (M : ℝ≥0) + 4 := (ht.trans hM).trans (le_add_of_nonneg_right zero_le)
    have hu_mem : (t : ℝ) / S ∈ I := ⟨div_nonneg (NNReal.coe_nonneg t) hS.le,
      (div_le_one hS).mpr (by linarith)⟩
    let u : I := ⟨(t : ℝ) / S, hu_mem⟩
    have hγt : (γ t : ℝ) = S * (lam u : ℝ) := by
      change ((if t ≤ (M : ℝ≥0) + 4 then ((M : ℝ≥0) + 4) *
        Real.toNNReal (lam (Set.projIcc 0 1 zero_le_one ((t : ℝ) / (((M : ℝ≥0) + 4 : ℝ≥0) : ℝ)))
          : ℝ) else t : ℝ≥0) : ℝ) = S * (lam u : ℝ)
      have hS_coe : (((M : ℝ≥0) + 4 : ℝ≥0) : ℝ) = S := by dsimp only [S]; push_cast; rfl
      simp only [htS, ↓reduceIte, NNReal.coe_mul, hS_coe, Real.coe_toNNReal _ (lam _).2.1,
        Set.projIcc_of_mem zero_le_one hu_mem, u]
    have htd : |(γ t : ℝ) - (t : ℝ)| ≤ c := by
      rw [show (γ t : ℝ) - (t : ℝ) = S * ((lam u : ℝ) - (u : ℝ)) by
          rw [hγt]; dsimp only [u]; field_simp [hS.ne'], abs_mul, abs_of_pos hS]
      exact (mul_le_mul_of_nonneg_left
        ((abs_timeChange_sub_le_skorokhodJ1Cost _ _ lam u).trans hlam.le) hS.le).trans_eq
        (mul_div_cancel₀ c hS.ne')
    refine ⟨htd, ?_⟩
    have hSu : Real.toNNReal (S * (u : ℝ)) = t := NNReal.coe_injective (by
      rw [Real.coe_toNNReal _ (mul_nonneg hS.le u.2.1), mul_div_cancel₀ _ hS.ne'])
    have hSlam : Real.toNNReal (S * (lam u : ℝ)) = γ t := NNReal.coe_injective (by
      rw [Real.coe_toNNReal _ (mul_nonneg hS.le (lam u).2.1), hγt])
    have hval :=
      (abs_apply_sub_le_skorokhodJ1Cost (cutoffRescale M x) (cutoffRescale M y) lam u).trans hlam.le
    simp only [cutoffRescale_apply, show (M : ℝ) + 4 = S from rfl, hSu, hSlam,
      cutoffFn_eq_one (by linarith : (t : ℝ) ≤ (M : ℝ) + 1),
      cutoffFn_eq_one (by linarith [(abs_le.mp htd).2, hc_lt.trans_le (min_le_right ε 1)] :
        (γ t : ℝ) ≤ (M : ℝ) + 1), mul_one] at hval
    rw [show (1 / S) * x (γ t) - (1 / S) * y t = (1 / S) * (x (γ t) - y t) by ring,
      abs_mul, abs_of_pos (one_div_pos.mpr hS)] at hval
    rw [Real.dist_eq]
    have hmul := mul_le_mul_of_nonneg_left hval hS.le
    rwa [← mul_assoc, mul_one_div_cancel hS.ne', one_mul, mul_div_cancel₀ c hS.ne'] at hmul
  exact ⟨γ, (skorokhodCostAt_le_iff.mpr ⟨timeDistortion_le fun t ht ↦ (hstep t ht).1,
    distSupAt_le fun t ht ↦ (hstep t ht).2⟩).trans_lt (hc_lt.trans_le (min_le_left ε 1))⟩

/-- The Skorokhod $J_1$ topology on `SkorokhodSpace ℝ` equals the initial topology induced by the
countable family of rescaled cutoff maps `cutoffRescale M`. -/
theorem topology_eq_induced_cutoffRescale :
    (inferInstance : TopologicalSpace (SkorokhodSpace ℝ)) =
      TopologicalSpace.induced (fun (x : SkorokhodSpace ℝ) (M : ℕ) ↦ cutoffRescale M x)
        inferInstance :=
  isInducing_cutoffRescale.eq_induced

/-- Endowed with its Skorokhod $J_1$ topology, the half-line Skorokhod space `SkorokhodSpace ℝ` is
second-countable (and hence separable). -/
instance instSecondCountableTopology : SecondCountableTopology (SkorokhodSpace ℝ) :=
  isInducing_cutoffRescale.secondCountableTopology

end CutoffRescaling

section HalfLineBorelAndUniqueness

/-- The cylindrical $\sigma$-algebra on `SkorokhodSpace ℝ`, generated by all coordinate evaluation
maps $x \mapsto x(t)$ for $t \in \mathbb{R}_{\ge 0}$. Declared as a `def` (never an `instance`) to
avoid typeclass diamonds with the canonical Borel measurable space
`SkorokhodSpace.instMeasurableSpace`. -/
@[instance_reducible]
def cylindricalMeasurableSpace : MeasurableSpace (SkorokhodSpace ℝ) :=
  ⨆ t : ℝ≥0, MeasurableSpace.comap (fun x : SkorokhodSpace ℝ ↦ x t) inferInstance

lemma cylindricalMeasurableSpace_def :
    cylindricalMeasurableSpace =
      ⨆ t : ℝ≥0, MeasurableSpace.comap (fun x : SkorokhodSpace ℝ ↦ x t) inferInstance := by rfl

/-- Every coordinate evaluation functional $x \mapsto x(t)$ ($t \in \mathbb{R}_{\ge 0}$) is Borel
measurable on `SkorokhodSpace ℝ`. -/
@[fun_prop]
theorem measurable_eval (t : ℝ≥0) : Measurable (fun x : SkorokhodSpace ℝ ↦ x t) := by
  rcases exists_nat_ge t with ⟨M, hM⟩
  have hMt : (t : ℝ) ≤ (M : ℝ) := by exact_mod_cast hM
  let S : ℝ := (M : ℝ) + 4; have hS : 0 < S := by dsimp only [S]; positivity
  let u₀ : I := ⟨(t : ℝ) / S, div_nonneg (NNReal.coe_nonneg t) hS.le,
    (div_le_one hS).mpr (by linarith)⟩
  have heq : (fun x : SkorokhodSpace ℝ ↦ x t) = fun x ↦ S * (cutoffRescale M x u₀) := by
    ext x
    have hSu : Real.toNNReal (S * (u₀ : ℝ)) = t := NNReal.coe_injective (by
      rw [Real.coe_toNNReal _ (mul_nonneg hS.le u₀.2.1), mul_div_cancel₀ _ hS.ne'])
    simp only [cutoffRescale_apply, show (M : ℝ) + 4 = S from rfl, hSu,
      cutoffFn_eq_one (by linarith : (t : ℝ) ≤ (M : ℝ) + 1), mul_one]
    field_simp [hS.ne']
  rw [heq]
  exact measurable_const.mul ((SkorokhodD01.measurable_eval u₀).comp
    (continuous_cutoffRescale M).measurable)

private lemma measurable_const_mul_eval_cylindrical (c : ℝ) (t : ℝ≥0) :
    @Measurable (SkorokhodSpace ℝ) ℝ cylindricalMeasurableSpace inferInstance
      (fun x : SkorokhodSpace ℝ ↦ c * x t) :=
  let _ : MeasurableSpace (SkorokhodSpace ℝ) := cylindricalMeasurableSpace
  measurable_const.mul (Measurable.of_comap_le
    (le_iSup (fun s : ℝ≥0 ↦ MeasurableSpace.comap (fun x : SkorokhodSpace ℝ ↦ x s) inferInstance)
      t))

/-- On `SkorokhodSpace ℝ` endowed with its Skorokhod $J_1$ topology, the Borel $\sigma$-algebra
coincides with the cylindrical $\sigma$-algebra generated by all coordinate evaluations. -/
theorem borel_eq_cylindricalMeasurableSpace :
    borel (SkorokhodSpace ℝ) = cylindricalMeasurableSpace := by
  refine le_antisymm ?_ (iSup_le fun t ↦
    (measurable_iff_comap_le (m₁ := borel (SkorokhodSpace ℝ))).mp (measurable_eval t))
  have hborel_comap : borel (SkorokhodSpace ℝ) =
      MeasurableSpace.comap (fun x M ↦ cutoffRescale M x) (borel (ℕ → SkorokhodD01)) := by
    change @borel (SkorokhodSpace ℝ) inferInstance = _
    rw [topology_eq_induced_cutoffRescale]; exact borel_comap
  have hpi : borel (ℕ → SkorokhodD01) =
      ⨆ M : ℕ, MeasurableSpace.comap (fun f : ℕ → SkorokhodD01 ↦ f M) (borel SkorokhodD01) := by
    rw [← BorelSpace.measurable_eq (α := ℕ → SkorokhodD01)]; rfl
  rw [hborel_comap, hpi, MeasurableSpace.comap_iSup]
  refine iSup_le fun M ↦ ?_
  rw [MeasurableSpace.comap_comp, SkorokhodD01.borel_eq_cylindricalMeasurableSpace,
    SkorokhodD01.cylindricalMeasurableSpace_def, MeasurableSpace.comap_iSup]
  refine iSup_le fun u ↦ ?_
  rw [MeasurableSpace.comap_comp]
  exact (@measurable_iff_comap_le (SkorokhodSpace ℝ) ℝ cylindricalMeasurableSpace inferInstance
    _).mp (measurable_const_mul_eval_cylindrical
      ((1 / ((M : ℝ) + 4)) * cutoffFn M (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))))
      (Real.toNNReal (((M : ℝ) + 4) * (u : ℝ))))

/-- The canonical `MeasurableSpace (SkorokhodSpace ℝ)` instance coincides with
`SkorokhodSpace.cylindricalMeasurableSpace`. -/
theorem instMeasurableSpace_eq_cylindricalMeasurableSpace :
    (inferInstance : MeasurableSpace (SkorokhodSpace ℝ)) = cylindricalMeasurableSpace :=
  (BorelSpace.measurable_eq (α := SkorokhodSpace ℝ)).trans borel_eq_cylindricalMeasurableSpace

/-- Uniqueness of Borel probability measures on `SkorokhodSpace ℝ`: two probability measures
agreeing on all finite-dimensional cylinder sets over strictly increasing time grids
`0 ≤ t₁ < ⋯ < t_n` in $\mathbb{R}_{\ge 0}$ are equal. -/
theorem measure_eq_of_cylindrical {μ ν : Measure (SkorokhodSpace ℝ)}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ), 1 ≤ n → ∀ (t : Fin n → ℝ≥0), StrictMono t →
      ∀ (B : Set (Fin n → ℝ)), MeasurableSet B →
        μ {x : SkorokhodSpace ℝ | (fun i ↦ x (t i)) ∈ B} =
          ν {x : SkorokhodSpace ℝ | (fun i ↦ x (t i)) ∈ B}) :
    μ = ν :=
  measure_eq_of_cylindrical_aux instMeasurableSpace_eq_cylindricalMeasurableSpace h

/-- Uniqueness of Borel probability measures on `SkorokhodSpace ℝ` agreeing on all
finite-dimensional cylinder sets (without ordering restriction on the time tuple). -/
theorem measure_eq_of_fin_eval {μ ν : Measure (SkorokhodSpace ℝ)}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ) (t : Fin n → ℝ≥0) (B : Set (Fin n → ℝ)), MeasurableSet B →
      μ {x : SkorokhodSpace ℝ | (fun i ↦ x (t i)) ∈ B} =
        ν {x : SkorokhodSpace ℝ | (fun i ↦ x (t i)) ∈ B}) :
    μ = ν :=
  measure_eq_of_cylindrical fun n _ t _ B hB ↦ h n t B hB

/-- Uniqueness of Borel probability measures on `SkorokhodSpace ℝ` with identical
finite-dimensional pushforward distributions. -/
theorem measure_eq_of_map_eval {μ ν : Measure (SkorokhodSpace ℝ)}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ (n : ℕ) (t : Fin n → ℝ≥0),
      μ.map (fun x : SkorokhodSpace ℝ ↦ fun i ↦ x (t i)) =
        ν.map (fun x : SkorokhodSpace ℝ ↦ fun i ↦ x (t i))) :
    μ = ν :=
  measure_eq_of_map_eval_aux instMeasurableSpace_eq_cylindricalMeasurableSpace measurable_eval h

end HalfLineBorelAndUniqueness

end SkorokhodSpace

end ProbabilityTheory
