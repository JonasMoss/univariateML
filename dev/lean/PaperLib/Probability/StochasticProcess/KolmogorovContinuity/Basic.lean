module

public import Mathlib.Probability.Process.Kolmogorov
public import Mathlib.Topology.MetricSpace.HolderNorm

import TauCeti.Topology.MetricSpace.Holder

/-!
# Subset and Local Hölder Regularity and Kolmogorov Process Restriction

This module develops subset and local Hölder continuity predicates (`MemHolderOn`,
`MemHolderLocally`), compact upgrading and horizon characterizations on `ℝ≥0`, strict separation
witnesses distinguishing local from global Hölder regularity, and Lipschitz/isometric pullbacks and
subset restrictions of Kolmogorov processes (`IsKolmogorovProcess`, `IsAEKolmogorovProcess`).

## Main declarations

* `MemHolderOn`, `memHolderOn_def`, `memHolderOn_iff`: subset `r`-Hölder continuity predicate and
  characterizations.
* `MemHolderLocally`, `memHolderLocally_def`, `memHolderLocally_iff`: local `r`-Hölder continuity
  predicate and characterizations.
* `MemHolderOn.mono`, `MemHolderOn.continuousOn`, `MemHolderLocally.continuous`,
  `MemHolderOn.of_le`, `memHolderLocally_iff_ball`, `MemHolderLocally.of_le`,
  `MemHolderLocally.memHolderOn_of_isCompact`, `memHolderLocally_nnreal_iff`: functoriality,
  exponent monotonicity, compact upgrading, and horizon characterization on `ℝ≥0`.
* `exists_memHolderLocally_not_memHolder_and_not`: nontrivial witness separating `MemHolderLocally`
  from `MemHolder` and exhibiting a non-locally-Hölder map on `ℝ≥0 → ℝ`.
* `ProbabilityTheory.IsKolmogorovProcess.comp_lipschitzWith`,
  `ProbabilityTheory.IsAEKolmogorovProcess.comp_lipschitzWith`,
  `ProbabilityTheory.IsKolmogorovProcess.restrict`,
  `ProbabilityTheory.IsAEKolmogorovProcess.restrict`: Lipschitz pullbacks and subset restrictions
  of Kolmogorov and a.e. Kolmogorov processes.
-/

@[expose] public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Real Topology

/-! ### Subset and local Hölder regularity -/

section HolderRegularity
variable {T E : Type*}

section PseudoEMetric
variable [PseudoEMetricSpace T] [PseudoEMetricSpace E]

/-- `f : T → E` is `r`-Hölder continuous on `s : Set T` if `HolderOnWith C r f s` holds for
some `C : ℝ≥0`. -/
def MemHolderOn (r : ℝ≥0) (f : T → E) (s : Set T) : Prop := ∃ C : ℝ≥0, HolderOnWith C r f s

/-- Unfolded characterization of `MemHolderOn`. -/
theorem memHolderOn_def (r : ℝ≥0) (f : T → E) (s : Set T) :
    MemHolderOn r f s = ∃ C : ℝ≥0, HolderOnWith C r f s := rfl

/-- Equivalence characterization of `MemHolderOn`. -/
@[simp, grind =] theorem memHolderOn_iff {r : ℝ≥0} {f : T → E} {s : Set T} :
    MemHolderOn r f s ↔ ∃ C : ℝ≥0, HolderOnWith C r f s := Iff.rfl

/-- `f : T → E` is locally `r`-Hölder continuous if every `t : T` admits `U ∈ 𝓝 t` with
`MemHolderOn r f U`. -/
def MemHolderLocally (r : ℝ≥0) (f : T → E) : Prop := ∀ t : T, ∃ U ∈ 𝓝 t, MemHolderOn r f U

/-- Unfolded characterization of `MemHolderLocally`. -/
theorem memHolderLocally_def (r : ℝ≥0) (f : T → E) :
    MemHolderLocally r f = ∀ t : T, ∃ U ∈ 𝓝 t, MemHolderOn r f U := rfl

/-- Equivalence characterization of `MemHolderLocally`. -/
@[simp, grind =] theorem memHolderLocally_iff {r : ℝ≥0} {f : T → E} :
    MemHolderLocally r f ↔ ∀ t : T, ∃ U ∈ 𝓝 t, MemHolderOn r f U := Iff.rfl

/-- `MemHolderOn` is downward-closed with respect to subset inclusion. -/
theorem MemHolderOn.mono {r : ℝ≥0} {f : T → E} {s u : Set T}
    (hf : MemHolderOn r f s) (hus : u ⊆ s) : MemHolderOn r f u :=
  let ⟨C, hC⟩ := hf; ⟨C, hC.mono hus⟩

/-- Every map that is `r`-Hölder on `s` with `0 < r` is continuous on `s`. -/
theorem MemHolderOn.continuousOn {r : ℝ≥0} {f : T → E} {s : Set T}
    (hf : MemHolderOn r f s) (hr : 0 < r) : ContinuousOn f s :=
  let ⟨_, hC⟩ := hf; hC.continuousOn hr

/-- Every locally `r`-Hölder map with `0 < r` is continuous. -/
theorem MemHolderLocally.continuous {r : ℝ≥0} {f : T → E} (hf : MemHolderLocally r f) (hr : 0 < r) :
    Continuous f :=
  continuous_iff_continuousAt.mpr fun t ↦
    let ⟨_, hU, hUf⟩ := hf t; (hUf.continuousOn hr).continuousAt hU
end PseudoEMetric

section PseudoMetric
variable [PseudoMetricSpace T] [PseudoMetricSpace E]

/-- On a bounded subset of a pseudometric space, `MemHolderOn` is downward-closed in the
exponent. -/
theorem MemHolderOn.of_le {r s : ℝ≥0} {f : T → E} {A : Set T}
    (hf : MemHolderOn r f A) (hsr : s ≤ r) (hA : Bornology.IsBounded A) : MemHolderOn s f A :=
  HolderOnWith.exists_holderOnWith_of_le hf hsr hA

/-- Metric-ball characterization of `MemHolderLocally`. -/
theorem memHolderLocally_iff_ball {r : ℝ≥0} {f : T → E} :
    MemHolderLocally r f ↔ ∀ t : T, ∃ ρ > 0, MemHolderOn r f (Metric.ball t ρ) :=
  ⟨fun hf t ↦ let ⟨_, hU, hUf⟩ := hf t; let ⟨ρ, hρ, hρU⟩ := Metric.mem_nhds_iff.mp hU
    ⟨ρ, hρ, hUf.mono hρU⟩,
   fun hf t ↦ let ⟨ρ, hρ, hρf⟩ := hf t; ⟨Metric.ball t ρ, Metric.ball_mem_nhds t hρ, hρf⟩⟩

/-- Local Hölder continuity on a pseudometric space is downward-closed in the exponent. -/
theorem MemHolderLocally.of_le {r s : ℝ≥0} {f : T → E} (hf : MemHolderLocally r f) (hsr : s ≤ r) :
    MemHolderLocally s f := by
  rw [memHolderLocally_iff_ball] at hf ⊢
  exact fun t ↦ let ⟨ρ, hρ, hρf⟩ := hf t; ⟨ρ, hρ, hρf.of_le hsr Metric.isBounded_ball⟩

/-- Any locally `r`-Hölder map between pseudometric spaces is `r`-Hölder on every compact set. -/
theorem MemHolderLocally.memHolderOn_of_isCompact {r : ℝ≥0} {f : T → E}
    (hf : MemHolderLocally r f) {K : Set T} (hK : IsCompact K) : MemHolderOn r f K := by
  choose! ρ hρ L hL using fun x (_ : x ∈ K) ↦ memHolderLocally_iff_ball.mp hf x
  obtain ⟨t, htK, hcover⟩ := hK.elim_nhds_subcover (fun x ↦ Metric.ball x (ρ x))
    fun x hx ↦ Metric.ball_mem_nhds x (hρ x hx)
  rcases t.eq_empty_or_nonempty with rfl | ⟨z₀, _⟩
  · exact eq_empty_of_subset (by simpa using hcover) rfl ▸ ⟨0, holderOnWith_empty 0 r f⟩
  obtain ⟨δ₀, hδ₀, hδ₀K⟩ := lebesgue_number_lemma_of_metric hK
    (c := fun z : t ↦ Metric.ball (z : T) (ρ z)) (fun _ ↦ Metric.isOpen_ball) fun y hy ↦
      let ⟨z, hzt, hyz⟩ := mem_iUnion₂.1 (hcover hy); mem_iUnion.2 ⟨⟨z, hzt⟩, hyz⟩
  let g : T → ℝ≥0 := fun z ↦ nndist (f z) (f z₀) + L z * (ρ z).toNNReal ^ (r : ℝ)
  have hbound (u : T) (hu : u ∈ K) : nndist (f u) (f z₀) ≤ ∑ z ∈ t, g z := by
    obtain ⟨z, hzt, huz⟩ := mem_iUnion₂.1 (hcover hu)
    have hdist : dist (f u) (f z₀) ≤ (g z : ℝ) := by
      simp only [g, NNReal.coe_add, coe_nndist, NNReal.coe_mul, NNReal.coe_rpow,
        Real.coe_toNNReal _ (hρ z (htK z hzt)).le]
      linarith [dist_triangle (f u) (f z) (f z₀),
        (hL z (htK z hzt)).dist_le_mul_rpow_of_mem_ball huz]
    exact (show nndist (f u) (f z₀) ≤ g z by exact_mod_cast hdist).trans
      (Finset.single_le_sum (f := g) (fun _ _ ↦ zero_le) hzt)
  set D : ℝ≥0 := 2 * ∑ z ∈ t, g z
  refine ⟨(∑ z ∈ t, L z) + D * δ₀.toNNReal ^ (-(r : ℝ)),
    HolderOnWith.of_dist_lt_of_dist_le (Real.toNNReal_pos.mpr hδ₀) (fun x hx y _ hxy ↦ ?_)
      fun x hx y hy ↦ ?_⟩
  · rw [Real.coe_toNNReal _ hδ₀.le] at hxy; obtain ⟨⟨z, hzt⟩, hz⟩ := hδ₀K x hx
    refine ((hL z (htK z hzt)).dist_le (hz (Metric.mem_ball_self hδ₀))
      (hz (Metric.mem_ball'.mpr hxy))).trans ?_
    gcongr; exact_mod_cast Finset.single_le_sum (f := L) (fun _ _ ↦ zero_le) hzt
  · have hxy : nndist (f x) (f y) ≤ D :=
      (nndist_comm (f z₀) (f y) ▸ nndist_triangle (f x) (f z₀) (f y)).trans
        ((add_le_add (hbound x hx) (hbound y hy)).trans_eq (two_mul (∑ z ∈ t, g z)).symm)
    exact_mod_cast hxy

/-- On `ℝ≥0`, `MemHolderLocally r f` holds iff `MemHolderOn r f (Set.Icc 0 N)` for all `N`. -/
theorem memHolderLocally_nnreal_iff {f : ℝ≥0 → E} {r : ℝ≥0} :
    MemHolderLocally r f ↔ ∀ N : ℝ≥0, MemHolderOn r f (Icc 0 N) :=
  ⟨fun hf _ ↦ hf.memHolderOn_of_isCompact isCompact_Icc, fun h t ↦
    ⟨Icc 0 (t + 1), mem_of_superset (Iio_mem_nhds (lt_add_of_pos_right t zero_lt_one))
      fun _ hs ↦ ⟨zero_le, hs.le⟩, h (t + 1)⟩⟩
end PseudoMetric

/-- **Non-tautology witness for `MemHolderLocally` and `MemHolder`**: on `ℝ≥0 → ℝ`, `t ↦ t ^ 2` is
locally `1`-Hölder without being globally `1`-Hölder, while `1_{(0, ∞)}` is not locally
`(1 / 2)`-Hölder. -/
theorem exists_memHolderLocally_not_memHolder_and_not :
    (∃ f : ℝ≥0 → ℝ, MemHolderLocally 1 f ∧ ¬ MemHolder 1 f) ∧
      (∃ g : ℝ≥0 → ℝ, ¬ MemHolderLocally (1 / 2) g) := by
  classical
  refine ⟨⟨fun t : ℝ≥0 ↦ (t : ℝ) ^ 2, memHolderLocally_nnreal_iff.mpr fun N ↦ ?_, ?_⟩,
    ⟨fun t : ℝ≥0 ↦ if t = 0 then 0 else 1, ?_⟩⟩
  · refine ⟨2 * N, HolderOnWith.of_dist_le fun s hs t ht ↦ ?_⟩
    have hsum : |(s : ℝ) + (t : ℝ)| ≤ 2 * (N : ℝ) := by
      have hsN : (s : ℝ) ≤ N := hs.2; have htN : (t : ℝ) ≤ N := ht.2
      rw [abs_of_nonneg (by positivity)]; linarith
    have hdiff : dist ((s : ℝ) ^ 2) ((t : ℝ) ^ 2) = |(s : ℝ) + (t : ℝ)| * dist s t := by
      rw [Real.dist_eq, show (s : ℝ) ^ 2 - (t : ℝ) ^ 2 = (s + t) * (s - t) by ring, abs_mul]; rfl
    simpa using hdiff.trans_le (mul_le_mul_of_nonneg_right hsum dist_nonneg)
  · rintro ⟨C, hC⟩; have h := hC.dist_le (C + 1) 0
    have hd1 : dist (((C + 1 : ℝ≥0) : ℝ) ^ 2) (((0 : ℝ≥0) : ℝ) ^ 2) = ((C : ℝ) + 1) ^ 2 := by
      rw [Real.dist_eq, NNReal.coe_zero, sq (0 : ℝ), mul_zero, sub_zero, NNReal.coe_add,
        NNReal.coe_one, abs_of_nonneg (sq_nonneg _)]
    have hd2 : dist (C + 1 : ℝ≥0) 0 = (C : ℝ) + 1 := by
      change |((C + 1 : ℝ≥0) : ℝ) - 0| = (C : ℝ) + 1
      rw [sub_zero, NNReal.coe_add, NNReal.coe_one, abs_of_nonneg (by positivity)]
    rw [hd1, hd2, NNReal.coe_one, Real.rpow_one] at h; nlinarith [NNReal.coe_nonneg C]
  · intro hg
    have hseq : Tendsto (fun n : ℕ ↦ (1 : ℝ≥0) / (n + 1)) atTop (𝓝 0) := by
      rw [← NNReal.tendsto_coe]; simpa using tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)
    have hlim := ((hg.continuous (by norm_num)).tendsto 0).comp hseq
    have h1 : ((fun t : ℝ≥0 ↦ if t = 0 then (0 : ℝ) else 1) ∘
        fun n : ℕ ↦ (1 : ℝ≥0) / (n + 1)) = fun _ ↦ 1 :=
      funext fun n ↦ ite_eq_right (div_pos zero_lt_one (by norm_cast; omega)).ne'
    rw [h1, ite_eq_left rfl] at hlim
    exact one_ne_zero (tendsto_nhds_unique tendsto_const_nhds hlim)
end HolderRegularity

namespace ProbabilityTheory

/-! ### Pullback and restriction of Kolmogorov processes -/

section KolmogorovRestriction
variable {S T Ω E : Type*} [PseudoEMetricSpace S] [PseudoEMetricSpace T]
  {mΩ : MeasurableSpace Ω} {P : Measure Ω} [PseudoEMetricSpace E] {p q : ℝ} {M K : ℝ≥0}

/-- Precomposing `IsKolmogorovProcess X P p q M` with a `K`-Lipschitz map scales `M` by `K ^ q`. -/
theorem IsKolmogorovProcess.comp_lipschitzWith {X : T → Ω → E}
    (hX : IsKolmogorovProcess X P p q M) {φ : S → T} (hφ : LipschitzWith K φ) :
    IsKolmogorovProcess (fun s ↦ X (φ s)) P p q (M * K ^ q) where
  measurablePair s t := hX.measurablePair (φ s) (φ t)
  kolmogorovCondition s t := (hX.kolmogorovCondition (φ s) (φ t)).trans <|
    (mul_le_mul_right (ENNReal.rpow_le_rpow (hφ.edist_le_mul s t) hX.q_pos.le) _).trans_eq <| by
      rw [ENNReal.mul_rpow_of_nonneg _ _ hX.q_pos.le, ENNReal.coe_mul,
        ENNReal.coe_rpow_of_nonneg _ hX.q_pos.le, mul_assoc]
  p_pos := hX.p_pos
  q_pos := hX.q_pos

/-- Precomposing `IsAEKolmogorovProcess X P p q M` with a `K`-Lipschitz map scales `M` by
`K ^ q`. -/
theorem IsAEKolmogorovProcess.comp_lipschitzWith {X : T → Ω → E}
    (hX : IsAEKolmogorovProcess X P p q M) {φ : S → T} (hφ : LipschitzWith K φ) :
    IsAEKolmogorovProcess (fun s ↦ X (φ s)) P p q (M * K ^ q) :=
  ⟨fun s ↦ hX.mk X (φ s), hX.IsKolmogorovProcess_mk.comp_lipschitzWith hφ,
    fun s ↦ hX.ae_eq_mk (φ s)⟩

private lemma IsKolmogorovProcess.comp_isometry {X : T → Ω → E}
    (hX : IsKolmogorovProcess X P p q M) {φ : S → T} (hφ : Isometry φ) :
    IsKolmogorovProcess (fun s ↦ X (φ s)) P p q M := by
  simpa using hX.comp_lipschitzWith hφ.lipschitzWith

private lemma IsAEKolmogorovProcess.comp_isometry {X : T → Ω → E}
    (hX : IsAEKolmogorovProcess X P p q M) {φ : S → T} (hφ : Isometry φ) :
    IsAEKolmogorovProcess (fun s ↦ X (φ s)) P p q M := by
  simpa using hX.comp_lipschitzWith hφ.lipschitzWith

/-- Restricting `IsKolmogorovProcess` to `A : Set T` preserves `(p, q, M)`. -/
theorem IsKolmogorovProcess.restrict {X : T → Ω → E}
    (hX : IsKolmogorovProcess X P p q M) (A : Set T) :
    IsKolmogorovProcess (fun s : A ↦ X s) P p q M := hX.comp_isometry isometry_subtype_coe

/-- Restricting `IsAEKolmogorovProcess` to `A : Set T` preserves `(p, q, M)`. -/
theorem IsAEKolmogorovProcess.restrict {X : T → Ω → E}
    (hX : IsAEKolmogorovProcess X P p q M) (A : Set T) :
    IsAEKolmogorovProcess (fun s : A ↦ X s) P p q M := hX.comp_isometry isometry_subtype_coe
end KolmogorovRestriction

end ProbabilityTheory
