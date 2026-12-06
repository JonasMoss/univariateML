module

public import PaperLib.Probability.StochasticProcess.KolmogorovContinuity.Basic
public import PaperLib.Probability.StochasticProcess.Modification

import PaperLib.Probability.StochasticProcess.KolmogorovContinuity.DyadicChaining
import TauCeti.Topology.MetricSpace.Holder

/-!
# Kolmogorov–Chentsov Hölder Modifications on Compact Intervals and `ℝ≥0`

This module proves the Kolmogorov–Chentsov continuity theorem on compact real intervals
`Set.Icc a b` and globally on `ℝ≥0` without separability assumptions on the target complete metric
space `E`. It constructs canonical Hölder-continuous modifications (`holderModificationIcc`),
patches compact-horizon modifications into globally continuous locally Hölder modifications on
`ℝ≥0`, and records the filtration-adapted companion under `P`-complete filtrations.

## Main declarations

* `ProbabilityTheory.IsAEKolmogorovProcess.exists_holderModification_Icc`: existence and
  indistinguishability uniqueness of a continuous `γ`-Hölder modification on `Set.Icc a b` for all
  `0 < γ < (q - 1) / p`.
* `ProbabilityTheory.IsAEKolmogorovProcess.holderModificationIcc`,
  `ProbabilityTheory.IsAEKolmogorovProcess.isModification_holderModificationIcc`,
  `ProbabilityTheory.IsAEKolmogorovProcess.continuous_holderModificationIcc`,
  `ProbabilityTheory.IsAEKolmogorovProcess.memHolder_holderModificationIcc`,
  `ProbabilityTheory.IsAEKolmogorovProcess.indistinguishable_holderModificationIcc`: canonical
  Hölder-continuous modification on `Set.Icc a b` and its API.
* `ProbabilityTheory.exists_locallyHolder_modification_nnreal`,
  `ProbabilityTheory.exists_stronglyAdapted_locallyHolder_modification_nnreal`,
  `ProbabilityTheory.IsAEKolmogorovProcess.exists_locallyHolder_modification_nnreal`: global
  continuous locally Hölder modifications on `ℝ≥0` and their strongly adapted companion.
-/

@[expose] public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Real Topology

namespace ProbabilityTheory

/-! ### Kolmogorov–Chentsov Hölder modification on compact intervals `[a, b]` -/

section CompactIntervalModification
variable {Ω E : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω}
  [MetricSpace E] {a b p q : ℝ} {M : ℝ≥0} {X : Icc a b → Ω → E}

private noncomputable def kolmogorovSeqExp (p q : ℝ) (m : ℕ) : ℝ≥0 :=
  ((q - 1) / p * ((m : ℝ) + 1) / ((m : ℝ) + 2)).toNNReal

private lemma kolmogorovSeqExp_pos {p q : ℝ} (hp : 0 < p) (hq : 1 < q) (m : ℕ) :
    0 < kolmogorovSeqExp p q m :=
  have : 0 < q - 1 := sub_pos.mpr hq; Real.toNNReal_pos.mpr (by positivity)

private lemma coe_kolmogorovSeqExp_lt {p q : ℝ} (hp : 0 < p) (hq : 1 < q) (m : ℕ) :
    (kolmogorovSeqExp p q m : ℝ) < (q - 1) / p := by
  have h1 : 0 < (q - 1) / p := div_pos (sub_pos.mpr hq) hp
  rw [kolmogorovSeqExp, Real.coe_toNNReal _ (by positivity)]
  have hm : ((m : ℝ) + 1) / ((m : ℝ) + 2) < 1 := (div_lt_one (by positivity)).mpr (by linarith)
  linarith [mul_lt_mul_of_pos_left hm h1,
    show (q - 1) / p * ((m : ℝ) + 1) / ((m : ℝ) + 2) =
      (q - 1) / p * (((m : ℝ) + 1) / ((m : ℝ) + 2)) by ring]

private lemma exists_le_kolmogorovSeqExp {p q : ℝ} (hp : 0 < p) (hq : 1 < q)
    {γ : ℝ≥0} (hγ : (γ : ℝ) < (q - 1) / p) : ∃ m : ℕ, γ ≤ kolmogorovSeqExp p q m := by
  have htop : 0 < (q - 1) / p := div_pos (sub_pos.mpr hq) hp
  have hgap : 0 < (q - 1) / p - (γ : ℝ) := sub_pos.mpr hγ
  obtain ⟨m, hm⟩ := exists_nat_gt (((q - 1) / p) / ((q - 1) / p - (γ : ℝ)))
  refine ⟨m, ?_⟩
  rw [← NNReal.coe_le_coe, kolmogorovSeqExp, Real.coe_toNNReal _ (by positivity),
    le_div_iff₀ (by positivity : (0 : ℝ) < (m : ℝ) + 2)]
  nlinarith [(div_lt_iff₀ hgap).mp hm, γ.coe_nonneg]

private lemma IsAEKolmogorovProcess.ae_forall_memHolderOn_dyadicGridSet
    (hab : a < b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) :
    ∀ᵐ ω ∂P, ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) := by
  rw [ae_all_iff]; intro m; have hpos := kolmogorovSeqExp_pos hX.p_pos hq m
  filter_upwards [hX.ae_eventually_dyadicPoint_lt hab hq
    (coe_kolmogorovSeqExp_lt hX.p_pos hq m)] with ω hω
  obtain ⟨n₀, hn₀⟩ := eventually_atTop.mp hω
  exact memHolderOn_dyadicGridSet_of_adjacent_bound n₀ hab zero_le_one hpos fun n hn k hk ↦ by
    simpa only [one_mul] using (hn₀ n hn k hk).le

variable [CompleteSpace E] [Nonempty E]

private noncomputable def rawHolderModIcc
    (hab : a ≤ b) (p q : ℝ) (X : Icc a b → Ω → E) : Icc a b → Ω → E := by
  classical
  exact fun t ω ↦
    if a < b ∧ ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) then
      ((isUniformInducing_val (dyadicGridSet a b)).isDenseInducing
        (dense_dyadicGridSet hab).denseRange_val).extend
        ((dyadicGridSet a b).domRestrict (X · ω)) t
    else if a < b then Classical.arbitrary E else X ⟨a, ⟨le_rfl, hab⟩⟩ ω

/-- **Kolmogorov–Chentsov Hölder Modification Theorem on Compact Intervals**: every process
`X : Set.Icc a b → Ω → E` (`a ≤ b`) into a complete nonempty metric space satisfying
`IsAEKolmogorovProcess X P p q M` with `1 < q` admits a modification `Y` whose sample paths are
everywhere `γ`-Hölder continuous (and continuous) on `Set.Icc a b` for all `0 < γ < (q - 1) / p`,
and any two modifications with `P`-almost surely continuous paths are `P`-indistinguishable. -/
theorem IsAEKolmogorovProcess.exists_holderModification_Icc
    (hab : a ≤ b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) :
    ∃ Y : Icc a b → Ω → E, IsModification P X Y ∧ (∀ ω, Continuous (Y · ω)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p → MemHolder γ (Y · ω)) ∧
      (∀ Z : Icc a b → Ω → E, IsModification P X Z →
        (∀ᵐ ω ∂P, Continuous (Z · ω)) → Z ≡ᵐ[P] Y) := by
  classical
  let Y := rawHolderModIcc hab p q X
  have : BoundedSpace (Icc a b) := boundedSpace_val_set_iff.mpr (Metric.isBounded_Icc a b)
  have hY_hold (ω : Ω) (γ : ℝ≥0) (hγ₀ : 0 < (γ : ℝ)) (hγ : (γ : ℝ) < (q - 1) / p) :
      MemHolder γ (Y · ω) := by
    by_cases hlt : a < b
    · by_cases hgood : ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b)
      · obtain ⟨m, hm⟩ := exists_le_kolmogorovSeqExp hX.p_pos hq hγ; obtain ⟨C, hC⟩ := hgood m
        have hm_pos : 0 < kolmogorovSeqExp p q m := (NNReal.coe_pos.mp hγ₀).trans_le hm
        obtain ⟨g, hg_hold, hg_eq⟩ := hC.extend_of_dense (dense_dyadicGridSet hab)
        have hu := hC.holderWith.uniformContinuous hm_pos
        have hi := isUniformInducing_val (dyadicGridSet a b)
        have hd := (dense_dyadicGridSet hab).denseRange_val
        set ext_fn := (hi.isDenseInducing hd).extend ((dyadicGridSet a b).domRestrict (X · ω))
        have hext_eq : EqOn ext_fn (X · ω) (dyadicGridSet a b) :=
          fun s hs ↦ uniformly_extend_of_ind hi hd hu ⟨s, hs⟩
        have hg_ext : ext_fn = g := Continuous.ext_on (dense_dyadicGridSet hab)
          (uniformContinuous_uniformly_extend hi hd hu).continuous (hg_hold.continuous hm_pos)
          (hext_eq.trans hg_eq)
        have hpath_eq : (Y · ω) = g := funext fun t ↦ by
          change (if a < b ∧
              ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) then
              ext_fn t else _) = g t
          rw [ite_eq_left ⟨hlt, hgood⟩, hg_ext]
        rw [hpath_eq]; exact hg_hold.memHolder.of_le hm
      · have hpath : (Y · ω) = fun _ ↦ Classical.arbitrary E := funext fun t ↦ by
          change (if a < b ∧
              ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) then _
            else if a < b then Classical.arbitrary E else _) = Classical.arbitrary E
          rw [ite_eq_right (fun h ↦ hgood h.2), ite_eq_left hlt]
        rw [hpath]; exact memHolder_const'
    · have hpath : (Y · ω) = fun _ ↦ X ⟨a, ⟨le_rfl, hab⟩⟩ ω := funext fun t ↦ by
        change (if a < b ∧
            ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) then _
          else if a < b then _ else X ⟨a, ⟨le_rfl, hab⟩⟩ ω) = X ⟨a, ⟨le_rfl, hab⟩⟩ ω
        rw [ite_eq_right (fun h ↦ hlt h.1), ite_eq_right hlt]
      rw [hpath]; exact memHolder_const'
  have hY_cont (ω : Ω) : Continuous (Y · ω) := by
    have hpos := kolmogorovSeqExp_pos hX.p_pos hq 0
    obtain ⟨_, hC⟩ := hY_hold ω (kolmogorovSeqExp p q 0) (NNReal.coe_pos.mpr hpos)
      (coe_kolmogorovSeqExp_lt hX.p_pos hq 0)
    exact hC.continuous hpos
  have hY_mod : IsModification P X Y := isModification_iff.mpr fun t ↦ by
    by_cases hlt : a < b
    · obtain ⟨seq, hseq_mem, hseq_tendsto⟩ :=
        mem_closure_iff_seq_limit.mp ((dense_dyadicGridSet hab).closure_eq.symm ▸ mem_univ t)
      obtain ⟨ns, hns_mono, hns_ae⟩ :=
        ((isContinuousInMeasureAt_iff_tendstoInMeasure.mp (hX.isContinuousInMeasureAt t)).comp
          hseq_tendsto).exists_seq_tendsto_ae
      filter_upwards [hX.ae_forall_memHolderOn_dyadicGridSet hlt hq, hns_ae] with ω hgood hω_lim
      obtain ⟨C, hC⟩ := hgood 0
      have hu := hC.holderWith.uniformContinuous (kolmogorovSeqExp_pos hX.p_pos hq 0)
      have hi := isUniformInducing_val (dyadicGridSet a b)
      have hd := (dense_dyadicGridSet hab).denseRange_val
      have hext_eq (k : ℕ) : Y (seq (ns k)) ω = X (seq (ns k)) ω := by
        change (if a < b ∧
            ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) then
            (hi.isDenseInducing hd).extend ((dyadicGridSet a b).domRestrict (X · ω)) (seq (ns k))
          else _) = X (seq (ns k)) ω
        rw [ite_eq_left ⟨hlt, hgood⟩]
        exact uniformly_extend_of_ind hi hd hu ⟨seq (ns k), hseq_mem (ns k)⟩
      exact tendsto_nhds_unique hω_lim ((((hY_cont ω).tendsto t).comp
        (hseq_tendsto.comp hns_mono.tendsto_atTop)).congr hext_eq)
    · have ht_eq : t = ⟨a, ⟨le_rfl, hab⟩⟩ :=
        Subtype.ext (t.2.1.antisymm ((hab.antisymm (not_lt.mp hlt)) ▸ t.2.2)).symm
      filter_upwards with ω; rw [ht_eq]; symm
      change (if a < b ∧
          ∀ m : ℕ, MemHolderOn (kolmogorovSeqExp p q m) (X · ω) (dyadicGridSet a b) then _
        else if a < b then _ else X ⟨a, ⟨le_rfl, hab⟩⟩ ω) = X ⟨a, ⟨le_rfl, hab⟩⟩ ω
      rw [ite_eq_right (fun h ↦ hlt h.1), ite_eq_right hlt]
  exact ⟨Y, hY_mod, hY_cont, hY_hold,
    fun _ hZ hZc ↦ (hZ.symm.trans hY_mod).indistinguishable_of_continuous hZc (.of_forall hY_cont)⟩

/-- Canonical Hölder-continuous modification on `Set.Icc a b` (`a ≤ b`) associated with an
almost-everywhere Kolmogorov process `hX : IsAEKolmogorovProcess X P p q M` for `1 < q`. -/
noncomputable def IsAEKolmogorovProcess.holderModificationIcc
    (hab : a ≤ b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) : Icc a b → Ω → E :=
  (hX.exists_holderModification_Icc hab hq).choose

/-- `hX.holderModificationIcc hab hq` is a `P`-modification of `X` on `Set.Icc a b`. -/
theorem IsAEKolmogorovProcess.isModification_holderModificationIcc
    (hab : a ≤ b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) :
    IsModification P X (hX.holderModificationIcc hab hq) :=
  (hX.exists_holderModification_Icc hab hq).choose_spec.1

/-- Every sample path of `hX.holderModificationIcc hab hq` is continuous on `Set.Icc a b`. -/
theorem IsAEKolmogorovProcess.continuous_holderModificationIcc
    (hab : a ≤ b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) (ω : Ω) :
    Continuous (hX.holderModificationIcc hab hq · ω) :=
  (hX.exists_holderModification_Icc hab hq).choose_spec.2.1 ω

/-- Every sample path of `hX.holderModificationIcc hab hq` is globally `γ`-Hölder on `Set.Icc a b`
for every `γ` satisfying `0 < (γ : ℝ)` and `(γ : ℝ) < (q - 1) / p`. -/
theorem IsAEKolmogorovProcess.memHolder_holderModificationIcc
    (hab : a ≤ b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) (ω : Ω)
    {γ : ℝ≥0} (hγ₀ : 0 < (γ : ℝ)) (hγ : (γ : ℝ) < (q - 1) / p) :
    MemHolder γ (hX.holderModificationIcc hab hq · ω) :=
  (hX.exists_holderModification_Icc hab hq).choose_spec.2.2.1 ω γ hγ₀ hγ

/-- Uniqueness of continuous modifications on `Set.Icc a b` up to `Indistinguishable P`. -/
theorem IsAEKolmogorovProcess.indistinguishable_holderModificationIcc
    (hab : a ≤ b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q)
    {Y : Icc a b → Ω → E} (hY_mod : IsModification P X Y)
    (hY_cont : ∀ᵐ ω ∂P, Continuous (Y · ω)) : Y ≡ᵐ[P] hX.holderModificationIcc hab hq :=
  (hX.exists_holderModification_Icc hab hq).choose_spec.2.2.2 Y hY_mod hY_cont
end CompactIntervalModification

/-! ### Global continuous and locally Hölder modification on `[0, ∞)` -/

section GlobalNNRealModification
variable {Ω E : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω}
  [MetricSpace E] [CompleteSpace E] [Nonempty E]

private def nnrealIccToRealIcc (K : ℕ) (t : Icc (0 : ℝ≥0) K) : Icc (0 : ℝ) K :=
  ⟨(t.1 : ℝ), ⟨t.1.coe_nonneg, by exact_mod_cast t.2.2⟩⟩

private def realIccToNNRealIcc (K : ℕ) (s : Icc (0 : ℝ) K) : Icc (0 : ℝ≥0) K :=
  ⟨Real.toNNReal s.1, ⟨zero_le, by
    rw [← NNReal.coe_le_coe, Real.coe_toNNReal s.1 s.2.1]; exact s.2.2⟩⟩

private lemma isometry_realIccToNNRealIcc (K : ℕ) : Isometry (realIccToNNRealIcc K) :=
  Isometry.of_dist_eq fun s₁ s₂ ↦ by
    change dist (Real.toNNReal s₁.1) (Real.toNNReal s₂.1) = dist s₁.1 s₂.1
    rw [NNReal.dist_eq, Real.coe_toNNReal s₁.1 s₁.2.1, Real.coe_toNNReal s₂.1 s₂.2.1, Real.dist_eq]

private lemma isometry_nnrealIccToRealIcc (K : ℕ) : Isometry (nnrealIccToRealIcc K) :=
  Isometry.of_dist_eq fun _ _ ↦ rfl

/-- **Global Continuous and Locally Hölder Modification Theorem on `ℝ≥0`**: if `X : ℝ≥0 → Ω → E`
satisfies the almost-everywhere Kolmogorov condition on every compact horizon `Set.Icc 0 K`
(`K : ℕ`, `1 ≤ K`) with exponents `p > 0`, `q > 1`, and horizon constant `M_K : ℝ≥0`, then `X`
admits a `P`-modification `Y : ℝ≥0 → Ω → E` whose sample paths are everywhere continuous on `ℝ≥0`
and everywhere `γ`-Hölder on `Set.Icc 0 T` for all `T : ℝ≥0` and `0 < γ < (q - 1) / p` (hence
locally `γ`-Hölder on `ℝ≥0`), unique up to `Indistinguishable P`. -/
theorem exists_locallyHolder_modification_nnreal {p q : ℝ} {X : ℝ≥0 → Ω → E} (hq : 1 < q)
    (hX : ∀ K : ℕ, 1 ≤ K →
      ∃ M_K : ℝ≥0, IsAEKolmogorovProcess (fun t : Icc (0 : ℝ≥0) K ↦ X t) P p q M_K) :
    ∃ Y : ℝ≥0 → Ω → E, IsModification P X Y ∧ (∀ ω, Continuous (Y · ω)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p →
        ∀ T : ℝ≥0, MemHolderOn γ (Y · ω) (Icc 0 T)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p → MemHolderLocally γ (Y · ω)) ∧
      (∀ Z : ℝ≥0 → Ω → E, IsModification P X Z →
        (∀ᵐ ω ∂P, Continuous (Z · ω)) → Z ≡ᵐ[P] Y) := by
  classical
  have hstage (k : ℕ) : ∃ Yk : Icc (0 : ℝ≥0) (k + 1 : ℕ) → Ω → E,
      IsModification P (fun t : Icc (0 : ℝ≥0) (k + 1 : ℕ) ↦ X t) Yk ∧ (∀ ω, Continuous (Yk · ω)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p → MemHolder γ (Yk · ω)) := by
    obtain ⟨M_k, hXk⟩ := hX (k + 1) (Nat.succ_le_succ (Nat.zero_le k))
    have hX_real : IsAEKolmogorovProcess
        (fun s ↦ X (realIccToNNRealIcc (k + 1) s)) P p q M_k := by
      simpa using hXk.comp_lipschitzWith (isometry_realIccToNNRealIcc (k + 1)).lipschitzWith
    have hab : (0 : ℝ) ≤ (k + 1 : ℕ) := by positivity
    refine ⟨fun t ω ↦ hX_real.holderModificationIcc hab hq (nnrealIccToRealIcc (k + 1) t) ω,
      fun t ↦ ?_, fun ω ↦ (hX_real.continuous_holderModificationIcc hab hq ω).comp
        (isometry_nnrealIccToRealIcc (k + 1)).continuous, fun ω γ hγ₀ hγ ↦ ?_⟩
    · have hmod :=
        hX_real.isModification_holderModificationIcc hab hq (nnrealIccToRealIcc (k + 1) t)
      rwa [show realIccToNNRealIcc (k + 1) (nnrealIccToRealIcc (k + 1) t) = t from
        Subtype.ext Real.toNNReal_coe] at hmod
    · obtain ⟨C, hC⟩ := hX_real.memHolder_holderModificationIcc hab hq ω hγ₀ hγ
      exact ⟨C, fun t₁ t₂ ↦ by
        simpa [(isometry_nnrealIccToRealIcc (k + 1)).edist_eq] using
          hC (nnrealIccToRealIcc (k + 1) t₁) (nnrealIccToRealIcc (k + 1) t₂)⟩
  choose Yk hYk_mod hYk_cont hYk_hold using hstage
  let Coh : Ω → Prop := fun ω ↦ ∀ k m : ℕ, ∀ hkm : k ≤ m, ∀ (t : ℝ≥0) (ht : t ≤ (k + 1 : ℕ)),
    Yk k ⟨t, ⟨zero_le, ht⟩⟩ ω =
      Yk m ⟨t, ⟨zero_le, ht.trans (by exact_mod_cast Nat.add_le_add_right hkm 1)⟩⟩ ω
  have hcompat_all : ∀ᵐ ω ∂P, Coh ω :=
    ae_all_iff.mpr fun k ↦ ae_all_iff.mpr fun m ↦ ae_all_iff.mpr fun hkm ↦ by
      let incl : Icc (0 : ℝ≥0) (k + 1 : ℕ) → Icc (0 : ℝ≥0) (m + 1 : ℕ) :=
        fun t ↦ ⟨t.1, ⟨zero_le, t.2.2.trans (by exact_mod_cast Nat.add_le_add_right hkm 1)⟩⟩
      have hincl_cont : Continuous incl := Continuous.subtype_mk continuous_subtype_val _
      have hmod_km := (hYk_mod k).symm.trans ((hYk_mod m).reindex incl)
      filter_upwards [hmod_km.indistinguishable_of_continuous (.of_forall (hYk_cont k))
        (.of_forall fun ω ↦ (hYk_cont m ω).comp hincl_cont)] with ω hω t ht
      exact hω ⟨t, ⟨zero_le, ht⟩⟩
  let x₀ : E := Classical.arbitrary E
  let Y : ℝ≥0 → Ω → E := fun t ω ↦
    if Coh ω then Yk ⌈t⌉₊ ⟨t, ⟨zero_le, (Nat.le_ceil t).trans (by norm_cast; omega)⟩⟩ ω else x₀
  have hY_eq_stage (ω : Ω) (hω : Coh ω) (N : ℕ) (t : Icc (0 : ℝ≥0) (N + 1 : ℕ)) :
      Y t.1 ω = Yk N t ω := by
    simp only [Y, ite_eq_left hω]
    rcases le_total ⌈t.1⌉₊ N with hle | hge
    · exact hω ⌈t.1⌉₊ N hle t.1 ((Nat.le_ceil t.1).trans (by norm_cast; omega))
    · exact (hω N ⌈t.1⌉₊ hge t.1 t.2.2).symm
  have hY_hold (ω : Ω) (γ : ℝ≥0) (hγ₀ : 0 < (γ : ℝ)) (hγ : (γ : ℝ) < (q - 1) / p) (T : ℝ≥0) :
      MemHolderOn γ (Y · ω) (Icc 0 T) := by
    by_cases hω : Coh ω
    · obtain ⟨C, hC⟩ := hYk_hold ⌈T⌉₊ ω γ hγ₀ hγ; refine ⟨C, fun s hs t ht ↦ ?_⟩
      have hsN : s ≤ (⌈T⌉₊ + 1 : ℕ) := hs.2.trans ((Nat.le_ceil T).trans (by norm_cast; omega))
      have htN : t ≤ (⌈T⌉₊ + 1 : ℕ) := ht.2.trans ((Nat.le_ceil T).trans (by norm_cast; omega))
      change edist (Y s ω) (Y t ω) ≤ (C : ℝ≥0∞) * edist s t ^ (γ : ℝ)
      rw [hY_eq_stage ω hω ⌈T⌉₊ ⟨s, ⟨zero_le, hsN⟩⟩, hY_eq_stage ω hω ⌈T⌉₊ ⟨t, ⟨zero_le, htN⟩⟩]
      exact hC ⟨s, ⟨zero_le, hsN⟩⟩ ⟨t, ⟨zero_le, htN⟩⟩
    · rw [show (Y · ω) = fun _ ↦ x₀ by ext; simp [Y, ite_eq_right hω]]
      exact ⟨0, (HolderWith.const (C := 0)).holderOnWith (Icc 0 T)⟩
  have hY_cont (ω : Ω) : Continuous (Y · ω) := by
    by_cases hω : Coh ω
    · refine continuous_iff_continuousAt.mpr fun t ↦ ?_
      have hon : ContinuousOn (Y · ω) (Icc (0 : ℝ≥0) (⌈t⌉₊ + 1 : ℕ)) := by
        rw [continuousOn_iff_continuous_domRestrict,
          show (Icc (0 : ℝ≥0) (⌈t⌉₊ + 1 : ℕ)).domRestrict (Y · ω) = fun s ↦ Yk ⌈t⌉₊ s ω from
            funext fun s ↦ hY_eq_stage ω hω ⌈t⌉₊ s]
        exact hYk_cont ⌈t⌉₊ ω
      exact hon.continuousAt (mem_of_superset
        (Iio_mem_nhds ((Nat.le_ceil t).trans_lt (by norm_cast; omega))) fun _ hs ↦ ⟨zero_le, hs.le⟩)
    · rw [show (Y · ω) = fun _ ↦ x₀ by ext; simp [Y, ite_eq_right hω]]; exact continuous_const
  have hY_mod : IsModification P X Y := isModification_iff.mpr fun t ↦ by
    filter_upwards [hYk_mod ⌈t⌉₊ ⟨t, ⟨zero_le, (Nat.le_ceil t).trans (by norm_cast; omega)⟩⟩,
      hcompat_all] with ω hω_mod hω_coh
    simpa only [Y, ite_eq_left hω_coh] using hω_mod
  exact ⟨Y, hY_mod, hY_cont, hY_hold,
    fun ω γ hγ₀ hγ ↦ memHolderLocally_nnreal_iff.mpr (hY_hold ω γ hγ₀ hγ),
    fun _ hZ hZc ↦ (hZ.symm.trans hY_mod).indistinguishable_of_continuous hZc (.of_forall hY_cont)⟩

/-- Filtration-adapted companion to `exists_locallyHolder_modification_nnreal`: when `E` is
second-countable, `ℱ` is a `P`-complete filtration on `ℝ≥0`, and `X` is `StronglyAdapted ℱ`, the
locally Hölder modification `Y` is also `StronglyAdapted ℱ`. -/
theorem exists_stronglyAdapted_locallyHolder_modification_nnreal
    [SecondCountableTopology E] {ℱ : Filtration ℝ≥0 mΩ} [ℱ.IsComplete P]
    {p q : ℝ} {X : ℝ≥0 → Ω → E} (hq : 1 < q) (hX_adap : StronglyAdapted ℱ X)
    (hX : ∀ K : ℕ, 1 ≤ K →
      ∃ M_K : ℝ≥0, IsAEKolmogorovProcess (fun t : Icc (0 : ℝ≥0) K ↦ X t) P p q M_K) :
    ∃ Y : ℝ≥0 → Ω → E, IsModification P X Y ∧ StronglyAdapted ℱ Y ∧ (∀ ω, Continuous (Y · ω)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p →
        ∀ T : ℝ≥0, MemHolderOn γ (Y · ω) (Icc 0 T)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p → MemHolderLocally γ (Y · ω)) := by
  obtain ⟨Y, hY_mod, hY_cont, hY_hold, hY_loc, _⟩ := exists_locallyHolder_modification_nnreal hq hX
  exact ⟨Y, hY_mod, hX_adap.of_isModification hY_mod, hY_cont, hY_hold, hY_loc⟩

/-- Direct specialization of `exists_locallyHolder_modification_nnreal` when `X : ℝ≥0 → Ω → E`
satisfies `IsAEKolmogorovProcess X P p q M` globally on `ℝ≥0` with `1 < q`. -/
theorem IsAEKolmogorovProcess.exists_locallyHolder_modification_nnreal
    {p q : ℝ} {M : ℝ≥0} {X : ℝ≥0 → Ω → E} (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q) :
    ∃ Y : ℝ≥0 → Ω → E, IsModification P X Y ∧ (∀ ω, Continuous (Y · ω)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p →
        ∀ T : ℝ≥0, MemHolderOn γ (Y · ω) (Icc 0 T)) ∧
      (∀ (ω : Ω) (γ : ℝ≥0), 0 < (γ : ℝ) → (γ : ℝ) < (q - 1) / p → MemHolderLocally γ (Y · ω)) ∧
      (∀ Z : ℝ≥0 → Ω → E, IsModification P X Z →
        (∀ᵐ ω ∂P, Continuous (Z · ω)) → Z ≡ᵐ[P] Y) :=
  ProbabilityTheory.exists_locallyHolder_modification_nnreal hq fun K _ ↦ ⟨M, hX.restrict (Icc 0 K)⟩
end GlobalNNRealModification

end ProbabilityTheory
