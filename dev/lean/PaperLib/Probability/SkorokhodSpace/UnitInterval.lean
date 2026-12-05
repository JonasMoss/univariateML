module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Topology.Order.Cadlag

/-!
# Skorokhod Space $\mathcal{D}[0, 1]$ and Billingsley's $J_1$ Metric

This module develops the real-valued Skorokhod space $\mathcal{D}[0, 1]$ of càdlàg functions on
the unit interval `I := Set.Icc (0 : ℝ) 1`, equipped with Billingsley's $J_1$ metric, its Borel
$\sigma$-algebra, continuity of point evaluations, flat-right piecewise-constant embeddings with
Borel measurability, and the 1-Lipschitz supremum functional criterion refuting weak convergence.

## Main declarations

- `ProbabilityTheory.IsCadlagOnIcc`, `ProbabilityTheory.isCadlagOnIcc_iff`,
  `ProbabilityTheory.isCadlagOnIcc_iff_isCadlag`: càdlàg predicate on `[0, 1]`, bridged to
  Mathlib's `IsCadlag`, with witnesses `ProbabilityTheory.isCadlagOnIcc_indicator_Ici_half` and
  `ProbabilityTheory.not_isCadlagOnIcc_indicator_Ioi_half`
- `ProbabilityTheory.TimeChange01`: the group of strictly increasing homeomorphisms of `[0, 1]`
- `ProbabilityTheory.SkorokhodD01`: the real vector space $\mathcal{D}[0, 1]$
  (`ProbabilityTheory.SkorokhodD01.instAddCommGroup`, `ProbabilityTheory.SkorokhodD01.instModule`,
  `ProbabilityTheory.SkorokhodD01.const`, `ProbabilityTheory.SkorokhodD01.ofContinuous`,
  `ProbabilityTheory.SkorokhodD01.exists_not_continuous_skorokhodD01`) with Billingsley's $J_1$
  metric `ProbabilityTheory.skorokhodJ1Dist`, Borel $\sigma$-algebra, and evaluation continuity
  (`ProbabilityTheory.continuous_eval_zero`, `ProbabilityTheory.continuous_eval_one`,
  `ProbabilityTheory.continuousAt_eval_of_continuousAt`)
- `ProbabilityTheory.flatRightInterpD01`, `ProbabilityTheory.lipschitzWith_flatRightInterpD01_fin`,
  `ProbabilityTheory.continuous_flatRightInterpD01_fin`,
  `ProbabilityTheory.measurable_flatRightInterpD01`,
  `ProbabilityTheory.aemeasurable_flatRightInterpD01`: flat-right step interpolation into
  `SkorokhodD01` and its 1-Lipschitz continuity/measurability
- `ProbabilityTheory.supFunctional`, `ProbabilityTheory.lipschitzWith_supFunctional`,
  `ProbabilityTheory.supFunctional_flatRightInterpD01`,
  `ProbabilityTheory.not_tendsto_probabilityMeasure_skorokhodD01_of_supFunctional`,
  `ProbabilityTheory.not_tendstoInDistribution_skorokhodD01_of_supFunctional`: the 1-Lipschitz
  supremum functional and weak non-convergence criterion
-/

@[expose] public section

namespace ProbabilityTheory

open Filter MeasureTheory Set Topology
open scoped ENNReal NNReal unitInterval

section Cadlag

/-- A function $f : [0, 1] \to \mathbb{R}$ is càdlàg on $[0, 1]$ if it is right-continuous at
every $t \in [0, 1)$ and admits a finite left limit at every $t \in (0, 1]$. -/
def IsCadlagOnIcc (f : I → ℝ) : Prop :=
  (∀ t : I, t < 1 → Tendsto f (𝓝[>] t) (𝓝 (f t))) ∧
    (∀ t : I, 0 < t → ∃ L : ℝ, Tendsto f (𝓝[<] t) (𝓝 L))

/-- Characterization of `IsCadlagOnIcc` by right-continuity on $[0, 1)$ and finite left limits
on $(0, 1]$. -/
lemma isCadlagOnIcc_iff (f : I → ℝ) :
    IsCadlagOnIcc f ↔
      (∀ t : I, t < 1 → Tendsto f (𝓝[>] t) (𝓝 (f t))) ∧
        (∀ t : I, 0 < t → ∃ L : ℝ, Tendsto f (𝓝[<] t) (𝓝 L)) :=
  Iff.rfl

/-- Right-continuity of a càdlàg function at any $t < 1$ in `[0, 1]`. -/
lemma IsCadlagOnIcc.tendsto_nhdsGT {f : I → ℝ} (hf : IsCadlagOnIcc f) {t : I} (ht : t < 1) :
    Tendsto f (𝓝[>] t) (𝓝 (f t)) :=
  hf.1 t ht

/-- Existence of a finite left limit of a càdlàg function at any $t > 0$ in `[0, 1]`. -/
lemma IsCadlagOnIcc.exists_tendsto_nhdsLT {f : I → ℝ} (hf : IsCadlagOnIcc f) {t : I}
    (ht : 0 < t) :
    ∃ L : ℝ, Tendsto f (𝓝[<] t) (𝓝 L) :=
  hf.2 t ht

private lemma nhdsLT_zero_unitInterval : 𝓝[<] (0 : I) = ⊥ := by
  simp [nhdsWithin, show Set.Iio (0 : I) = ∅ by ext s; simp]

private lemma nhdsGT_one_unitInterval : 𝓝[>] (1 : I) = ⊥ := by
  have hempty : Set.Ioi (1 : I) = ∅ := by
    ext s; simp [not_lt_of_ge (unitInterval.le_one' (t := s))]
  simp [nhdsWithin, hempty]

/-- Equivalence between `IsCadlagOnIcc` and Mathlib's order-theoretic `IsCadlag` on `[0, 1]`. -/
lemma isCadlagOnIcc_iff_isCadlag (f : I → ℝ) : IsCadlagOnIcc f ↔ IsCadlag f := by
  constructor
  · intro hf
    refine ⟨fun t ↦ ?_, fun t ↦ ?_⟩
    · rcases eq_or_lt_of_le (unitInterval.le_one' (t := t)) with rfl | ht
      · change Tendsto f (𝓝[>] (1 : I)) (𝓝 (f 1))
        rw [nhdsGT_one_unitInterval]
        exact tendsto_bot
      · exact hf.tendsto_nhdsGT ht
    · rcases eq_or_lt_of_le (unitInterval.nonneg' (t := t)) with ht | ht
      · exact ⟨f 0, by rw [← ht, nhdsLT_zero_unitInterval]; exact tendsto_bot⟩
      · exact hf.exists_tendsto_nhdsLT ht
  · intro hf
    exact ⟨fun t _ ↦ hf.isRightContinuous t, fun t _ ↦ hf.tendsto_nhdsLT t⟩

/-- Every constant function on `[0, 1]` is càdlàg. -/
lemma isCadlagOnIcc_const (c : ℝ) : IsCadlagOnIcc (fun _ : I ↦ c) :=
  (isCadlagOnIcc_iff_isCadlag _).mpr IsCadlag.const

/-- Every continuous function on `[0, 1]` is càdlàg. -/
lemma Continuous.isCadlagOnIcc {f : I → ℝ} (hf : Continuous f) : IsCadlagOnIcc f :=
  (isCadlagOnIcc_iff_isCadlag f).mpr hf.isCadlag

/-- Post-composing a càdlàg function on `[0, 1]` with a continuous function yields a càdlàg
function. -/
lemma IsCadlagOnIcc.continuous_comp {f : I → ℝ} {g : ℝ → ℝ}
    (hf : IsCadlagOnIcc f) (hg : Continuous g) :
    IsCadlagOnIcc (g ∘ f) :=
  (isCadlagOnIcc_iff_isCadlag _).mpr (((isCadlagOnIcc_iff_isCadlag f).mp hf).continuous_comp hg)

/-- The sum of two càdlàg functions on `[0, 1]` is càdlàg. -/
lemma IsCadlagOnIcc.add {f g : I → ℝ} (hf : IsCadlagOnIcc f) (hg : IsCadlagOnIcc g) :
    IsCadlagOnIcc (f + g) :=
  (isCadlagOnIcc_iff_isCadlag _).mpr
    (((isCadlagOnIcc_iff_isCadlag f).mp hf).add ((isCadlagOnIcc_iff_isCadlag g).mp hg))

/-- The negation of a càdlàg function on `[0, 1]` is càdlàg. -/
lemma IsCadlagOnIcc.neg {f : I → ℝ} (hf : IsCadlagOnIcc f) : IsCadlagOnIcc (-f) :=
  hf.continuous_comp continuous_neg

/-- The difference of two càdlàg functions on `[0, 1]` is càdlàg. -/
lemma IsCadlagOnIcc.sub {f g : I → ℝ} (hf : IsCadlagOnIcc f) (hg : IsCadlagOnIcc g) :
    IsCadlagOnIcc (f - g) :=
  (isCadlagOnIcc_iff_isCadlag _).mpr
    (((isCadlagOnIcc_iff_isCadlag f).mp hf).sub ((isCadlagOnIcc_iff_isCadlag g).mp hg))

/-- A scalar multiple of a càdlàg function on `[0, 1]` is càdlàg. -/
lemma IsCadlagOnIcc.smul {f : I → ℝ} (c : ℝ) (hf : IsCadlagOnIcc f) :
    IsCadlagOnIcc (c • f) :=
  (isCadlagOnIcc_iff_isCadlag _).mpr (((isCadlagOnIcc_iff_isCadlag f).mp hf).const_smul c)

/-- The absolute value of a càdlàg function on `[0, 1]` is càdlàg. -/
lemma IsCadlagOnIcc.abs {f : I → ℝ} (hf : IsCadlagOnIcc f) :
    IsCadlagOnIcc (fun t ↦ |f t|) :=
  hf.continuous_comp continuous_abs

/-- Positive non-vacuity witness: the indicator of $[1/2, 1]$ on $[0, 1]$ is càdlàg. -/
theorem isCadlagOnIcc_indicator_Ici_half :
    IsCadlagOnIcc (fun t : I ↦ if (1 / 2 : ℝ) ≤ t.1 then (1 : ℝ) else 0) := by
  refine ⟨fun t _ ↦ ?_, fun t _ ↦ ?_⟩
  · by_cases ht : (1 / 2 : ℝ) ≤ t.1
    · simp only [ht, ↓reduceIte]
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [self_mem_nhdsWithin] with s hs
      simp only [le_trans ht (show t.1 < s.1 from hs).le, ↓reduceIte]
    · simp only [ht, ↓reduceIte]
      have hopen : IsOpen {s : I | s.1 < (1 / 2 : ℝ)} :=
        isOpen_lt continuous_subtype_val continuous_const
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [nhdsWithin_le_nhds (hopen.mem_nhds (not_le.mp ht))] with s hs
      simp only [not_le_of_gt hs, ↓reduceIte]
  · by_cases ht : (1 / 2 : ℝ) < t.1
    · refine ⟨1, tendsto_const_nhds.congr' ?_⟩
      have hopen : IsOpen {s : I | (1 / 2 : ℝ) < s.1} :=
        isOpen_lt continuous_const continuous_subtype_val
      filter_upwards [nhdsWithin_le_nhds (hopen.mem_nhds ht)] with s hs
      simp only [le_of_lt hs, ↓reduceIte]
    · refine ⟨0, tendsto_const_nhds.congr' ?_⟩
      filter_upwards [self_mem_nhdsWithin] with s hs
      simp only [not_le_of_gt (lt_of_lt_of_le (show s.1 < t.1 from hs) (not_lt.mp ht)), ↓reduceIte]

/-- Negative non-tautology witness: the indicator of $(1/2, 1]$ on $[0, 1]$ is not càdlàg because
it fails right-continuity at $1/2$. -/
theorem not_isCadlagOnIcc_indicator_Ioi_half :
    ¬ IsCadlagOnIcc (fun t : I ↦ if (1 / 2 : ℝ) < t.1 then (1 : ℝ) else 0) := by
  intro h
  let t0 : I := ⟨1 / 2, by norm_num, by norm_num⟩
  have ht0_lt : t0 < 1 := by rw [← unitInterval.coe_lt_one]; norm_num [t0]
  rcases Metric.tendsto_nhdsWithin_nhds.mp (h.tendsto_nhdsGT ht0_lt) (1 / 2) (by norm_num) with
    ⟨δ, hδ, hδ_lt⟩
  have hpos : (0 : ℝ) < min (δ / 2) (1 / 4) := lt_min (half_pos hδ) (by norm_num)
  let s : I := ⟨(1 / 2 : ℝ) + min (δ / 2) (1 / 4),
    ⟨by positivity, by linarith [min_le_right (δ / 2) (1 / 4)]⟩⟩
  have hts : t0 < s := lt_add_of_pos_right (1 / 2 : ℝ) hpos
  have hds : dist s t0 < δ := by
    change |(s : ℝ) - (1 / 2 : ℝ)| < δ
    have hsub : (s : ℝ) - (1 / 2 : ℝ) = min (δ / 2) (1 / 4) := by simp [s]
    rw [hsub, abs_of_pos hpos]
    exact (min_le_left (δ / 2) (1 / 4)).trans_lt (half_lt_self hδ)
  have hval := hδ_lt hts hds
  have hs_gt : (1 / 2 : ℝ) < s.1 := hts
  simp only [Real.dist_eq, t0, hs_gt, ↓reduceIte, lt_self_iff_false, sub_zero, abs_one] at hval
  norm_num at hval

/-- Every càdlàg function on `[0, 1]` is uniformly bounded. -/
lemma IsCadlagOnIcc.exists_abs_le {f : I → ℝ} (hf : IsCadlagOnIcc f) :
    ∃ B : ℝ, ∀ t : I, |f t| ≤ B := by
  have hbdd : Bornology.IsBounded (f '' Set.univ) :=
    isBounded_image_of_isCadlag_of_isCompact ((isCadlagOnIcc_iff_isCadlag f).mp hf) isCompact_univ
  rcases (Metric.isBounded_iff_subset_closedBall (0 : ℝ)).mp hbdd with ⟨B, hB⟩
  exact ⟨B, fun t ↦ by simpa [Real.dist_eq] using hB ⟨t, mem_univ t, rfl⟩⟩

/-- The range of any càdlàg function on `[0, 1]` is bounded above. -/
lemma IsCadlagOnIcc.bddAbove {f : I → ℝ} (hf : IsCadlagOnIcc f) : BddAbove (Set.range f) := by
  rcases hf.exists_abs_le with ⟨B, hB⟩
  exact ⟨B, by rintro _ ⟨t, rfl⟩; exact le_trans (le_abs_self (f t)) (hB t)⟩

/-- The range of any càdlàg function on `[0, 1]` is bounded below. -/
lemma IsCadlagOnIcc.bddBelow {f : I → ℝ} (hf : IsCadlagOnIcc f) : BddBelow (Set.range f) := by
  rcases hf.exists_abs_le with ⟨B, hB⟩
  exact ⟨-B, by rintro _ ⟨t, rfl⟩; exact (abs_le.mp (hB t)).1⟩

private lemma exists_nat_lt_and_le_add_one_of_pos {x : ℝ} (hx : 0 < x) :
    ∃ m : ℕ, (m : ℝ) < x ∧ x ≤ (m : ℝ) + 1 := by
  rcases eq_or_lt_of_le (Nat.floor_le hx.le) with hfl | hlt
  · have hpos : 0 < ⌊x⌋₊ := Nat.pos_of_ne_zero fun h0 ↦ by simp [h0] at hfl; linarith
    refine ⟨⌊x⌋₊ - 1, ?_, ?_⟩ <;> (rw [Nat.cast_sub hpos]; push_cast; linarith)
  · exact ⟨⌊x⌋₊, hlt, (Nat.lt_floor_add_one x).le⟩

/-- For any sequence $f : \mathbb{N} \to \mathbb{R}$ and scale $n \in \mathbb{N}$, the flat-right
step interpolation $t \mapsto f(\lfloor n t \rfloor_+)$ is càdlàg on `[0, 1]`. -/
lemma isCadlagOnIcc_flatRight (f : ℕ → ℝ) (n : ℕ) :
    IsCadlagOnIcc (fun t : I ↦ f ⌊(n : ℝ) * (t : ℝ)⌋₊) := by
  refine ⟨fun t _ ↦ ?_, fun t ht ↦ ?_⟩
  · set k := ⌊(n : ℝ) * (t : ℝ)⌋₊
    have hopen : IsOpen {s : I | (n : ℝ) * (s : ℝ) < (k : ℝ) + 1} :=
      isOpen_lt (by fun_prop) continuous_const
    have hmem : {s : I | (n : ℝ) * (s : ℝ) < (k : ℝ) + 1} ∈ 𝓝[>] t :=
      nhdsWithin_le_nhds (hopen.mem_nhds (Nat.lt_floor_add_one ((n : ℝ) * (t : ℝ))))
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hmem, self_mem_nhdsWithin] with s hs1 hs2
    have hk_le : (k : ℝ) ≤ (n : ℝ) * (s : ℝ) :=
      (Nat.floor_le (mul_nonneg (Nat.cast_nonneg n) t.2.1)).trans
        (mul_le_mul_of_nonneg_left (le_of_lt hs2) (Nat.cast_nonneg n))
    have hfl : ⌊(n : ℝ) * (s : ℝ)⌋₊ = k :=
      (Nat.floor_eq_iff (mul_nonneg (Nat.cast_nonneg n) s.2.1)).mpr ⟨hk_le, hs1⟩
    simp [hfl, k]
  · rcases Nat.eq_zero_or_pos n with rfl | hn
    · exact ⟨f 0, by simpa using tendsto_const_nhds (x := f 0) (f := 𝓝[<] t)⟩
    · have hn_pos : (0 : ℝ) < (n : ℝ) := Nat.cast_pos.mpr hn
      rcases exists_nat_lt_and_le_add_one_of_pos (mul_pos hn_pos ht) with ⟨m, hm1, hm2⟩
      refine ⟨f m, ?_⟩
      have hopen : IsOpen {s : I | (m : ℝ) < (n : ℝ) * (s : ℝ)} :=
        isOpen_lt continuous_const (by fun_prop)
      have hmem : {s : I | (m : ℝ) < (n : ℝ) * (s : ℝ)} ∈ 𝓝[<] t :=
        nhdsWithin_le_nhds (hopen.mem_nhds hm1)
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [hmem, self_mem_nhdsWithin] with s hs1 hs2
      have hlt : (n : ℝ) * (s : ℝ) < (m : ℝ) + 1 :=
        (mul_lt_mul_of_pos_left hs2 hn_pos).trans_le hm2
      have hfl : ⌊(n : ℝ) * (s : ℝ)⌋₊ = m :=
        (Nat.floor_eq_iff (mul_nonneg (Nat.cast_nonneg n) s.2.1)).mpr ⟨hs1.le, hlt⟩
      simp [hfl]

end Cadlag

section TimeChange

/-- The group of order-preserving homeomorphisms (time changes) of `[0, 1]`. -/
structure TimeChange01 extends I ≃ₜ I where
  /-- A time change is strictly increasing on `[0, 1]`. -/
  strictMono' : StrictMono toFun

namespace TimeChange01

/-- Coercion of a time change to a function `I → I`. -/
instance instFunLike : FunLike TimeChange01 I I where
  coe lam := lam.toHomeomorph
  coe_injective lam mu h := by
    cases lam; cases mu; congr; exact DFunLike.coe_injective h

@[simp, grind =]
lemma mk_apply (h : I ≃ₜ I) (hs : StrictMono h) (t : I) : (⟨h, hs⟩ : TimeChange01) t = h t := rfl

/-- Two time changes are equal if they agree pointwise on `[0, 1]`. -/
@[ext]
lemma ext {lam mu : TimeChange01} (h : ∀ t : I, lam t = mu t) : lam = mu := DFunLike.ext lam mu h

/-- Every time change is strictly increasing. -/
lemma strictMono (lam : TimeChange01) : StrictMono lam := lam.strictMono'

/-- Every time change is monotone. -/
lemma monotone (lam : TimeChange01) : Monotone lam := lam.strictMono.monotone

/-- Every time change is continuous. -/
@[continuity, fun_prop]
lemma continuous (lam : TimeChange01) : Continuous lam := lam.toHomeomorph.continuous

/-- Every time change is bijective. -/
lemma bijective (lam : TimeChange01) : Function.Bijective lam := lam.toHomeomorph.bijective

/-- Every time change is injective. -/
lemma injective (lam : TimeChange01) : Function.Injective lam := lam.strictMono.injective

/-- Every time change is surjective. -/
lemma surjective (lam : TimeChange01) : Function.Surjective lam := lam.bijective.2

/-- Every time change fixes the left endpoint `0`. -/
@[simp, grind =]
lemma map_zero (lam : TimeChange01) : lam 0 = 0 :=
  le_antisymm ((lam.monotone unitInterval.nonneg').trans_eq (lam.toHomeomorph.apply_symm_apply 0))
    unitInterval.nonneg'

/-- Every time change fixes the right endpoint `1`. -/
@[simp, grind =]
lemma map_one (lam : TimeChange01) : lam 1 = 1 :=
  le_antisymm unitInterval.le_one'
    ((lam.toHomeomorph.apply_symm_apply 1).symm.trans_le (lam.monotone unitInterval.le_one'))

/-- The identity time change on `[0, 1]`. -/
def refl : TimeChange01 where
  toHomeomorph := Homeomorph.refl I
  strictMono' := strictMono_id

/-- Identity element of `TimeChange01`. -/
instance instOne : One TimeChange01 := ⟨refl⟩

/-- `TimeChange01` is inhabited by the identity time change. -/
instance instInhabited : Inhabited TimeChange01 := ⟨1⟩

@[simp, grind =]
lemma one_apply (t : I) : (1 : TimeChange01) t = t := rfl

@[simp, grind =]
lemma refl_apply (t : I) : refl t = t := rfl

/-- Composition of two time changes on `[0, 1]`. -/
def comp (lam mu : TimeChange01) : TimeChange01 where
  toHomeomorph := mu.toHomeomorph.trans lam.toHomeomorph
  strictMono' := lam.strictMono.comp mu.strictMono

/-- Multiplication on `TimeChange01` given by composition. -/
instance instMul : Mul TimeChange01 := ⟨comp⟩

@[simp, grind =]
lemma mul_apply (lam mu : TimeChange01) (t : I) : (lam * mu) t = lam (mu t) := rfl

@[simp, grind =]
lemma comp_apply (lam mu : TimeChange01) (t : I) : comp lam mu t = lam (mu t) := rfl

/-- The inverse of a time change on `[0, 1]` is strictly increasing. -/
lemma strictMono_symm (lam : TimeChange01) : StrictMono lam.toHomeomorph.symm := by
  intro a b hab
  by_contra hnot
  have hba : b ≤ a :=
    (lam.toHomeomorph.apply_symm_apply b).symm.trans_le
      ((lam.monotone (not_lt.mp hnot)).trans_eq (lam.toHomeomorph.apply_symm_apply a))
  exact not_le_of_gt hab hba

/-- The inverse time change on `[0, 1]`. -/
def symm (lam : TimeChange01) : TimeChange01 where
  toHomeomorph := lam.toHomeomorph.symm
  strictMono' := strictMono_symm lam

/-- Inversion on `TimeChange01`. -/
instance instInv : Inv TimeChange01 := ⟨symm⟩

@[simp, grind =]
lemma apply_inv_apply (lam : TimeChange01) (t : I) : lam (lam⁻¹ t) = t :=
  lam.toHomeomorph.apply_symm_apply t

@[simp, grind =]
lemma inv_apply_apply (lam : TimeChange01) (t : I) : lam⁻¹ (lam t) = t :=
  lam.toHomeomorph.symm_apply_apply t

@[simp, grind =]
lemma symm_apply (lam : TimeChange01) (t : I) : lam.symm t = lam⁻¹ t := rfl

/-- Characterization of the inverse time change: `lam⁻¹ t = s ↔ t = lam s`. -/
lemma inv_apply_eq_iff (lam : TimeChange01) {t s : I} : lam⁻¹ t = s ↔ t = lam s :=
  ⟨fun h ↦ by rw [← h, apply_inv_apply], fun h ↦ by rw [h, inv_apply_apply]⟩

/-- Group structure on `TimeChange01` under composition. -/
instance instGroup : Group TimeChange01 where
  mul_assoc _ _ _ := by ext; rfl
  one_mul _ := by ext; rfl
  mul_one _ := by ext; rfl
  inv_mul_cancel lam := by ext t; exact congrArg Subtype.val (inv_apply_apply lam t)

/-- A time change preserves right-sided neighborhoods. -/
lemma tendsto_nhdsGT (lam : TimeChange01) (t : I) : Tendsto lam (𝓝[>] t) (𝓝[>] (lam t)) :=
  tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
    (lam.continuous.continuousAt.tendsto.mono_left nhdsWithin_le_nhds)
    (eventually_nhdsWithin_of_forall fun _ hs ↦ lam.strictMono hs)

/-- A time change preserves left-sided neighborhoods. -/
lemma tendsto_nhdsLT (lam : TimeChange01) (t : I) : Tendsto lam (𝓝[<] t) (𝓝[<] (lam t)) :=
  tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
    (lam.continuous.continuousAt.tendsto.mono_left nhdsWithin_le_nhds)
    (eventually_nhdsWithin_of_forall fun _ hs ↦ lam.strictMono hs)

/-- Composing a càdlàg function on `[0, 1]` with a time change preserves the càdlàg property. -/
lemma isCadlagOnIcc_comp (lam : TimeChange01) {f : I → ℝ} (hf : IsCadlagOnIcc f) :
    IsCadlagOnIcc (f ∘ lam) := by
  refine ⟨fun t ht ↦ ?_, fun t ht ↦ ?_⟩
  · exact (hf.tendsto_nhdsGT (by simpa using lam.strictMono ht)).comp (lam.tendsto_nhdsGT t)
  · rcases hf.exists_tendsto_nhdsLT (by simpa using lam.strictMono ht) with ⟨L, hL⟩
    exact ⟨L, hL.comp (lam.tendsto_nhdsLT t)⟩

/-- For any time change $\lambda$, the range of $|\lambda(t) - t|$ on `[0, 1]` is bounded above
by $1$. -/
lemma bddAbove_range_abs_sub (lam : TimeChange01) :
    BddAbove (Set.range fun t : I ↦ |(lam t : ℝ) - (t : ℝ)|) := by
  refine ⟨1, ?_⟩
  rintro _ ⟨t, rfl⟩
  exact abs_sub_le_iff.mpr ⟨by linarith [(lam t).2.2, t.2.1], by linarith [(lam t).2.1, t.2.2]⟩

end TimeChange01

end TimeChange

section SkorokhodSpace

/-- The Skorokhod space $\mathcal{D}[0, 1]$ of real-valued càdlàg functions on `[0, 1]`. -/
structure SkorokhodD01 where
  /-- The underlying function on `[0, 1]`. -/
  toFun : I → ℝ
  /-- Proof that `toFun` is càdlàg on `[0, 1]`. -/
  cadlag : IsCadlagOnIcc toFun

namespace SkorokhodD01

/-- Coercion of an element of `SkorokhodD01` to a function `I → ℝ`. -/
instance instFunLike : FunLike SkorokhodD01 I ℝ where
  coe f := f.toFun
  coe_injective f g h := by cases f; cases g; congr

@[simp, grind =]
lemma mk_apply (f : I → ℝ) (hf : IsCadlagOnIcc f) (t : I) : (⟨f, hf⟩ : SkorokhodD01) t = f t := rfl

/-- Constant càdlàg path equal to `c` everywhere on `[0, 1]`. -/
def const (c : ℝ) : SkorokhodD01 := ⟨fun _ ↦ c, isCadlagOnIcc_const c⟩

@[simp, grind =]
lemma const_apply (c : ℝ) (t : I) : const c t = c := rfl

/-- Canonical inclusion of continuous paths `C(I, ℝ)` into `SkorokhodD01`. -/
def ofContinuous (f : C(I, ℝ)) : SkorokhodD01 := ⟨f, Continuous.isCadlagOnIcc f.continuous⟩

@[simp, grind =]
lemma ofContinuous_apply (f : C(I, ℝ)) (t : I) : ofContinuous f t = f t := rfl

/-- `SkorokhodD01` is inhabited by the zero function. -/
instance instInhabited : Inhabited SkorokhodD01 := ⟨const 0⟩

/-- `SkorokhodD01` is nontrivial (witnessed by the constant `0` and constant `1` paths). -/
instance instNontrivial : Nontrivial SkorokhodD01 :=
  ⟨const 0, const 1, fun h ↦ by
    have h0 := DFunLike.congr_fun h 0
    simp at h0⟩

/-- Non-surjectivity witness: `SkorokhodD01` strictly contains `C(I, ℝ)` via the indicator
$\mathbf{1}_{[1/2, 1]}$. -/
theorem exists_not_continuous_skorokhodD01 : ∃ f : SkorokhodD01, ¬ Continuous f := by
  refine ⟨⟨fun t : I ↦ if (1 / 2 : ℝ) ≤ t.1 then 1 else 0, isCadlagOnIcc_indicator_Ici_half⟩,
    fun hc ↦ ?_⟩
  let t0 : I := ⟨1 / 2, by norm_num, by norm_num⟩
  rcases Metric.continuousAt_iff.mp (hc.continuousAt (x := t0)) (1 / 2) (by norm_num) with
    ⟨δ, hδ, hδ_lt⟩
  have hpos : (0 : ℝ) < min (δ / 2) (1 / 4) := lt_min (half_pos hδ) (by norm_num)
  let s : I := ⟨(1 / 2 : ℝ) - min (δ / 2) (1 / 4),
    ⟨by linarith [min_le_right (δ / 2) (1 / 4)], by linarith⟩⟩
  have hds : dist s t0 < δ := by
    change |(s : ℝ) - (1 / 2 : ℝ)| < δ
    have hsub : (s : ℝ) - (1 / 2 : ℝ) = -min (δ / 2) (1 / 4) := by simp [s]
    rw [hsub, abs_neg, abs_of_pos hpos]
    exact (min_le_left (δ / 2) (1 / 4)).trans_lt (half_lt_self hδ)
  have hval := hδ_lt hds
  have hs_lt : ¬ (1 / 2 : ℝ) ≤ s.1 := not_le.mpr (sub_lt_self (1 / 2 : ℝ) hpos)
  simp only [mk_apply, Real.dist_eq, t0, hs_lt, le_refl, ↓reduceIte, zero_sub, abs_neg,
    abs_one] at hval
  norm_num at hval

/-- Two elements of `SkorokhodD01` are equal if they agree pointwise on `[0, 1]`. -/
@[ext]
lemma ext {f g : SkorokhodD01} (h : ∀ t : I, f t = g t) : f = g := DFunLike.ext f g h

/-- Every element of `SkorokhodD01` satisfies `IsCadlagOnIcc`. -/
lemma isCadlag (f : SkorokhodD01) : IsCadlagOnIcc f := f.cadlag

/-- Every element of `SkorokhodD01` satisfies Mathlib's `IsCadlag`. -/
lemma toIsCadlag (f : SkorokhodD01) : IsCadlag f := (isCadlagOnIcc_iff_isCadlag f).mp f.isCadlag

/-- Pointwise zero element of `SkorokhodD01`. -/
instance instZero : Zero SkorokhodD01 := ⟨const 0⟩

@[simp, grind =]
lemma zero_apply (t : I) : (0 : SkorokhodD01) t = 0 := rfl

/-- Pointwise addition on `SkorokhodD01`. -/
instance instAdd : Add SkorokhodD01 :=
  ⟨fun f g ↦ ⟨fun t ↦ f t + g t, f.isCadlag.add g.isCadlag⟩⟩

@[simp, grind =]
lemma add_apply (f g : SkorokhodD01) (t : I) : (f + g) t = f t + g t := rfl

/-- Pointwise negation on `SkorokhodD01`. -/
instance instNeg : Neg SkorokhodD01 :=
  ⟨fun f ↦ ⟨fun t ↦ -f t, f.isCadlag.neg⟩⟩

@[simp, grind =]
lemma neg_apply (f : SkorokhodD01) (t : I) : (-f) t = -f t := rfl

/-- Pointwise subtraction on `SkorokhodD01`. -/
instance instSub : Sub SkorokhodD01 :=
  ⟨fun f g ↦ ⟨fun t ↦ f t - g t, f.isCadlag.sub g.isCadlag⟩⟩

@[simp, grind =]
lemma sub_apply (f g : SkorokhodD01) (t : I) : (f - g) t = f t - g t := rfl

/-- Pointwise scalar multiplication on `SkorokhodD01` for any continuous scalar action on `ℝ`. -/
instance instSMul {R : Type*} [SMul R ℝ] [ContinuousConstSMul R ℝ] : SMul R SkorokhodD01 :=
  ⟨fun c f ↦ ⟨fun t ↦ c • f t, (isCadlagOnIcc_iff_isCadlag _).mpr (f.toIsCadlag.const_smul c)⟩⟩

@[simp, grind =]
lemma smul_apply {R : Type*} [SMul R ℝ] [ContinuousConstSMul R ℝ]
    (c : R) (f : SkorokhodD01) (t : I) : (c • f) t = c • f t := rfl

/-- Pointwise additive commutative monoid structure on `SkorokhodD01`. -/
instance instAddCommMonoid : AddCommMonoid SkorokhodD01 :=
  DFunLike.coe_injective.addCommMonoid _ rfl (fun _ _ ↦ rfl) (fun _ _ ↦ rfl)

/-- Pointwise additive commutative group structure on `SkorokhodD01`. -/
instance instAddCommGroup : AddCommGroup SkorokhodD01 :=
  DFunLike.coe_injective.addCommGroup _ rfl (fun _ _ ↦ rfl) (fun _ ↦ rfl)
    (fun _ _ ↦ rfl) (fun _ _ ↦ rfl) (fun _ _ ↦ rfl)

/-- Pointwise module structure on `SkorokhodD01` over any semiring acting continuously on `ℝ`
(in particular, the real vector space structure over `ℝ`). -/
instance instModule {R : Type*} [Semiring R] [Module R ℝ] [ContinuousConstSMul R ℝ] :
    Module R SkorokhodD01 :=
  DFunLike.coe_injective.module R ⟨⟨_, rfl⟩, fun _ _ ↦ rfl⟩ (fun _ _ ↦ rfl)

/-- The range of $f \in \mathcal{D}[0, 1]$ is bounded above. -/
lemma bddAbove_range (f : SkorokhodD01) : BddAbove (Set.range f) := f.isCadlag.bddAbove

/-- The range of $f \in \mathcal{D}[0, 1]$ is bounded below. -/
lemma bddBelow_range (f : SkorokhodD01) : BddBelow (Set.range f) := f.isCadlag.bddBelow

/-- For any $f, g \in \mathcal{D}[0, 1]$ and any map $\varphi : [0, 1] \to [0, 1]$, the set of
values $|f(\varphi(t)) - g(t)|$ is bounded above. -/
lemma bddAbove_range_abs_sub_comp (f g : SkorokhodD01) (φ : I → I) :
    BddAbove (Set.range fun t : I ↦ |f (φ t) - g t|) := by
  rcases f.isCadlag.exists_abs_le with ⟨Bf, hBf⟩
  rcases g.isCadlag.exists_abs_le with ⟨Bg, hBg⟩
  refine ⟨Bf + Bg, ?_⟩
  rintro _ ⟨t, rfl⟩
  exact (abs_sub _ _).trans (add_le_add (hBf (φ t)) (hBg t))

end SkorokhodD01

/-- Supremum distortion $\sup_{t \in [0, 1]} |\lambda(t) - t|$ of a time change $\lambda$. -/
noncomputable def timeChangeDist (lam : TimeChange01) : ℝ :=
  ⨆ t : I, |(lam t : ℝ) - (t : ℝ)|

lemma timeChangeDist_def (lam : TimeChange01) :
    timeChangeDist lam = ⨆ t : I, |(lam t : ℝ) - (t : ℝ)| := rfl

/-- Pointwise bound $|\lambda(t) - t| \le \mathrm{timeChangeDist}(\lambda)$. -/
lemma abs_sub_le_timeChangeDist (lam : TimeChange01) (t : I) :
    |(lam t : ℝ) - (t : ℝ)| ≤ timeChangeDist lam :=
  le_ciSup lam.bddAbove_range_abs_sub t

/-- Upper bound for `timeChangeDist` from a uniform pointwise bound on $|\lambda(t) - t|$. -/
lemma timeChangeDist_le {lam : TimeChange01} {c : ℝ}
    (h : ∀ t : I, |(lam t : ℝ) - (t : ℝ)| ≤ c) :
    timeChangeDist lam ≤ c :=
  ciSup_le h

/-- The time distortion `timeChangeDist lam` is non-negative. -/
lemma timeChangeDist_nonneg (lam : TimeChange01) : 0 ≤ timeChangeDist lam :=
  le_trans (abs_nonneg _) (abs_sub_le_timeChangeDist lam 0)

@[simp]
lemma timeChangeDist_one : timeChangeDist 1 = 0 := by simp [timeChangeDist_def]

@[simp]
lemma timeChangeDist_inv (lam : TimeChange01) : timeChangeDist lam⁻¹ = timeChangeDist lam := by
  rw [timeChangeDist_def, timeChangeDist_def, ← lam.toHomeomorph.toEquiv.iSup_comp]
  congr 1; ext t
  change |(lam⁻¹ (lam t) : ℝ) - (lam t : ℝ)| = |(lam t : ℝ) - (t : ℝ)|
  rw [TimeChange01.inv_apply_apply, abs_sub_comm]

/-- Subadditivity of `timeChangeDist` under composition of time changes. -/
lemma timeChangeDist_mul_le (lam₁ lam₂ : TimeChange01) :
    timeChangeDist (lam₁ * lam₂) ≤ timeChangeDist lam₁ + timeChangeDist lam₂ :=
  timeChangeDist_le fun t ↦
    (abs_sub_le (lam₁ (lam₂ t) : ℝ) (lam₂ t : ℝ) (t : ℝ)).trans
      (add_le_add (abs_sub_le_timeChangeDist lam₁ (lam₂ t)) (abs_sub_le_timeChangeDist lam₂ t))

/-- Billingsley's $J_1$ alignment cost of $f, g \in \mathcal{D}[0, 1]$ via a time change
$\lambda$. -/
noncomputable def skorokhodJ1Cost (f g : SkorokhodD01) (lam : TimeChange01) : ℝ :=
  max (timeChangeDist lam) (⨆ t : I, |f (lam t) - g t|)

lemma skorokhodJ1Cost_def (f g : SkorokhodD01) (lam : TimeChange01) :
    skorokhodJ1Cost f g lam = max (timeChangeDist lam) (⨆ t : I, |f (lam t) - g t|) := rfl

/-- The alignment cost `skorokhodJ1Cost f g lam` is non-negative. -/
lemma skorokhodJ1Cost_nonneg (f g : SkorokhodD01) (lam : TimeChange01) :
    0 ≤ skorokhodJ1Cost f g lam :=
  le_trans (timeChangeDist_nonneg lam) (le_max_left _ _)

/-- The range of `skorokhodJ1Cost f g` over `TimeChange01` is bounded below by $0$. -/
lemma bddBelow_range_skorokhodJ1Cost (f g : SkorokhodD01) :
    BddBelow (Set.range (skorokhodJ1Cost f g)) :=
  ⟨0, by rintro _ ⟨lam, rfl⟩; exact skorokhodJ1Cost_nonneg f g lam⟩

/-- The time distortion `timeChangeDist lam` is bounded by `skorokhodJ1Cost f g lam`. -/
lemma timeChangeDist_le_skorokhodJ1Cost (f g : SkorokhodD01) (lam : TimeChange01) :
    timeChangeDist lam ≤ skorokhodJ1Cost f g lam :=
  le_max_left _ _

/-- The time distortion $|\lambda(t) - t|$ is bounded by `skorokhodJ1Cost f g lam`. -/
lemma abs_timeChange_sub_le_skorokhodJ1Cost (f g : SkorokhodD01) (lam : TimeChange01) (t : I) :
    |(lam t : ℝ) - (t : ℝ)| ≤ skorokhodJ1Cost f g lam :=
  le_trans (abs_sub_le_timeChangeDist lam t) (le_max_left _ _)

/-- The value discrepancy $|f(\lambda(t)) - g(t)|$ is bounded by `skorokhodJ1Cost f g lam`. -/
lemma abs_apply_sub_le_skorokhodJ1Cost (f g : SkorokhodD01) (lam : TimeChange01) (t : I) :
    |f (lam t) - g t| ≤ skorokhodJ1Cost f g lam :=
  le_trans (le_ciSup (f.bddAbove_range_abs_sub_comp g lam) t) (le_max_right _ _)

/-- Upper bound for `skorokhodJ1Cost` from uniform bounds on time distortion and value
discrepancy. -/
lemma skorokhodJ1Cost_le {f g : SkorokhodD01} {lam : TimeChange01} {c : ℝ}
    (hlam : ∀ t : I, |(lam t : ℝ) - (t : ℝ)| ≤ c)
    (hval : ∀ t : I, |f (lam t) - g t| ≤ c) :
    skorokhodJ1Cost f g lam ≤ c :=
  max_le (timeChangeDist_le hlam) (ciSup_le hval)

@[simp]
lemma skorokhodJ1Cost_self_one (f : SkorokhodD01) : skorokhodJ1Cost f f 1 = 0 := by
  simp [skorokhodJ1Cost_def]

/-- Symmetry of `skorokhodJ1Cost` upon inverting the time change $\lambda$. -/
lemma skorokhodJ1Cost_inv (f g : SkorokhodD01) (lam : TimeChange01) :
    skorokhodJ1Cost g f lam⁻¹ = skorokhodJ1Cost f g lam := by
  rw [skorokhodJ1Cost_def, skorokhodJ1Cost_def, timeChangeDist_inv,
    ← lam.toHomeomorph.toEquiv.iSup_comp]
  congr 2; ext t
  change |g (lam⁻¹ (lam t)) - f (lam t)| = |f (lam t) - g t|
  rw [TimeChange01.inv_apply_apply, abs_sub_comm]

/-- Triangle inequality for `skorokhodJ1Cost` under composition of time changes. -/
lemma skorokhodJ1Cost_mul_le (f g h : SkorokhodD01) (lam₁ lam₂ : TimeChange01) :
    skorokhodJ1Cost f h (lam₁ * lam₂) ≤
      skorokhodJ1Cost f g lam₁ + skorokhodJ1Cost g h lam₂ :=
  max_le ((timeChangeDist_mul_le lam₁ lam₂).trans (add_le_add (le_max_left _ _) (le_max_left _ _)))
    (ciSup_le fun t ↦ (abs_sub_le (f (lam₁ (lam₂ t))) (g (lam₂ t)) (h t)).trans
      (add_le_add (abs_apply_sub_le_skorokhodJ1Cost f g lam₁ (lam₂ t))
        (abs_apply_sub_le_skorokhodJ1Cost g h lam₂ t)))

/-- Billingsley's Skorokhod $J_1$ distance on $\mathcal{D}[0, 1]$, defined as the infimum of
`skorokhodJ1Cost f g lam` over all time changes $\lambda$. -/
noncomputable def skorokhodJ1Dist (f g : SkorokhodD01) : ℝ :=
  ⨅ lam : TimeChange01, skorokhodJ1Cost f g lam

lemma skorokhodJ1Dist_def (f g : SkorokhodD01) :
    skorokhodJ1Dist f g = ⨅ lam : TimeChange01, skorokhodJ1Cost f g lam := rfl

/-- For any time change $\lambda$, `skorokhodJ1Dist f g` is at most `skorokhodJ1Cost f g lam`. -/
lemma skorokhodJ1Dist_le_cost (f g : SkorokhodD01) (lam : TimeChange01) :
    skorokhodJ1Dist f g ≤ skorokhodJ1Cost f g lam :=
  ciInf_le (bddBelow_range_skorokhodJ1Cost f g) lam

/-- Whenever `skorokhodJ1Dist f g < r`, there exists a time change $\lambda$ achieving alignment
cost strictly less than $r$. -/
lemma exists_timeChange01_skorokhodJ1Cost_lt {f g : SkorokhodD01} {r : ℝ}
    (h : skorokhodJ1Dist f g < r) :
    ∃ lam : TimeChange01, skorokhodJ1Cost f g lam < r :=
  exists_lt_of_ciInf_lt h

/-- The Skorokhod $J_1$ distance is non-negative. -/
lemma skorokhodJ1Dist_nonneg (f g : SkorokhodD01) : 0 ≤ skorokhodJ1Dist f g :=
  le_ciInf (skorokhodJ1Cost_nonneg f g)

@[simp]
lemma skorokhodJ1Dist_self (f : SkorokhodD01) : skorokhodJ1Dist f f = 0 :=
  le_antisymm (by simpa using skorokhodJ1Dist_le_cost f f 1) (skorokhodJ1Dist_nonneg f f)

/-- The Skorokhod $J_1$ distance is symmetric. -/
lemma skorokhodJ1Dist_comm (f g : SkorokhodD01) : skorokhodJ1Dist f g = skorokhodJ1Dist g f := by
  rw [skorokhodJ1Dist_def, skorokhodJ1Dist_def, ← (Equiv.inv TimeChange01).iInf_comp]
  congr 1; ext lam; exact skorokhodJ1Cost_inv g f lam

/-- Triangle inequality for the Skorokhod $J_1$ distance on $\mathcal{D}[0, 1]$. -/
lemma skorokhodJ1Dist_triangle (f g h : SkorokhodD01) :
    skorokhodJ1Dist f h ≤ skorokhodJ1Dist f g + skorokhodJ1Dist g h := by
  refine le_of_forall_pos_le_add fun ε hε ↦ ?_
  rcases exists_timeChange01_skorokhodJ1Cost_lt (lt_add_of_pos_right (skorokhodJ1Dist f g)
    (half_pos hε)) with ⟨lam₁, hlam₁⟩
  rcases exists_timeChange01_skorokhodJ1Cost_lt (lt_add_of_pos_right (skorokhodJ1Dist g h)
    (half_pos hε)) with ⟨lam₂, hlam₂⟩
  have hcost := (skorokhodJ1Dist_le_cost f h (lam₁ * lam₂)).trans
    (skorokhodJ1Cost_mul_le f g h lam₁ lam₂)
  linarith

/-- At the left endpoint `0`, $|f(0) - g(0)| \le d_{J_1}(f, g)$. -/
lemma abs_apply_zero_sub_le_skorokhodJ1Dist (f g : SkorokhodD01) :
    |f 0 - g 0| ≤ skorokhodJ1Dist f g :=
  le_ciInf fun lam ↦ by simpa using abs_apply_sub_le_skorokhodJ1Cost f g lam 0

/-- At the right endpoint `1`, $|f(1) - g(1)| \le d_{J_1}(f, g)$. -/
lemma abs_apply_one_sub_le_skorokhodJ1Dist (f g : SkorokhodD01) :
    |f 1 - g 1| ≤ skorokhodJ1Dist f g :=
  le_ciInf fun lam ↦ by simpa using abs_apply_sub_le_skorokhodJ1Cost f g lam 1

private lemma exists_delta_nhdsGT_unitInterval {f : I → ℝ} {t : I}
    (hf : Tendsto f (𝓝[>] t) (𝓝 (f t))) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ u : I, t < u → (u : ℝ) - (t : ℝ) < δ → |f u - f t| < ε := by
  rcases Metric.tendsto_nhdsWithin_nhds.mp hf ε hε with ⟨δ, hδ, hfδ⟩
  refine ⟨δ, hδ, fun u htu hdist ↦ ?_⟩
  have hdu : dist u t < δ := by
    change |(u : ℝ) - (t : ℝ)| < δ
    have hlt : (t : ℝ) < (u : ℝ) := htu
    rwa [abs_of_pos (sub_pos.mpr hlt)]
  simpa [Real.dist_eq] using hfδ htu hdu

private lemma dist_apply_le_of_skorokhodJ1Dist_eq_zero {f g : SkorokhodD01}
    (h : skorokhodJ1Dist f g = 0) {t : I} (ht1 : t < 1) {ε : ℝ} (hε : 0 < ε) :
    dist (f t) (g t) ≤ ε := by
  rcases exists_delta_nhdsGT_unitInterval (f.isCadlag.tendsto_nhdsGT ht1)
      (by linarith : 0 < ε / 3) with ⟨δ₁, hδ₁, hfδ⟩
  rcases exists_delta_nhdsGT_unitInterval (g.isCadlag.tendsto_nhdsGT ht1)
      (by linarith : 0 < ε / 3) with ⟨δ₂, hδ₂, hgδ⟩
  set δ := min (min δ₁ δ₂) (1 - (t : ℝ))
  have hδ_pos : 0 < δ := lt_min (lt_min hδ₁ hδ₂) (sub_pos.mpr ht1)
  let s : I := ⟨(t : ℝ) + δ / 2,
    ⟨by linarith [t.2.1, hδ_pos], by linarith [min_le_right (min δ₁ δ₂) (1 - (t : ℝ))]⟩⟩
  have hts : t < s := by rw [← Subtype.coe_lt_coe]; change (t : ℝ) < (t : ℝ) + δ / 2; linarith
  have hinf_lt : skorokhodJ1Dist f g < min (δ / 2) (ε / 3) := by
    rw [h]; exact lt_min (half_pos hδ_pos) (by linarith)
  rcases exists_timeChange01_skorokhodJ1Cost_lt hinf_lt with ⟨lam, hlam⟩
  have hlam_dist : |(lam s : ℝ) - (s : ℝ)| < δ / 2 :=
    (abs_timeChange_sub_le_skorokhodJ1Cost f g lam s).trans_lt (hlam.trans_le (min_le_left _ _))
  have hlam_val : |f (lam s) - g s| < ε / 3 :=
    (abs_apply_sub_le_skorokhodJ1Cost f g lam s).trans_lt (hlam.trans_le (min_le_right _ _))
  have htlams : t < lam s := by
    rw [← Subtype.coe_lt_coe]
    linarith [(abs_lt.mp hlam_dist).1, show (s : ℝ) = (t : ℝ) + δ / 2 from rfl]
  have hft : |f (lam s) - f t| < ε / 3 := hfδ (lam s) htlams (by
    have : δ ≤ δ₁ := (min_le_left _ _).trans (min_le_left _ _)
    linarith [(abs_lt.mp hlam_dist).2, show (s : ℝ) = (t : ℝ) + δ / 2 from rfl])
  have hgt : |g s - g t| < ε / 3 := hgδ s hts (by
    have : δ ≤ δ₂ := (min_le_left _ _).trans (min_le_right _ _)
    linarith [show (s : ℝ) = (t : ℝ) + δ / 2 from rfl])
  rw [Real.dist_eq]
  linarith [abs_sub_le (f t) (f (lam s)) (g t), abs_sub_le (f (lam s)) (g s) (g t),
    abs_sub_comm (f t) (f (lam s))]

/-- Separation of points for the Skorokhod $J_1$ distance. -/
lemma eq_of_skorokhodJ1Dist_eq_zero {f g : SkorokhodD01} (h : skorokhodJ1Dist f g = 0) :
    f = g := by
  ext t
  rcases eq_or_lt_of_le (unitInterval.le_one' (t := t)) with rfl | ht1
  · have h1 := abs_apply_one_sub_le_skorokhodJ1Dist f g
    rw [h] at h1
    exact sub_eq_zero.mp (abs_nonpos_iff.mp h1)
  · exact eq_of_forall_dist_le fun _ hε ↦ dist_apply_le_of_skorokhodJ1Dist_eq_zero h ht1 hε

@[simp]
lemma skorokhodJ1Dist_eq_zero_iff {f g : SkorokhodD01} : skorokhodJ1Dist f g = 0 ↔ f = g :=
  ⟨eq_of_skorokhodJ1Dist_eq_zero, by rintro rfl; exact skorokhodJ1Dist_self f⟩

/-- Billingsley's $J_1$ metric space structure on `SkorokhodD01`. -/
noncomputable instance SkorokhodD01.instMetricSpace : MetricSpace SkorokhodD01 where
  dist := skorokhodJ1Dist
  dist_self := skorokhodJ1Dist_self
  dist_comm := skorokhodJ1Dist_comm
  dist_triangle := skorokhodJ1Dist_triangle
  eq_of_dist_eq_zero := eq_of_skorokhodJ1Dist_eq_zero

@[simp, grind =]
lemma SkorokhodD01.dist_eq (f g : SkorokhodD01) : dist f g = skorokhodJ1Dist f g := rfl

/-- Borel measurable space structure on `SkorokhodD01` induced by the $J_1$ metric topology. -/
noncomputable instance SkorokhodD01.instMeasurableSpace : MeasurableSpace SkorokhodD01 :=
  borel SkorokhodD01

/-- `SkorokhodD01` is a Borel space with respect to its $J_1$ topology. -/
instance SkorokhodD01.instBorelSpace : BorelSpace SkorokhodD01 := ⟨rfl⟩

/-- The Skorokhod $J_1$ distance is bounded above by the uniform distance. -/
lemma dist_le_sup_abs (f g : SkorokhodD01) {C : ℝ} (hC : 0 ≤ C)
    (h : ∀ t : I, |f t - g t| ≤ C) :
    dist f g ≤ C :=
  (skorokhodJ1Dist_le_cost f g 1).trans (by
    simpa [skorokhodJ1Cost_def] using max_le hC (ciSup_le h))

/-- Uniform $L^\infty$ bound on a $J_1$ ball: if $|f(s)| \le B$ for all $s \in [0, 1]$, then
$|g(t)| \le B + d_{J_1}(f, g)$ for every $g \in \mathcal{D}[0, 1]$ and $t \in [0, 1]$. -/
lemma abs_apply_le_of_dist {f g : SkorokhodD01} {B : ℝ} (hB : ∀ s : I, |f s| ≤ B) (t : I) :
    |g t| ≤ B + dist f g := by
  rw [SkorokhodD01.dist_eq, ← sub_le_iff_le_add']
  refine le_ciInf fun lam ↦ ?_
  have h1 := abs_apply_sub_le_skorokhodJ1Cost f g lam t
  linarith [abs_sub_abs_le_abs_sub (g t) (f (lam t)), abs_sub_comm (f (lam t)) (g t), hB (lam t)]

/-- Point evaluation at `0` is 1-Lipschitz on `SkorokhodD01`. -/
lemma lipschitzWith_eval_zero : LipschitzWith 1 (fun f : SkorokhodD01 ↦ f 0) :=
  lipschitzWith_iff_dist_le_mul.mpr fun f g ↦ by
    simpa [Real.dist_eq] using abs_apply_zero_sub_le_skorokhodJ1Dist f g

/-- Point evaluation at `0` is continuous on `SkorokhodD01`. -/
@[continuity]
lemma continuous_eval_zero : Continuous (fun f : SkorokhodD01 ↦ f 0) :=
  lipschitzWith_eval_zero.continuous

/-- Point evaluation at `1` is 1-Lipschitz on `SkorokhodD01`. -/
lemma lipschitzWith_eval_one : LipschitzWith 1 (fun f : SkorokhodD01 ↦ f 1) :=
  lipschitzWith_iff_dist_le_mul.mpr fun f g ↦ by
    simpa [Real.dist_eq] using abs_apply_one_sub_le_skorokhodJ1Dist f g

/-- Point evaluation at `1` is continuous on `SkorokhodD01`. -/
@[continuity]
lemma continuous_eval_one : Continuous (fun f : SkorokhodD01 ↦ f 1) :=
  lipschitzWith_eval_one.continuous

/-- Point evaluation $g \mapsto g(t)$ on `SkorokhodD01` is continuous at every
$f \in \mathcal{D}[0, 1]$ that is continuous at $t \in [0, 1]$. -/
theorem continuousAt_eval_of_continuousAt {f : SkorokhodD01} {t : I} (hf : ContinuousAt f t) :
    ContinuousAt (fun g : SkorokhodD01 ↦ g t) f := by
  rw [Metric.continuousAt_iff]
  intro ε hε
  rcases Metric.continuousAt_iff.mp hf (ε / 2) (half_pos hε) with ⟨δ, hδ, hfδ⟩
  refine ⟨min δ (ε / 2), lt_min hδ (half_pos hε), fun g hgf ↦ ?_⟩
  have hfg : skorokhodJ1Dist f g < min δ (ε / 2) := by
    simpa [SkorokhodD01.dist_eq, skorokhodJ1Dist_comm] using hgf
  rcases exists_timeChange01_skorokhodJ1Cost_lt hfg with ⟨lam, hlam⟩
  have hdt : dist (lam t) t < δ :=
    (abs_timeChange_sub_le_skorokhodJ1Cost f g lam t).trans_lt (hlam.trans_le (min_le_left _ _))
  have h1 : |f (lam t) - f t| < ε / 2 := by simpa [Real.dist_eq] using hfδ hdt
  have h2 : |f (lam t) - g t| < ε / 2 :=
    (abs_apply_sub_le_skorokhodJ1Cost f g lam t).trans_lt (hlam.trans_le (min_le_right _ _))
  rw [Real.dist_eq]
  linarith [abs_sub_le (g t) (f (lam t)) (f t), abs_sub_comm (g t) (f (lam t))]

end SkorokhodSpace

section FlatRightEmbedding

/-- Flat-right piecewise-constant embedding of a sequence $f : \mathbb{N} \to \mathbb{R}$ at scale
$n \in \mathbb{N}$ into `SkorokhodD01`, given by $t \mapsto f(\lfloor n t \rfloor_+)$. -/
noncomputable def flatRightInterpD01 (f : ℕ → ℝ) (n : ℕ) : SkorokhodD01 :=
  ⟨fun t : I ↦ f ⌊(n : ℝ) * (t : ℝ)⌋₊, isCadlagOnIcc_flatRight f n⟩

@[simp, grind =]
lemma flatRightInterpD01_apply (f : ℕ → ℝ) (n : ℕ) (t : I) :
    flatRightInterpD01 f n t = f ⌊(n : ℝ) * (t : ℝ)⌋₊ := rfl

lemma flatRightInterpD01_zero (f : ℕ → ℝ) (n : ℕ) : flatRightInterpD01 f n 0 = f 0 := by simp

lemma flatRightInterpD01_one (f : ℕ → ℝ) (n : ℕ) : flatRightInterpD01 f n 1 = f n := by simp

lemma flatRightInterpD01_grid (f : ℕ → ℝ) {n k : ℕ} (hn : 0 < n) (hk : (k : ℝ) / (n : ℝ) ∈ I) :
    flatRightInterpD01 f n ⟨(k : ℝ) / (n : ℝ), hk⟩ = f k := by
  simp [mul_div_cancel₀ (k : ℝ) (Nat.cast_ne_zero.mpr hn.ne')]

private lemma floor_mul_le_of_unitInterval (n : ℕ) (t : I) : ⌊(n : ℝ) * (t : ℝ)⌋₊ ≤ n :=
  Nat.floor_le_of_le (by simpa using mul_le_mul_of_nonneg_left t.2.2 (Nat.cast_nonneg n))

/-- The $J_1$ distance between two flat-right interpolations at scale $n$ is bounded by the
maximum coordinatewise difference over $k \le n$. -/
lemma dist_flatRightInterpD01_le (f g : ℕ → ℝ) (n : ℕ) {C : ℝ} (hC : 0 ≤ C)
    (h : ∀ k ≤ n, |f k - g k| ≤ C) :
    dist (flatRightInterpD01 f n) (flatRightInterpD01 g n) ≤ C :=
  dist_le_sup_abs _ _ hC fun t ↦ h _ (floor_mul_le_of_unitInterval n t)

/-- The flat-right embedding of the first $n + 1$ coordinates `(Fin (n + 1) → ℝ) → SkorokhodD01`
is 1-Lipschitz for the supremum metric on `Fin (n + 1) → ℝ` and Billingsley's $J_1$ metric. -/
lemma lipschitzWith_flatRightInterpD01_fin (n : ℕ) :
    LipschitzWith 1 (fun v : Fin (n + 1) → ℝ ↦
      flatRightInterpD01 (fun k ↦ if hk : k < n + 1 then v ⟨k, hk⟩ else 0) n) := by
  refine lipschitzWith_iff_dist_le_mul.mpr fun v w ↦ ?_
  simp only [NNReal.coe_one, one_mul]
  refine dist_flatRightInterpD01_le _ _ n dist_nonneg fun k hk ↦ ?_
  have hlt : k < n + 1 := Nat.lt_succ_of_le hk
  simp only [hlt, ↓reduceDIte]
  simpa [Real.dist_eq] using dist_le_pi_dist v w ⟨k, hlt⟩

/-- The flat-right embedding of the first $n + 1$ coordinates `(Fin (n + 1) → ℝ) → SkorokhodD01`
is continuous. -/
lemma continuous_flatRightInterpD01_fin (n : ℕ) :
    Continuous (fun v : Fin (n + 1) → ℝ ↦
      flatRightInterpD01 (fun k ↦ if hk : k < n + 1 then v ⟨k, hk⟩ else 0) n) :=
  (lipschitzWith_flatRightInterpD01_fin n).continuous

private lemma flatRightInterpD01_trunc_eq (f : ℕ → ℝ) (n : ℕ) :
    flatRightInterpD01 (fun k ↦ if _ : k < n + 1 then f k else 0) n =
      flatRightInterpD01 f n := by
  ext t
  have hlt : ⌊(n : ℝ) * (t : ℝ)⌋₊ < n + 1 :=
    Nat.lt_succ_of_le (floor_mul_le_of_unitInterval n t)
  simp only [flatRightInterpD01_apply, hlt, ↓reduceDIte]

/-- If each coordinate random variable $X_k$ ($k \le n$) is measurable, then the flat-right
interpolation `ω ↦ flatRightInterpD01 (X · ω) n` is Borel measurable into `SkorokhodD01`. -/
theorem measurable_flatRightInterpD01 {Ω : Type*} [MeasurableSpace Ω]
    {X : ℕ → Ω → ℝ} {n : ℕ} (hX : ∀ k ≤ n, Measurable (X k)) :
    Measurable (fun ω ↦ flatRightInterpD01 (fun k ↦ X k ω) n) := by
  have htuple : Measurable (fun ω (i : Fin (n + 1)) ↦ X i.1 ω) :=
    Measurable.of_eval fun i ↦ hX i.1 (Nat.le_of_lt_succ i.2)
  simpa only [Function.comp_def, flatRightInterpD01_trunc_eq] using
    (continuous_flatRightInterpD01_fin n).measurable.comp htuple

/-- If each coordinate random variable $X_k$ ($k \le n$) is a.e.-measurable with respect to `P`,
then the flat-right interpolation `ω ↦ flatRightInterpD01 (X · ω) n` is a.e.-measurable into
`SkorokhodD01`. -/
theorem aemeasurable_flatRightInterpD01 {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : ℕ → Ω → ℝ} {n : ℕ} (hX : ∀ k ≤ n, AEMeasurable (X k) P) :
    AEMeasurable (fun ω ↦ flatRightInterpD01 (fun k ↦ X k ω) n) P := by
  have htuple : AEMeasurable (fun ω (i : Fin (n + 1)) ↦ X i.1 ω) P :=
    AEMeasurable.of_eval fun i ↦ hX i.1 (Nat.le_of_lt_succ i.2)
  simpa only [Function.comp_def, flatRightInterpD01_trunc_eq] using
    (continuous_flatRightInterpD01_fin n).measurable.comp_aemeasurable htuple

end FlatRightEmbedding

section SupremumFunctional

/-- The supremum functional $f \mapsto \sup_{t \in [0, 1]} f(t)$ on `SkorokhodD01`. -/
noncomputable def supFunctional (f : SkorokhodD01) : ℝ := sSup (Set.range f)

lemma supFunctional_def (f : SkorokhodD01) : supFunctional f = sSup (Set.range f) := rfl

/-- For every $f \in \mathcal{D}[0, 1]$ and $t \in [0, 1]$, $f(t) \le \mathrm{supFunctional}(f)$. -/
lemma le_supFunctional (f : SkorokhodD01) (t : I) : f t ≤ supFunctional f :=
  le_csSup f.bddAbove_range ⟨t, rfl⟩

/-- If $f(t) \le c$ for all $t \in [0, 1]$, then $\mathrm{supFunctional}(f) \le c$. -/
lemma supFunctional_le {f : SkorokhodD01} {c : ℝ} (hc : ∀ t : I, f t ≤ c) :
    supFunctional f ≤ c :=
  csSup_le (Set.range_nonempty f) (by rintro _ ⟨t, rfl⟩; exact hc t)

@[simp]
lemma iSup_comp_timeChange01 (f : SkorokhodD01) (lam : TimeChange01) :
    (⨆ t : I, f (lam t)) = supFunctional f :=
  lam.toHomeomorph.toEquiv.iSup_comp

private lemma abs_supFunctional_sub_le_cost (f g : SkorokhodD01) (lam : TimeChange01) :
    |supFunctional f - supFunctional g| ≤ skorokhodJ1Cost f g lam := by
  have hle : ∀ a b : SkorokhodD01, ∀ mu : TimeChange01,
      supFunctional a - supFunctional b ≤ skorokhodJ1Cost a b mu := by
    intro a b mu
    rw [← iSup_comp_timeChange01 a mu, sub_le_iff_le_add]
    refine ciSup_le fun t ↦ ?_
    linarith [le_supFunctional b t, (abs_le.mp (abs_apply_sub_le_skorokhodJ1Cost a b mu t)).2]
  exact abs_sub_le_iff.mpr ⟨hle f g lam, by simpa [skorokhodJ1Cost_inv] using hle g f lam⁻¹⟩

/-- The supremum functional `supFunctional` is 1-Lipschitz with respect to the Skorokhod $J_1$
metric. -/
lemma lipschitzWith_supFunctional : LipschitzWith 1 supFunctional :=
  lipschitzWith_iff_dist_le_mul.mpr fun f g ↦ by
    have h : |supFunctional f - supFunctional g| ≤ skorokhodJ1Dist f g :=
      le_ciInf (abs_supFunctional_sub_le_cost f g)
    simpa [Real.dist_eq] using h

/-- The supremum functional `supFunctional` is continuous with respect to the Skorokhod $J_1$
topology. -/
@[continuity, fun_prop]
lemma continuous_supFunctional : Continuous supFunctional :=
  lipschitzWith_supFunctional.continuous

/-- For any sequence $f : \mathbb{N} \to \mathbb{R}$ and $n \in \mathbb{N}$, the supremum
functional of `flatRightInterpD01 f n` equals $\max_{0 \le k \le n} f(k)$. -/
lemma supFunctional_flatRightInterpD01 (f : ℕ → ℝ) (n : ℕ) :
    supFunctional (flatRightInterpD01 f n) =
      Finset.sup' (Finset.range (n + 1)) (by simp) f := by
  apply le_antisymm
  · refine supFunctional_le fun t ↦ Finset.le_sup' f ?_
    exact Finset.mem_range.mpr (Nat.lt_succ_of_le (floor_mul_le_of_unitInterval n t))
  · refine Finset.sup'_le _ f fun k hk ↦ ?_
    rcases Nat.eq_zero_or_pos n with rfl | hn
    · have hk0 : k = 0 := by simpa using Finset.mem_range.mp hk
      subst hk0
      simpa using le_supFunctional (flatRightInterpD01 f 0) 0
    · have hk_mem : (k : ℝ) / (n : ℝ) ∈ I :=
        unitInterval.div_mem (Nat.cast_nonneg k) (Nat.cast_nonneg n)
          (Nat.cast_le.mpr (Nat.lt_succ_iff.mp (Finset.mem_range.mp hk)))
      simpa [flatRightInterpD01_grid f hn hk_mem] using
        le_supFunctional (flatRightInterpD01 f n) ⟨(k : ℝ) / (n : ℝ), hk_mem⟩

/-- The superlevel set $\{f \in \mathcal{D}[0, 1] \mid c \le \mathrm{supFunctional}(f)\}$ is
closed in the Skorokhod $J_1$ topology for every $c \in \mathbb{R}$. -/
lemma isClosed_supFunctional_ge (c : ℝ) : IsClosed {f : SkorokhodD01 | c ≤ supFunctional f} :=
  isClosed_Ici.preimage continuous_supFunctional

/-- If a sequence of probability measures $\mu_n$ on `SkorokhodD01` satisfies
$\mu_n(\{f \mid c \le \mathrm{supFunctional}(f)\}) \to 1$ for every $c \in \mathbb{R}$, then
$(\mu_n)$ has no weak limit in `ProbabilityMeasure SkorokhodD01`. -/
theorem not_tendsto_probabilityMeasure_skorokhodD01_of_supFunctional
    {μs : ℕ → ProbabilityMeasure SkorokhodD01}
    (hdiv : ∀ c : ℝ,
      Tendsto (fun n ↦ (μs n : Measure SkorokhodD01).real {f | c ≤ supFunctional f})
        atTop (𝓝 1))
    (ν : ProbabilityMeasure SkorokhodD01) :
    ¬ Tendsto μs atTop (𝓝 ν) := by
  intro hlim
  have hge_one : ∀ c : ℝ, (1 : ℝ≥0∞) ≤ (ν : Measure SkorokhodD01) {f | c ≤ supFunctional f} := by
    intro c
    have hport := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hlim
      (isClosed_supFunctional_ge c)
    have hto1 : Tendsto (fun n ↦ (μs n : Measure SkorokhodD01) {f | c ≤ supFunctional f})
        atTop (𝓝 1) := by
      simpa [Measure.real, ENNReal.ofReal_toReal (measure_ne_top _ _)] using
        ENNReal.tendsto_ofReal (hdiv c)
    rwa [hto1.limsup_eq] at hport
  have h_antitone : Antitone (fun k : ℕ ↦ {f : SkorokhodD01 | (k : ℝ) ≤ supFunctional f}) :=
    fun _ _ hij _ hf ↦ le_trans (Nat.cast_le (α := ℝ).mpr hij) hf
  have h_inter : (⋂ k : ℕ, {f : SkorokhodD01 | (k : ℝ) ≤ supFunctional f}) = ∅ := by
    ext f
    simp only [mem_iInter, mem_ofPred_eq, mem_empty_iff_false, iff_false, not_forall, not_le]
    exact exists_nat_gt (supFunctional f)
  have h_tendsto0 :
      Tendsto (fun k : ℕ ↦ (ν : Measure SkorokhodD01) {f | (k : ℝ) ≤ supFunctional f})
        atTop (𝓝 0) := by
    have hinter := tendsto_measure_iInter_atTop
      (fun k : ℕ ↦ (isClosed_supFunctional_ge (k : ℝ)).measurableSet.nullMeasurableSet)
      h_antitone ⟨0, measure_ne_top (ν : Measure SkorokhodD01) _⟩
    simpa [h_inter, Function.comp_def] using hinter
  have h10 : (1 : ℝ≥0∞) ≤ 0 :=
    ge_of_tendsto h_tendsto0 (Eventually.of_forall fun k ↦ hge_one (k : ℝ))
  exact not_le_of_gt zero_lt_one h10

/-- If a sequence of `SkorokhodD01`-valued random elements $X_n$ on $(\Omega, P)$ satisfies
$P(\mathrm{supFunctional}(X_n) \ge c) \to 1$ as $n \to \infty$ for every $c \in \mathbb{R}$, then
$(X_n)$ does not converge in distribution in `SkorokhodD01` to any random element $Z$. -/
theorem not_tendstoInDistribution_skorokhodD01_of_supFunctional
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : ℕ → Ω → SkorokhodD01}
    (hdiv : ∀ c : ℝ, Tendsto (fun n ↦ P.real {ω | c ≤ supFunctional (X n ω)}) atTop (𝓝 1))
    (Z : Ω' → SkorokhodD01) :
    ¬ TendstoInDistribution X atTop Z (fun _ ↦ P) P' := by
  intro hdist
  refine not_tendsto_probabilityMeasure_skorokhodD01_of_supFunctional
    (μs := fun n ↦ ⟨P.map (X n), inferInstance⟩)
    (fun c ↦ (hdiv c).congr fun n ↦ ?_) ⟨P'.map Z, inferInstance⟩ hdist.tendsto
  have hm : MeasurableSet {f : SkorokhodD01 | c ≤ supFunctional f} :=
    (isClosed_supFunctional_ge c).measurableSet
  simp [Measure.real, Measure.map_apply_of_aemeasurable (hdist.forall_aemeasurable n) hm,
    Set.preimage]

end SupremumFunctional

end ProbabilityTheory
