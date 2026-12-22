module

public import UnivariateML.Family.AE17SGEDSubunit

import Mathlib.MeasureTheory.Measure.Haar.Disintegration
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Skewed GED with shape held at one (asymmetric Laplace), skew free

At shape one the weighted two-piece likelihood has join `c` and side widths
`a, b`. Its mean is `c + b - a` and its variance `a² + b²` (`mem_slice`). With
the mean and the variance each free or held at one value, almost every sample
with at least three distinct levels has at most one global maximizer. The
domain is `AE17SGEDSubunit.domain {1} M V univ` and the likelihood
`AE4SGED.logLik`. The set `AE4SGED.momentDomain {1} M V univ` is empty, since it
requires shape above one, and is not used.

`shape_one_winners_ae_unique` is the version for a fit over any set of shapes
that contains one: its winners of shape one are winners of the slice.

## Proof

`ae_slope_eq` compares two countably covered families of sections. For almost
every sample, two that both attain the common top height have the same slope in
each level. It is applied to all admissible fits in a level away from their
joins and, with the mean held, to the fits whose join is level `j`, in that level.

* Mean and sd free. Stationarity in each width puts a level strictly on each
  side of a winning join. Two winners therefore share both widths, and
  stationarity then fixes the join.
* Sd held. A level away from both joins gives one common width, hence both.
  With the mean held this fixes the join. With the mean free, stationarity along
  the circle `a² + b² = sd²` does.
* Mean held, sd free. Equal joins reduce to one common width. For joins
  `c < c'`, all levels but one lie, up to reflection, at or above `c'`, and the
  lowest is at `c`. Its slope in the first fit and stationarity of the second
  fit in its left width contradict each other.

## Deviations

None in the statements. The samples are vectors of `n ≥ 3` distinct levels with
fixed positive counts. The held-mean step replaces the null-set argument of the
[written proof](../../../research/evaluations/2026-12-21-uniqueness-audit.md)
by a direct contradiction after the slope equalities.
-/

@[expose] public section

open Set MeasureTheory Real Filter
open scoped Topology

namespace UnivariateML.AE17SGEDLaplace

open AE4SGED (Parameter logLik)
open AE17SGEDSubunit (domain)

noncomputable section

variable {n : ℕ}

/-! ### Slopes of tied charts -/

/-- On a ball, two parameter pieces whose slopes in level `k` are separated by
`m₂ < m₁` have equal attained heights only on a null set. -/
private theorem piece_null {P Q : Type*} {f : P → (Fin n → ℝ) → ℝ} {g : Q → (Fin n → ℝ) → ℝ}
    (k : Fin n) {m₁ m₂ : ℝ} (hm : m₂ < m₁) (A : Set P) (B : Set Q) {O : Set (Fin n → ℝ)}
    (hO : IsOpen O) (hf : ∀ p ∈ A, ContinuousOn (f p) O) (hg : ∀ q ∈ B, ContinuousOn (g q) O)
    (hfs : ∀ p ∈ A, ∀ y ∈ O, ∀ s, 0 < s → y + (Pi.single k s : Fin n → ℝ) ∈ O →
      f p y + m₁ * s ≤ f p (y + (Pi.single k s : Fin n → ℝ)))
    (hgs : ∀ q ∈ B, ∀ y ∈ O, ∀ s, 0 < s → y + (Pi.single k s : Fin n → ℝ) ∈ O →
      g q (y + (Pi.single k s : Fin n → ℝ)) ≤ g q y + m₂ * s) :
    volume {y | y ∈ O ∧ ∃ p ∈ A, ∃ q ∈ B, (∀ p' ∈ A, f p' y ≤ g q y) ∧
      ∀ q' ∈ B, g q' y ≤ f p y} = 0 := by
  classical
  let G (t : ℚ) : Set (Fin n → ℝ) := ⋃ p ∈ A, O ∩ f p ⁻¹' Ioi (t : ℝ)
  let H (t : ℚ) : Set (Fin n → ℝ) := ⋃ q ∈ B, O ∩ g q ⁻¹' Ioi (t : ℝ)
  have hG (t) : MeasurableSet (G t) := (isOpen_biUnion fun p hp ↦
    (hf p hp).isOpen_inter_preimage hO isOpen_Ioi).measurableSet
  have hH (t) : MeasurableSet (H t) := (isOpen_biUnion fun q hq ↦
    (hg q hq).isOpen_inter_preimage hO isOpen_Ioi).measurableSet
  let T : Set (Fin n → ℝ) := O ∩ ((⋃ t, G t) ∩ (⋃ t, (G t)ᶜ) ∩
    ⋂ t, ((G t ∩ H t) ∪ ((G t)ᶜ ∩ (H t)ᶜ)))
  have hT : MeasurableSet T := hO.measurableSet.inter
    (((MeasurableSet.iUnion hG).inter (MeasurableSet.iUnion fun t ↦ (hG t).compl)).inter
      (MeasurableSet.iInter fun t ↦ ((hG t).inter (hH t)).union ((hG t).compl.inter (hH t).compl)))
  have memG {y} (hy : y ∈ O) (t : ℚ) : y ∈ G t ↔ ∃ p ∈ A, (t : ℝ) < f p y := by
    simp [G, hy]
  have memH {y} (hy : y ∈ O) (t : ℚ) : y ∈ H t ↔ ∃ q ∈ B, (t : ℝ) < g q y := by
    simp [H, hy]
  have top {y} (hy : y ∈ T) : ∃ v : ℝ, (∀ p ∈ A, f p y ≤ v) ∧ (∀ q ∈ B, g q y ≤ v) ∧
      (∀ t < v, ∃ p ∈ A, t < f p y) ∧ ∀ t < v, ∃ q ∈ B, t < g q y := by
    obtain ⟨hyO, ⟨h1, h2⟩, h3⟩ := hy
    obtain ⟨t₁, h1⟩ := mem_iUnion.1 h1
    obtain ⟨t₂, h2⟩ := mem_iUnion.1 h2
    have h3 (t : ℚ) : y ∈ G t ↔ y ∈ H t := by
      have := mem_iInter.1 h3 t
      simp only [mem_union, mem_inter_iff, mem_compl_iff] at this
      tauto
    obtain ⟨p₀, hp₀, -⟩ := (memG hyO _).1 h1
    have hb : ∀ p ∈ A, f p y ≤ t₂ := fun p hp ↦ not_lt.1 fun h ↦ h2 ((memG hyO _).2 ⟨p, hp, h⟩)
    have hl : IsLUB ((fun p ↦ f p y) '' A) (sSup ((fun p ↦ f p y) '' A)) :=
      isLUB_csSup ⟨_, p₀, hp₀, rfl⟩ ⟨t₂, by rintro _ ⟨p, hp, rfl⟩; exact hb p hp⟩
    set v := sSup ((fun p ↦ f p y) '' A)
    have h4 : ∀ t < v, ∃ p ∈ A, t < f p y := by
      intro t ht
      obtain ⟨_, ⟨p, hp, rfl⟩, h, -⟩ := hl.exists_between ht
      exact ⟨p, hp, h⟩
    have h5 : ∀ p ∈ A, f p y ≤ v := fun p hp ↦ hl.1 ⟨p, hp, rfl⟩
    refine ⟨v, h5, ?_, h4, ?_⟩
    · intro q hq
      by_contra! h
      obtain ⟨t, ht1, ht2⟩ := exists_rat_btwn h
      obtain ⟨p, hp, h⟩ := (memG hyO t).1 ((h3 t).2 ((memH hyO t).2 ⟨q, hq, ht2⟩))
      linarith [h5 p hp]
    · intro t ht
      obtain ⟨t', ht1, ht2⟩ := exists_rat_btwn ht
      obtain ⟨p, hp, h⟩ := h4 _ ht2
      obtain ⟨q, hq, h⟩ := (memH hyO t').1 ((h3 t').1 ((memG hyO t').2 ⟨p, hp, h⟩))
      exact ⟨q, hq, ht1.trans h⟩
  have hstep {y} (hy : y ∈ T) {s : ℝ} (hs : 0 < s) : y + (Pi.single k s : Fin n → ℝ) ∉ T := by
    intro hy'
    obtain ⟨v, -, h2, h3, -⟩ := top hy
    obtain ⟨v', h1', -, -, h4'⟩ := top hy'
    have a1 : v + m₁ * s ≤ v' := by
      by_contra! h
      obtain ⟨p, hp, h⟩ := h3 (v' - m₁ * s) (by linarith)
      linarith [hfs p hp y hy.1 s hs hy'.1, h1' p hp]
    have a2 : v' ≤ v + m₂ * s := by
      by_contra! h
      obtain ⟨q, hq, h⟩ := h4' _ h
      linarith [hgs q hq y hy.1 s hs hy'.1, h2 q hq]
    linarith [mul_lt_mul_of_pos_right hm hs]
  have hae : ∀ᵐ x : Fin n → ℝ, x ∈ Tᶜ := by
    refine ae_mem_of_ae_add_linearMap_mem (LinearMap.single ℝ (fun _ : Fin n ↦ ℝ) k)
      (volume : Measure ℝ) volume hT.compl fun x ↦ ?_
    have hsub : {s : ℝ | x + (Pi.single k s : Fin n → ℝ) ∈ T}.Subsingleton := by
      have key {s t : ℝ} (hs : x + (Pi.single k s : Fin n → ℝ) ∈ T)
          (ht : x + (Pi.single k t : Fin n → ℝ) ∈ T) : ¬ s < t := by
        intro hst
        apply hstep hs (sub_pos.mpr hst)
        rwa [add_assoc, ← Pi.single_add, add_sub_cancel]
      intro s hs t ht
      exact le_antisymm (not_lt.mp (key ht hs)) (not_lt.mp (key hs ht))
    have h0 := hsub.measure_zero (volume : Measure ℝ)
    rw [ae_iff]
    simpa using h0
  rw [ae_iff] at hae
  refine measure_mono_null (fun y hy ↦ ?_) hae
  obtain ⟨hyO, p, hp, q, hq, h1, h2⟩ := hy
  have he : f p y = g q y := le_antisymm (h1 p hp) (h2 q hq)
  simp only [mem_compl_iff, not_not, mem_ofPred_eq]
  refine ⟨hyO, ⟨?_, ?_⟩, mem_iInter.2 fun t ↦ ?_⟩
  · obtain ⟨t, ht⟩ := exists_rat_lt (f p y)
    exact mem_iUnion.2 ⟨t, (memG hyO t).2 ⟨p, hp, ht⟩⟩
  · obtain ⟨t, ht⟩ := exists_rat_gt (g q y)
    refine mem_iUnion.2 ⟨t, fun h ↦ ?_⟩
    obtain ⟨p', hp', h⟩ := (memG hyO t).1 h
    linarith [h1 p' hp']
  · have : y ∈ G t ↔ y ∈ H t := by
      rw [memG hyO, memH hyO]
      constructor
      · rintro ⟨p', hp', h⟩
        exact ⟨q, hq, h.trans_le (h1 p' hp')⟩
      · rintro ⟨q', hq', h⟩
        exact ⟨p, hp, h.trans_le (h2 q' hq')⟩
    simp only [mem_union, mem_inter_iff, mem_compl_iff]
    tauto

private theorem slope_bound {φ φ' : ℝ → ℝ} {s : ℝ} (hs : 0 < s)
    (h : ∀ t ∈ Icc 0 s, HasDerivAt φ (φ' t) t) : ∃ t ∈ Icc 0 s, φ s - φ 0 = φ' t * s := by
  obtain ⟨t, ht, h⟩ := exists_hasDerivAt_eq_slope φ φ' hs
    (fun t ht ↦ (h t ht).continuousAt.continuousWithinAt) fun t ht ↦ h t ⟨ht.1.le, ht.2.le⟩
  refine ⟨t, ⟨ht.1.le, ht.2.le⟩, ?_⟩
  rw [h, sub_zero, div_mul_cancel₀ _ hs.ne']

/-- A chart of a likelihood: sections continuous in the sample, with a slope in
level `k` that is continuous in the chart coordinate and the sample. -/
private structure Chart {P : Type*} [TopologicalSpace P] (f : P → (Fin n → ℝ) → ℝ) (k : Fin n)
    (U : Set (P × (Fin n → ℝ))) (f' : P × (Fin n → ℝ) → ℝ) : Prop where
  isOpen : IsOpen U
  cont : ∀ z ∈ U, ContinuousAt (f z.1) z.2
  deriv : ∀ z ∈ U, HasDerivAt (fun s ↦ f z.1 (z.2 + (Pi.single k s : Fin n → ℝ))) (f' z) 0
  slope : ∀ z ∈ U, ContinuousAt f' z

private theorem Chart.step {P : Type*} [TopologicalSpace P] {f : P → (Fin n → ℝ) → ℝ}
    {k : Fin n} {U : Set (P × (Fin n → ℝ))} {f' : P × (Fin n → ℝ) → ℝ} (h : Chart f k U f')
    {p : P} {x : Fin n → ℝ} {r : ℝ} (hU : ∀ y ∈ Metric.ball x r, (p, y) ∈ U)
    {y : Fin n → ℝ} (hy : y ∈ Metric.ball x r) {s : ℝ} (hs : 0 < s)
    (hy' : y + (Pi.single k s : Fin n → ℝ) ∈ Metric.ball x r) :
    ∃ z ∈ Metric.ball x r, f p (y + (Pi.single k s : Fin n → ℝ)) - f p y = f' (p, z) * s := by
  have hmem (t : ℝ) (ht : t ∈ Icc 0 s) : y + (Pi.single k t : Fin n → ℝ) ∈ Metric.ball x r := by
    have hc := (convex_ball x r) hy hy' (a := 1 - t / s) (b := t / s)
      (by have := (div_le_one hs).2 ht.2; linarith) (div_nonneg ht.1 hs.le) (by ring)
    convert hc using 1
    ext l
    by_cases hl : l = k
    · subst hl
      simp only [Pi.add_apply, Pi.single_eq_same, Pi.smul_apply, smul_eq_mul]
      field_simp
      ring
    · simp only [Pi.add_apply, Pi.single_eq_of_ne hl, Pi.smul_apply, smul_eq_mul]
      ring
  obtain ⟨t, ht, he⟩ := slope_bound (φ := fun t ↦ f p (y + (Pi.single k t : Fin n → ℝ)))
    (φ' := fun t ↦ f' (p, y + (Pi.single k t : Fin n → ℝ))) hs (fun t ht ↦ by
      have hd := h.deriv (p, y + (Pi.single k t : Fin n → ℝ)) (hU _ (hmem t ht))
      rw [← sub_self t] at hd
      refine (hd.comp_sub_const t t).congr_of_eventuallyEq (Eventually.of_forall fun u ↦ ?_)
      simp only [add_assoc, ← Pi.single_add, add_sub_cancel])
  exact ⟨_, hmem t ht, by simpa using he⟩

private theorem pick {P : Type*} [TopologicalSpace P] [SecondCountableTopology P]
    {S : Set (P × (Fin n → ℝ))} {p : P} {x : Fin n → ℝ} (h : S ∈ 𝓝 (p, x)) :
    ∃ N ∈ TopologicalSpace.countableBasis P, p ∈ N ∧ ∃ r > 0,
      ∀ p' ∈ N, ∀ y ∈ Metric.ball x r, (p', y) ∈ S := by
  obtain ⟨u, hu, v, hv, huv⟩ := mem_nhds_prod_iff.1 h
  obtain ⟨N, hN, hpN, hNu⟩ := (TopologicalSpace.isBasis_countableBasis P).mem_nhds_iff.1 hu
  obtain ⟨r, hr, hrv⟩ := Metric.mem_nhds_iff.1 hv
  exact ⟨N, hN, hpN, r, hr, fun p' hp' y hy ↦ huv ⟨hNu hp', hrv hy⟩⟩

private theorem ae_not_lt {P Q : Type*} [TopologicalSpace P] [SecondCountableTopology P]
    [TopologicalSpace Q] [SecondCountableTopology Q]
    {f : P → (Fin n → ℝ) → ℝ} {g : Q → (Fin n → ℝ) → ℝ} {k : Fin n}
    {U : Set (P × (Fin n → ℝ))} {W : Set (Q × (Fin n → ℝ))}
    {f' : P × (Fin n → ℝ) → ℝ} {g' : Q × (Fin n → ℝ) → ℝ}
    (hf : Chart f k U f') (hg : Chart g k W g') :
    ∀ᵐ x : Fin n → ℝ, ∀ p q, (p, x) ∈ U → (q, x) ∈ W → (∀ p', (p', x) ∈ U → f p' x ≤ g q x) →
      (∀ q', (q', x) ∈ W → g q' x ≤ f p x) → ¬ g' (q, x) < f' (p, x) := by
  let I := (TopologicalSpace.countableBasis P × TopologicalSpace.countableBasis Q) × (ℚ × ℚ)
  let good (i : I) (x : Fin n → ℝ) (r : ℝ) : Prop := 0 < r ∧
    (∀ p ∈ i.1.1.1, ∀ y ∈ Metric.ball x r, (p, y) ∈ U ∧ (i.2.1 : ℝ) < f' (p, y)) ∧
    ∀ q ∈ i.1.2.1, ∀ y ∈ Metric.ball x r, (q, y) ∈ W ∧ g' (q, y) < (i.2.2 : ℝ)
  let T (i : I) : Set (Fin n → ℝ) := {x | i.2.2 < i.2.1 ∧ (∃ r, good i x r) ∧
    ∃ p ∈ i.1.1.1, ∃ q ∈ i.1.2.1, (∀ p' ∈ i.1.1.1, f p' x ≤ g q x) ∧
      ∀ q' ∈ i.1.2.1, g q' x ≤ f p x}
  have hT (i : I) : volume (T i) = 0 := by
    refine measure_null_of_locally_null _ fun x hx ↦ ?_
    obtain ⟨hm, ⟨r, hr, hA, hB⟩, -⟩ := hx
    refine ⟨T i ∩ Metric.ball x r, inter_mem self_mem_nhdsWithin
      (mem_nhdsWithin_of_mem_nhds (Metric.ball_mem_nhds x hr)), ?_⟩
    have hnull := piece_null (f := f) (g := g) k (Rat.cast_lt.2 hm : (i.2.2 : ℝ) < i.2.1)
      i.1.1.1 i.1.2.1 (Metric.isOpen_ball (x := x) (ε := r))
      (fun p hp y hy ↦ (hf.cont (p, y) (hA p hp y hy).1).continuousWithinAt)
      (fun q hq y hy ↦ (hg.cont (q, y) (hB q hq y hy).1).continuousWithinAt)
      (fun p hp y hy s hs hy' ↦ by
        obtain ⟨z, hz, he⟩ := hf.step (fun y hy ↦ (hA p hp y hy).1) hy hs hy'
        linarith [mul_lt_mul_of_pos_right (hA p hp z hz).2 hs])
      (fun q hq y hy s hs hy' ↦ by
        obtain ⟨z, hz, he⟩ := hg.step (fun y hy ↦ (hB q hq y hy).1) hy hs hy'
        linarith [mul_lt_mul_of_pos_right (hB q hq z hz).2 hs])
    refine measure_mono_null ?_ hnull
    rintro y ⟨⟨-, -, hy⟩, hyb⟩
    exact ⟨hyb, hy⟩
  have hall : ∀ᵐ x : Fin n → ℝ, ∀ i, x ∉ T i := by
    rw [ae_all_iff]
    exact fun i ↦ measure_eq_zero_iff_ae_notMem.1 (hT i)
  filter_upwards [hall] with x hx p q hp hq h1 h2 hlt
  obtain ⟨m₂, h2m, hm2⟩ := exists_rat_btwn hlt
  obtain ⟨m₁, h1m, hm1⟩ := exists_rat_btwn hm2
  obtain ⟨N, hN, hpN, r, hr, hNr⟩ := pick (inter_mem (hf.isOpen.mem_nhds hp)
    ((hf.slope _ hp).preimage_mem_nhds (Ioi_mem_nhds hm1)))
  obtain ⟨N', hN', hqN, r', hr', hNr'⟩ := pick (inter_mem (hg.isOpen.mem_nhds hq)
    ((hg.slope _ hq).preimage_mem_nhds (Iio_mem_nhds h2m)))
  refine hx ((⟨N, hN⟩, ⟨N', hN'⟩), (m₁, m₂)) ⟨Rat.cast_lt.1 h1m, ⟨min r r', lt_min hr hr', ?_, ?_⟩,
    p, hpN, q, hqN, fun p' hp' ↦ h1 p' (hNr p' hp' x (Metric.mem_ball_self hr)).1,
    fun q' hq' ↦ h2 q' (hNr' q' hq' x (Metric.mem_ball_self hr')).1⟩
  · exact fun p' hp' y hy ↦ hNr p' hp' y (Metric.ball_subset_ball (min_le_left _ _) hy)
  · exact fun q' hq' y hy ↦ hNr' q' hq' y (Metric.ball_subset_ball (min_le_right _ _) hy)

/-- Almost every sample: two charts that both attain the common top height have equal
slopes in level `k`. -/
private theorem ae_slope_eq {P Q : Type*} [TopologicalSpace P] [SecondCountableTopology P]
    [TopologicalSpace Q] [SecondCountableTopology Q]
    {f : P → (Fin n → ℝ) → ℝ} {g : Q → (Fin n → ℝ) → ℝ} {k : Fin n}
    {U : Set (P × (Fin n → ℝ))} {W : Set (Q × (Fin n → ℝ))}
    {f' : P × (Fin n → ℝ) → ℝ} {g' : Q × (Fin n → ℝ) → ℝ}
    (hf : Chart f k U f') (hg : Chart g k W g') :
    ∀ᵐ x : Fin n → ℝ, ∀ p q, (p, x) ∈ U → (q, x) ∈ W → (∀ p', (p', x) ∈ U → f p' x ≤ g q x) →
      (∀ q', (q', x) ∈ W → g q' x ≤ f p x) → f' (p, x) = g' (q, x) := by
  filter_upwards [ae_not_lt hf hg, ae_not_lt hg hf] with x h1 h2 p q hp hq hpq hqp
  exact le_antisymm (not_lt.1 (h1 p q hp hq hpq hqp)) (not_lt.1 (h2 q p hq hp hqp hpq))

/-! ### The shape-one likelihood -/

private def total (w : Fin n → ℕ) : ℝ := ∑ i, (w i : ℝ)

private def loss (u a b : ℝ) : ℝ := max u 0 / a + max (-u) 0 / b

/-- The shape-one log likelihood at join `p.1` and side widths `p.2.1`, `p.2.2`. -/
private def lap (w : Fin n → ℕ) (p : ℝ × ℝ × ℝ) (x : Fin n → ℝ) : ℝ :=
  -(total w * log (p.2.1 + p.2.2)) - ∑ i, (w i : ℝ) * loss (p.1 - x i) p.2.1 p.2.2

private theorem max_deriv {g : ℝ → ℝ} {g' t : ℝ} (h : HasDerivAt g g' t) (h0 : g t ≠ 0) :
    HasDerivAt (fun s ↦ max (g s) 0) (if 0 < g t then g' else 0) t := by
  rcases h0.lt_or_gt with h1 | h1
  · rw [ite_eq_right h1.not_gt]
    refine (hasDerivAt_const t (0 : ℝ)).congr_of_eventuallyEq ?_
    filter_upwards [h.continuousAt.eventually_lt_const h1] with s hs
    exact max_eq_right hs.le
  · rw [ite_eq_left h1]
    refine h.congr_of_eventuallyEq ?_
    filter_upwards [h.continuousAt.eventually_const_lt h1] with s hs
    exact max_eq_left hs.le

private theorem loss_deriv {u a b : ℝ → ℝ} {u' a' b' t : ℝ} (hu : HasDerivAt u u' t)
    (ha : HasDerivAt a a' t) (hb : HasDerivAt b b' t) (h0 : u t ≠ 0) (ha0 : a t ≠ 0)
    (hb0 : b t ≠ 0) :
    HasDerivAt (fun s ↦ loss (u s) (a s) (b s))
      (if 0 < u t then (u' * a t - u t * a') / a t ^ 2 else
        (-u' * b t + u t * b') / b t ^ 2) t := by
  have h := ((max_deriv hu h0).fun_div ha ha0).fun_add
    ((max_deriv hu.fun_neg (neg_ne_zero.2 h0)).fun_div hb hb0)
  refine h.congr_deriv ?_
  rcases h0.lt_or_gt with h1 | h1
  · simp [h1.not_gt, h1, h1.le]
  · simp [h1.not_gt, h1, h1.le]

private def reg (w : Fin n → ℕ) (k : Fin n) (p : ℝ × ℝ × ℝ) (x : Fin n → ℝ) : ℝ :=
  w k * if 0 < p.1 - x k then 1 / p.2.1 else -(1 / p.2.2)

private def tilt (u a b : ℝ) : ℝ := if 0 < u then (a - u) / a ^ 2 else -(1 / b)

private def knot (w : Fin n → ℕ) (m : ℝ) (j : Fin n) (b : ℝ) (x : Fin n → ℝ) : ℝ :=
  -(total w / (b + x j - m + b)) -
    ∑ l, if l = j then 0 else (w l : ℝ) * tilt (x j - x l) (b + x j - m) b

private theorem continuousAt_ite_pos {Z : Type*} [TopologicalSpace Z] {u f g : Z → ℝ} {z : Z}
    (hu : ContinuousAt u z) (h0 : u z ≠ 0) (hf : ContinuousAt f z) (hg : ContinuousAt g z) :
    ContinuousAt (fun y ↦ if 0 < u y then f y else g y) z := by
  rcases h0.lt_or_gt with h1 | h1
  · refine hg.congr ?_
    filter_upwards [hu.eventually_lt_const h1] with s hs
    exact (ite_eq_right (not_lt.2 (le_of_lt hs))).symm
  · refine hf.congr ?_
    filter_upwards [hu.eventually_const_lt h1] with s hs
    exact (ite_eq_left hs).symm

/-- Every admissible set of finite fits, in a noncontact level. -/
private theorem reg_chart (w : Fin n → ℕ) (k : Fin n) {D : Set (ℝ × ℝ × ℝ)}
    (hD : ∀ p ∈ D, 0 < p.2.1 ∧ 0 < p.2.2) :
    Chart (fun p : D ↦ lap w p.1) k {z | z.1.1.1 - z.2 k ≠ 0} fun z ↦ reg w k z.1.1 z.2 where
  isOpen := isOpen_ne_fun (by fun_prop) (by fun_prop)
  cont z _ := by
    unfold lap loss
    fun_prop
  deriv z hz := by
    obtain ⟨⟨p, hp⟩, x⟩ := z
    obtain ⟨ha, hb⟩ := hD p hp
    simp only [mem_ofPred_eq] at hz
    unfold lap
    have h := (HasDerivAt.fun_sum (u := Finset.univ) (x := (0 : ℝ))
      (A := fun i s ↦ (w i : ℝ) * loss (p.1 - (x + (Pi.single k s : Fin n → ℝ)) i) p.2.1 p.2.2)
      (A' := fun i ↦ if i = k then -reg w k p x else 0) fun i _ ↦ by
        by_cases hi : i = k
        · subst hi
          rw [ite_eq_left rfl]
          simp only [Pi.add_apply, Pi.single_eq_same]
          have h := (loss_deriv (t := 0) (((hasDerivAt_id (0 : ℝ)).const_add (x i)).const_sub p.1)
            (hasDerivAt_const _ p.2.1) (hasDerivAt_const _ p.2.2) (by simpa using hz)
            ha.ne' hb.ne').const_mul (w i : ℝ)
          refine h.congr_deriv ?_
          unfold reg
          simp only [id_eq, add_zero]
          split_ifs <;> field_simp <;> ring
        · rw [ite_eq_right hi]
          simp only [Pi.add_apply, Pi.single_eq_of_ne hi]
          exact hasDerivAt_const _ _).const_sub (-(total w * log (p.2.1 + p.2.2)))
    refine h.congr_deriv ?_
    simp
  slope z hz := by
    obtain ⟨ha, hb⟩ := hD z.1.1 z.1.2
    have h1 : ContinuousAt (fun z : D × (Fin n → ℝ) ↦ z.1.1.2.1) z := by fun_prop
    have h2 : ContinuousAt (fun z : D × (Fin n → ℝ) ↦ z.1.1.2.2) z := by fun_prop
    have h3 : ContinuousAt (fun z : D × (Fin n → ℝ) ↦ z.1.1.1 - z.2 k) z := by fun_prop
    exact continuousAt_const.mul (continuousAt_ite_pos h3 hz (continuousAt_const.div h1 ha.ne')
      (continuousAt_const.div h2 hb.ne').neg)

private theorem tilt_deriv (u a b : ℝ) (hu : u ≠ 0) (ha : a ≠ 0)
    (hb : b ≠ 0) : HasDerivAt (fun s ↦ loss (u + s) (a + s) b) (tilt u a b) 0 := by
  have h := loss_deriv (t := 0) ((hasDerivAt_id (0 : ℝ)).const_add u)
    ((hasDerivAt_id (0 : ℝ)).const_add a) (hasDerivAt_const _ b) (by simpa using hu)
    (by simpa using ha) hb
  refine h.congr_deriv ?_
  unfold tilt
  simp only [id_eq, add_zero]
  split_ifs <;> field_simp
  ring

private theorem norm_deriv (W a b : ℝ) (h : a + b ≠ 0) :
    HasDerivAt (fun s ↦ -(W * log (a + s + b))) (-(W / (a + b))) 0 := by
  have h := ((((hasDerivAt_id (0 : ℝ)).const_add a).add_const b).log
    (by simpa using h)).const_mul W |>.neg
  refine h.congr_deriv ?_
  simp [div_eq_mul_inv]

/-- Fits with held mean `m` whose join is level `j`, in that level. -/
private theorem knot_chart (w : Fin n → ℕ) (m : ℝ) (j : Fin n) :
    Chart (fun (b : ℝ) x ↦ lap w (x j, b + x j - m, b) x) j
      {z | 0 < z.1 ∧ 0 < z.1 + z.2 j - m ∧ ∀ l, l ≠ j → z.2 j - z.2 l ≠ 0}
      fun z ↦ knot w m j z.1 z.2 where
  isOpen := by
    have h1 : IsOpen {z : ℝ × (Fin n → ℝ) | 0 < z.1} := isOpen_lt (by fun_prop) (by fun_prop)
    have h2 : IsOpen {z : ℝ × (Fin n → ℝ) | 0 < z.1 + z.2 j - m} :=
      isOpen_lt (by fun_prop) (by fun_prop)
    have h3 : IsOpen {z : ℝ × (Fin n → ℝ) | ∀ l, l ≠ j → z.2 j - z.2 l ≠ 0} := by
      simp only [ofPred_forall]
      exact isOpen_iInter_of_finite fun l ↦ isOpen_iInter_of_finite fun _ ↦
        isOpen_ne_fun (by fun_prop) (by fun_prop)
    exact h1.inter (h2.inter h3)
  cont z hz := by
    obtain ⟨b, x⟩ := z
    obtain ⟨hb, ha, -⟩ := hz
    unfold lap loss
    dsimp only at hb ha ⊢
    have h1 : ContinuousAt (fun x : Fin n → ℝ ↦ b + x j - m) x :=
      ((continuous_const.add (continuous_apply j)).sub continuous_const).continuousAt
    refine ((((h1.add continuousAt_const).log (add_pos ha hb).ne').const_mul _).neg).sub ?_
    refine tendsto_finsetSum _ fun i _ ↦ ContinuousAt.const_mul ?_ _
    exact (ContinuousAt.div (by fun_prop) h1 ha.ne').add (by fun_prop)
  deriv z hz := by
    obtain ⟨b, x⟩ := z
    obtain ⟨hb, ha, hl⟩ := hz
    dsimp only at hb ha hl ⊢
    unfold lap
    have h := (norm_deriv (total w) (b + x j - m) b (add_pos ha hb).ne').fun_sub
      (HasDerivAt.fun_sum (u := Finset.univ) (x := (0 : ℝ))
      (A := fun i s ↦ (w i : ℝ) * loss ((x + (Pi.single j s : Fin n → ℝ)) j -
        (x + (Pi.single j s : Fin n → ℝ)) i) (b + x j - m + s) b)
      (A' := fun l ↦ if l = j then 0 else (w l : ℝ) * tilt (x j - x l) (b + x j - m) b)
      fun i _ ↦ by
        by_cases hi : i = j
        · subst hi
          rw [ite_eq_left rfl]
          simp only [sub_self, loss, neg_zero, max_self, zero_div, add_zero, mul_zero]
          exact hasDerivAt_const _ _
        · rw [ite_eq_right hi]
          simp only [Pi.add_apply, Pi.single_eq_of_ne hi, Pi.single_eq_same, add_zero]
          refine ((tilt_deriv _ _ _ (hl i hi) ha.ne' hb.ne').const_mul (w i : ℝ))
            |>.congr_of_eventuallyEq (Eventually.of_forall fun s ↦ ?_)
          simp only [add_sub_right_comm])
    refine h.congr_of_eventuallyEq (Eventually.of_forall fun s ↦ ?_)
    simp only [Pi.add_apply, Pi.single_eq_same]
    rw [show b + (x j + s) - m = b + x j - m + s by ring]
  slope z hz := by
    obtain ⟨hb, ha, hl⟩ := hz
    have h1 : ContinuousAt (fun z : ℝ × (Fin n → ℝ) ↦ z.1 + z.2 j - m) z := by fun_prop
    have h2 : ContinuousAt (fun z : ℝ × (Fin n → ℝ) ↦ z.1) z := by fun_prop
    unfold knot
    refine (continuousAt_const.div (h1.add h2) (add_pos ha hb).ne').neg.sub ?_
    refine tendsto_finsetSum _ fun i _ ↦ ?_
    by_cases hi : i = j
    · simp only [hi, ite_true]
      exact tendsto_const_nhds
    · simp only [hi, ite_false]
      have h3 : ContinuousAt (fun z : ℝ × (Fin n → ℝ) ↦ z.2 j - z.2 i) z := by fun_prop
      exact continuousAt_const.mul (continuousAt_ite_pos h3 (hl i hi)
        ((h1.sub h3).div (h1.pow 2) (pow_pos ha 2).ne') (continuousAt_const.div h2 hb.ne').neg)

/-! ### Winners -/

/-- Join and side widths with mean in `M` and variance in `V`. -/
private def holds (M V : Set ℝ) : Set (ℝ × ℝ × ℝ) :=
  {p | (0 < p.2.1 ∧ 0 < p.2.2) ∧ p.1 + (p.2.2 - p.2.1) ∈ M ∧ p.2.1 ^ 2 + p.2.2 ^ 2 ∈ V}

private def Wins (w : Fin n → ℕ) (D : Set (ℝ × ℝ × ℝ)) (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) : Prop :=
  p ∈ D ∧ ∀ q ∈ D, lap w q x ≤ lap w p x

/-- Two winners have the same slope in every level that is at neither join. -/
private def SameReg (w : Fin n → ℕ) (x : Fin n → ℝ) (p q : ℝ × ℝ × ℝ) : Prop :=
  ∀ k, x k ≠ p.1 → x k ≠ q.1 → reg w k p x = reg w k q x

/-- The slope of a knot fit agrees with that of a winner whose join is elsewhere. -/
private def SameKnot (w : Fin n → ℕ) (m : ℝ) (x : Fin n → ℝ) (p q : ℝ × ℝ × ℝ) : Prop :=
  ∀ j, x j = p.1 → x j ≠ q.1 → knot w m j p.2.2 x = reg w j q x

private theorem ae_reg (w : Fin n → ℕ) (M V : Set ℝ) :
    ∀ᵐ x : Fin n → ℝ, ∀ p q, Wins w (holds M V) x p → Wins w (holds M V) x q →
      SameReg w x p q := by
  have hD : ∀ p ∈ holds M V, 0 < p.2.1 ∧ 0 < p.2.2 := fun p hp ↦ hp.1
  filter_upwards [ae_all_iff.2 fun k ↦ ae_slope_eq (reg_chart w k hD) (reg_chart w k hD)]
    with x hx p q hp hq k hk hk'
  exact hx k ⟨p, hp.1⟩ ⟨q, hq.1⟩ (sub_ne_zero.2 hk.symm) (sub_ne_zero.2 hk'.symm)
    (fun p' _ ↦ hq.2 _ p'.2) fun q' _ ↦ hp.2 _ q'.2

private theorem ae_knot (w : Fin n → ℕ) (m : ℝ) :
    ∀ᵐ x : Fin n → ℝ, Function.Injective x → ∀ p q, Wins w (holds {m} univ) x p →
      Wins w (holds {m} univ) x q → SameKnot w m x p q := by
  have hD : ∀ p ∈ holds {m} univ, 0 < p.2.1 ∧ 0 < p.2.2 := fun p hp ↦ hp.1
  filter_upwards [ae_all_iff.2 fun j ↦ ae_slope_eq (knot_chart w m j) (reg_chart w j hD)]
    with x hx hinj p q hp hq j hj hj'
  obtain ⟨c, a, b⟩ := p
  obtain ⟨⟨ha, hb⟩, hm, -⟩ := hp.1
  simp only [mem_singleton_iff] at ha hb hm hj
  have hab : b + x j - m = a := by rw [hj]; linarith
  refine hx j b ⟨q, hq.1⟩ ⟨hb, hab.symm ▸ ha, fun l hl ↦ sub_ne_zero.2 fun h ↦ hl (hinj h).symm⟩
    (sub_ne_zero.2 hj'.symm) ?_ ?_
  · rintro b' ⟨hb', ha', -⟩
    refine hq.2 _ ⟨⟨ha', hb'⟩, ?_, mem_univ _⟩
    simp only [mem_singleton_iff]
    ring
  · intro q' _
    rw [hab, hj]
    exact hp.2 _ q'.2

private theorem reg_left {w : Fin n → ℕ} {k : Fin n} (hw : 0 < w k) {x : Fin n → ℝ}
    {p q : ℝ × ℝ × ℝ} (h : reg w k p x = reg w k q x) (hp : x k < p.1) (hq : x k < q.1) :
    p.2.1 = q.2.1 := by
  unfold reg at h
  rw [ite_eq_left (sub_pos.2 hp), ite_eq_left (sub_pos.2 hq)] at h
  have h := mul_left_cancel₀ (by exact_mod_cast hw.ne') h
  simpa using h

private theorem reg_right {w : Fin n → ℕ} {k : Fin n} (hw : 0 < w k) {x : Fin n → ℝ}
    {p q : ℝ × ℝ × ℝ} (h : reg w k p x = reg w k q x) (hp : p.1 < x k) (hq : q.1 < x k) :
    p.2.2 = q.2.2 := by
  unfold reg at h
  rw [ite_eq_right (by linarith), ite_eq_right (by linarith)] at h
  have h := mul_left_cancel₀ (by exact_mod_cast hw.ne') h
  simpa using h

private theorem reg_cross {w : Fin n → ℕ} {k : Fin n} (hw : 0 < w k) {x : Fin n → ℝ}
    {p q : ℝ × ℝ × ℝ} (h : reg w k p x = reg w k q x) (hp : p.1 < x k) (hq : x k < q.1)
    (hb : 0 < p.2.2) (ha : 0 < q.2.1) : False := by
  unfold reg at h
  rw [ite_eq_right (by linarith), ite_eq_left (sub_pos.2 hq)] at h
  have h := mul_left_cancel₀ (by exact_mod_cast hw.ne') h
  have h1 := one_div_pos.2 hb
  have h2 := one_div_pos.2 ha
  linarith

/-- Three distinct levels leave one away from any two given points. -/
private theorem exists_other (hn : 3 ≤ n) {x : Fin n → ℝ} (hx : Function.Injective x) (u v : ℝ) :
    ∃ k, x k ≠ u ∧ x k ≠ v := by
  by_contra! h
  have h1 := Finset.card_le_card_of_injOn (s := Finset.univ) (t := ({u, v} : Finset ℝ)) x
    (fun k _ ↦ by
      by_cases hk : x k = u
      · simp [hk]
      · simp [h k hk]) hx.injOn
  have h2 := Finset.card_le_two (a := u) (b := v)
  simp only [Finset.card_univ, Fintype.card_fin] at h1
  omega

/-! ### First-order conditions -/

private def lower (w : Fin n → ℕ) (x : Fin n → ℝ) (c : ℝ) : ℝ := ∑ i, (w i : ℝ) * max (c - x i) 0

private def upper (w : Fin n → ℕ) (x : Fin n → ℝ) (c : ℝ) : ℝ := ∑ i, (w i : ℝ) * max (x i - c) 0

private theorem lap_eq (w : Fin n → ℕ) (x : Fin n → ℝ) (c a b : ℝ) :
    lap w (c, a, b) x = -(total w * log (a + b)) - (lower w x c / a + upper w x c / b) := by
  unfold lap lower upper loss
  simp only [Finset.sum_div, ← Finset.sum_add_distrib]
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [neg_sub]
  ring

private theorem lower_mono (w : Fin n → ℕ) (x : Fin n → ℝ) {c d : ℝ} (h : c ≤ d) :
    lower w x c ≤ lower w x d :=
  Finset.sum_le_sum fun _ _ ↦ mul_le_mul_of_nonneg_left
    (max_le_max (sub_le_sub_right h _) le_rfl) (Nat.cast_nonneg _)

private theorem upper_anti (w : Fin n → ℕ) (x : Fin n → ℝ) {c d : ℝ} (h : c ≤ d) :
    upper w x d ≤ upper w x c :=
  Finset.sum_le_sum fun _ _ ↦ mul_le_mul_of_nonneg_left
    (max_le_max (sub_le_sub_left h _) le_rfl) (Nat.cast_nonneg _)

private theorem lower_lt {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) {x : Fin n → ℝ} {c d : ℝ}
    (h : c < d) {k : Fin n} (hk : x k < d) : lower w x c < lower w x d := by
  refine Finset.sum_lt_sum (fun _ _ ↦ mul_le_mul_of_nonneg_left
    (max_le_max (sub_le_sub_right h.le _) le_rfl) (Nat.cast_nonneg _)) ⟨k, Finset.mem_univ _, ?_⟩
  refine mul_lt_mul_of_pos_left ?_ (by exact_mod_cast hw k)
  rw [max_eq_left (a := d - x k) (by linarith)]
  exact max_lt (by linarith) (by linarith)

private theorem upper_lt {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) {x : Fin n → ℝ} {c d : ℝ}
    (h : c < d) {k : Fin n} (hk : c < x k) : upper w x d < upper w x c := by
  refine Finset.sum_lt_sum (fun _ _ ↦ mul_le_mul_of_nonneg_left
    (max_le_max (sub_le_sub_left h.le _) le_rfl) (Nat.cast_nonneg _)) ⟨k, Finset.mem_univ _, ?_⟩
  refine mul_lt_mul_of_pos_left ?_ (by exact_mod_cast hw k)
  rw [max_eq_left (a := x k - c) (by linarith)]
  exact max_lt (by linarith) (by linarith)

private theorem exists_of_lower {w : Fin n → ℕ} {x : Fin n → ℝ} {c : ℝ}
    (h : 0 < lower w x c) : ∃ k, x k < c := by
  by_contra! hk
  refine h.ne' (Finset.sum_eq_zero fun i _ ↦ ?_)
  rw [max_eq_right (by linarith [hk i]), mul_zero]

private theorem exists_of_upper {w : Fin n → ℕ} {x : Fin n → ℝ} {c : ℝ}
    (h : 0 < upper w x c) : ∃ k, c < x k := by
  by_contra! hk
  refine h.ne' (Finset.sum_eq_zero fun i _ ↦ ?_)
  rw [max_eq_right (by linarith [hk i]), mul_zero]

private theorem total_pos {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n) : 0 < total w :=
  Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i) ⟨⟨0, hn⟩, Finset.mem_univ _⟩

/-- Stationarity along a curve of widths with the join fixed. -/
private theorem width_stationary {w : Fin n → ℕ} {x : Fin n → ℝ} {c : ℝ} {a b : ℝ → ℝ}
    {a' b' : ℝ} (ha : HasDerivAt a a' 0) (hb : HasDerivAt b b' 0) (ha0 : 0 < a 0) (hb0 : 0 < b 0)
    (hm : ∀ᶠ s in 𝓝 0, lap w (c, a s, b s) x ≤ lap w (c, a 0, b 0) x) :
    -(total w * ((a' + b') / (a 0 + b 0))) +
      (lower w x c * a' / a 0 ^ 2 + upper w x c * b' / b 0 ^ 2) = 0 := by
  have hd : HasDerivAt (fun s ↦ lap w (c, a s, b s) x) (-(total w * ((a' + b') / (a 0 + b 0))) +
      (lower w x c * a' / a 0 ^ 2 + upper w x c * b' / b 0 ^ 2)) 0 := by
    simp only [lap_eq]
    have h := (((ha.fun_add hb).log (add_pos ha0 hb0).ne').const_mul (total w)).fun_neg.fun_sub
      (((hasDerivAt_const 0 (lower w x c)).fun_div ha ha0.ne').fun_add
        ((hasDerivAt_const 0 (upper w x c)).fun_div hb hb0.ne'))
    refine h.congr_deriv ?_
    ring
  exact IsLocalMax.hasDerivAt_eq_zero hm hd

private theorem free_stationary {w : Fin n → ℕ} {x : Fin n → ℝ} {p : ℝ × ℝ × ℝ}
    (hp : Wins w (holds univ univ) x p) :
    total w / (p.2.1 + p.2.2) = lower w x p.1 / p.2.1 ^ 2 ∧
      total w / (p.2.1 + p.2.2) = upper w x p.1 / p.2.2 ^ 2 := by
  obtain ⟨c, a, b⟩ := p
  obtain ⟨⟨⟨ha, hb⟩, -⟩, hm⟩ := hp
  dsimp only at ha hb hm ⊢
  have line (r : ℝ) : HasDerivAt (fun s ↦ r + s) 1 0 := (hasDerivAt_id 0).const_add r
  have hev {r : ℝ} (hr : 0 < r) : ∀ᶠ s : ℝ in 𝓝 0, 0 < r + s :=
    (line r).continuousAt.eventually_const_lt (by simpa using hr)
  have h1 := width_stationary (w := w) (x := x) (c := c) (line a) (hasDerivAt_const 0 b)
    (by simpa using ha) hb (by
      filter_upwards [hev ha] with s hs
      simpa using hm (c, a + s, b) ⟨⟨hs, hb⟩, mem_univ _, mem_univ _⟩)
  have h2 := width_stationary (w := w) (x := x) (c := c) (hasDerivAt_const 0 a) (line b)
    ha (by simpa using hb) (by
      filter_upwards [hev hb] with s hs
      simpa using hm (c, a, b + s) ⟨⟨ha, hs⟩, mem_univ _, mem_univ _⟩)
  simp only [add_zero, zero_add, mul_one, mul_zero, zero_div] at h1 h2
  constructor
  · linear_combination -h1
  · linear_combination -h2

private theorem sd_stationary {w : Fin n → ℕ} {x : Fin n → ℝ} {v : ℝ} {p : ℝ × ℝ × ℝ}
    (hp : Wins w (holds univ {v}) x p) :
    -(total w * ((-p.2.2 + p.2.1) / (p.2.1 + p.2.2))) +
      (lower w x p.1 * -p.2.2 / p.2.1 ^ 2 + upper w x p.1 * p.2.1 / p.2.2 ^ 2) = 0 := by
  obtain ⟨c, a, b⟩ := p
  obtain ⟨⟨⟨ha, hb⟩, -, hv⟩, hm⟩ := hp
  dsimp only at ha hb hm hv ⊢
  have h1 : HasDerivAt (fun s ↦ a * cos s - b * sin s) (-b) 0 := by
    have h := ((hasDerivAt_cos 0).const_mul a).fun_sub ((hasDerivAt_sin 0).const_mul b)
    refine h.congr_deriv (by simp)
  have h2 : HasDerivAt (fun s ↦ a * sin s + b * cos s) a 0 := by
    have h := ((hasDerivAt_sin 0).const_mul a).fun_add ((hasDerivAt_cos 0).const_mul b)
    refine h.congr_deriv (by simp)
  have h := width_stationary (w := w) (x := x) (c := c) h1 h2 (by simpa using ha)
    (by simpa using hb) (by
      filter_upwards [h1.continuousAt.eventually_const_lt (u := 0) (by simpa using ha),
        h2.continuousAt.eventually_const_lt (u := 0) (by simpa using hb)] with s hs hs'
      have h := hm (c, a * cos s - b * sin s, a * sin s + b * cos s)
        ⟨⟨hs, hs'⟩, mem_univ _, by
          simp only [mem_singleton_iff] at hv ⊢
          linear_combination hv + (a ^ 2 + b ^ 2) * sin_sq_add_cos_sq s⟩
      simpa using h)
  simpa using h

/-- With the mean held, stationarity in the left width when no level is at the join. -/
private theorem mean_stationary {w : Fin n → ℕ} {x : Fin n → ℝ} {m : ℝ} {p : ℝ × ℝ × ℝ}
    (hp : Wins w (holds {m} univ) x p) (hx : ∀ l, x l ≠ p.1) :
    -(total w / (p.2.1 + p.2.2)) -
      ∑ l, (w l : ℝ) * tilt (p.1 - x l) p.2.1 p.2.2 = 0 := by
  obtain ⟨c, a, b⟩ := p
  obtain ⟨⟨⟨ha, hb⟩, hv, -⟩, hm⟩ := hp
  dsimp only at ha hb hm hv hx ⊢
  have hd := (norm_deriv (total w) a b (add_pos ha hb).ne').fun_sub
    (HasDerivAt.fun_sum (u := Finset.univ) (x := (0 : ℝ)) fun l _ ↦
      (tilt_deriv (c - x l) a b (sub_ne_zero.2 (hx l).symm) ha.ne' hb.ne').const_mul (w l : ℝ))
  refine IsLocalMax.hasDerivAt_eq_zero ?_ hd
  have hev : ∀ᶠ s : ℝ in 𝓝 0, 0 < a + s :=
    ((hasDerivAt_id (0 : ℝ)).const_add a).continuousAt.eventually_const_lt (by simpa using ha)
  filter_upwards [hev] with s hs
  have h := hm (c + s, a + s, b) ⟨⟨hs, hb⟩, by
    simp only [mem_singleton_iff] at hv ⊢; linarith, mem_univ _⟩
  unfold lap at h
  simpa only [add_zero, add_sub_right_comm] using h

/-! ### Held mean -/

private theorem sum_drop {g : Fin n → ℝ} (j : Fin n) :
    (∑ l, if l = j then 0 else g l) = ∑ l, g l - g j := by
  have h (l : Fin n) : (if l = j then 0 else g l) = g l - if l = j then g l else 0 := by
    split_ifs <;> simp
  simp [h, Finset.sum_sub_distrib]

private theorem sum_split (w : Fin n → ℕ) (i : Fin n) (s r : ℝ) :
    ∑ l, (w l : ℝ) * (if l = i then s else r) = w i * s + (total w - w i) * r := by
  have h (l : Fin n) : (w l : ℝ) * (if l = i then s else r) =
      w l * r + if l = i then (w l : ℝ) * (s - r) else 0 := by
    split_ifs <;> ring
  simp only [h, Finset.sum_add_distrib, ← Finset.sum_mul, Finset.sum_ite_eq', Finset.mem_univ,
    ite_true]
  unfold total
  ring

/-- With the mean held, two winners with all levels at or above the first join
and one level above the second join cannot have different joins. -/
private theorem no_upper {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) {m : ℝ} {x : Fin n → ℝ}
    (hx : Function.Injective x) {p q : ℝ × ℝ × ℝ} (hp : Wins w (holds {m} univ) x p)
    (hq : Wins w (holds {m} univ) x q) (hr : SameReg w x p q) (hk1 : SameKnot w m x p q)
    (hk2 : SameKnot w m x q p) (hlt : p.1 < q.1) (hge : ∀ l, p.1 ≤ x l) {k : Fin n}
    (hk : q.1 < x k) : False := by
  have hsp := mean_stationary hp
  have hsq := mean_stationary hq
  have hbb := reg_right (hw k) (hr k (hlt.trans hk).ne' hk.ne') (hlt.trans hk) hk
  obtain ⟨c, a, b⟩ := p
  obtain ⟨c', a', b'⟩ := q
  obtain ⟨⟨⟨ha, hb⟩, hmp, -⟩, -⟩ := hp
  obtain ⟨⟨⟨ha', hb'⟩, hmq, -⟩, -⟩ := hq
  simp only [mem_singleton_iff] at *
  subst hbb
  have hW : 0 < total w := total_pos hw k.pos
  -- the first join is the lowest level
  have hcon : ∃ i, x i = c := by
    by_contra! h
    have h1 := hsp h
    have h2 (l : Fin n) : tilt (c - x l) a b = -(1 / b) := by
      unfold tilt
      rw [ite_eq_right (by linarith [hge l])]
    simp only [h2, ← Finset.sum_mul] at h1
    change -(total w / (a + b)) - total w * -(1 / b) = 0 at h1
    have h3 : total w / (a + b) < total w / b := div_lt_div_of_pos_left hW hb (by linarith)
    have h4 : total w * -(1 / b) = -(total w / b) := by ring
    linarith
  obtain ⟨i, hi⟩ := hcon
  have hlow {l : Fin n} (hl : l ≠ i) : c' ≤ x l := by
    have h1 : c < x l := lt_of_le_of_ne (hge l) fun h ↦ hl (hx (hi.trans h)).symm
    by_contra! h
    exact reg_cross (hw l) (hr l h1.ne' h.ne) h1 h hb ha'
  -- slope of the first fit in the lowest level
  have e1 := hk1 i hi (by dsimp only; linarith)
  unfold knot reg at e1
  dsimp only at e1
  have hai : b + x i - m = a := by linarith
  have h2 (l : Fin n) (hl : l ≠ i) : tilt (x i - x l) a b = -(1 / b) := by
    unfold tilt
    rw [ite_eq_right (by linarith [hlow hl])]
  have h3 : (∑ l, if l = i then 0 else (w l : ℝ) * tilt (x i - x l) a b) =
      ∑ l, (w l : ℝ) * (if l = i then 0 else -(1 / b)) := by
    refine Finset.sum_congr rfl fun l _ ↦ ?_
    by_cases hl : l = i
    · simp [hl]
    · simp [hl, h2 l hl]
  rw [hai, h3, sum_split, ite_eq_left (by linarith)] at e1
  -- the second fit is stationary in its left width, at a level or not
  let T (l : Fin n) : ℝ := if l = i then (a' - (c' - c)) / a' ^ 2 else -(1 / b)
  have hT (l : Fin n) : tilt (c' - x l) a' b = T l := by
    by_cases hl : l = i
    · simp only [T, hl, ite_true, tilt, hi]
      rw [ite_eq_left (by linarith)]
    · simp only [T, hl, ite_false, tilt]
      rw [ite_eq_right (by linarith [hlow hl])]
  have e2 : -(total w / (a' + b)) - ∑ l, (w l : ℝ) * T l = 0 := by
    by_cases h : ∃ j, x j = c'
    · obtain ⟨j, hj⟩ := h
      have hji : j ≠ i := by
        rintro rfl
        linarith
      have e2 := hk2 j hj (by dsimp only; linarith)
      unfold knot reg at e2
      dsimp only at e2
      have haj : b + x j - m = a' := by linarith
      rw [haj, hj, ite_eq_right (by linarith)] at e2
      simp only [hT] at e2
      rw [sum_drop, show T j = -(1 / b) by simp [T, hji]] at e2
      linarith
    · push Not at h
      simpa only [hT] using hsq h
  rw [sum_split] at e2
  have hcc : a' - (c' - c) = a := by linarith
  have haa : a < a' := by linarith
  rw [hcc] at e2
  have hwi : (0 : ℝ) < w i := by exact_mod_cast hw i
  have f1 : total w / (a' + b) < total w / (a + b) :=
    div_lt_div_of_pos_left hW (by linarith) (by linarith)
  have f2 : a / a' ^ 2 < 1 / a' := by
    rw [div_lt_div_iff₀ (by positivity) ha']
    nlinarith
  have f3 := mul_lt_mul_of_pos_left f2 hwi
  linarith

private theorem lap_reflect (w : Fin n → ℕ) (x : Fin n → ℝ) (c a b : ℝ) :
    lap w (-c, b, a) (-x) = lap w (c, a, b) x := by
  unfold lap loss
  simp only [Pi.neg_apply]
  rw [add_comm b a]
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [show -c - -x i = -(c - x i) by ring, neg_neg, add_comm]

private def flip (p : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ := (-p.1, p.2.2, p.2.1)

private theorem wins_flip {w : Fin n → ℕ} {m : ℝ} {x : Fin n → ℝ} {p : ℝ × ℝ × ℝ}
    (hp : Wins w (holds {m} univ) x p) : Wins w (holds {-m} univ) (-x) (flip p) := by
  obtain ⟨⟨⟨ha, hb⟩, hm, -⟩, hmax⟩ := hp
  simp only [mem_singleton_iff] at hm
  refine ⟨⟨⟨hb, ha⟩, ?_, mem_univ _⟩, ?_⟩
  · simp only [flip, mem_singleton_iff]
    linarith
  · rintro ⟨c, a, b⟩ ⟨⟨ha', hb'⟩, hm', -⟩
    simp only [mem_singleton_iff] at ha' hb' hm'
    have h1 := lap_reflect w (-x) c a b
    have h2 := lap_reflect w x p.1 p.2.1 p.2.2
    rw [neg_neg] at h1
    rw [← h1]
    unfold flip
    rw [h2]
    refine hmax _ ⟨⟨hb', ha'⟩, ?_, mem_univ _⟩
    simp only [mem_singleton_iff]
    linarith

private theorem mean_join {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 3 ≤ n) (m : ℝ) :
    ∀ᵐ x : Fin n → ℝ, Function.Injective x → ∀ p q, Wins w (holds {m} univ) x p →
      Wins w (holds {m} univ) x q → ¬ p.1 < q.1 := by
  have hneg {P : (Fin n → ℝ) → Prop} (h : ∀ᵐ x, P x) : ∀ᵐ x : Fin n → ℝ, P (-x) :=
    (Measure.measurePreserving_neg (volume : Measure (Fin n → ℝ))).quasiMeasurePreserving.ae h
  filter_upwards [ae_reg w {m} univ, ae_knot w m, hneg (ae_reg w {-m} univ),
    hneg (ae_knot w (-m))] with x h1 h2 h3 h4 hx p q hp hq hlt
  have hx' : Function.Injective (-x) := fun i j h ↦ hx (neg_injective h)
  have hr := h1 p q hp hq
  obtain ⟨k, hk, hk'⟩ := exists_other hn hx p.1 q.1
  rcases hk.lt_or_gt with hk | hk
  · -- a level below both joins: reflect
    have hp' := wins_flip hp
    have hq' := wins_flip hq
    refine no_upper hw hx' hq' hp' (h3 _ _ hq' hp') (h4 hx' _ _ hq' hp') (h4 hx' _ _ hp' hq')
      (neg_lt_neg hlt) (fun l ↦ ?_) (k := k) (neg_lt_neg hk)
    refine neg_le_neg (not_lt.1 fun hl ↦ ?_)
    have e1 := reg_left (hw k) (hr k hk.ne hk') hk (hk.trans hlt)
    have e2 := reg_right (hw l) (hr l (hlt.trans hl).ne' hl.ne') (hlt.trans hl) hl
    have hp1 := hp.1.2.1
    have hq1 := hq.1.2.1
    simp only [mem_singleton_iff] at hp1 hq1
    linarith
  · have hk'' : q.1 < x k := hk'.lt_or_gt.resolve_left fun h ↦
      reg_cross (hw k) (hr k hk.ne' h.ne) hk h hp.1.1.2 hq.1.1.1
    refine no_upper hw hx hp hq hr (h2 hx p q hp hq) (h2 hx q p hq hp) hlt (fun l ↦ ?_) hk''
    refine not_lt.1 fun hl ↦ ?_
    have e1 := reg_left (hw l) (hr l hl.ne (hl.trans hlt).ne) hl (hl.trans hlt)
    have e2 := reg_right (hw k) (hr k hk.ne' hk') hk hk''
    have hp1 := hp.1.2.1
    have hq1 := hq.1.2.1
    simp only [mem_singleton_iff] at hp1 hq1
    linarith

/-! ### All four holds -/

private theorem circle {a b a' b' : ℝ} (ha : 0 < a) (hb : 0 < b) (ha' : 0 < a') (hb' : 0 < b')
    (h : a ^ 2 + b ^ 2 = a' ^ 2 + b' ^ 2) (he : a = a' ∨ b = b') : a = a' ∧ b = b' := by
  rcases he with rfl | rfl
  · exact ⟨rfl, (sq_eq_sq₀ hb.le hb'.le).1 (by linarith)⟩
  · exact ⟨(sq_eq_sq₀ ha.le ha'.le).1 (by linarith), rfl⟩

private theorem free_join {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n) {x : Fin n → ℝ}
    {p q : ℝ × ℝ × ℝ} (hp : Wins w (holds univ univ) x p) (hq : Wins w (holds univ univ) x q)
    (hr : SameReg w x p q) : p.2 = q.2 ∧ ¬ p.1 < q.1 := by
  have hW := total_pos hw hn
  obtain ⟨p1, p2⟩ := free_stationary hp
  obtain ⟨q1, q2⟩ := free_stationary hq
  obtain ⟨⟨ha, hb⟩, -⟩ := hp.1
  obtain ⟨⟨ha', hb'⟩, -⟩ := hq.1
  have pos {L a b s : ℝ} (ha : 0 < a) (hb : 0 < b) (hs : 0 < s)
      (h : total w / (a + b) = L / s ^ 2) : 0 < L := by
    have h1 : 0 < L / s ^ 2 := h ▸ div_pos hW (add_pos ha hb)
    exact (div_pos_iff_of_pos_right (pow_pos hs 2)).1 h1
  obtain ⟨i, hi⟩ := exists_of_lower (pos ha hb ha p1)
  obtain ⟨j, hj⟩ := exists_of_upper (pos ha hb hb p2)
  obtain ⟨i', hi'⟩ := exists_of_lower (pos ha' hb' ha' q1)
  obtain ⟨j', hj'⟩ := exists_of_upper (pos ha' hb' hb' q2)
  have he : p.2 = q.2 := by
    rcases le_total p.1 q.1 with h | h
    · exact Prod.ext
        (reg_left (hw i) (hr i hi.ne (hi.trans_le h).ne) hi (hi.trans_le h))
        (reg_right (hw j') (hr j' (h.trans_lt hj').ne' hj'.ne') (h.trans_lt hj') hj')
    · exact Prod.ext
        (reg_left (hw i') (hr i' (hi'.trans_le h).ne hi'.ne) (hi'.trans_le h) hi')
        (reg_right (hw j) (hr j hj.ne' (h.trans_lt hj).ne') hj (h.trans_lt hj))
  refine ⟨he, fun hlt ↦ ?_⟩
  rw [← he, p1] at q1
  exact (lower_lt hw hlt hi').ne ((div_left_inj₀ (pow_pos ha 2).ne').1 q1)

private theorem sd_join {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n) {x : Fin n → ℝ} {v : ℝ}
    {p q : ℝ × ℝ × ℝ} (hp : Wins w (holds univ {v}) x p) (hq : Wins w (holds univ {v}) x q)
    (he : p.2 = q.2) : ¬ p.1 < q.1 := by
  intro hlt
  have e1 := sd_stationary hp
  have e2 := sd_stationary hq
  obtain ⟨⟨ha, hb⟩, -⟩ := hp.1
  rw [← he] at e2
  have h1 : 0 < p.2.2 / p.2.1 ^ 2 := by positivity
  have h2 : 0 < p.2.1 / p.2.2 ^ 2 := by positivity
  have h3 : (lower w x q.1 - lower w x p.1) * (p.2.2 / p.2.1 ^ 2) +
      (upper w x p.1 - upper w x q.1) * (p.2.1 / p.2.2 ^ 2) = 0 := by
    linear_combination e1 - e2
  have h4 := sub_nonneg.2 (lower_mono w x hlt.le)
  have h5 := sub_nonneg.2 (upper_anti w x hlt.le)
  by_cases hk : x ⟨0, hn⟩ < q.1
  · have := mul_pos (sub_pos.2 (lower_lt hw hlt hk)) h1
    have := mul_nonneg h5 h2.le
    linarith
  · have := mul_pos (sub_pos.2 (upper_lt hw hlt (hlt.trans_le (not_lt.1 hk)))) h2
    have := mul_nonneg h4 h1.le
    linarith

/-- A level away from both joins gives a common width, or the joins are separated by it. -/
private theorem common_width {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 3 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) {p q : ℝ × ℝ × ℝ} (hp : 0 < p.2.1 ∧ 0 < p.2.2)
    (hq : 0 < q.2.1 ∧ 0 < q.2.2) (hr : SameReg w x p q) : p.2.1 = q.2.1 ∨ p.2.2 = q.2.2 := by
  obtain ⟨k, hk, hk'⟩ := exists_other hn hx p.1 q.1
  have h := hr k hk hk'
  rcases hk.lt_or_gt with h1 | h1 <;> rcases hk'.lt_or_gt with h2 | h2
  · exact .inl (reg_left (hw k) h h1 h2)
  · exact (reg_cross (hw k) h.symm h2 h1 hq.2 hp.1).elim
  · exact (reg_cross (hw k) h h1 h2 hp.2 hq.1).elim
  · exact .inr (reg_right (hw k) h h1 h2)

private theorem wins_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 3 ≤ n) {M V : Set ℝ}
    (hM : M = univ ∨ ∃ m, M = {m}) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ, Function.Injective x → ∀ p q, Wins w (holds M V) x p →
      Wins w (holds M V) x q → p = q := by
  rcases hM with rfl | ⟨m, rfl⟩ <;> rcases hV with rfl | ⟨v, rfl⟩
  · filter_upwards [ae_reg w univ univ] with x h _ p q hp hq
    obtain ⟨he, h1⟩ := free_join hw (by omega) hp hq (h p q hp hq)
    obtain ⟨-, h2⟩ := free_join hw (by omega) hq hp (h q p hq hp)
    exact Prod.ext (le_antisymm (not_lt.1 h2) (not_lt.1 h1)) he
  · filter_upwards [ae_reg w univ {v}] with x h hx p q hp hq
    have hv := hp.1.2.2.trans hq.1.2.2.symm
    obtain ⟨h1, h2⟩ := circle hp.1.1.1 hp.1.1.2 hq.1.1.1 hq.1.1.2 hv
      (common_width hw hn hx hp.1.1 hq.1.1 (h p q hp hq))
    have he : p.2 = q.2 := Prod.ext h1 h2
    exact Prod.ext (le_antisymm (not_lt.1 (sd_join hw (by omega) hq hp he.symm))
      (not_lt.1 (sd_join hw (by omega) hp hq he))) he
  · filter_upwards [ae_reg w {m} univ, mean_join hw hn m] with x h hj hx p q hp hq
    have h1 : p.1 = q.1 := le_antisymm (not_lt.1 (hj hx q p hq hp)) (not_lt.1 (hj hx p q hp hq))
    have hm := hp.1.2.1.trans hq.1.2.1.symm
    refine Prod.ext h1 ?_
    rcases common_width hw hn hx hp.1.1 hq.1.1 (h p q hp hq) with h2 | h2
    · exact Prod.ext h2 (by linarith)
    · exact Prod.ext (by linarith) h2
  · filter_upwards [ae_reg w {m} {v}] with x h hx p q hp hq
    have hm := hp.1.2.1.trans hq.1.2.1.symm
    have hv := hp.1.2.2.trans hq.1.2.2.symm
    obtain ⟨h1, h2⟩ := circle hp.1.1.1 hp.1.1.2 hq.1.1.1 hq.1.1.2 hv
      (common_width hw hn hx hp.1.1 hq.1.1 (h p q hp hq))
    exact Prod.ext (by linarith) (Prod.ext h1 h2)

/-! ### The SGED domain at shape one -/

private theorem logLik_one (w : Fin n → ℕ) (p : ℝ × ℝ × ℝ) (x : Fin n → ℝ) :
    logLik w (1, p) x = lap w p x := by
  unfold logLik lap loss total
  simp only [rpow_one, div_one, one_add_one_eq_two, Gamma_two, log_one, sub_zero, mul_sub,
    Finset.sum_sub_distrib, neg_sub, mul_neg, Finset.sum_neg_distrib, Finset.sum_mul]

/-- The shape-one slice in side widths: the mean is `c + b - a` and the variance `a² + b²`. -/
theorem mem_slice {M V : Set ℝ} {p : Parameter} :
    p ∈ domain {1} M V univ ↔ p.1 = 1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 ∧
      p.2.1 + (p.2.2.2 - p.2.2.1) ∈ M ∧ p.2.2.1 ^ 2 + p.2.2.2 ^ 2 ∈ V := by
  obtain ⟨s, c, a, b⟩ := p
  have h3 : Gamma (3 : ℝ) = 2 := by
    rw [show (3 : ℝ) = (2 : ℕ) + 1 by norm_num, Gamma_nat_eq_factorial]
    norm_num
  have he : 2 * (a ^ 2 - a * b + b ^ 2) - (b - a) ^ 2 = a ^ 2 + b ^ 2 := by ring
  constructor
  · rintro ⟨-, ha, hb, hs, hM, hV, -⟩
    simp only [mem_singleton_iff] at hs
    subst hs
    simp only [div_one, Gamma_one, Gamma_two, h3, one_mul, he] at hM hV
    exact ⟨rfl, ha, hb, hM, hV⟩
  · rintro ⟨hs, ha, hb, hM, hV⟩
    dsimp only at hs
    subst hs
    refine ⟨one_pos, ha, hb, rfl, ?_, ?_, mem_univ _⟩
    · simpa only [div_one, Gamma_one, Gamma_two, one_mul] using hM
    · simpa only [div_one, Gamma_one, Gamma_two, h3, one_mul, he] using hV

/-- The slice is nonempty whenever the held mean set is nonempty and the held variance set
contains a positive number. -/
theorem slice_nonempty {M V : Set ℝ} (hM : M.Nonempty) {v : ℝ} (hv : v ∈ V) (hv0 : 0 < v) :
    (domain {1} M V univ).Nonempty := by
  obtain ⟨m, hm⟩ := hM
  refine ⟨(1, m, √(v / 2), √(v / 2)), mem_slice.2 ⟨rfl, ?_, ?_, ?_, ?_⟩⟩
  · exact sqrt_pos.2 (by positivity)
  · exact sqrt_pos.2 (by positivity)
  · simpa using hm
  · dsimp only
    rw [sq_sqrt (by positivity), add_halves]
    exact hv

/-- At shape one with skew free, and the mean and the variance each free or held at one value,
almost every sample with at least three distinct levels has at most one global maximizer. -/
theorem laplace_ae_unique_with_holds (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 3 ≤ n)
    {M V : Set ℝ} (hM : M = univ ∨ ∃ m, M = {m}) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ domain {1} M V univ, ∀ q ∈ domain {1} M V univ,
        IsMaxOn (fun r ↦ logLik w r x) (domain {1} M V univ) p →
        IsMaxOn (fun r ↦ logLik w r x) (domain {1} M V univ) q → p = q := by
  filter_upwards [wins_unique w hw hn hM hV] with x hx hinj p hp q hq hmp hmq
  have lift {p : Parameter} (hp : p ∈ domain {1} M V univ)
      (hm : IsMaxOn (fun r ↦ logLik w r x) (domain {1} M V univ) p) :
      p.1 = 1 ∧ Wins w (holds M V) x p.2 := by
    obtain ⟨h1, ha, hb, h2, h3⟩ := mem_slice.1 hp
    refine ⟨h1, ⟨⟨ha, hb⟩, h2, h3⟩, fun q hq ↦ ?_⟩
    have h := isMaxOn_iff.1 hm (1, q) (mem_slice.2 ⟨rfl, hq.1.1, hq.1.2, hq.2.1, hq.2.2⟩)
    rwa [show p = (1, p.2) from Prod.ext h1 rfl, logLik_one, logLik_one] at h
  obtain ⟨hp1, hp2⟩ := lift hp hmp
  obtain ⟨hq1, hq2⟩ := lift hq hmq
  exact Prod.ext (hp1.trans hq1.symm) (hx hinj _ _ hp2 hq2)

/-- Under the same holds, almost every sample with at least three distinct levels has a
maximizer exactly when it has a unique one. -/
theorem laplace_ae_existsUnique_iff (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 3 ≤ n)
    {M V : Set ℝ} (hM : M = univ ∨ ∃ m, M = {m}) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ((∃! p, p ∈ domain {1} M V univ ∧
          IsMaxOn (fun r ↦ logLik w r x) (domain {1} M V univ) p) ↔
        ∃ p ∈ domain {1} M V univ,
          IsMaxOn (fun r ↦ logLik w r x) (domain {1} M V univ) p) := by
  filter_upwards [laplace_ae_unique_with_holds w hw hn hM hV] with x hx hinj
  exact AE6Counts.existsUnique_iff_exists fun p q hp hq ↦ hx hinj p hp.1 q hq.1 hp.2 hq.2

/-- The four regimes with shape held at one and skew free: nothing else, sd, mean, and
mean and sd. Three distinct levels suffice. -/
theorem laplace_four_regimes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 3 ≤ n) (mean sd : ℝ) :
    ∀ D ∈ ({domain {1} univ univ univ, domain {1} univ {sd ^ 2} univ,
        domain {1} {mean} univ univ, domain {1} {mean} {sd ^ 2} univ} : Set (Set Parameter)),
      ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
        ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (fun r ↦ logLik w r x) D p →
          IsMaxOn (fun r ↦ logLik w r x) D q → p = q := by
  rintro D (rfl | rfl | rfl | rfl)
  · exact laplace_ae_unique_with_holds w hw hn (.inl rfl) (.inl rfl)
  · exact laplace_ae_unique_with_holds w hw hn (.inl rfl) (.inr ⟨_, rfl⟩)
  · exact laplace_ae_unique_with_holds w hw hn (.inr ⟨_, rfl⟩) (.inl rfl)
  · exact laplace_ae_unique_with_holds w hw hn (.inr ⟨_, rfl⟩) (.inr ⟨_, rfl⟩)

/-- Each of the four domains is nonempty when the held sd is positive. -/
theorem laplace_four_nonempty (mean : ℝ) {sd : ℝ} (hsd : 0 < sd) :
    ∀ D ∈ ({domain {1} univ univ univ, domain {1} univ {sd ^ 2} univ,
        domain {1} {mean} univ univ, domain {1} {mean} {sd ^ 2} univ} : Set (Set Parameter)),
      D.Nonempty := by
  rintro D (rfl | rfl | rfl | rfl)
  · exact slice_nonempty univ_nonempty (mem_univ 1) one_pos
  · exact slice_nonempty univ_nonempty rfl (pow_pos hsd 2)
  · exact slice_nonempty (singleton_nonempty _) (mem_univ 1) one_pos
  · exact slice_nonempty (singleton_nonempty _) rfl (pow_pos hsd 2)

/-- A global maximizer over shapes `S` that has shape one maximizes the shape-one slice. -/
theorem slice_of_isMaxOn {S M V : Set ℝ} (hS : (1 : ℝ) ∈ S) {w : Fin n → ℕ} {x : Fin n → ℝ}
    {p : Parameter} (hp : p ∈ domain S M V univ)
    (hm : IsMaxOn (fun r ↦ logLik w r x) (domain S M V univ) p) (h1 : p.1 = 1) :
    p ∈ domain {1} M V univ ∧ IsMaxOn (fun r ↦ logLik w r x) (domain {1} M V univ) p := by
  refine ⟨⟨hp.1, hp.2.1, hp.2.2.1, h1, hp.2.2.2.2⟩, hm.of_subset fun q hq ↦ ?_⟩
  exact ⟨hq.1, hq.2.1, hq.2.2.1, (show q.1 = 1 from hq.2.2.2.1) ▸ hS, hq.2.2.2.2⟩

/-- For a fit over any set `S` of shapes containing one, almost every sample with at least
three distinct levels has at most one global maximizer of shape one. -/
theorem shape_one_winners_ae_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 3 ≤ n)
    {S M V : Set ℝ} (hS : (1 : ℝ) ∈ S) (hM : M = univ ∨ ∃ m, M = {m})
    (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ domain S M V univ, ∀ q ∈ domain S M V univ, p.1 = 1 → q.1 = 1 →
        IsMaxOn (fun r ↦ logLik w r x) (domain S M V univ) p →
        IsMaxOn (fun r ↦ logLik w r x) (domain S M V univ) q → p = q := by
  filter_upwards [laplace_ae_unique_with_holds w hw hn hM hV] with x hx hinj p hp q hq h1 h2 hmp hmq
  obtain ⟨hp', hmp'⟩ := slice_of_isMaxOn hS hp hmp h1
  obtain ⟨hq', hmq'⟩ := slice_of_isMaxOn hS hq hmq h2
  exact hx hinj p hp' q hq' hmp' hmq'

end

end UnivariateML.AE17SGEDLaplace

end
