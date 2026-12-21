module

public import UnivariateML.Family.TwoPiece2GED
public import UnivariateML.Family.J4SGED
public import UnivariateML.Family.TwoPiece2SGED
public import UnivariateML.Family.AE5Lomax

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Almost-everywhere uniqueness of the GED and skewed GED at a held shape below one

At a held shape `0 < p < 1` the winning locations are exactly the observations of
least power loss, and all of them share one scale (`TwoPiece2GED.heldShape_maximizers`,
`TwoPiece2GED.heldSd_maximizers`, `J4SGED.held_shape_skew`,
`TwoPiece2SGED.heldWidth_maximizers`). This module shows that two different
observations almost never tie. The sample repeats level `x i` exactly `m i` times,
through `AE5Lomax.expanded`.

For every held shape in `(0, 1)`, every held skew weight in `(0, 1)`, every fixed
vector of positive counts and Lebesgue-almost every vector of levels with at least
three distinct values, the maximizer set is a singleton. The four regimes are the GED
with shape held, the GED with shape and standard deviation held, the skewed GED with
shape and skew held, and the skewed GED with shape, skew and width held.

Proof. Fix two levels `a < b` and move a third level `t`. The loss difference between
the two knots is a constant plus a positive multiple of `φ (t - a) - φ (t - b)`. That
function of `t` is strictly monotone on each of `t < a`, `a < t < b` and `b < t`, so it
vanishes at finitely many `t`, and Fubini's theorem finishes the proof.

Two levels are a true exception. There the two knots tie exactly when
`m 1 * w ^ p = m 0 * (1 - w) ^ p`, whatever the levels are. For the symmetric GED this
says `m 0 = m 1`. The `two_levels` theorems record that equivalence in each regime.

Deviations: none. The coordinates of `x` may coincide, and no order is assumed. The
exceptional null set depends on the held parameters.
-/

@[expose] public section

open Set MeasureTheory Real
open UnivariateML.TwoPieceSGED UnivariateML.TwoPiece2SGED

namespace UnivariateML.AE17GEDKnots

noncomputable section

/-! ### One moving level -/

/-- Increments of a power below one strictly decrease. -/
private theorem increment_lt {p u v d : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hu : 0 ≤ u) (huv : u < v) (hd : 0 < d) :
    (v + d)^p - v^p < (u + d)^p - u^p := by
  have hL : 0 < v + d - u := by linarith
  have hc := (Real.strictConcaveOn_rpow hp hp').2 (show u ∈ Ici (0 : ℝ) from hu)
    (show v + d ∈ Ici (0 : ℝ) from by simp only [mem_Ici]; linarith) (by linarith)
  have hs : (v - u) / (v + d - u) + d / (v + d - u) = 1 := by field_simp; ring
  have h1 := hc (div_pos (sub_pos.mpr huv) hL) (div_pos hd hL) hs
  have h2 := hc (div_pos hd hL) (div_pos (sub_pos.mpr huv) hL) ((add_comm _ _).trans hs)
  simp only [smul_eq_mul] at h1 h2
  rw [show (v - u) / (v + d - u) * u + d / (v + d - u) * (v + d) = u + d by
    field_simp; ring] at h1
  rw [show d / (v + d - u) * u + (v - u) / (v + d - u) * (v + d) = v by
    field_simp; ring] at h2
  have he : (v - u) / (v + d - u) = 1 - d / (v + d - u) := by linarith
  rw [he] at h1 h2
  linarith

private theorem penalty_left {p w r : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (hr : r < 0) :
    powerPenalty p w r = (-r)^p / w^p := by
  rw [powerPenalty, ite_eq_left hr, abs_of_neg hr, div_rpow (neg_pos.mpr hr).le hw.1.le]

private theorem penalty_right {p w r : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (hr : 0 ≤ r) :
    powerPenalty p w r = r^p / (1 - w)^p := by
  rw [powerPenalty, ite_eq_right hr.not_gt, abs_of_nonneg hr,
    div_rpow hr (sub_pos.mpr hw.2).le]

/-- Each value of the loss difference is taken at countably many positions of a level. -/
private theorem countable_level {p w : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) {a b : ℝ} (hab : a ≠ b) (c : ℝ) :
    {t | powerPenalty p w (t - a) - powerPenalty p w (t - b) = c}.Countable := by
  wlog h : a < b generalizing a b c
  · refine (this hab.symm (-c) (lt_of_le_of_ne (le_of_not_gt h) hab.symm)).mono ?_
    intro t ht
    simp only [mem_ofPred_eq] at ht ⊢
    linarith
  let g : ℝ → ℝ := fun t ↦ powerPenalty p w (t - a) - powerPenalty p w (t - b)
  have hA : 0 < w^p := rpow_pos_of_pos hw.1 p
  have hB : 0 < (1 - w)^p := rpow_pos_of_pos (sub_pos.mpr hw.2) p
  have h1 : StrictAntiOn g (Iio a) := by
    intro s hs t ht hst
    simp only [mem_Iio] at hs ht
    have hi := increment_lt hp hp' (sub_pos.mpr ht).le
      (show a - t < a - s by linarith) (sub_pos.mpr h)
    dsimp only [g]
    rw [penalty_left hw (by linarith), penalty_left hw (by linarith),
      penalty_left hw (by linarith), penalty_left hw (by linarith),
      ← sub_div, ← sub_div, div_lt_div_iff_of_pos_right hA]
    rw [show a - s + (b - a) = -(s - b) by ring, show a - t + (b - a) = -(t - b) by ring,
      show a - s = -(s - a) by ring, show a - t = -(t - a) by ring] at hi
    linarith
  have h2 : StrictMonoOn g (Ioo a b) := by
    intro s hs t ht hst
    have hl := rpow_lt_rpow (sub_pos.mpr hs.1).le (show s - a < t - a by linarith) hp
    have hr := rpow_lt_rpow (show 0 ≤ -(t - b) by linarith [ht.2])
      (show -(t - b) < -(s - b) by linarith) hp
    dsimp only [g]
    rw [penalty_right hw (by linarith [hs.1]), penalty_left hw (by linarith [hs.2]),
      penalty_right hw (by linarith [ht.1]), penalty_left hw (by linarith [ht.2])]
    exact sub_lt_sub (div_lt_div_of_pos_right hl hB) (div_lt_div_of_pos_right hr hA)
  have h3 : StrictAntiOn g (Ioi b) := by
    intro s hs t ht hst
    simp only [mem_Ioi] at hs ht
    have hi := increment_lt hp hp' (sub_pos.mpr hs).le
      (show s - b < t - b by linarith) (sub_pos.mpr h)
    dsimp only [g]
    rw [penalty_right hw (by linarith), penalty_right hw (by linarith),
      penalty_right hw (by linarith), penalty_right hw (by linarith),
      ← sub_div, ← sub_div, div_lt_div_iff_of_pos_right hB]
    rwa [show t - b + (b - a) = t - a by ring, show s - b + (b - a) = s - a by ring] at hi
  have cnt {I : Set ℝ} (hI : InjOn g I) : ({t | g t = c} ∩ I).Countable :=
    Set.Subsingleton.countable fun s hs t ht ↦ hI hs.2 ht.2 (hs.1.trans ht.1.symm)
  refine ((((countable_singleton a).union (countable_singleton b)).union
    (cnt h1.injOn)).union ((cnt h2.injOn).union (cnt h3.injOn))).mono ?_
  intro t ht
  have ht' : g t = c := ht
  rcases lt_trichotomy t a with h4 | h4 | h4
  · exact Or.inl (Or.inr ⟨ht', h4⟩)
  · exact Or.inl (Or.inl (Or.inl h4))
  · rcases lt_trichotomy t b with h5 | h5 | h5
    · exact Or.inr (Or.inl ⟨ht', h4, h5⟩)
    · exact Or.inl (Or.inl (Or.inr h5))
    · exact Or.inr (Or.inr ⟨ht', h5⟩)

/-! ### Knots with counts -/

/-- Power loss of the sample that repeats level `x i` exactly `m i` times. -/
private def knotLoss {n : ℕ} (p w : ℝ) (m : Fin n → ℕ) (x : Fin n → ℝ) (c : ℝ) : ℝ :=
  ∑ i, (m i : ℝ) * powerPenalty p w (x i - c)

private theorem measurable_penalty (p w : ℝ) : Measurable (powerPenalty p w) := by
  change Measurable fun r ↦ (|r| / (if r < 0 then w else 1-w))^p
  exact (continuous_abs.measurable.div
    (Measurable.ite (measurableSet_lt measurable_id measurable_const)
      measurable_const measurable_const)).pow_const p

/-- Two different levels tie on a null set as soon as there is a third index. -/
private theorem ae_no_tie {n : ℕ} {p w : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) (m : Fin (n + 1) → ℕ) (hm : ∀ i, 0 < m i)
    (k : Fin (n + 1)) (i j : Fin n) :
    ∀ᵐ x : Fin (n + 1) → ℝ ∂volume, x (k.succAbove i) ≠ x (k.succAbove j) →
      knotLoss p w m x (x (k.succAbove i)) ≠ knotLoss p w m x (x (k.succAbove j)) := by
  let G (y : Fin n → ℝ) (c : ℝ) : ℝ :=
    ∑ l, (m (k.succAbove l) : ℝ) * powerPenalty p w (y l - c)
  let P (t : ℝ) (y : Fin n → ℝ) : Prop := y i ≠ y j →
    (m k : ℝ) * powerPenalty p w (t - y i) + G y (y i) ≠
      (m k : ℝ) * powerPenalty p w (t - y j) + G y (y j)
  have hφ := measurable_penalty p w
  have hG (a : Fin n) : Measurable fun z : ℝ × (Fin n → ℝ) ↦ G z.2 (z.2 a) := by
    refine Finset.measurable_sum _ fun l _ ↦ measurable_const.mul (hφ.comp ?_)
    fun_prop
  have hF (a : Fin n) : Measurable fun z : ℝ × (Fin n → ℝ) ↦
      (m k : ℝ) * powerPenalty p w (z.1 - z.2 a) + G z.2 (z.2 a) :=
    (measurable_const.mul (hφ.comp (by fun_prop))).add (hG a)
  have hP : MeasurableSet {z : ℝ × (Fin n → ℝ) | P z.1 z.2} := by
    have h1 : MeasurableSet {z : ℝ × (Fin n → ℝ) | z.2 i = z.2 j} :=
      measurableSet_eq_fun (by fun_prop) (by fun_prop)
    have h2 := (measurableSet_eq_fun (hF i) (hF j)).compl
    convert h1.union h2 using 1
    ext z
    simp only [P, mem_ofPred_eq, mem_union, mem_compl_iff, ne_eq]
    tauto
  have hae : ∀ᵐ z : ℝ × (Fin n → ℝ) ∂(volume.prod volume), P z.1 z.2 := by
    refine (Measure.ae_prod_iff_ae_ae hP).mpr ((Measure.ae_ae_comm hP).mpr ?_)
    refine Filter.Eventually.of_forall fun y ↦ ?_
    by_cases hy : y i = y j
    · exact Filter.Eventually.of_forall fun t h ↦ (h hy).elim
    · filter_upwards [(countable_level hp hp' hw hy
        ((G y (y j) - G y (y i)) / m k)).ae_notMem volume] with t ht _ he
      apply ht
      have hk : (0 : ℝ) < m k := by exact_mod_cast hm k
      rw [eq_div_iff hk.ne']
      linarith
  filter_upwards [(volume_preserving_piFinSuccAbove
    (fun _ : Fin (n + 1) ↦ ℝ) k).quasiMeasurePreserving.ae hae] with x hx hne
  have h := hx hne
  simp only [knotLoss, Fin.sum_univ_succAbove _ k]
  exact h

/-- Levels of least loss. -/
private def winners {n : ℕ} (L : ℝ → ℝ) (x : Fin n → ℝ) : Set ℝ :=
  {c | ∃ i, c = x i ∧ ∀ j, L (x i) ≤ L (x j)}

private theorem ae_winners {n : ℕ} {p w : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) (m : Fin n → ℕ) (hm : ∀ i, 0 < m i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃ i, winners (knotLoss p w m x) x = {x i} := by
  cases n with
  | zero =>
    filter_upwards [] with x hx
    simp at hx
  | succ n =>
    have H := ae_all_iff.mpr fun k ↦ ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦
      ae_no_tie hp hp' hw m hm k i j
    filter_upwards [H] with x hx h3
    obtain ⟨i, hi⟩ := Finite.exists_min fun i ↦ knotLoss p w m x (x i)
    refine ⟨i, Set.eq_singleton_iff_unique_mem.mpr ⟨⟨i, rfl, hi⟩, ?_⟩⟩
    rintro c ⟨j, rfl, hj⟩
    by_contra hne
    have hc : 0 < (((Finset.univ.image x).erase (x i)).erase (x j)).card := by
      have h1 := Finset.pred_card_le_card_erase (s := Finset.univ.image x) (a := x i)
      have h2 := Finset.pred_card_le_card_erase
        (s := (Finset.univ.image x).erase (x i)) (a := x j)
      omega
    obtain ⟨t, ht⟩ := Finset.card_pos.mp hc
    simp only [Finset.mem_erase, Finset.mem_image, Finset.mem_univ, true_and] at ht
    obtain ⟨htj, hti, k, rfl⟩ := ht
    obtain ⟨a, ha⟩ := Fin.exists_succAbove_eq (x := j) (y := k) (fun h ↦ htj (h ▸ rfl))
    obtain ⟨b, hb⟩ := Fin.exists_succAbove_eq (x := i) (y := k) (fun h ↦ hti (h ▸ rfl))
    have h := hx k a b
    rw [ha, hb] at h
    exact h hne ((hj i).antisymm (hi j))

/-- At two levels the loss tie is a balance of the counts. -/
private theorem winners_two {p w : ℝ} (hp : 0 < p) (hw : w ∈ Ioo (0 : ℝ) 1)
    (m : Fin 2 → ℕ) {x : Fin 2 → ℝ} (hx : x 0 < x 1) :
    (∃ c, winners (knotLoss p w m x) x = {c}) ↔ (m 1 : ℝ) * w^p ≠ m 0 * (1 - w)^p := by
  have hA : 0 < w^p := rpow_pos_of_pos hw.1 p
  have hB : 0 < (1 - w)^p := rpow_pos_of_pos (sub_pos.mpr hw.2) p
  have hd : 0 < (x 1 - x 0)^p := rpow_pos_of_pos (sub_pos.mpr hx) p
  have hz : powerPenalty p w 0 = 0 := by
    rw [penalty_right hw le_rfl, zero_rpow hp.ne', zero_div]
  have h0 : knotLoss p w m x (x 0) = m 1 * ((x 1 - x 0)^p / (1 - w)^p) := by
    simp [knotLoss, Fin.sum_univ_two, hz, penalty_right hw (sub_pos.mpr hx).le]
  have h1 : knotLoss p w m x (x 1) = m 0 * ((x 1 - x 0)^p / w^p) := by
    simp [knotLoss, Fin.sum_univ_two, hz, penalty_left hw (sub_neg.mpr hx)]
  have htie : knotLoss p w m x (x 0) = knotLoss p w m x (x 1) ↔
      (m 1 : ℝ) * w^p = m 0 * (1 - w)^p := by
    rw [h0, h1, ← mul_div_assoc, ← mul_div_assoc, div_eq_div_iff hB.ne' hA.ne']
    constructor
    · intro h
      apply mul_right_cancel₀ hd.ne'
      linear_combination h
    · intro h
      linear_combination (x 1 - x 0)^p * h
  rw [ne_eq, ← htie]
  constructor
  · rintro ⟨c, hc⟩ he
    have a0 : x 0 ∈ winners (knotLoss p w m x) x :=
      ⟨0, rfl, Fin.forall_fin_two.mpr ⟨le_rfl, he.le⟩⟩
    have a1 : x 1 ∈ winners (knotLoss p w m x) x :=
      ⟨1, rfl, Fin.forall_fin_two.mpr ⟨he.ge, le_rfl⟩⟩
    rw [hc, mem_singleton_iff] at a0 a1
    exact hx.ne (a0.trans a1.symm)
  · intro hne
    obtain ⟨i, hi⟩ := Finite.exists_min fun i ↦ knotLoss p w m x (x i)
    refine ⟨x i, Set.eq_singleton_iff_unique_mem.mpr ⟨⟨i, rfl, hi⟩, ?_⟩⟩
    rintro c ⟨j, rfl, hj⟩
    have he := (hj i).antisymm (hi j)
    fin_cases i <;> fin_cases j
    · rfl
    · exact (hne he.symm).elim
    · exact (hne he).elim
    · rfl

/-! ### The replicated sample -/

private theorem sum_expanded {n : ℕ} (m : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (AE5Lomax.expanded m x j) = ∑ i, (m i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (m i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _ (fun j ↦ by simp [AE5Lomax.expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

private theorem exists_expanded {n : ℕ} (m : Fin n → ℕ) (hm : ∀ i, 0 < m i)
    (x : Fin n → ℝ) (i : Fin n) : ∃ j, AE5Lomax.expanded m x j = x i :=
  ⟨Fintype.equivFin (Σ i, Fin (m i)) ⟨i, ⟨0, hm i⟩⟩, by simp [AE5Lomax.expanded]⟩

private theorem winners_expanded {n : ℕ} (m : Fin n → ℕ) (hm : ∀ i, 0 < m i)
    (x : Fin n → ℝ) (L : ℝ → ℝ) : winners L (AE5Lomax.expanded m x) = winners L x := by
  ext c
  constructor
  · rintro ⟨i, rfl, hi⟩
    refine ⟨_, rfl, fun j ↦ ?_⟩
    obtain ⟨a, ha⟩ := exists_expanded m hm x j
    exact ha ▸ hi a
  · rintro ⟨i, rfl, hi⟩
    obtain ⟨a, ha⟩ := exists_expanded m hm x i
    exact ⟨a, ha.symm, fun j ↦ ha.symm ▸ hi _⟩

private theorem loss_winners {n : ℕ} (p w : ℝ) (m : Fin n → ℕ) (hm : ∀ i, 0 < m i)
    (x : Fin n → ℝ) :
    {c | ∃ i, c = AE5Lomax.expanded m x i ∧
      ∀ j, loss (AE5Lomax.expanded m x) p w (AE5Lomax.expanded m x i) ≤
        loss (AE5Lomax.expanded m x) p w (AE5Lomax.expanded m x j)} =
      winners (knotLoss p w m x) x := by
  have h : loss (AE5Lomax.expanded m x) p w = knotLoss p w m x :=
    funext fun c ↦ sum_expanded m x fun t ↦ powerPenalty p w (t - c)
  rw [h]
  exact winners_expanded m hm x _

private theorem half_mem : (1 / 2 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num

/-- The symmetric loss is the two-sided loss at weight one half, up to a factor. -/
private theorem residual_winners {n : ℕ} (ν : ℝ) (m : Fin n → ℕ)
    (hm : ∀ i, 0 < m i) (x : Fin n → ℝ) :
    {c | ∃ i, c = AE5Lomax.expanded m x i ∧
      ∀ j, Ged.residualSum ν (AE5Lomax.expanded m x) (AE5Lomax.expanded m x i) ≤
        Ged.residualSum ν (AE5Lomax.expanded m x) (AE5Lomax.expanded m x j)} =
      winners (knotLoss ν (1 / 2) m x) x := by
  have hc : 0 < ((1 / 2 : ℝ)^ν)⁻¹ := inv_pos.mpr (rpow_pos_of_pos (by norm_num) ν)
  have h (c : ℝ) : loss (AE5Lomax.expanded m x) ν (1 / 2) c =
      ((1 / 2 : ℝ)^ν)⁻¹ * Ged.residualSum ν (AE5Lomax.expanded m x) c := by
    rw [loss, Ged.residualSum, Finset.mul_sum]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [powerPenalty, show (1 : ℝ) - 1 / 2 = 1 / 2 by norm_num, ite_self,
      div_rpow (abs_nonneg _) (by norm_num), div_eq_inv_mul]
  rw [← loss_winners ν (1 / 2) m hm x]
  simp only [h, mul_le_mul_iff_right₀ hc]

private theorem card_pos {n : ℕ} (m : Fin n → ℕ) (hm : ∀ i, 0 < m i) (i : Fin n) :
    0 < Fintype.card (Σ i, Fin (m i)) :=
  Fintype.card_pos_iff.mpr ⟨⟨i, ⟨0, hm i⟩⟩⟩

private theorem nonconstant {n : ℕ} (m : Fin n → ℕ) (hm : ∀ i, 0 < m i)
    {x : Fin n → ℝ} {i j : Fin n} (h : x i ≠ x j) :
    LocationScale.Nonconstant (AE5Lomax.expanded m x) := by
  obtain ⟨a, ha⟩ := exists_expanded m hm x i
  obtain ⟨b, hb⟩ := exists_expanded m hm x j
  exact ⟨a, b, by rwa [ha, hb]⟩

private theorem distinct {n : ℕ} {x : Fin n → ℝ} (h : 3 ≤ (Finset.univ.image x).card) :
    ∃ i j, x i ≠ x j := by
  obtain ⟨a, ha, b, hb, hab⟩ :=
    Finset.one_lt_card.mp (show 1 < (Finset.univ.image x).card by omega)
  obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp ha
  obtain ⟨j, _, rfl⟩ := Finset.mem_image.mp hb
  exact ⟨i, j, hab⟩

private theorem prod_singleton_iff {W : Set ℝ} {s : ℝ} :
    (∃ q, W ×ˢ {s} = ({q} : Set (ℝ × ℝ))) ↔ ∃ c, W = {c} := by
  constructor
  · rintro ⟨q, hq⟩
    refine ⟨q.1, ?_⟩
    have h := congrArg (Prod.fst '' ·) hq
    simpa only [Set.fst_image_prod _ (singleton_nonempty s), image_singleton] using h
  · rintro ⟨c, rfl⟩
    exact ⟨(c, s), singleton_prod_singleton⟩

private theorem half_balance {ν : ℝ} (m : Fin 2 → ℕ) :
    (m 1 : ℝ) * (1 / 2 : ℝ)^ν ≠ m 0 * (1 - 1 / 2 : ℝ)^ν ↔ m 0 ≠ m 1 := by
  have h : 0 < (1 / 2 : ℝ)^ν := rpow_pos_of_pos (by norm_num) ν
  rw [show (1 : ℝ) - 1 / 2 = 1 / 2 by norm_num, ne_eq, mul_left_inj' h.ne', Nat.cast_inj,
    ne_comm]

/-! ### Three or more distinct levels -/

/-- **GED, shape held below one.** For every fixed vector of positive counts and almost
every vector of levels with at least three distinct values, the joint maximizer set is
one location, which is an observation, with one standard deviation. -/
theorem ged_heldShape_ae_unique {n : ℕ} {ν : ℝ} (hν : 0 < ν) (hν' : ν < 1)
    (m : Fin n → ℕ) (hm : ∀ i, 0 < m i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃ i, ∃ s > 0, Ged.jointMaximizers ν (AE5Lomax.expanded m x) = {(x i, s)} := by
  filter_upwards [ae_winners hν hν' half_mem m hm] with x hx h3
  obtain ⟨a, b, hab⟩ := distinct h3
  obtain ⟨i, hi⟩ := hx h3
  obtain ⟨s, hs, h⟩ := ((TwoPiece2GED.heldShape_maximizers hν (card_pos m hm a)
    (AE5Lomax.expanded m x)).2 (nonconstant m hm hab)).2.2 hν'
  exact ⟨i, s, hs, by rw [h, residual_winners ν m hm x, hi, singleton_prod_singleton]⟩

/-- **GED, shape held below one and standard deviation held.** For every fixed vector of
positive counts and almost every vector of levels with at least three distinct values,
exactly one location maximizes the likelihood, and it is an observation. -/
theorem ged_heldSd_ae_unique {n : ℕ} {ν σ : ℝ} (hν : 0 < ν) (hν' : ν < 1) (hσ : 0 < σ)
    (m : Fin n → ℕ) (hm : ∀ i, 0 < m i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃ i, {μ | IsMaxOn (fun t ↦ Ged.logLik ν (AE5Lomax.expanded m x) (t, σ)) univ μ} =
        {x i} := by
  filter_upwards [ae_winners hν hν' half_mem m hm] with x hx h3
  obtain ⟨a, _⟩ := distinct h3
  obtain ⟨i, hi⟩ := hx h3
  have h := (TwoPiece2GED.heldSd_maximizers hν hσ (card_pos m hm a)
    (AE5Lomax.expanded m x)).2.2 hν'
  exact ⟨i, by rw [h, residual_winners ν m hm x, hi]⟩

/-- **Skewed GED, shape held below one and skew held.** For every fixed vector of positive
counts and almost every vector of levels with at least three distinct values, the joint
maximizer set is one mode, which is an observation, with one total width. -/
theorem sged_heldShapeSkew_ae_unique {n : ℕ} {p w : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) (m : Fin n → ℕ) (hm : ∀ i, 0 < m i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃ i, ∃ s > 0, {cs ∈ LocationScale.domain |
        IsMaxOn (fixedSkewLogLik (AE5Lomax.expanded m x) p w) LocationScale.domain cs} =
          {(x i, s)} := by
  filter_upwards [ae_winners hp hp' hw m hm] with x hx h3
  obtain ⟨a, b, hab⟩ := distinct h3
  obtain ⟨i, hi⟩ := hx h3
  obtain ⟨s, hs, _, _, _, h⟩ := (J4SGED.held_shape_skew (card_pos m hm a)
    (AE5Lomax.expanded m x) hp hw).2.1 (nonconstant m hm hab)
  exact ⟨i, s, hs, by rw [h hp', loss_winners p w m hm x, hi, singleton_prod_singleton]⟩

/-- **Skewed GED, shape held below one, skew and width held.** Fixing the standard
deviation fixes the total width `s`. For every fixed vector of positive counts and almost
every vector of levels with at least three distinct values, exactly one mode maximizes
the likelihood, and it is an observation. -/
theorem sged_heldWidth_ae_unique {n : ℕ} {p w s : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) (m : Fin n → ℕ) (hm : ∀ i, 0 < m i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃ i, {c | IsMaxOn (fun d ↦ fixedSkewLogLik (AE5Lomax.expanded m x) p w (d, s))
        univ c} = {x i} := by
  filter_upwards [ae_winners hp hp' hw m hm] with x hx h3
  obtain ⟨a, _⟩ := distinct h3
  obtain ⟨i, hi⟩ := hx h3
  have h := (TwoPiece2SGED.heldWidth_maximizers (card_pos m hm a)
    (AE5Lomax.expanded m x) hp hw hs).2.2 hp'
  exact ⟨i, by rw [h, loss_winners p w m hm x, hi]⟩

/-! ### Exactly two levels -/

/-- With two levels the shape-held GED has one maximizer exactly when the counts differ. -/
theorem ged_heldShape_two_levels {ν : ℝ} (hν : 0 < ν) (hν' : ν < 1)
    (m : Fin 2 → ℕ) (hm : ∀ i, 0 < m i) {x : Fin 2 → ℝ} (hx : x 0 < x 1) :
    (∃ q, Ged.jointMaximizers ν (AE5Lomax.expanded m x) = {q}) ↔ m 0 ≠ m 1 := by
  obtain ⟨s, _, h⟩ := ((TwoPiece2GED.heldShape_maximizers hν (card_pos m hm 0)
    (AE5Lomax.expanded m x)).2 (nonconstant m hm hx.ne)).2.2 hν'
  rw [h, residual_winners ν m hm x, prod_singleton_iff, winners_two hν half_mem m hx,
    half_balance]

/-- With two levels the GED with shape and standard deviation held has one maximizer
exactly when the counts differ. -/
theorem ged_heldSd_two_levels {ν σ : ℝ} (hν : 0 < ν) (hν' : ν < 1) (hσ : 0 < σ)
    (m : Fin 2 → ℕ) (hm : ∀ i, 0 < m i) {x : Fin 2 → ℝ} (hx : x 0 < x 1) :
    (∃ c, {μ | IsMaxOn (fun t ↦ Ged.logLik ν (AE5Lomax.expanded m x) (t, σ)) univ μ} =
      {c}) ↔ m 0 ≠ m 1 := by
  have h := (TwoPiece2GED.heldSd_maximizers hν hσ (card_pos m hm 0)
    (AE5Lomax.expanded m x)).2.2 hν'
  rw [h, residual_winners ν m hm x, winners_two hν half_mem m hx, half_balance]

/-- With two levels the skewed GED with shape and skew held has one maximizer exactly
when the weighted counts differ. -/
theorem sged_heldShapeSkew_two_levels {p w : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) (m : Fin 2 → ℕ) (hm : ∀ i, 0 < m i)
    {x : Fin 2 → ℝ} (hx : x 0 < x 1) :
    (∃ q, {cs ∈ LocationScale.domain |
      IsMaxOn (fixedSkewLogLik (AE5Lomax.expanded m x) p w) LocationScale.domain cs} =
        {q}) ↔ (m 1 : ℝ) * w^p ≠ m 0 * (1 - w)^p := by
  obtain ⟨s, _, _, _, _, h⟩ := (J4SGED.held_shape_skew (card_pos m hm 0)
    (AE5Lomax.expanded m x) hp hw).2.1 (nonconstant m hm hx.ne)
  rw [h hp', loss_winners p w m hm x, prod_singleton_iff, winners_two hp hw m hx]

/-- With two levels the skewed GED with shape, skew and width held has one maximizer
exactly when the weighted counts differ. -/
theorem sged_heldWidth_two_levels {p w s : ℝ} (hp : 0 < p) (hp' : p < 1)
    (hw : w ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) (m : Fin 2 → ℕ) (hm : ∀ i, 0 < m i)
    {x : Fin 2 → ℝ} (hx : x 0 < x 1) :
    (∃ b, {c | IsMaxOn (fun d ↦ fixedSkewLogLik (AE5Lomax.expanded m x) p w (d, s))
      univ c} = {b}) ↔ (m 1 : ℝ) * w^p ≠ m 0 * (1 - w)^p := by
  have h := (TwoPiece2SGED.heldWidth_maximizers (card_pos m hm 0)
    (AE5Lomax.expanded m x) hp hw hs).2.2 hp'
  rw [h, loss_winners p w m hm x, winners_two hp hw m hx]

end

end UnivariateML.AE17GEDKnots

end
