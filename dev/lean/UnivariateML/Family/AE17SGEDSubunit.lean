module

public import UnivariateML.Family.AE4SGED
public import UnivariateML.Family.TwoPieceSGED
public import UnivariateML.Generic.AE6Counts
public import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Skewed GED with shape held below one

At a held shape in `(0, 1)` the global maximizer of the weighted two-piece
generalized-error likelihood is almost surely unique at five distinct levels,
under any closed holds on the mean, the variance and the squared skew.

A winning join can sit on an observation, where the log likelihood is not
Lipschitz in that observation. The proof never moves such an observation.
`ae_winners_line_deriv_eq` shows, for almost every sample, that two global
maximizers have equal derivatives along each coordinate in which both are
differentiable. It uses only joint continuity and a sigma-compact parameter
space: if one winner's slope exceeds another's, the value function has a
convex kink at the sample, and kinks of a given size are isolated on every line.

## Deviations

`AE4SGED.momentDomain` contains the constraint `1 < p.1`, so it is empty at a
subunit shape. The domain used here is `domain`, the same set with `0 < p.1`.
`superunit_domain` records the relation. The written proof uses charts whose
join follows the observation. They are not needed here.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology Pointwise

namespace UnivariateML.AE17SGEDSubunit

noncomputable section

private theorem pinched_null {P E : Type*} [TopologicalSpace P] [SigmaCompactSpace P]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] (μ : Measure E) [μ.IsAddHaarMeasure]
    {L : P → E → ℝ} (hL : Continuous fun z : P × E ↦ L z.1 z.2) (v : E)
    {a b d : ℝ} (hab : b < a) (hd : 0 < d) :
    μ {x | ∃ p q, (∀ r, L r x ≤ L p x) ∧ (∀ r, L r x ≤ L q x) ∧
      ∀ h ∈ Icc 0 d, L p x + a * h ≤ L p (x + h • v) ∧
        L q x - b * h ≤ L q (x - h • v)} = 0 := by
  have : ProperSpace E := FiniteDimensional.proper ℝ E
  set B := {x | ∃ p q, (∀ r, L r x ≤ L p x) ∧ (∀ r, L r x ≤ L q x) ∧
      ∀ h ∈ Icc 0 d, L p x + a * h ≤ L p (x + h • v) ∧
        L q x - b * h ≤ L q (x - h • v)} with hB
  let C : Set ((P × P) × E) := {z | (∀ r, L r z.2 ≤ L z.1.1 z.2) ∧ (∀ r, L r z.2 ≤ L z.1.2 z.2) ∧
      ∀ h ∈ Icc 0 d, L z.1.1 z.2 + a * h ≤ L z.1.1 (z.2 + h • v) ∧
        L z.1.2 z.2 - b * h ≤ L z.1.2 (z.2 - h • v)}
  have hC : IsClosed C := by
    have c₀ (r : P) : Continuous fun z : (P × P) × E ↦ L r z.2 :=
      hL.comp (f := fun z : (P × P) × E ↦ (r, z.2)) (by fun_prop)
    have c₁ (h : ℝ) : Continuous fun z : (P × P) × E ↦ L z.1.1 (z.2 + h • v) :=
      hL.comp (f := fun z : (P × P) × E ↦ (z.1.1, z.2 + h • v)) (by fun_prop)
    have c₂ (h : ℝ) : Continuous fun z : (P × P) × E ↦ L z.1.2 (z.2 - h • v) :=
      hL.comp (f := fun z : (P × P) × E ↦ (z.1.2, z.2 - h • v)) (by fun_prop)
    have c₃ : Continuous fun z : (P × P) × E ↦ L z.1.1 z.2 := by simpa using c₁ 0
    have c₄ : Continuous fun z : (P × P) × E ↦ L z.1.2 z.2 := by simpa using c₂ 0
    simp only [C, ofPred_and, ofPred_forall]
    refine (isClosed_iInter fun r ↦ isClosed_le (c₀ r) c₃).inter
      ((isClosed_iInter fun r ↦ isClosed_le (c₀ r) c₄).inter
        (isClosed_iInter fun h ↦ isClosed_iInter fun _ ↦
          (isClosed_le (c₃.add continuous_const) (c₁ h)).inter
            (isClosed_le (c₄.sub continuous_const) (c₂ h))))
  have hm : MeasurableSet B := by
    have himage : B = Prod.snd '' C := by
      ext x
      constructor
      · rintro ⟨p, q, h⟩
        exact ⟨((p, q), x), h, rfl⟩
      · rintro ⟨⟨⟨p, q⟩, y⟩, h, rfl⟩
        exact ⟨p, q, h⟩
    have hcover : Prod.snd '' C = ⋃ k, Prod.snd '' (compactCovering ((P × P) × E) k ∩ C) := by
      rw [← image_iUnion, ← iUnion_inter, iUnion_compactCovering, univ_inter]
    rw [himage, hcover]
    exact MeasurableSet.iUnion fun k ↦
      (((isCompact_compactCovering _ k).inter_right hC).image continuous_snd).measurableSet
  -- Two points of the pinched set on one line are at least `d` apart.
  have hgap (x : E) (h : ℝ) (hh : 0 < h) (hhd : h ≤ d) (hx : x ∈ B)
      (hy : x + h • v ∈ B) : False := by
    obtain ⟨p, _, hp, _, h₁⟩ := hx
    obtain ⟨_, q, _, hq, h₂⟩ := hy
    have e₁ := (h₁ h ⟨hh.le, hhd⟩).1
    have e₂ := (h₂ h ⟨hh.le, hhd⟩).2
    rw [add_sub_cancel_right] at e₂
    have := hq p
    have := hp q
    nlinarith [mul_pos (sub_pos.mpr hab) hh]
  let u (k : ℕ) : ℝ := d / (k + 1)
  have hu (k : ℕ) : 0 < u k ∧ u k ≤ d :=
    ⟨by positivity, div_le_self hd.le (by linarith [(Nat.cast_nonneg k : (0 : ℝ) ≤ k)])⟩
  have hanti {k l : ℕ} (hkl : k < l) : u l < u k := by
    have : (k : ℝ) < l := by exact_mod_cast hkl
    exact div_lt_div_of_pos_left hd (by positivity) (by linarith)
  apply Measure.addHaar_eq_zero_of_disjoint_translates μ (fun k ↦ u k • v) _ _ hm
  · refine (isBounded_iff_forall_norm_le.mpr ⟨d * ‖v‖, ?_⟩)
    rintro _ ⟨k, rfl⟩
    rw [norm_smul, norm_of_nonneg (hu k).1.le]
    exact mul_le_mul_of_nonneg_right (hu k).2 (norm_nonneg _)
  · have key {k l : ℕ} (hkl : k < l) : Disjoint ({u k • v} + B) ({u l • v} + B) := by
      rw [disjoint_left]
      rintro y hy hz
      simp only [singleton_add, image_add_left, mem_preimage] at hy hz
      refine hgap _ (u k - u l) (sub_pos.mpr (hanti hkl)) (by linarith [(hu k).2, (hu l).1]) hy ?_
      convert hz using 1
      module
    intro k l hkl
    rcases hkl.lt_or_gt with h | h
    · exact key h
    · exact (key h).symm

/-- For almost every sample, all global maximizers of a jointly continuous
objective have equal derivatives along a fixed direction, whenever those
derivatives exist. No compactness of the maximizing set and no
differentiability of the objective elsewhere is needed. -/
theorem ae_winners_line_deriv_eq {P E : Type*} [TopologicalSpace P] [SigmaCompactSpace P]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] (μ : Measure E) [μ.IsAddHaarMeasure]
    {L : P → E → ℝ} (hL : Continuous fun z : P × E ↦ L z.1 z.2) (v : E) :
    ∀ᵐ x ∂μ, ∀ p q, (∀ r, L r x ≤ L p x) → (∀ r, L r x ≤ L q x) →
      ∀ s t : ℝ, HasDerivAt (fun h : ℝ ↦ L p (x + h • v)) s 0 →
        HasDerivAt (fun h : ℝ ↦ L q (x + h • v)) t 0 → s = t := by
  have hall : ∀ᵐ x ∂μ, ∀ a b : ℚ, (b : ℝ) < a → ∀ N : ℕ,
      ¬ ∃ p q, (∀ r, L r x ≤ L p x) ∧ (∀ r, L r x ≤ L q x) ∧
        ∀ h ∈ Icc 0 (1 / ((N : ℝ) + 1)), L p x + a * h ≤ L p (x + h • v) ∧
          L q x - b * h ≤ L q (x - h • v) := by
    refine ae_all_iff.mpr fun a ↦ ae_all_iff.mpr fun b ↦ ?_
    by_cases hab : (b : ℝ) < a
    · filter_upwards [ae_all_iff.mpr fun N : ℕ ↦ measure_eq_zero_iff_ae_notMem.mp
        (pinched_null μ hL v hab (d := 1 / ((N : ℝ) + 1)) (by positivity))] with x hx _ N
      exact hx N
    · exact ae_of_all _ fun x h ↦ absurd h hab
  filter_upwards [hall] with x hx
  have key (p q : P) (hp : ∀ r, L r x ≤ L p x) (hq : ∀ r, L r x ≤ L q x) (s t : ℝ)
      (hs : HasDerivAt (fun h : ℝ ↦ L p (x + h • v)) s 0)
      (ht : HasDerivAt (fun h : ℝ ↦ L q (x + h • v)) t 0) : s ≤ t := by
    by_contra! hts
    obtain ⟨b, hb, hbs⟩ := exists_rat_btwn hts
    obtain ⟨a, hba, ha⟩ := exists_rat_btwn hbs
    have e₁ := hs.isLittleO.def (sub_pos.mpr ha)
    have e₂ := ht.isLittleO.def (sub_pos.mpr hb)
    obtain ⟨d, hd, hball⟩ := Metric.eventually_nhds_iff.mp (e₁.and e₂)
    obtain ⟨N, hN⟩ := exists_nat_one_div_lt hd
    refine hx a b hba N ⟨p, q, hp, hq, fun h hh ↦ ⟨?_, ?_⟩⟩
    · have := (hball (y := h) (by
        rw [dist_zero_right, norm_of_nonneg hh.1]; exact hh.2.trans_lt hN)).1
      simp only [zero_smul, add_zero, sub_zero, smul_eq_mul, norm_of_nonneg hh.1,
        Real.norm_eq_abs] at this
      have := (abs_le.mp this).1
      nlinarith
    · have := (hball (y := -h) (by
        rw [dist_zero_right, norm_neg, norm_of_nonneg hh.1]; exact hh.2.trans_lt hN)).2
      simp only [zero_smul, add_zero, sub_zero, smul_eq_mul, norm_neg, norm_of_nonneg hh.1,
        Real.norm_eq_abs, neg_smul, ← sub_eq_add_neg] at this
      have := (abs_le.mp this).1
      nlinarith
  intro p q hp hq s t hs ht
  exact le_antisymm (key p q hp hq s t hs ht) (key q p hq hp t s ht hs)

open UnivariateML.AE4SGED (Parameter logLik)

/-- Score magnitude at distance `r` from the join on a side of width `a`. -/
private def mag (s a r : ℝ) : ℝ := s * r ^ (s - 1) / a ^ s

private def score (p : Parameter) (t : ℝ) : ℝ :=
  if t < p.2.1 then mag p.1 p.2.2.1 (p.2.1 - t) else -mag p.1 p.2.2.2 (t - p.2.1)

private theorem mag_pos {s a r : ℝ} (hs : 0 < s) (ha : 0 < a) (hr : 0 < r) : 0 < mag s a r := by
  unfold mag
  positivity

private theorem width_of_mag {s a b r : ℝ} (hs : 0 < s) (ha : 0 < a) (hb : 0 < b) (hr : 0 < r)
    (h : mag s a r = mag s b r) : a = b := by
  unfold mag at h
  have hr' : 0 < s * r ^ (s - 1) := by positivity
  rw [div_eq_div_iff (by positivity) (by positivity)] at h
  exact ((rpow_left_inj hb.le ha.le hs.ne').mp (mul_left_cancel₀ hr'.ne' h)).symm

/-- Along a common exterior, two joins at distance `d` match at most once. -/
private theorem exterior_once {s a b d r r' : ℝ} (hs : 0 < s) (hs' : s ≠ 1)
    (ha : 0 < a) (hb : 0 < b) (hd : 0 < d) (hr : 0 < r) (hr' : 0 < r')
    (h : mag s a r = mag s b (r + d)) (h' : mag s a r' = mag s b (r' + d)) : r = r' := by
  have ratio {y : ℝ} (hy : 0 < y) (e : mag s a y = mag s b (y + d)) :
      (y / (y + d)) ^ (s - 1) = a ^ s / b ^ s := by
    unfold mag at e
    have hyd : 0 < y + d := by positivity
    have h₁ := rpow_pos_of_pos hyd (s - 1)
    have h₂ := rpow_pos_of_pos ha s
    have h₃ := rpow_pos_of_pos hb s
    rw [div_rpow hy.le hyd.le, div_eq_div_iff h₁.ne' h₃.ne']
    rw [div_eq_div_iff h₂.ne' h₃.ne'] at e
    apply mul_left_cancel₀ hs.ne'
    linear_combination e
  have e := (ratio hr h).trans (ratio hr' h').symm
  have e' := (rpow_left_inj (by positivity) (by positivity) (sub_ne_zero.mpr hs')).mp e
  rw [div_eq_div_iff (by positivity) (by positivity)] at e'
  apply mul_right_cancel₀ hd.ne'
  linear_combination e'

private def Valid (s : ℝ) (p : Parameter) : Prop := p.1 = s ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2

private theorem no_three {s : ℝ} (hs : 0 < s) (hs' : s ≠ 1) {p q : Parameter}
    (hp : Valid s p) (hq : Valid s q) (hj : p.2.1 < q.2.1) {f : Fin 3 → ℝ} (hf : StrictMono f)
    (hfp : ∀ i, f i ≠ p.2.1) (hfq : ∀ i, f i ≠ q.2.1)
    (he : ∀ i, score p (f i) = score q (f i)) : False := by
  obtain ⟨hp₁, hpa, hpb⟩ := hp
  obtain ⟨hq₁, hqa, hqb⟩ := hq
  have hd := sub_pos.mpr hj
  have left (i j : Fin 3) (hi : f i < p.2.1) (hj' : f j < p.2.1) : f i = f j := by
    have key (k : Fin 3) (hk : f k < p.2.1) : mag s p.2.2.1 (p.2.1 - f k) =
        mag s q.2.2.1 (p.2.1 - f k + (q.2.1 - p.2.1)) := by
      have h := he k
      rw [score, score, ite_eq_left hk, ite_eq_left (hk.trans hj), hp₁, hq₁] at h
      rw [h]
      congr 1
      ring
    linarith [exterior_once hs hs' hpa hqa hd (sub_pos.mpr hi) (sub_pos.mpr hj')
      (key i hi) (key j hj')]
  have right (i j : Fin 3) (hi : q.2.1 < f i) (hj' : q.2.1 < f j) : f i = f j := by
    have key (k : Fin 3) (hk : q.2.1 < f k) : mag s q.2.2.2 (f k - q.2.1) =
        mag s p.2.2.2 (f k - q.2.1 + (q.2.1 - p.2.1)) := by
      have h := he k
      rw [score, score, ite_eq_right (hj.trans hk).not_gt, ite_eq_right hk.not_gt, hp₁, hq₁] at h
      rw [← neg_inj.mp h]
      congr 1
      ring
    linarith [exterior_once hs hs' hqb hpb hd (sub_pos.mpr hi) (sub_pos.mpr hj')
      (key i hi) (key j hj')]
  have h₁ : f 0 < f 1 := hf (by decide)
  have h₂ : f 1 < f 2 := hf (by decide)
  rcases (hfp 1).lt_or_gt with h | h
  · exact h₁.ne (left 0 1 (h₁.trans h) h)
  rcases (hfq 1).lt_or_gt with h' | h'
  · have e := he 1
    rw [score, score, ite_eq_right h.not_gt, ite_eq_left h', hp₁, hq₁] at e
    linarith [mag_pos hs hpb (sub_pos.mpr h), mag_pos hs hqa (sub_pos.mpr h')]
  · exact h₂.ne (right 1 2 h' (h'.trans h₂))

private theorem separates {n : ℕ} {s : ℝ} (hs : 0 < s) (hs' : s ≠ 1) {p q : Parameter}
    (hp : Valid s p) (hq : Valid s q) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 5 ≤ n)
    {x : Fin n → ℝ} (hx : Function.Injective x)
    (he : ∀ i, x i ≠ p.2.1 → x i ≠ q.2.1 → score p (x i) = score q (x i))
    (hv : logLik w p x = logLik w q x) : p = q := by
  classical
  let S := ((Finset.univ.image x).erase p.2.1).erase q.2.1
  have hS : 3 ≤ S.card := by
    have h₀ : (Finset.univ.image x).card = n := by
      simpa using Finset.card_image_of_injective Finset.univ hx
    have h₁ := Finset.pred_card_le_card_erase (s := Finset.univ.image x) (a := p.2.1)
    have h₂ := Finset.pred_card_le_card_erase (s := (Finset.univ.image x).erase p.2.1) (a := q.2.1)
    have h₃ : S.card = (((Finset.univ.image x).erase p.2.1).erase q.2.1).card := rfl
    omega
  let f := S.orderEmbOfCardLe hS
  have hmem (i : Fin 3) : f i ≠ q.2.1 ∧ f i ≠ p.2.1 ∧ ∃ j, x j = f i := by
    simpa [S] using Finset.orderEmbOfCardLe_mem S hS i
  have hfe (i : Fin 3) : score p (f i) = score q (f i) := by
    obtain ⟨h₁, h₂, j, hj⟩ := hmem i
    rw [← hj] at h₁ h₂ ⊢
    exact he j h₂ h₁
  have hj : p.2.1 = q.2.1 := by
    rcases lt_trichotomy p.2.1 q.2.1 with h | h | h
    · exact (no_three hs hs' hp hq h f.strictMono (fun i ↦ (hmem i).2.1)
        (fun i ↦ (hmem i).1) hfe).elim
    · exact h
    · exact (no_three hs hs' hq hp h f.strictMono (fun i ↦ (hmem i).1)
        (fun i ↦ (hmem i).2.1) (fun i ↦ (hfe i).symm)).elim
  obtain ⟨hp₁, hpa, hpb⟩ := hp
  obtain ⟨hq₁, hqa, hqb⟩ := hq
  have hl (i : Fin n) (hi : x i < p.2.1) : p.2.2.1 = q.2.2.1 := by
    have h := he i hi.ne (hj ▸ hi.ne)
    rw [score, score, ite_eq_left hi, ite_eq_left (hj ▸ hi), ← hj, hp₁, hq₁] at h
    exact width_of_mag hs hpa hqa (sub_pos.mpr hi) h
  have hr (i : Fin n) (hi : p.2.1 < x i) : p.2.2.2 = q.2.2.2 := by
    have h := he i hi.ne' (hj ▸ hi.ne')
    rw [score, score, ite_eq_right hi.not_gt, ite_eq_right (hj ▸ hi.not_gt), ← hj, hp₁, hq₁] at h
    exact width_of_mag hs hpb hqb (sub_pos.mpr hi) (neg_inj.mp h)
  have left (i : Fin n) :
      max (p.2.1 - x i) 0 / p.2.2.1 = max (q.2.1 - x i) 0 / q.2.2.1 := by
    rw [← hj]
    by_cases h : x i < p.2.1
    · rw [hl i h]
    · simp [max_eq_right (sub_nonpos.mpr (le_of_not_gt h))]
  have right (i : Fin n) :
      max (x i - p.2.1) 0 / p.2.2.2 = max (x i - q.2.1) 0 / q.2.2.2 := by
    rw [← hj]
    by_cases h : p.2.1 < x i
    · rw [hr i h]
    · simp [max_eq_right (sub_nonpos.mpr (le_of_not_gt h))]
  have hwpos : 0 < ∑ i, (w i : ℝ) := by
    let _ : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
    exact Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i) Finset.univ_nonempty
  unfold logLik at hv
  simp only [hp₁, hq₁, mul_sub, Finset.sum_sub_distrib, ← Finset.sum_mul, left, right] at hv
  have hlogs := neg_inj.mp (mul_left_cancel₀ hwpos.ne'
    (sub_left_injective (sub_left_injective hv)))
  have hsum := strictMonoOn_log.injOn (add_pos hpa hpb) (add_pos hqa hqb) hlogs
  obtain ⟨-, hne, i, hi⟩ := hmem 0
  rw [← hi] at hne
  have hshape := hp₁.trans hq₁.symm
  rcases hne.lt_or_gt with h | h
  · exact Prod.ext hshape (Prod.ext hj (Prod.ext (hl i h) (by linarith [hl i h])))
  · exact Prod.ext hshape (Prod.ext hj (Prod.ext (by linarith [hr i h]) (hr i h)))

private theorem power_deriv {s a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    HasDerivAt (fun y : ℝ ↦ (max y 0 / a) ^ s) (mag s a r) r := by
  have h : HasDerivAt (fun y : ℝ ↦ y ^ s / a ^ s) (mag s a r) r :=
    (hasDerivAt_rpow_const (Or.inl hr.ne')).div_const _
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hr] with y hy
  rw [max_eq_left (le_of_lt hy), div_rpow (le_of_lt hy) ha.le]

private theorem power_flat {s a r : ℝ} (hs : 0 < s) (hr : r < 0) :
    HasDerivAt (fun y : ℝ ↦ (max y 0 / a) ^ s) 0 r := by
  apply (hasDerivAt_const r (0 : ℝ)).congr_of_eventuallyEq
  filter_upwards [Iio_mem_nhds hr] with y hy
  rw [max_eq_right (le_of_lt hy), zero_div, zero_rpow hs.ne']

/-- Away from its join a subunit log density is differentiable. -/
private theorem term_deriv {p : Parameter} (hs : 0 < p.1) (ha : 0 < p.2.2.1) (hb : 0 < p.2.2.2)
    {t : ℝ} (ht : t ≠ p.2.1) :
    HasDerivAt (fun y ↦ -log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)) -
      ((max (p.2.1-y) 0 / p.2.2.1) ^ p.1 + (max (y-p.2.1) 0 / p.2.2.2) ^ p.1))
      (score p t) t := by
  have e₁ : HasDerivAt (fun y ↦ p.2.1 - y) (-1) t := (hasDerivAt_id t).const_sub p.2.1
  have e₂ : HasDerivAt (fun y ↦ y - p.2.1) 1 t := (hasDerivAt_id t).sub_const p.2.1
  unfold score
  rcases ht.lt_or_gt with h | h
  · rw [ite_eq_left h]
    have hl := (power_deriv (s := p.1) ha (sub_pos.mpr h)).comp t e₁
    have hr := (power_flat (a := p.2.2.2) hs (sub_neg.mpr h)).comp t e₂
    exact ((hl.add hr).const_sub (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)))).congr_deriv
      (by ring)
  · rw [ite_eq_right h.not_gt]
    have hl := (power_flat (a := p.2.2.1) hs (sub_neg.mpr h)).comp t e₁
    have hr := (power_deriv (s := p.1) hb (sub_pos.mpr h)).comp t e₂
    exact ((hl.add hr).const_sub (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)))).congr_deriv
      (by ring)

private theorem coordinate_deriv {n : ℕ} (w : Fin n → ℕ) {p : Parameter} (hs : 0 < p.1)
    (ha : 0 < p.2.2.1) (hb : 0 < p.2.2.2) (x : Fin n → ℝ) (i : Fin n) (hi : x i ≠ p.2.1) :
    HasDerivAt (fun h : ℝ ↦ logLik w p (x + h • Pi.single i (1 : ℝ)))
      ((w i : ℝ) * score p (x i)) 0 := by
  classical
  have hsum : (w i : ℝ) * score p (x i) =
      ∑ j, if j = i then (w i : ℝ) * score p (x i) else 0 := by simp
  rw [hsum]
  unfold logLik
  apply HasDerivAt.fun_sum
  intro j _
  by_cases hj : j = i
  · subst j
    rw [ite_eq_left rfl]
    have hm : HasDerivAt (fun h : ℝ ↦ (x + h • (Pi.single i 1 : Fin n → ℝ)) i) 1 0 := by
      simpa using (hasDerivAt_id (0 : ℝ)).const_add (x i)
    have ht := term_deriv hs ha hb hi
    have h₀ : (x + (0 : ℝ) • (Pi.single i 1 : Fin n → ℝ)) i = x i := by simp
    rw [← h₀] at ht
    simpa [Function.comp_def] using (ht.comp (0 : ℝ) hm).const_mul (w i : ℝ)
  · rw [ite_eq_right hj]
    simpa [Pi.single_eq_of_ne hj] using hasDerivAt_const (0 : ℝ) _

private theorem continuous_logLik {n : ℕ} (w : Fin n → ℕ) (A : Set Parameter)
    (hpar : ∀ p ∈ A, 0 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) :
    Continuous fun z : A × (Fin n → ℝ) ↦ logLik w z.1.val z.2 := by
  let E := A × (Fin n → ℝ)
  let P (z : E) := z.1.val.1
  let a (z : E) := z.1.val.2.2.1
  let b (z : E) := z.1.val.2.2.2
  let U (i : Fin n) (z : E) := max (z.1.val.2.1-z.2 i) 0
  let V (i : Fin n) (z : E) := max (z.2 i-z.1.val.2.1) 0
  have hp (z : E) := (hpar _ z.1.property).1
  have ha (z : E) := (hpar _ z.1.property).2.1
  have hb (z : E) := (hpar _ z.1.property).2.2
  have hP : Continuous P := by unfold P E; fun_prop
  have hac : Continuous a := by unfold a E; fun_prop
  have hbc : Continuous b := by unfold b E; fun_prop
  have hU (i) : Continuous (U i) := by unfold U E; fun_prop
  have hV (i) : Continuous (V i) := by unfold V E; fun_prop
  unfold logLik
  apply continuous_finsetSum Finset.univ
  intro i _
  have hd := ((hac.add hbc).log (fun z ↦ (add_pos (ha z) (hb z)).ne')).neg
  let G (z : E) := 1+1/P z
  have hG : Continuous G := continuous_const.add (continuous_const.div hP (fun z ↦ (hp z).ne'))
  have hpos (z : E) : 0 < G z := add_pos one_pos (one_div_pos.mpr (hp z))
  have hγ : Continuous (fun z ↦ Gamma (G z)) := by
    rw [continuous_iff_continuousAt]
    intro z
    exact (differentiableAt_Gamma (fun m ↦ by
      have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
      linarith [hpos z])).continuousAt.comp hG.continuousAt
  have hg := hγ.log (fun z ↦ (Gamma_pos_of_pos (hpos z)).ne')
  have hl := ((hU i).div hac (fun z ↦ (ha z).ne')).rpow hP (fun z ↦ Or.inr (hp z))
  have hr := ((hV i).div hbc (fun z ↦ (hb z).ne')).rpow hP (fun z ↦ Or.inr (hp z))
  exact ((hd.sub hg).sub (hl.add hr)).const_mul (w i : ℝ)

/-- At a fixed subunit shape, five distinct levels suffice for
almost-everywhere uniqueness under any locally closed hold restrictions,
including maximizers whose join is an observation. -/
theorem held_nu_subunit_ae_unique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) (A : Set Parameter) (hA : IsLocallyClosed A) {shape : ℝ}
    (hs : 0 < shape) (hs' : shape < 1)
    (hpar : ∀ p ∈ A, p.1 = shape ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ A, ∀ q ∈ A, IsMaxOn (fun r ↦ logLik w r x) A p →
        IsMaxOn (fun r ↦ logLik w r x) A q → p = q := by
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  have hpos (p) (hp : p ∈ A) : 0 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 :=
    ⟨(hpar p hp).1.symm ▸ hs, (hpar p hp).2⟩
  filter_upwards [ae_all_iff.mpr fun i : Fin n ↦
    ae_winners_line_deriv_eq (volume : Measure (Fin n → ℝ))
      (L := fun p : A ↦ logLik w p.val) (continuous_logLik w A hpos)
      (Pi.single i (1 : ℝ))] with x hx hinj p hp q hq hmp hmq
  refine separates hs hs'.ne (hpar p hp) (hpar q hq) w hw hn hinj (fun i hip hiq ↦ ?_)
    (le_antisymm (hmq hp) (hmp hq))
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') (hx i ⟨p, hp⟩ ⟨q, hq⟩
    (fun r ↦ hmp r.property) (fun r ↦ hmq r.property) _ _
    (coordinate_deriv w (hpos p hp).1 (hpos p hp).2.1 (hpos p hp).2.2 x i hip)
    (coordinate_deriv w (hpos q hq).1 (hpos q hq).2.1 (hpos q hq).2.2 x i hiq))

/-- The SGED chart at every positive shape, with restrictions on shape,
population mean, variance and squared skew. -/
def domain (S M V K : Set ℝ) : Set Parameter :=
  {p | 0 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 ∧ p.1 ∈ S ∧
    p.2.1 + (Gamma (2/p.1)/Gamma (1/p.1))*(p.2.2.2-p.2.2.1) ∈ M ∧
    (Gamma (3/p.1)/Gamma (1/p.1))*(p.2.2.1^2-p.2.2.1*p.2.2.2+p.2.2.2^2) -
      ((Gamma (2/p.1)/Gamma (1/p.1))*(p.2.2.2-p.2.2.1))^2 ∈ V ∧
    p.2.2.2/p.2.2.1 ∈ K}

/-- `AE4SGED.momentDomain` is the superunit part of `domain`. -/
theorem superunit_domain (S M V K : Set ℝ) :
    AE4SGED.momentDomain S M V K = domain (S ∩ Ioi 1) M V K := by
  ext p
  constructor
  · rintro ⟨h, ha, hb, hS, hr⟩
    exact ⟨zero_lt_one.trans h, ha, hb, ⟨hS, h⟩, hr⟩
  · rintro ⟨-, ha, hb, ⟨hS, h⟩, hr⟩
    exact ⟨h, ha, hb, hS, hr⟩

private theorem domain_locallyClosed (S M V K : Set ℝ)
    (hS : IsClosed S) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :
    IsLocallyClosed (domain S M V K) := by
  let O : Set Parameter := Ioi 0 ×ˢ (univ ×ˢ Ioi 0 ×ˢ Ioi 0)
  have hO : IsOpen O := isOpen_Ioi.prod (isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioi))
  have hp (p : O) : 0 < p.val.1 := p.property.1
  have hleft (p : O) : 0 < p.val.2.2.1 := p.property.2.2.1
  have hpc : Continuous (fun p : O ↦ p.val.1) := by fun_prop
  have hγ (c : ℝ) (hc : 0 < c) : Continuous (fun p : O ↦ Gamma (c/p.val.1)) := by
    have hh := (continuous_const (y := c)).div hpc (fun p ↦ (hp p).ne')
    rw [continuous_iff_continuousAt]
    intro p
    exact (differentiableAt_Gamma (fun m ↦ by
      have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
      have hpos := div_pos hc (hp p)
      linarith)).continuousAt.comp hh.continuousAt
  let A (p : O) := Gamma (2/p.val.1)/Gamma (1/p.val.1)
  let B (p : O) := Gamma (3/p.val.1)/Gamma (1/p.val.1)
  have hden (p : O) : Gamma (1/p.val.1) ≠ 0 :=
    (Gamma_pos_of_pos (one_div_pos.mpr (hp p))).ne'
  have hA : Continuous A := (hγ 2 (by norm_num)).div (hγ 1 one_pos) hden
  have hB : Continuous B := (hγ 3 (by norm_num)).div (hγ 1 one_pos) hden
  let m (p : O) := p.val.2.1 + A p*(p.val.2.2.2-p.val.2.2.1)
  let v (p : O) := B p*(p.val.2.2.1^2-p.val.2.2.1*p.val.2.2.2+p.val.2.2.2^2) -
    (A p*(p.val.2.2.2-p.val.2.2.1))^2
  let k (p : O) := p.val.2.2.2/p.val.2.2.1
  have hm : Continuous m := by unfold m; fun_prop
  have hv : Continuous v := by unfold v; fun_prop
  have hk : Continuous k := Continuous.div (by fun_prop) (by fun_prop) (fun p ↦ (hleft p).ne')
  let C : Set O := {p | p.val.1 ∈ S ∧ m p ∈ M ∧ v p ∈ V ∧ k p ∈ K}
  have hC : IsClosed C :=
    (hS.preimage hpc).inter ((hM.preimage hm).inter ((hV.preimage hv).inter (hK.preimage hk)))
  obtain ⟨F,hF,hEq⟩ := isClosed_induced_iff.mp hC
  have he : domain S M V K = O ∩ F := by
    ext p
    constructor
    · intro h
      have ho : p ∈ O := ⟨h.1,mem_univ _,h.2.1,h.2.2.1⟩
      have hc : (⟨p,ho⟩ : O) ∈ C := h.2.2.2
      rw [← hEq] at hc
      exact ⟨ho,hc⟩
    · rintro ⟨ho,hf⟩
      have hc : (⟨p,ho⟩ : O) ∈ Subtype.val ⁻¹' F := hf
      rw [hEq] at hc
      exact ⟨ho.1,ho.2.2.1,ho.2.2.2,hc⟩
  exact he ▸ hO.isLocallyClosed.inter hF.isLocallyClosed

/-- Five-level a.e. uniqueness at a held shape in `(0, 1)` with optional held
moments or held skew. Use a singleton for a hold and `univ` for a free
coefficient. -/
theorem held_nu_subunit_ae_unique_with_holds {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {shape : ℝ} (hs : 0 < shape) (hs' : shape < 1)
    (M V K : Set ℝ) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ domain {shape} M V K, ∀ q ∈ domain {shape} M V K,
        IsMaxOn (fun r ↦ logLik w r x) (domain {shape} M V K) p →
        IsMaxOn (fun r ↦ logLik w r x) (domain {shape} M V K) q → p = q :=
  held_nu_subunit_ae_unique w hw hn _
    (domain_locallyClosed _ _ _ _ isClosed_singleton hM hV hK) hs hs'
    (fun _ h ↦ ⟨h.2.2.2.1,h.2.1,h.2.2.1⟩)

/-- With shape held in `(0, 1)` and closed holds, almost every sample with
five distinct levels has a maximizer exactly when it has a unique one. -/
theorem held_nu_subunit_ae_existsUnique_iff {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {shape : ℝ} (hs : 0 < shape) (hs' : shape < 1)
    (M V K : Set ℝ) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ((∃! p, p ∈ domain {shape} M V K ∧
          IsMaxOn (fun r ↦ logLik w r x) (domain {shape} M V K) p) ↔
        ∃ p ∈ domain {shape} M V K,
          IsMaxOn (fun r ↦ logLik w r x) (domain {shape} M V K) p) := by
  filter_upwards [held_nu_subunit_ae_unique_with_holds w hw hn hs hs' M V K hM hV hK]
    with x hx hinj
  exact AE6Counts.existsUnique_iff_exists fun p q hp hq ↦ hx hinj p hp.1 q hq.1 hp.2 hq.2

/-- The five regimes with shape held in `(0, 1)`: nothing else, sd, mean,
mean and sd, and mean and skew. In each, five distinct levels suffice for
almost-everywhere uniqueness on the whole held domain. -/
theorem held_nu_subunit_five_regimes {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {shape : ℝ} (hs : 0 < shape) (hs' : shape < 1) (mean sd xi : ℝ) :
    ∀ D ∈ ({domain {shape} univ univ univ, domain {shape} univ {sd ^ 2} univ,
        domain {shape} {mean} univ univ, domain {shape} {mean} {sd ^ 2} univ,
        domain {shape} {mean} univ {xi ^ 2}} : Set (Set Parameter)),
      ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
        ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (fun r ↦ logLik w r x) D p →
          IsMaxOn (fun r ↦ logLik w r x) D q → p = q := by
  have h (M V K : Set ℝ) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :=
    held_nu_subunit_ae_unique_with_holds w hw hn hs hs' M V K hM hV hK
  rintro D (rfl | rfl | rfl | rfl | rfl)
  · exact h _ _ _ isClosed_univ isClosed_univ isClosed_univ
  · exact h _ _ _ isClosed_univ isClosed_singleton isClosed_univ
  · exact h _ _ _ isClosed_singleton isClosed_univ isClosed_univ
  · exact h _ _ _ isClosed_singleton isClosed_singleton isClosed_univ
  · exact h _ _ _ isClosed_singleton isClosed_univ isClosed_singleton

/-- The join and widths of a held-mean, held-skew fit with inverse total
width `u` and left width fraction `v`. -/
private def meanSkewParam (mean s v u : ℝ) : Parameter :=
  (s, mean - TwoPieceSGED.halfMoment s * (1 - 2 * v) / u, v / u, (1 - v) / u)

private theorem heldMeanSkew_eq {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) {mean s v u : ℝ}
    (hs : 0 < s) (hv : v ∈ Ioo (0 : ℝ) 1) (hu : 0 < u) :
    TwoPieceSGED.heldMeanSkew (AE5Lomax.expanded w x) mean s v u =
      logLik w (meanSkewParam mean s v u) x := by
  have hv' : 0 < 1 - v := sub_pos.mpr hv.2
  unfold TwoPieceSGED.heldMeanSkew logLik meanSkewParam
  rw [AE6Counts.sum_expanded w x fun y ↦ TwoPieceSGED.powerPenalty s v
    ((y - mean) * u + TwoPieceSGED.halfMoment s * (1 - 2 * v))]
  have hcard : (Fintype.card (Σ i, Fin (w i)) : ℝ) = ∑ i, (w i : ℝ) := by simp
  rw [hcard, Finset.sum_mul, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hsum : v / u + (1 - v) / u = 1 / u := by ring
  rw [← mul_sub]
  simp only [hsum, one_div, log_inv, neg_neg]
  congr 2
  set c := mean - TwoPieceSGED.halfMoment s * (1 - 2 * v) / u with hc
  have hr : (x i - mean) * u + TwoPieceSGED.halfMoment s * (1 - 2 * v) = (x i - c) * u := by
    rw [hc]
    field_simp
    ring
  rw [hr, TwoPieceSGED.powerPenalty]
  rcases lt_or_ge (x i) c with h | h
  · have hneg : (x i - c) * u < 0 := mul_neg_of_neg_of_pos (sub_neg.mpr h) hu
    rw [ite_eq_left hneg, abs_of_neg hneg, max_eq_left (sub_nonneg.mpr h.le),
      max_eq_right (sub_nonpos.mpr h.le), zero_div, zero_rpow hs.ne', add_zero]
    congr 1
    field_simp
    ring
  · have hpos : 0 ≤ (x i - c) * u := mul_nonneg (sub_nonneg.mpr h) hu.le
    rw [ite_eq_right hpos.not_gt, abs_of_nonneg hpos, max_eq_right (sub_nonpos.mpr h),
      max_eq_left (sub_nonneg.mpr h), zero_div, zero_rpow hs.ne', zero_add]
    congr 1
    field_simp

/-- Shape, mean and skew held, in the inverse total width of
`TwoPieceSGED.heldMeanSkew` and `SG3MeanShapeSkew.unique_when_attained_and_subunit_tie`.
The subunit ties shown there are null at five distinct levels. -/
theorem heldMeanSkew_subunit_ae_unique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {shape : ℝ} (hs : 0 < shape) (hs' : shape < 1) (mean : ℝ) {v : ℝ}
    (hv : v ∈ Ioo (0 : ℝ) 1) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ a ∈ Ioi (0 : ℝ), ∀ b ∈ Ioi (0 : ℝ),
        IsMaxOn (TwoPieceSGED.heldMeanSkew (AE5Lomax.expanded w x) mean shape v) (Ioi 0) a →
        IsMaxOn (TwoPieceSGED.heldMeanSkew (AE5Lomax.expanded w x) mean shape v) (Ioi 0) b →
        a = b := by
  have hv' : 0 < 1 - v := sub_pos.mpr hv.2
  let D := domain {shape} {mean} univ {(1 - v) / v}
  have hmem {u : ℝ} (hu : 0 < u) : meanSkewParam mean shape v u ∈ D := by
    refine ⟨hs, div_pos hv.1 hu, div_pos hv' hu, rfl, ?_, mem_univ _, ?_⟩
    · simp only [meanSkewParam, TwoPieceSGED.halfMoment, mem_singleton_iff]
      ring
    · simp only [meanSkewParam, mem_singleton_iff]
      field_simp
  have hsurj {p : Parameter} (hp : p ∈ D) : ∃ u > 0, meanSkewParam mean shape v u = p := by
    obtain ⟨s, c, a, b⟩ := p
    obtain ⟨-, ha, hb, h₁, h₂, -, h₃⟩ := hp
    simp only [mem_singleton_iff] at ha hb h₁ h₂ h₃
    subst h₁
    have hv₀ := hv.1.ne'
    rw [div_eq_div_iff ha.ne' hv₀] at h₃
    have hS : 0 < a + b := add_pos ha hb
    have ea : v * (a + b) = a := by linear_combination h₃
    have eb : (1 - v) * (a + b) = b := by linear_combination -h₃
    refine ⟨1 / (a + b), one_div_pos.mpr hS, ?_⟩
    simp only [meanSkewParam, TwoPieceSGED.halfMoment, div_div_eq_mul_div, div_one, ea, eb]
    refine Prod.ext rfl (Prod.ext ?_ rfl)
    simp only
    linear_combination -h₂ - (Gamma (2 / s) / Gamma (1 / s)) * (eb - ea)
  filter_upwards [held_nu_subunit_ae_unique_with_holds w hw hn hs hs' {mean} univ {(1 - v) / v}
    isClosed_singleton isClosed_univ isClosed_singleton] with x hx hinj a ha b hb hma hmb
  have hmax {u : ℝ} (hu : 0 < u)
      (hm : IsMaxOn (TwoPieceSGED.heldMeanSkew (AE5Lomax.expanded w x) mean shape v) (Ioi 0) u) :
      IsMaxOn (fun r ↦ logLik w r x) D (meanSkewParam mean shape v u) := by
    intro p hp
    obtain ⟨t, ht, rfl⟩ := hsurj hp
    change logLik w _ x ≤ logLik w _ x
    rw [← heldMeanSkew_eq w x hs hv ht, ← heldMeanSkew_eq w x hs hv hu]
    exact hm ht
  have h := congrArg (fun p : Parameter ↦ p.2.2.1)
    (hx hinj _ (hmem ha) _ (hmem hb) (hmax ha hma) (hmax hb hmb))
  simp only [meanSkewParam] at h
  rw [div_eq_div_iff (ne_of_gt ha) (ne_of_gt hb)] at h
  exact (mul_left_cancel₀ hv.1.ne' h).symm

end

end UnivariateML.AE17SGEDSubunit

end
