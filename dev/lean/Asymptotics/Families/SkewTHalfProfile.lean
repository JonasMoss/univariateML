module

public import Asymptotics.Families.SkewTHalfBulk
public import Asymptotics.Families.SkewTHalfPenalty
public import Asymptotics.Families.HalfSkewStudentConfine
public import Asymptotics.Families.LeftEMGEdgeWindow

set_option linter.style.header false

/-! # Physical skew-Student fits and the smoothing chart

At fixed scale and inverse degrees of freedom, displacing the join
changes the log likelihood by the bulk gain less the selection penalty.
The first observation gives the optimal hard fit for those nuisance
parameters. Every positive inward slant is covered by this comparison.

## Deviations

The result assumes a global fit with positive likelihood and positive
inward slant. The shift comparison keeps the fitted nuisance parameters
fixed. It does not optimize those parameters separately.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfProfile
open HalfSkewStudentConfine
open HalfStudentFiniteTruth (H H_pos)
open TwoPieceStudentRegular (V)
open LeftEMGEdgeWindow (Point smooth)
open Twopiece4GedProfilePath (first first_le first_witness)
open SkewTHalfBulk (gain log_deriv)
open SkewTHalfPenalty (term loss)
open SkewStudentCDF (cdfInv cdfInv_pos)

variable {c : ℝ} {n : ℕ} {y : Fin n → ℝ} {q : V}

noncomputable def width (q : V) := q 1*(1-q 2)/(q 2*sqrt (1+q 3))

noncomputable def point (c m : ℝ) (n : ℕ) (q : V) : Point :=
  (n*c*(q 0-m), n*c*width q)

noncomputable def trial (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (r k : ℝ) (p : Point) :=
  if 0 < p.2 then gain y r k (first hn y) (first hn y + p.1/(n*c)) -
    ∑ i, term c n r k p.1 p.2 (n*c*(y i - first hn y)) else 0

theorem width_pos (hq : q ∈ D) (hs : q 2 ∈ Ioo (0 : ℝ) 1) : 0 < width q :=
  div_pos (mul_pos hq.1 (sub_pos.mpr hs.2)) (mul_pos hs.1
    (sqrt_pos.mpr (add_pos_of_pos_of_nonneg one_pos hq.2.2.1)))

private theorem sel (hq : q ∈ D) (hs : q 2 ∈ Ioo (0 : ℝ) 1) (x : ℝ) :
    selection (q 2) (q 3) ((x-q 0)/q 1) =
      cdfInv (q 3) (((x-q 0)/width q) / sqrt (1+q 3*((x-q 0)/q 1)^2)) := by
  rw [selection, ite_eq_right hs.2.ne, ite_eq_right (show q 2 ≠ -1 by linarith [hs.1])]
  congr 1
  have ht := hq.2.2.1
  rw [HalfNormalSelectionConfine.alpha, abs_of_pos hs.1, sqrt_div (by positivity), width]
  have hr := hq.1
  have hs' := sub_pos.mpr hs.2
  have hq' := hs.1
  field_simp

private theorem smooth_log (hc : 0 < c) (hn : 0 < n) (y : Fin n → ℝ)
    (hq : q ∈ D) (hs : q 2 ∈ Ioo (0 : ℝ) 1) :
    0 < ∏ i, density (y i) q ∧
      trial c hn y (q 1) (q 3) (point c (first hn y) n q) =
        log (∏ i, density (y i) q) - ∑ i, log (H (q 1) (q 3) (y i-first hn y)) := by
  have hC := mul_pos (Nat.cast_pos.mpr hn : (0 : ℝ) < n) hc
  have hw := width_pos hq hs
  have hsel (x : ℝ) : 0 < selection (q 2) (q 3) ((x-q 0)/q 1) := by
    rw [sel hq hs]
    exact cdfInv_pos hq.2.2.1 _
  have hd (x : ℝ) : 0 < density x q := mul_pos (H_pos hq.1 (q 3) (x-q 0)) (hsel x)
  refine ⟨Finset.prod_pos fun i _ ↦ hd _, ?_⟩
  have hl : first hn y + n*c*(q 0-first hn y)/(n*c) = q 0 := by
    rw [mul_div_cancel_left₀ _ hC.ne']
    ring
  simp only [trial, point, ite_eq_left (mul_pos hC hw), hl, gain]
  rw [log_prod (fun i _ ↦ (hd _).ne'), ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  have hz : n*c*(y i-first hn y)-n*c*(q 0-first hn y) = n*c*(y i-q 0) := by ring
  have he : density (y i) q =
      H (q 1) (q 3) (y i-q 0)*selection (q 2) (q 3) ((y i-q 0)/q 1) := rfl
  rw [he, log_mul (H_pos hq.1 _ _).ne' (hsel _).ne', sel hq hs, term, hz,
    mul_div_mul_left _ _ hC.ne', mul_div_mul_left _ _ hC.ne', loss]
  ring

/-- Every admissible nuisance pair gives a positive hard fit at the sample minimum. -/
theorem hard_realize (hn : 0 < n) (y : Fin n → ℝ) {r k : ℝ}
    (hr : 0 < r) (hk : k ∈ Icc (0 : ℝ) 1) :
    ∃ v ∈ D, v 2 = 1 ∧ 0 < ∏ i, density (y i) v ∧
      log (∏ i, density (y i) v) = ∑ i, log (H r k (y i-first hn y)) := by
  let v : V := WithLp.toLp 2 ![first hn y,r,1,k]
  have hv : v ∈ D := ⟨hr, by norm_num [v], hk⟩
  have he (i : Fin n) : density (y i) v = H r k (y i-first hn y) := by
    simp [density,v,selection,div_nonneg (sub_nonneg.mpr (first_le hn y i)) hr.le,
      HalfStudentFiniteTruth.H]
  refine ⟨v, hv, rfl, ?_⟩
  simp only [he]
  exact ⟨Finset.prod_pos fun i _ ↦ H_pos hr _ _, log_prod fun i _ ↦ (H_pos hr _ _).ne'⟩

private theorem hard_strict {r k a m x : ℝ} (hr : 0 < r) (hk : k ∈ Icc (0 : ℝ) 1)
    (ha : a < m) (hx : m ≤ x) : log (H r k (x-a)) < log (H r k (x-m)) := by
  let F (v : ℝ) := log (H r k (x-v))
  let G (v : ℝ) := HalfStudentFiniteHeldDrift.locScore r k (x-v)
  have hd (v : ℝ) : HasDerivAt F (G v) v := log_deriv hr hk x v
  have hc : Continuous F := continuous_iff_continuousAt.mpr fun v ↦ (hd v).continuousAt
  obtain ⟨z,hz,he⟩ := exists_hasDerivAt_eq_slope F G ha hc.continuousOn fun v _ ↦ hd v
  have hG : 0 < G z := by
    have hx' := sub_pos.mpr (hz.2.trans_le hx)
    have ht := hk.1
    unfold G HalfStudentFiniteHeldDrift.locScore
    positivity
  exact sub_pos.mp (((eq_div_iff (sub_ne_zero.mpr ha.ne')).mp he).symm ▸
    mul_pos hG (sub_pos.mpr ha))

/-- A maximizer on the positive hard face has its join at the sample minimum. -/
theorem hard_location (hn : 0 < n) (hq : q ∈ D) (hs : q 2 = 1)
    (hp : 0 < ∏ i, density (y i) q)
    (hmax : ∀ v ∈ D, v 2 = 1 → (∏ i, density (y i) v) ≤ ∏ i, density (y i) q) :
    q 0 = first hn y ∧ log (∏ i, density (y i) q) =
      ∑ i, log (H (q 1) (q 3) (y i-first hn y)) := by
  have hl : q 0 ≤ first hn y := by
    obtain ⟨i, hi⟩ := first_witness hn y
    rw [hi]
    by_contra! h
    have hz : density (y i) q = 0 := by
      simp [density,hs,selection,not_le.mpr (div_neg_of_neg_of_pos (sub_neg.mpr h) hq.1)]
    exact hp.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  have he (i : Fin n) : density (y i) q = H (q 1) (q 3) (y i-q 0) := by
    simp [density, hs, selection, div_nonneg (sub_nonneg.mpr (hl.trans (first_le hn y i))) hq.1.le,
      HalfStudentFiniteTruth.H]
  have hlog : log (∏ i, density (y i) q) = ∑ i, log (H (q 1) (q 3) (y i-q 0)) := by
    simp only [he]
    exact log_prod fun i _ ↦ (H_pos hq.1 _ _).ne'
  rcases hl.eq_or_lt with h | h
  · exact ⟨h, by simpa only [h] using hlog⟩
  obtain ⟨v,hv,hs',hvp,hve⟩ := hard_realize hn y hq.1 hq.2.2
  have hh := log_le_log hvp (hmax v hv hs')
  rw [hlog,hve] at hh
  exact False.elim (hh.not_gt (Finset.sum_lt_sum_of_nonempty
    ⟨⟨0,hn⟩, Finset.mem_univ _⟩ (fun i _ ↦ hard_strict hq.1 hq.2.2 h (first_le hn y i))))

/-- Every trial with positive transition width has a physical realization
with the same surviving scale and inverse degrees of freedom. -/
theorem realize (hc : 0 < c) (hn : 0 < n) (y : Fin n → ℝ) {r k : ℝ}
    (hr : 0 < r) (hk : k ∈ Icc (0 : ℝ) 1) {p : Point}
    (hp : p ∈ insert (0 : Point) smooth) :
    ∃ v ∈ D, 0 < ∏ i, density (y i) v ∧
      trial c hn y r k p = log (∏ i, density (y i) v) - ∑ i, log (H r k (y i-first hn y)) := by
  rcases hp with rfl | hp
  · obtain ⟨v,hv,_,hvp,hve⟩ := hard_realize hn y hr hk
    exact ⟨v,hv,hvp,by simp [hve,trial]⟩
  let C := n*c
  have hC : 0 < C := mul_pos (Nat.cast_pos.mpr hn) hc
  let l := first hn y + p.1/C
  let t := p.2/C
  have ht : 0 < t := div_pos hp hC
  have hsqrt : 0 < sqrt (1+k) := sqrt_pos.mpr (add_pos_of_pos_of_nonneg one_pos hk.1)
  let a := t*sqrt (1+k)
  have ha : 0 < a := mul_pos ht hsqrt
  have hra : 0 < r+a := add_pos hr ha
  let v : V := WithLp.toLp 2 ![l,r,r/(r+a),k]
  have hs : v 2 ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos hr hra, (div_lt_one hra).mpr (lt_add_of_pos_right _ ha)⟩
  have hv : v ∈ D := ⟨hr, ⟨le_trans (by norm_num : (-1 : ℝ) ≤ 0) hs.1.le, hs.2.le⟩, hk⟩
  have hw : width v = t := by
    change r*(1-r/(r+a))/(r/(r+a)*sqrt (1+k)) = t
    field_simp
    unfold a
    ring
  have he : point c (first hn y) n v = p := by
    apply Prod.ext
    · change C*(first hn y + p.1/C - first hn y) = p.1
      rw [add_sub_cancel_left, mul_div_cancel₀ _ hC.ne']
    · change C*width v = p.2
      rw [hw, show t = p.2/C from rfl, mul_div_cancel₀ _ hC.ne']
  refine ⟨v,hv,?_⟩
  rw [← he]
  exact smooth_log hc hn y hv hs

theorem profile_identity (hc : 0 < c) (hn : 0 < n) (hq : q ∈ D) (hs : 0 < q 2)
    (hp : 0 < ∏ i, density (y i) q)
    (hmax : ∀ v ∈ D, (∏ i, density (y i) v) ≤ ∏ i, density (y i) q) :
    let p := point c (first hn y) n q
    p ∈ insert (0 : Point) smooth ∧ (p = 0 ↔ q 2 = 1) ∧
      trial c hn y (q 1) (q 3) p =
        log (∏ i, density (y i) q) - ∑ i, log (H (q 1) (q 3) (y i-first hn y)) := by
  intro p
  rcases hq.2.1.2.eq_or_lt with h | h
  · obtain ⟨hl, he⟩ := hard_location hn hq h hp (fun v hv _ ↦ hmax v hv)
    have hz : p = 0 := by simp [p, point, width, h, hl]
    exact ⟨Or.inl hz, iff_of_true hz h, by simp [hz, trial, he]⟩
  · have ht : 0 < p.2 :=
      mul_pos (mul_pos (Nat.cast_pos.mpr hn) hc) (width_pos hq ⟨hs,h⟩)
    have hne : p ≠ 0 := fun h ↦ ht.ne' (congrArg Prod.snd h)
    exact ⟨Or.inr ht, iff_of_false hne h.ne, (smooth_log hc hn y hq ⟨hs,h⟩).2⟩

theorem profile_eq (hc : 0 < c) (hn : 0 < n) (hq : q ∈ D) (hs : 0 < q 2)
    (hp : 0 < ∏ i, density (y i) q)
    (hmax : ∀ v ∈ D, (∏ i, density (y i) v) ≤ ∏ i, density (y i) q) :
    let p := point c (first hn y) n q
    trial c hn y (q 1) (q 3) p =
      log (∏ i, density (y i) q) - ∑ i, log (H (q 1) (q 3) (y i-first hn y)) :=
  (profile_identity hc hn hq hs hp hmax).2.2

/-- The chart winner from any global fit, including exact hard contacts.
No restriction on the displacement or on nuisance consistency is used. -/
theorem profile (hc : 0 < c) (hn : 0 < n) (hq : q ∈ D) (hs : 0 < q 2)
    (hp : 0 < ∏ i, density (y i) q)
    (hmax : ∀ v ∈ D, (∏ i, density (y i) v) ≤ ∏ i, density (y i) q) :
    let p := point c (first hn y) n q
    p ∈ insert (0 : Point) smooth ∧
      IsMaxOn (trial c hn y (q 1) (q 3)) (insert 0 smooth) p ∧ (p = 0 ↔ q 2 = 1) := by
  intro p
  have hm := profile_identity hc hn hq hs hp hmax
  refine ⟨hm.1, ?_, hm.2.1⟩
  intro z hz
  obtain ⟨v,hv,hvp,he⟩ := realize hc hn y hq.1 hq.2.2 hz
  change trial c hn y (q 1) (q 3) z ≤ trial c hn y (q 1) (q 3) p
  rw [he, hm.2.2]
  exact sub_le_sub (log_le_log hvp (hmax v hv)) le_rfl

theorem trial_perm (c : ℝ) (hn : 0 < n) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ)
    (r k : ℝ) (p : Point) : trial c hn (y ∘ σ) r k p = trial c hn y r k p := by
  simp only [trial, gain, Twopiece4GedProfilePath.first_perm, Function.comp_apply]
  rw [Equiv.sum_comp σ (fun i ↦ log (H r k (y i - (first hn y + p.1/(n*c)))) -
    log (H r k (y i-first hn y))),
    Equiv.sum_comp σ (fun i ↦ term c n r k p.1 p.2 (n*c*(y i-first hn y)))]

end Asymptotics.SkewTHalfProfile
