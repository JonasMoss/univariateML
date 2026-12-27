module

public import Asymptotics.Families.FKMLShiftBridge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Controlling both mixed FKML errors by the likelihood comparison

## Deviations
Issue #114. The scale and the fast shape stay at truth. The proof
assumes CompareLS for the joint fit and its location-only reference.
It uses the single observation with smallest fast gap.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

theorem shift_locStep {q z : Chart} (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hσ : z.1.2 = q.1.2) (ha : z.2.1 = q.2.1) :
    shift q z = -(q.2.1 * locStep q z) := by
  have hs := hq.1
  rw [shift, lower, lower, unit, locStep, hσ, ha]
  field_simp
  ring

private theorem absorb_contrast {c k R : ℝ} (hc : 0 < c) (hk : 0 < k) :
    ∃ η > (0 : ℝ), ∀ X Y S : ℝ, |Y| ≤ R → 0 ≤ S →
      c * ((X - Y) ^ 2 + S) ≤ η * (1 + X ^ 2) → |X - Y| < k ∧ S < k ^ 2 := by
  let η := min (c / 4) (c * k ^ 2 / (4 * (1 + 2 * R ^ 2)))
  have hη : 0 < η := by unfold η; positivity
  refine ⟨η, hη, ?_⟩
  intro X Y S hY hS h
  have h₁ : η ≤ c / 4 := min_le_left _ _
  have h₂ : η * (4 * (1 + 2 * R ^ 2)) ≤ c * k ^ 2 :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hY' := pow_le_pow_left₀ (abs_nonneg Y) hY 2
  rw [sq_abs] at hY'
  have hx : X ^ 2 ≤ 2 * (X - Y) ^ 2 + 2 * R ^ 2 := by
    linarith only [sq_nonneg (X - 2 * Y), hY']
  have hlt : (X - Y) ^ 2 + S < k ^ 2 := by
    apply lt_of_mul_lt_mul_left _ hc.le
    linarith only [h, h₂, mul_le_mul_of_nonneg_left hx hη.le,
      mul_le_mul_of_nonneg_right h₁ (sq_nonneg (X - Y)), mul_nonneg hc.le hS,
      mul_pos hc (sq_pos_of_pos hk)]
  refine ⟨?_, (le_add_of_nonneg_left (sq_nonneg _)).trans_lt hlt⟩
  apply lt_of_pow_lt_pow_left₀ 2 hk.le
  rw [sq_abs]
  exact (le_add_of_nonneg_right hS).trans_lt hlt

private theorem absorb_gap {k R ε g m b a : ℝ} (ha : 0 < a) (hg : 0 < g)
    (hk : 0 < k) (hk₁ : k ≤ 1 / 2) (hk₂ : 6 * R * k ≤ ε)
    (hmin : a * g ≤ R) (hb : a * |b| ≤ R)
    (h : ((m - b) / (g + |m| + |b|)) ^ 2 < k ^ 2) :
    a * |m - b| < ε := by
  have h₀ : |(m - b) / (g + |m| + |b|)| < k := by
    apply lt_of_pow_lt_pow_left₀ 2 hk.le
    rwa [sq_abs]
  rw [abs_div, abs_of_pos (by positivity : 0 < g + |m| + |b|),
    div_lt_iff₀ (by positivity)] at h₀
  have hm : |m| ≤ |m - b| + |b| := by simpa using abs_sub_le m b 0
  have h₁ : a * (g + |m| + |b|) ≤ 3 * R + a * |m - b| := by
    linarith only [hmin, hb, mul_le_mul_of_nonneg_left hm ha.le]
  linarith only [mul_lt_mul_of_pos_left h₀ ha, mul_le_mul_of_nonneg_left h₁ hk.le, hk₂,
    mul_le_mul_of_nonneg_right hk₁ (show 0 ≤ a * |m - b| by positivity)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {q : Chart} {a b : Option ℝ} {Q B : ℕ → Ω → Chart}

private theorem fixed_shift (d : Bool) (hq : q ∈ domain)
    (ht : 0 < (orient d q).2.1) (hd : side d a b = some (orient d q).2.1)
    {z : Chart} (hz : z ∈ holds none (some q.1.2) a b) :
    shift (orient d q) (orient d z) = -((orient d q).2.1 * locStep (orient d q) (orient d z)) := by
  have hσ : (orient d q).1.2 = q.1.2 := by cases d <;> rfl
  have h := (orient_holds d).mpr hz
  rw [hd] at h
  exact shift_locStep (orient_domain d hq) ht (by rw [hσ]; exact h.1.2) h.2.1

/-- A small combined contrast forces agreement with the reference at
the fractional rate and with the projected score at the root-n rate. -/
theorem close_of_compare (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1)
    (hf : GlobalFit s hq (some q.1.2) a b Q)
    (hfB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B)
    (hc : CompareLS s d q Q B) : CloseLS s d q Q B := by
  intro R hR ε hε
  let k := min (1 / 2 : ℝ) (min ε (ε / (6 * R)))
  have hk : 0 < k := by unfold k; positivity
  have hk₁ : k ≤ 1 / 2 := min_le_left _ _
  have hke : k ≤ ε := (min_le_right _ _).trans (min_le_left _ _)
  have hk₂ : 6 * R * k ≤ ε := by
    rw [mul_comm, ← le_div_iff₀ (by positivity)]
    exact (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨c, hc, hcomp⟩ := hc
  obtain ⟨η, hη, hab⟩ := absorb_contrast (R := R) hc hk
  filter_upwards [sample_interior s, hf, hfB, hcomp R hR η hη] with w hw hwQ hwB hwc
  filter_upwards [eventually_gt_atTop (0 : ℕ), hwQ, hwB, hwc] with n hn hnQ hnB hnc hB hY hM
  let x := orient d q
  let t := x.2.1
  let r := x.2.2
  let m := locStep x (orient d (Q n w))
  let b₀ := locStep x (orient d (B n w))
  let p := fun i ↦ (fromSide s d).obs i w
  let C := fun i ↦ charge t r (p i) m b₀
  have hC (i : ℕ) : 0 ≤ C i := sq_nonneg _
  obtain ⟨hslow, hsmall⟩ := hab _ _ _ hY (Finset.sum_nonneg (s := Finset.range n)
    (fun i _ ↦ hC i)) (hnc hB hY)
  refine ⟨?_, hslow.trans_le hke⟩
  obtain ⟨i, hi, he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hn.ne') (fun i ↦ (gaps s d q).obs i w)
  have hcharge := (Finset.single_le_sum (f := C) (fun j _ ↦ hC j) hi).trans_lt hsmall
  have hmin : Threshold.sampleMin (gaps s d q) n w = gap t r (p i) := by
    have he' : Threshold.sampleMin (gaps s d q) n w = (gaps s d q).obs i w := by
      simpa [Threshold.sampleMin, hn.ne'] using he
    rw [he', gaps_obs s d hw]
    unfold t r x p
    rw [fromSide_obs s d hw]
  have ht0 : 0 < t := by unfold t x; linarith [ht.1]
  have hp : p i ∈ Ioo (0 : ℝ) 1 := by
    unfold p
    rw [fromSide_obs s d hw]
    exact mark_mem d (hw i)
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by unfold r x; linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr' ⟨hp.1.le, hp.2⟩)
  have hn' : 0 < (n : ℝ) ^ t := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hG : (n : ℝ) ^ t * t * gap t r (p i) ≤ R := by
    unfold minLS at hM
    rw [hmin] at hM
    rw [mul_right_comm]
    exact (mul_le_of_le_one_right (mul_pos hn' hg).le ht.2.le).trans ((le_abs_self _).trans hM)
  have hside : side d (some q.2.1) (some q.2.2) = some (orient d q).2.1 := by
    cases d <;> rfl
  have hsQ : shift x (orient d (Q n w)) = -(t * m) := fixed_shift d hq ht0 hd hnQ.1.2
  have hsB : shift x (orient d (B n w)) = -(t * b₀) := fixed_shift d hq ht0 hside hnB.1.2
  have hb₀ : (n : ℝ) ^ t * t * |b₀| ≤ R := by
    change |(n : ℝ) ^ t * shift x (orient d (B n w))| ≤ R at hB
    rw [hsB, abs_mul, abs_neg, abs_mul, abs_of_pos ht0, abs_of_pos hn', ← mul_assoc] at hB
    exact hB
  change |(n : ℝ) ^ t * shift x (orient d (Q n w)) -
    (n : ℝ) ^ t * shift x (orient d (B n w))| < ε
  rw [hsQ, hsB, ← mul_sub, show -(t * m) - -(t * b₀) = -(t * (m - b₀)) by ring,
    abs_mul, abs_neg, abs_mul, abs_of_pos hn',
    abs_of_pos ht0, ← mul_assoc]
  exact absorb_gap (mul_pos hn' ht0) hg hk hk₁ hk₂ hG hb₀ hcharge

end Asymptotics.FKMLMixed
