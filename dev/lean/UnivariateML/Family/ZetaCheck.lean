module

public import UnivariateML.Family.Discrete2
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Untruncated Zeta score certificates

Bound both series tails by a telescoping difference of reciprocal powers.
The leading run of ones is stored as a multiplicity.

## Deviations

This direct tail estimate requires probes at or above three and may need a
large prefix. Search completeness is outside the proof.
-/

@[expose] public section
namespace UnivariateML.Zeta.Check
open Real Set Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)

variable {n N j m d a ones : ℕ}

private theorem step {x : ℝ} (hx : 0 < x) (hj : 0 < j) :
    1 / (x + 1) ^ (j + 1) ≤ 1 / x ^ j - 1 / (x + 1) ^ j := by
  obtain ⟨i, rfl⟩ := Nat.exists_eq_succ_of_ne_zero hj.ne'
  have h : x ^ (i + 1) ≤ (x + 1) ^ i * x := by
    rw [pow_succ]
    exact mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hx.le (by linarith) _) hx.le
  apply le_trans _ (sub_le_sub (one_div_le_one_div_of_le (by positivity) h) le_rfl)
  rw [pow_succ, pow_succ]
  field_simp
  nlinarith

private theorem major {s : ℝ} (hj : 0 < j) (hs : (j : ℝ) + 2 ≤ s)
    (k : ℕ) (hk : 0 < k) :
    ((k : ℝ) + 1) * weight s k ≤ 1 / (k : ℝ)^j - 1 / ((k : ℝ) + 1)^j := by
  have hk' : 0 < (k : ℝ) := by exact_mod_cast hk
  apply le_trans _ (step hk' hj)
  let x := (k : ℝ) + 1
  have hx : 1 ≤ x := by unfold x; linarith
  have hp : 0 < x := by linarith
  have he : weight s k = 1 / x ^ s := by
    rw [weight, Real.rpow_def_of_pos hp, one_div, ← exp_neg]
    unfold x
    congr 1
    ring
  have hh := Real.rpow_le_rpow_of_exponent_le hx
    (show ((j + 2 : ℕ) : ℝ) ≤ s by push_cast; exact hs)
  rw [Real.rpow_natCast] at hh
  rw [he]
  apply le_trans (mul_le_mul_of_nonneg_left (one_div_le_one_div_of_le (by positivity) hh) hp.le)
  change x * (1 / x ^ (j + 2)) ≤ 1 / x ^ (j + 1)
  rw [pow_succ x (j + 1)]
  exact le_of_eq (by field_simp)

theorem tail {f : ℕ → ℝ} {s : ℝ} (hj : 0 < j) (hs : (j : ℝ) + 2 ≤ s) (hN : 0 < N)
    (hf : ∀ k, 0 ≤ f k) (hu : ∀ k, f k ≤ ((k : ℝ) + 1) * weight s k) :
    (∑' k, f k) ∈ Icc (∑ i : Fin N, f i) ((∑ i : Fin N, f i) + 1 / (N : ℝ)^j) := by
  let g := fun k : ℕ ↦ 1 / ((k + N : ℕ) : ℝ) ^ j
  have b (r : ℕ) : ∑ k ∈ Finset.range r, f (k + N) ≤ 1 / (N : ℝ)^j := calc
    _ ≤ ∑ k ∈ Finset.range r, (g k - g (k + 1)) := by
      apply Finset.sum_le_sum
      intro k _
      simpa [g, add_right_comm (k : ℝ) 1] using (hu (k + N)).trans (major hj hs _ (by omega))
    _ = g 0 - g r := Finset.sum_range_sub' g r
    _ ≤ _ := (sub_le_self _ (by unfold g; positivity)).trans (by simp [g])
  have ht := summable_of_sum_range_le (fun k ↦ hf (k + N)) b
  have ht' := (summable_nat_add_iff N).mp ht
  rw [← ht'.sum_add_tsum_nat_add N, Fin.sum_univ_eq_sum_range]
  exact ⟨le_add_of_nonneg_right (tsum_nonneg (fun k ↦ hf (k + N))),
    add_le_add_right (ht.tsum_le_of_sum_range_le b) _⟩

def partialBox (z : Fin N → Box) (j : ℕ) : Box :=
  ⟨(total z).lo, (total z).hi + 1 / (N : ℚ)^j⟩

private theorem partialBox_has {f : ℕ → ℝ} {s : ℝ} (hj : 0 < j) (hs : (j : ℝ) + 2 ≤ s)
    (hN : 0 < N) (hf : ∀ k, 0 ≤ f k)
    (hu : ∀ k, f k ≤ ((k : ℝ) + 1) * weight s k)
    {z : Fin N → Box} (hz : ∀ i : Fin N, (z i).Has (f i)) :
    (partialBox z j).Has (∑' k, f k) := by
  have h := tail hj hs hN hf hu
  have b := total_has hz
  refine ⟨b.1.trans h.1, h.2.trans ?_⟩
  simp only [partialBox, Rat.cast_add, Rat.cast_div, Rat.cast_natCast, Rat.cast_pow, Rat.cast_one]
  exact add_le_add_left b.2 _

def negLog (z : Box) : Box := ⟨-z.hi, -z.lo⟩

def Valid (m d j : ℕ) (z : Fin N → Box) (s : ℚ) (v : Fin N → Box) :=
  0 < N ∧ 0 < j ∧ (j : ℚ) + 2 ≤ s ∧ 0 < (partialBox v j).lo ∧
    ∀ i, PowerCheck m d s (negLog (z i)) (v i)

instance (m d j : ℕ) (z : Fin N → Box) (s : ℚ) (v : Fin N → Box) :
    Decidable (Valid m d j z s v) := by
  unfold Valid
  infer_instance

def estimate (j : ℕ) (z v : Fin N → Box) :=
  product (partialBox (fun i ↦ product (z i) (v i)) j) (inverse (partialBox v j))

theorem Valid.correct {z v : Fin N → Box} {s : ℚ} (h : Valid m d j z s v)
    (hl : ∀ i : Fin N, LogCheck m d ((i.val : ℚ) + 1) (z i)) :
    1 < (s : ℝ) ∧ (estimate j z v).Has (modelMean s) := by
  obtain ⟨hN, hj, hs, hp, hv⟩ := h
  have hr : (j : ℝ) + 2 ≤ s := by exact_mod_cast hs
  have hpos : 0 < s := by linarith [Nat.cast_nonneg (α := ℚ) j]
  have hz (i : Fin N) : (z i).Has (log ((i.val : ℝ) + 1)) := by
    simpa using log_correct (by positivity) (hl i)
  have hwt (i : Fin N) : (v i).Has (weight s i) := by
    have hneg : (negLog (z i)).Has (-log ((i.val : ℝ) + 1)) := by
      simp only [negLog, Box.Has, Rat.cast_neg]
      exact ⟨neg_le_neg (hz i).2, neg_le_neg (hz i).1⟩
    simpa [weight, neg_mul] using power_correct hpos hneg (hv i)
  have hh (k : ℕ) : 1 ≤ (k : ℝ) + 1 := by simp
  have hw (k : ℕ) : 0 ≤ weight s k := (exp_pos _).le
  refine ⟨by linarith [(Nat.cast_nonneg (α := ℝ) j)], ?_⟩
  unfold modelMean normalizer
  rw [div_eq_mul_inv]
  exact product_has
    (partialBox_has hj hr hN (fun k ↦ mul_nonneg (log_nonneg (hh k)) (hw k))
      (fun k ↦ mul_le_mul_of_nonneg_right
        ((log_le_sub_one_of_pos (show 0 < (k : ℝ) + 1 by positivity)).trans (by linarith))
        (hw k))
      (fun i ↦ product_has (hz i) (hwt i)))
    (inverse_has hp (partialBox_has hj hr hN hw (fun k ↦ le_mul_of_one_le_left (hw k) (hh k)) hwt))

structure Witness (n N : ℕ) where
  xsLogs : Fin n → Box
  logs : Fin N → Box
  l : ℚ
  r : ℚ
  lowWeights : Fin N → Box
  highWeights : Fin N → Box

def sample (ones : ℕ) (xs : Fin n → ℕ) : Fin (ones + n) → ℕ :=
  Fin.addCases (fun _ ↦ 1) xs

def empirical (ones : ℕ) (z : Fin n → Box) :=
  product (total z) (pointBox ((ones + n : ℕ) : ℚ)⁻¹)

def Accept (m d j ones : ℕ) (xs : Fin n → ℕ) (w : Witness n N) (a : ℕ) :=
  (∀ i, 0 < xs i ∧ LogCheck m d (xs i) (w.xsLogs i)) ∧
  (∀ i : Fin N, LogCheck m d ((i.val : ℚ) + 1) (w.logs i)) ∧
  0 < (empirical ones w.xsLogs).lo ∧
  finite a ∧ Fits ⟨w.l, w.r⟩ a ∧
  Valid m d j w.logs w.l w.lowWeights ∧ Valid m d j w.logs w.r w.highWeights ∧
  (empirical ones w.xsLogs).hi < (estimate j w.logs w.lowWeights).lo ∧
  (estimate j w.logs w.highWeights).hi < (empirical ones w.xsLogs).lo

instance (m d j ones : ℕ) (xs : Fin n → ℕ) (w : Witness n N) (a : ℕ) :
    Decidable (Accept m d j ones xs w a) := by
  unfold Accept finite
  infer_instance

theorem Accept.correct {xs : Fin n → ℕ} {w : Witness n N}
    (h : Accept m d j ones xs w a) :
    ∃ t, rounds t a ∧ ∀ z, 1 < z ∧ IsMaxOn (logLik (sample ones xs)) (Ioi 1) z ↔ z = t := by
  obtain ⟨data, logw, pos, fin, fits, left, right, lo, hi⟩ := h
  have hem : (empirical ones w.xsLogs).Has (empiricalMeanLog (sample ones xs)) := by
    rw [empiricalMeanLog, Fin.sum_univ_add]
    simp only [sample, Fin.addCases_left, Fin.addCases_right, Nat.cast_one, log_one,
      Finset.sum_const_zero, zero_add, div_eq_mul_inv]
    apply product_has (total_has fun i ↦ ?_)
    · simp [Box.Has, pointBox]
    · simpa using log_correct (by exact_mod_cast (data i).1) (data i).2
  have hp := (Rat.cast_pos.mpr pos).trans_le hem.1
  obtain ⟨⟨t, ⟨ht, root⟩, unique⟩, opt⟩ := mle hp
  have hg := (hem.2.trans_lt (Rat.cast_lt.mpr lo)).trans_le (left.correct logw).2.1
  have hl := ((right.correct logw).2.2.trans_lt (Rat.cast_lt.mpr hi)).trans_le hem.1
  have tl := (modelMean_strictAnti.lt_iff_gt ht (left.correct logw).1).mp (root.trans_lt hg)
  have tr := (modelMean_strictAnti.lt_iff_gt (right.correct logw).1 ht).mp (hl.trans_eq root.symm)
  exact ⟨t, fits_correct fin fits ⟨tl.le, tr.le⟩, fun z ↦
    ⟨fun hz ↦ unique z ⟨hz.1, (opt z hz.1).mp hz.2⟩,
      by rintro rfl; exact ⟨ht, (opt z ht).mpr root⟩⟩⟩

def AllOnes (n : ℕ) := 0 < n

instance (n : ℕ) : Decidable (AllOnes n) := by unfold AllOnes; infer_instance

theorem AllOnes.correct (h : AllOnes n) :
    0 < n ∧ sSup (logLik (fun _ : Fin n ↦ 1) '' Ioi 1) = 0 ∧
      ¬ ∃ t ∈ Ioi 1, IsMaxOn (logLik (fun _ : Fin n ↦ 1)) (Ioi 1) t :=
  ⟨h, (allOnes_boundary (fun _ ↦ rfl)).2⟩

end UnivariateML.Zeta.Check
