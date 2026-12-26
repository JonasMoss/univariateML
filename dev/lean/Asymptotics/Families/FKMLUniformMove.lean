module

public import Asymptotics.Families.FKMLUniformWidth
public import Asymptotics.Families.FKMLUniformPositive
import all Asymptotics.Families.FKMLUniformRank
import all Asymptotics.Families.FKMLUniformSandwich
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Moving the endpoints in the free FKML chart

A change of normalized spatial position controls the powered ranks.
This yields a one-sided bound for arbitrary positive fits and the
opposite bound for trials with explicit clearance.

## Deviations
Both shapes are between one half and one, and data lie strictly within
the true uniform support. The fitted endpoints may be attained.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone

namespace Move
open TukeyLambdaRegular

def pos (c d p : ℝ) :=
  ((1 + c) * p ^ (1 + c)⁻¹ + (1 + d) * (1 - (1 - p) ^ (1 + d)⁻¹)) / (2 + c + d)

def term (c p : ℝ) := ((1 + c)⁻¹ - 1) * log p

def readout (c d p : ℝ) :=
  log (2 + c + d) - log (exp (term c p) + exp (term d (1 - p)))

variable {c d p q l u x : ℝ}

private theorem fact (hc : c ∈ Icc (0 : ℝ) 1) :
    (1 + c)⁻¹ ∈ Icc (1 / 2 : ℝ) 1 ∧ 0 < (1 + c)⁻¹ ∧ 1 - (1 + c)⁻¹ ≤ c := by
  have hp : 0 < 1 + c := by linarith [hc.1]
  refine ⟨⟨?_, inv_le_one_of_one_le₀ (by linarith [hc.1])⟩, inv_pos.mpr hp, ?_⟩
  · rw [← one_div, div_le_div_iff₀ (by norm_num) hp]
    linarith [hc.2]
  · field_simp
    nlinarith [sq_nonneg c]

private theorem complement (hp : p ∈ Icc (0 : ℝ) 1) : 1 - p ∈ Icc (0 : ℝ) 1 :=
  ⟨sub_nonneg.mpr hp.2, sub_le_self _ hp.1⟩

private theorem flip (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1) (p : ℝ) :
    pos d c (1 - p) = 1 - pos c d p := by
  have h : 0 < 2 + c + d := by linarith [hc.1, hd.1]
  rw [pos, pos, sub_sub_cancel, show 2 + d + c = 2 + c + d by ring]
  field_simp
  ring

private theorem floor (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) : pos c d p ≤ p ^ (1 + c)⁻¹ := by
  have h : 0 < 2 + c + d := by linarith [hc.1, hd.1]
  have hs {z t : ℝ} (hz : z ∈ Icc (0 : ℝ) 1) (ht : t ∈ Icc (0 : ℝ) 1) :
      z ≤ z ^ (1 + t)⁻¹ := by
    rcases hz.1.eq_or_lt with h0|h0
    · rw [← h0, zero_rpow (fact ht).2.1.ne']
    simpa using rpow_le_rpow_of_exponent_ge h0 hz.2 (fact ht).1.2
  rw [pos, div_le_iff₀ h]
  have hw : 1 - (1 - p) ^ (1 + d)⁻¹ ≤ p ^ (1 + c)⁻¹ := by
    linarith [hs hp hc, hs (complement hp) hd]
  linarith [mul_le_mul_of_nonneg_left hw (show 0 ≤ 1 + d by linarith [hd.1])]

private theorem rise {D : ℝ} (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) (hq : q ∈ Icc (0 : ℝ) 1)
    (hD : 0 ≤ D) (hm : pos c d p - pos c d q ≤ D) :
    p ^ (1 + c)⁻¹ - q ^ (1 + c)⁻¹ ≤ 4 * D := by
  rcases le_total p q with h|h
  · exact (sub_nonpos.mpr (rpow_le_rpow hp.1 h (fact hc).2.1.le)).trans (by positivity)
  have h1 := rpow_le_rpow hq.1 h (fact hc).2.1.le
  have h2 := rpow_le_rpow (complement hp).1 (sub_le_sub_left h 1) (fact hd).2.1.le
  have h3 : 0 < 2 + c + d := by linarith [hc.1, hd.1]
  rw [pos, pos, ← sub_div, div_le_iff₀ h3] at hm
  linarith [mul_le_mul_of_nonneg_left h1 hc.1,
    mul_le_mul_of_nonneg_left h2 (show 0 ≤ 1 + d by linarith [hd.1]),
    mul_le_mul_of_nonneg_left (show 2 + c + d ≤ 4 by linarith [hc.2, hd.2]) hD]

private theorem log_rise_closed {D t s : ℝ} (hs : 1 / 2 ≤ s) (hp : 0 < p)
    (hu : 0 < q) (ht : 0 < t) (hl : t ≤ 2 * q ^ s)
    (hd : 0 ≤ D) (he : p ^ s - q ^ s ≤ D) :
    log p - log q ≤ 4 * (2 * D) ^ exponent * t ^ (-exponent) := by
  have h0 := rpow_pos_of_pos hu s
  have h1 : p ^ s / q ^ s ≤ 1 + 2 * D / t := by
    rw [div_le_iff₀ h0, add_mul, one_mul, div_mul_eq_mul_div, ← sub_le_iff_le_add',
      le_div_iff₀ ht]
    nlinarith [mul_le_mul_of_nonneg_right he ht.le]
  have h2 := log_le_log (div_pos (rpow_pos_of_pos hp s) h0) h1
  rw [log_div (rpow_pos_of_pos hp _).ne' h0.ne', log_rpow hp, log_rpow hu] at h2
  have hz : 0 ≤ 2 * D / t := by positivity
  have h3 := log_le_sub_one_of_pos (show 0 < (1 + 2 * D / t) ^ exponent by positivity)
  rw [log_rpow (by positivity)] at h3
  have h4 := rpow_add_le_add_rpow zero_le_one hz
    (show 0 ≤ exponent by norm_num [exponent]) (show exponent ≤ 1 by norm_num [exponent])
  rw [one_rpow] at h4
  rw [rpow_neg ht.le, mul_assoc, ← div_eq_mul_inv, ← div_rpow (by positivity) ht.le]
  have h5 : 0 ≤ (2 * D / t) ^ exponent := by positivity
  apply le_of_mul_le_mul_left _ (show 0 < s by linarith)
  have h6 := mul_le_mul_of_nonneg_right hs h5
  unfold exponent at *
  linarith

private theorem upper_term {t D : ℝ} (ht : 0 < t) (hD : 0 ≤ D)
    (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) (hq : q ∈ Icc (0 : ℝ) 1)
    (hzero : p = 0 → c = 0)
    (hl : t ≤ 2 * pos c d q) (hm : pos c d p - pos c d q ≤ D) :
    term c q - term c p ≤ c * (4 * (8 * D) ^ exponent * t ^ (-exponent)) := by
  rcases hp.1.eq_or_lt with h|h
  · rw [hzero h.symm]; norm_num [term]
  have hl' := hl.trans (mul_le_mul_of_nonneg_left (floor hc hd hq) (by norm_num))
  have hq' : 0 < q := by
    refine hq.1.lt_of_ne ?_
    intro he
    rw [← he, zero_rpow (fact hc).2.1.ne'] at hl'
    linarith
  have hb := log_rise_closed (fact hc).1.1 h hq' ht hl' (by positivity) (rise hc hd hp hq hD hm)
  rw [show 2 * (4 * D) = 8 * D by ring] at hb
  have ha := (fact hc).1.2
  unfold term
  refine le_trans ?_ (mul_le_mul_of_nonneg_right (fact hc).2.2
    (show 0 ≤ 4 * (8 * D) ^ exponent * t ^ (-exponent) by positivity))
  linarith [mul_le_mul_of_nonneg_left hb (sub_nonneg.mpr ha)]

private theorem lower_term {t S K n : ℝ} (ht : 0 < t) (hK : 0 < K) (hn : 0 < n)
    (hC : 1 ≤ 2 * S * n ^ 2)
    (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) (hq : q ∈ Icc (0 : ℝ) 1)
    (hf : 1 ≤ 2 * S * n ^ 2 * pos c d p)
    (hl : t ≤ 2 * pos c d q) (hm : pos c d q - pos c d p ≤ K / n / 4) :
    term c p - term c q ≤ c * (lossFactor S K n * t ^ (-exponent)) := by
  have h1 := hf.trans (mul_le_mul_of_nonneg_left (floor hc hd hp) (by linarith))
  have h2 := hl.trans (mul_le_mul_of_nonneg_left (floor hc hd hq) (by norm_num))
  have hp' : 0 < p := by
    refine hp.1.lt_of_ne ?_
    intro he
    rw [← he, zero_rpow (fact hc).2.1.ne'] at h1
    linarith
  have hq' : 0 < q := by
    refine hq.1.lt_of_ne ?_
    intro he
    rw [← he, zero_rpow (fact hc).2.1.ne'] at h2
    linarith
  have h3 := rise hc hd hq hp (by positivity) hm
  rw [mul_div_cancel₀ _ (by norm_num : (4 : ℝ) ≠ 0)] at h3
  have hb := log_drop ht (div_pos hK hn) hC (rpow_pos_of_pos hp' _)
    (rpow_le_one hq.1 hq.2 (fact hc).2.1.le) h2 h1 h3
  rw [log_rpow hp', log_rpow hq'] at hb
  have h0 := log_nonneg hC
  have h4 : 0 ≤ (1 + log (2 * S * n ^ 2)) * (4 * (K / n)) ^ exponent * t ^ (-exponent) := by
    positivity
  have h5 : log q - log p ≤ lossFactor S K n * t ^ (-exponent) := by
    unfold lossFactor
    nlinarith [(fact hc).1.1]
  unfold term
  refine le_trans ?_ (mul_le_mul_of_nonneg_right (fact hc).2.2
    (show 0 ≤ lossFactor S K n * t ^ (-exponent) by unfold lossFactor; positivity))
  linarith [mul_le_mul_of_nonneg_left h5 (sub_nonneg.mpr (fact hc).1.2)]

private theorem combine {E : ℝ} (hE : 0 ≤ E)
    (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hl : term c q - term c p ≤ c * E)
    (hr : term d (1 - q) - term d (1 - p) ≤ d * E) :
    readout c d p - readout c d q ≤ (c + d) * E := by
  have h1 : exp (term c q) ≤ exp (term c p) * exp ((c + d) * E) := by
    rw [← exp_add, exp_le_exp]
    linarith [mul_nonneg hd.1 hE]
  have h2 : exp (term d (1 - q)) ≤ exp (term d (1 - p)) * exp ((c + d) * E) := by
    rw [← exp_add, exp_le_exp]
    linarith [mul_nonneg hc.1 hE]
  have h := add_le_add h1 h2
  rw [← add_mul] at h
  have hh := log_le_log (by positivity) h
  rw [log_mul (by positivity) (by positivity), log_exp] at hh
  unfold readout
  linarith

private theorem witness {v : Chart} (hv : v ∈ domain) (ha : 0 < v.2.1) (hb : 0 < v.2.2)
    (hx : 0 < density x v) :
    ∃ p ∈ Icc (0 : ℝ) 1, physical v p = x ∧ density x v = weight v p ∧
      (p = 0 → v.2.1 = 1) ∧ (1 - p = 0 → v.2.2 = 1) := by
  by_cases h : ∃ p ∈ Ioo (0 : ℝ) 1, physical v p = x
  · obtain ⟨p, hp, rfl⟩ := h
    exact ⟨p, ⟨hp.1.le, hp.2.le⟩, rfl, density_on hv hp, fun h ↦ (hp.1.ne' h).elim,
      fun h ↦ ((sub_pos.mpr hp.2).ne' h).elim⟩
  rw [density, dite_eq_right h] at hx ⊢
  split at hx
  · rename_i he
    rw [ite_eq_left he]
    rcases he with ⟨he, rfl⟩|⟨he, rfl⟩
    · refine ⟨0, ⟨le_rfl, zero_le_one⟩, ?_, ?_, fun _ ↦ he, by simp⟩
      · simp [physical, tail, he, hb.ne', sub_eq_add_neg]
      · norm_num [weight, he, mul_comm]
    · refine ⟨1, ⟨zero_le_one, le_rfl⟩, ?_, ?_, by simp, fun _ ↦ he⟩
      · simp [physical, tail, he, ha.ne']
      · norm_num [weight, he, mul_comm]
  · exact (lt_irrefl _ hx).elim

private theorem term_exp (_hc : c ∈ Icc (0 : ℝ) 1) (hp : p ∈ Icc (0 : ℝ) 1)
    (hz : p = 0 → (1 + c)⁻¹ = 1) :
    p ^ ((1 + c)⁻¹ - 1) = exp (term c p) := by
  rcases hp.1.eq_or_lt with h|h
  · simp [term, hz h.symm]
  rw [term, rpow_def_of_pos h, mul_comm]

variable {C : Pair}

private theorem rank (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hl : l < u) (hx : 0 < density x (chart l u C)) :
    ∃ p ∈ Icc (0 : ℝ) 1, x - l = (u - l) * pos (C false) (C true) p ∧
      log (density x (chart l u C)) + log (u - l) = readout (C false) (C true) p ∧
      (p = 0 → C false = 0) ∧ (1 - p = 0 → C true = 0) := by
  have hf : C ∈ feasible (fun _ ↦ true) := by
    rintro (_|_)
    · exact ⟨hc.1, by simp⟩
    · exact ⟨hd.1, by simp⟩
  have h1 : 0 < 1 + C false := by linarith [hc.1]
  have h2 : 0 < 1 + C true := by linarith [hd.1]
  have h3 : 0 < 2 + C false + C true := by linarith [hc.1, hd.1]
  obtain ⟨p, hp, he, hw, hf1, hf2⟩ := witness (chart_mem hl hf).1
    (fact hc).2.1 (fact hd).2.1 hx
  simp only [chart] at hf1 hf2
  refine ⟨p, hp, ?_, ?_, by simpa using hf1, by simpa using hf2⟩
  · rw [← he]
    simp only [physical, chart, tail, ite_eq_right (inv_pos.mpr h1).ne',
      ite_eq_right (inv_pos.mpr h2).ne', div_inv_eq_mul, pos]
    ring
  rw [hw, weight, log_inv, readout]
  simp only [chart, term_exp hc hp hf1, term_exp hd (complement hp) hf2]
  rw [log_mul (div_pos (sub_pos.mpr hl) h3).ne' (by positivity),
    log_div (sub_pos.mpr hl).ne' h3.ne']
  ring

variable {S m : ℝ}

def motion (m S l u : ℝ) := |l - (m - S)| + |u - (m + S)|

theorem motion_nonneg (m S l u : ℝ) : 0 ≤ motion m S l u :=
  add_nonneg (abs_nonneg _) (abs_nonneg _)

private theorem estimate {P Q : ℝ} (hs : 0 < S) (hl : l < u)
    (hx : x ∈ Ioo (m - S) (m + S)) (hw : x ∈ Icc l u)
    (hp : x - l = (u - l) * P) (hq : x - (m - S) = (m + S - (m - S)) * Q) :
    let t := Alias.edge (2 * coord false m S x)
    0 < t ∧ t ≤ 2 * Q ∧ t ≤ 2 * (1 - Q) ∧ |P - Q| ≤ motion m S l u / (2 * S) := by
  have h1 : 0 < Q := pos_of_mul_pos_right (hq ▸ sub_pos.mpr hx.1 :
    0 < (m + S - (m - S)) * Q) (by linarith)
  have h2 : 0 < 1 - Q := pos_of_mul_pos_right (by
    linarith [hx.2] : 0 < (m + S - (m - S)) * (1 - Q)) (by linarith)
  have h3 : coord false m S x = Q := by
    simp only [coord, orient, Bool.false_eq_true, ite_false]
    rw [div_eq_iff (by positivity)]
    linarith
  simp only [h3, Alias.edge]
  refine ⟨lt_min (by linarith) (by linarith), min_le_left _ _,
    (min_le_right _ _).trans (by linarith), ?_⟩
  have h4 : 0 ≤ P := nonneg_of_mul_nonneg_right (hp ▸ sub_nonneg.mpr hw.1 :
    0 ≤ (u - l) * P) (sub_pos.mpr hl)
  have h5 : 0 ≤ 1 - P := nonneg_of_mul_nonneg_right (by
    linarith [hw.2] : 0 ≤ (u - l) * (1 - P)) (sub_pos.mpr hl)
  rw [le_div_iff₀ (by positivity), ← abs_of_pos (mul_pos (by norm_num : (0 : ℝ) < 2) hs),
    ← abs_mul, show (P - Q) * (2 * S) =
      (1 - P) * ((m - S) - l) + P * ((m + S) - u) by linarith]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul, abs_mul, abs_of_nonneg h4, abs_of_nonneg h5, abs_sub_comm (m - S),
    abs_sub_comm (m + S)]
  exact add_le_add (mul_le_of_le_one_left (abs_nonneg _) (by linarith))
    (mul_le_of_le_one_left (abs_nonneg _) (by linarith))

theorem true_pos (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hs : 0 < S) (hx : x ∈ Ioo (m - S) (m + S)) :
    0 < density x (chart (m - S) (m + S) C) := by
  have hf : C ∈ feasible (fun _ ↦ true) := by
    rintro (_|_)
    · exact ⟨hc.1, by simp⟩
    · exact ⟨hd.1, by simp⟩
  exact (chart_density (by linarith) hf _).mpr ⟨Or.inl hx.1, Or.inl hx.2⟩

private theorem closed (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hl : l < u) (hp : 0 < density x (chart l u C)) : x ∈ Icc l u := by
  have hf : C ∈ feasible (fun _ ↦ true) := by
    rintro (_|_)
    · exact ⟨hc.1, by simp⟩
    · exact ⟨hd.1, by simp⟩
  obtain ⟨h1, h2⟩ := (chart_density hl hf x).mp hp
  exact ⟨h1.elim le_of_lt (fun h ↦ h.1.le), h2.elim le_of_lt (fun h ↦ h.1.le)⟩

def riseFactor (m S l u : ℝ) := 4 * (4 * motion m S l u / S) ^ exponent

theorem upper (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hs : 0 < S) (hl : l < u) (hx : x ∈ Ioo (m - S) (m + S))
    (hp : 0 < density x (chart l u C)) :
    (log (density x (chart l u C)) + log (u - l)) -
      (log (density x (chart (m - S) (m + S) C)) + log (m + S - (m - S))) ≤
      (C false + C true) * (riseFactor m S l u * moment m S x) := by
  obtain ⟨p, hp', he, hg, hz, hw⟩ := rank hc hd hl hp
  obtain ⟨q, hq, hb, ha, _, _⟩ := rank hc hd (by linarith) (true_pos hc hd hs hx)
  obtain ⟨ht, h1, h2, h3⟩ := estimate hs hl hx (closed hc hd hl hp) he hb
  have hD := div_nonneg (motion_nonneg m S l u) (mul_pos (by norm_num : (0 : ℝ) < 2) hs).le
  rw [hg, ha, riseFactor, show 4 * motion m S l u / S = 8 * (motion m S l u / (2 * S)) by ring]
  unfold moment
  refine combine (by positivity) hc hd (upper_term ht hD hc hd hp' hq hz h1
    (le_of_abs_le h3)) ?_
  rw [← flip hc hd] at h2
  refine upper_term ht hD hd hc (complement hp') (complement hq) hw h2 ?_
  rw [flip hc hd, flip hc hd]
  linarith [(abs_le.mp h3).1]

theorem lower {n K : ℝ} (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hs : 0 < S) (hl : l < u) (hu : u - l ≤ 4 * S) (hx : x ∈ Ioo (m - S) (m + S))
    (hn : 0 < n) (hK : 0 < K) (hC : 1 ≤ 2 * (2 * S) * n ^ 2)
    (hm : motion m S l u / (2 * S) ≤ K / n / 4)
    (hxL : 1 / n / n ≤ x - l) (hxR : 1 / n / n ≤ u - x) :
    0 < density x (chart l u C) ∧
    (log (density x (chart (m - S) (m + S) C)) + log (m + S - (m - S))) -
      (log (density x (chart l u C)) + log (u - l)) ≤
      (C false + C true) * (lossFactor (2 * S) K n * moment m S x) := by
  have hf : C ∈ feasible (fun _ ↦ true) := by
    rintro (_|_)
    · exact ⟨hc.1, by simp⟩
    · exact ⟨hd.1, by simp⟩
  have h0 : 0 < 1 / n / n := by positivity
  have hp : 0 < density x (chart l u C) := (chart_density hl hf _).mpr
    ⟨Or.inl (sub_pos.mp (h0.trans_le hxL)), Or.inl (sub_pos.mp (h0.trans_le hxR))⟩
  refine ⟨hp, ?_⟩
  obtain ⟨p, hp', he, hg, _, _⟩ := rank hc hd hl hp
  obtain ⟨q, hq, hb, ha, _, _⟩ := rank hc hd (by linarith) (true_pos hc hd hs hx)
  obtain ⟨ht, h1, h2, h3⟩ := estimate hs hl hx (closed hc hd hl hp) he hb
  have hfloor {P y : ℝ} (hy : 1 / n / n ≤ y) (he' : y = (u - l) * P) :
      1 ≤ 2 * (2 * S) * n ^ 2 * P := by
    have h' : 0 < P := pos_of_mul_pos_right (he' ▸ h0.trans_le hy : 0 < (u - l) * P)
      (sub_pos.mpr hl).le
    rw [div_le_iff₀ hn, div_le_iff₀ hn] at hy
    rw [he'] at hy
    linarith [mul_le_mul_of_nonneg_right hu (show 0 ≤ P * n ^ 2 by positivity)]
  have hl' := hfloor hxL he
  have hr' := hfloor (P := pos (C true) (C false) (1 - p)) hxR (by rw [flip hc hd];linarith)
  have h4 := abs_le.mp (h3.trans hm)
  rw [hg, ha]
  have hln := log_nonneg hC
  unfold moment
  refine combine (by unfold lossFactor; positivity) hc hd
    (lower_term ht hK hn hC hc hd hp' hq hl' h1 (by linarith [h4.1])) ?_
  rw [← flip hc hd] at h2
  refine lower_term ht hK hn hC hd hc (complement hp') (complement hq) hr' h2 ?_
  rw [flip hc hd, flip hc hd]
  linarith [h4.2]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω} {n : ℕ}

/-- One-sided motion cost for every positive fit, including exact contacts. -/
theorem sample_upper (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hs : 0 < S) (hl : l < u) (hn : 0 < n)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    (hp : Positive y n w (chart l u C)) :
    shapeGain y n w l u C - shapeGain y n w (m - S) (m + S) C ≤
      (n : ℝ) * (C false + C true) * riseFactor m S l u * empiricalMean y (moment m S) n w := by
  unfold shapeGain
  rw [← Finset.sum_sub_distrib]
  refine (Finset.sum_le_sum (fun (i : Fin n) _ ↦ upper hc hd hs hl (hx i) (hp i))).trans_eq ?_
  rw [← Finset.mul_sum, ← Finset.mul_sum, sum_mean y hn]
  ring

/-- The lower bound is for trials with positive clearance on both sides. -/
theorem sample_lower {K : ℝ} (hc : C false ∈ Icc (0 : ℝ) 1) (hd : C true ∈ Icc (0 : ℝ) 1)
    (hs : 0 < S) (hl : l < u) (hu : u - l ≤ 4 * S)
    (hn : 0 < n) (hK : 0 < K) (hC : 1 ≤ 2 * (2 * S) * (n : ℝ) ^ 2)
    (hm : motion m S l u / (2 * S) ≤ K / n / 4)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    (hxL : ∀ i : Fin n, 1 / (n : ℝ) / n ≤ y.obs i w - l)
    (hxR : ∀ i : Fin n, 1 / (n : ℝ) / n ≤ u - y.obs i w) :
    Positive y n w (chart l u C) ∧
    shapeGain y n w (m - S) (m + S) C - shapeGain y n w l u C ≤
      (n : ℝ) * (C false + C true) * lossFactor (2 * S) K n * empiricalMean y (moment m S) n w := by
  have h (i : Fin n) := lower hc hd hs hl hu (hx i) (Nat.cast_pos.mpr hn) hK hC hm
    (hxL i) (hxR i)
  refine ⟨fun i ↦ (h i).1, ?_⟩
  unfold shapeGain
  rw [← Finset.sum_sub_distrib]
  refine (Finset.sum_le_sum (fun i _ ↦ (h i).2)).trans_eq ?_
  rw [← Finset.mul_sum, ← Finset.mul_sum, sum_mean y hn]
  ring

end Move
end Asymptotics.FKMLGlobal.Uniform.Cone
