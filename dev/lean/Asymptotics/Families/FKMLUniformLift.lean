module

public import Asymptotics.Families.FKMLUniformNegative
import all Asymptotics.Families.FKMLUniformMotion
import all Asymptotics.Families.FKMLUniformRank
import all Asymptotics.Families.FKMLUniformSlice
import all Asymptotics.Families.FKMLUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Increasing scale and both shapes with fixed FKML endpoints

## Deviations
The center is held and both fitted endpoints lie inside the true
uniform support. We compare interior fits with an explicit feasible lift.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform

variable {p u a b k s m S x c : ℝ}

private theorem log_pair (hu : u ∈ Ioo (0 : ℝ) 1) :
    (-log u) * (-log (1 - u)) ≤ 1 := by
  have h (v : ℝ) (hv : 0 < v) : -log v ≤ (1 - v) / v := by
    have ht := log_le_sub_one_of_pos (inv_pos.mpr hv)
    rw [log_inv] at ht
    rwa [sub_div, div_self hv.ne', one_div]
  have hr := complement_mem hu
  refine (mul_le_mul (h u hu.1) (h (1 - u) hr.1)
    (neg_nonneg.mpr (log_nonpos hr.1.le hr.2.le)) (div_nonneg hr.1.le hu.1.le)).trans ?_
  rw [sub_sub_cancel, div_mul_div_comm, mul_comm,
    div_self (by have := hu.1; have := hr.1; positivity)]

private theorem power_cost (hu : u ∈ Ioo (0 : ℝ) 1) (_hb : 0 < b) (hb1 : b ≤ 1)
    (hk : 1 < k) :
    (1 - u) ^ b - (1 - u) ^ (k * b) ≤ (k - 1) * u := by
  let v := (1 - u) ^ b
  have hr := complement_mem hu
  have hv : 0 < v := rpow_pos_of_pos hr.1 _
  have h1 : 1 - u ≤ v := by simpa [v] using rpow_le_rpow_of_exponent_ge hr.1 hr.2.le hb1
  have h2 := log_le_sub_one_of_pos (inv_pos.mpr hv)
  rw [log_inv] at h2
  have h3 := mul_le_mul_of_nonneg_left h2 hv.le
  rw [mul_sub, mul_inv_cancel₀ hv.ne'] at h3
  have h4 := add_one_le_exp (log v * (k - 1))
  rw [show (1 - u) ^ (k * b) = v * exp (log v * (k - 1)) by
    rw [← rpow_def_of_pos hv, mul_comm v, ← rpow_add_one hv.ne', sub_add_cancel,
      show v = (1 - u) ^ b from rfl, ← rpow_mul hr.1.le, mul_comm b]]
  change v - _ ≤ _
  linarith [mul_le_mul_of_nonneg_left h4 hv.le,
    mul_le_mul_of_nonneg_left (show -(v * log v) ≤ u by linarith) (sub_nonneg.mpr hk.le)]

private theorem log_motion (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (ha : 1 / 2 ≤ a) (ha1 : a ≤ 1) (hb : 1 / 2 ≤ b) (hb1 : b ≤ 1) (hk : 1 < k)
    (he : (p ^ a - u ^ (k * a)) / a = ((1 - p) ^ b - (1 - u) ^ (k * b)) / b) :
    log p - log u ≤ 4 * (k - 1) := by
  have ha0 : 0 < a := by linarith
  have hb0 : 0 < b := by linarith
  rcases le_total p u with h|h
  · linarith [log_le_log hp.1 h]
  have hl := rpow_le_rpow (complement_mem hp).1.le (sub_le_sub_left h 1) hb0.le
  have hr := power_cost hu hb0 hb1 hk
  have hd := rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (show a ≤ k * a by nlinarith)
  have he' := (div_eq_div_iff ha0.ne' hb0.ne').mp he
  have H : p ^ a - u ^ a ≤ 2 * (k - 1) * u := by
    have ht := mul_le_mul_of_nonneg_right
      (show (1 - p) ^ b - (1 - u) ^ (k * b) ≤ (k - 1) * u by linarith) ha0.le
    have hh := mul_le_mul_of_nonneg_left ha1 (mul_nonneg (sub_nonneg.mpr hk.le) hu.1.le)
    have hg := mul_le_mul_of_nonneg_right hb (sub_nonneg.mpr
      (rpow_le_rpow hu.1.le h ha0.le))
    nlinarith [mul_le_mul_of_nonneg_right hd hb0.le]
  have hu' : u ≤ u ^ a := by simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le ha1
  have hlog := log_le_sub_one_of_pos (div_pos (rpow_pos_of_pos hp.1 a) (rpow_pos_of_pos hu.1 a))
  rw [log_div (rpow_pos_of_pos hp.1 _).ne' (rpow_pos_of_pos hu.1 _).ne',
    log_rpow hp.1, log_rpow hu.1, div_sub_one (rpow_pos_of_pos hu.1 _).ne'] at hlog
  have hq := hlog.trans (show (p ^ a - u ^ a) / u ^ a ≤ 2 * (k - 1) by
    rw [div_le_iff₀ (rpow_pos_of_pos hu.1 _)]
    nlinarith)
  nlinarith [mul_le_mul_of_nonneg_left ha (sub_nonneg.mpr (log_le_log hu.1 h))]

private theorem weighted_floor {l r : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1)
    (hl : 1 ≤ l) (hr : 1 ≤ r) (he : r = (1 - u) ^ (b - 1)) (hb : b ≤ 1) :
    (-log u) / 2 - (1 - b) ≤ l / (l + r) * (-log u) := by
  have hr0 : 0 < r := by linarith
  have h1 := log_le_sub_one_of_pos (inv_pos.mpr hr0)
  rw [log_inv] at h1
  have h2 := mul_le_mul_of_nonneg_left h1 hr0.le
  rw [mul_sub, mul_inv_cancel₀ hr0.ne'] at h2
  have h3 : 1 / 2 - log r ≤ l / (l + r) := by
    rw [le_div_iff₀ (by linarith : 0 < l + r)]
    nlinarith [mul_nonneg (log_nonneg hr) (show 0 ≤ l by linarith)]
  rw [show log r = (b - 1) * log (1 - u) by rw [he, log_rpow (complement_mem hu).1]] at h3
  linarith [mul_le_mul_of_nonneg_right h3 (neg_nonneg.mpr (log_nonpos hu.1.le hu.2.le)),
    mul_le_mul_of_nonneg_left (log_pair hu) (sub_nonneg.mpr hb)]

private theorem depth_floor (hs : 1 / 2 ≤ s) (ha : s ≤ a) (hb : s ≤ b)
    (hk : 1 < k) (ha1 : k * a ≤ 1) (hb1 : k * b ≤ 1)
    (hu : u ∈ Ioo (0 : ℝ) 1) (_hc : 0 < c)
    (he : 2 * c = 1 + k * s * (tail (k * b) (1 - u) - tail (k * a) u)) :
    -log c - 2 * (1 - s) ≤ -log u := by
  have hs0 : 0 < s := by linarith
  have hk0 : 0 < k := by linarith
  have hka : s ≤ k * a := by nlinarith
  have hkb : s ≤ k * b := by nlinarith
  have ha0 := hs0.trans_le hka
  have hb0 := hs0.trans_le hkb
  have h1 := rpow_one_add_le_one_add_mul_self (s := -u) (by linarith [hu.2]) hb0.le hb1
  rw [← sub_eq_add_neg] at h1
  have h2 : u ≤ u ^ (k * a) := by simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le ha1
  have h3 : u ≤ tail (k * b) (1 - u) := by
    rw [tail, ite_eq_right hb0.ne', le_div_iff₀ hb0]
    linarith
  have h4 : u ≤ 1 / (k * a) - tail (k * a) u := by
    rw [tail, ite_eq_right ha0.ne', ← sub_div, le_div_iff₀ ha0]
    nlinarith [hu.1]
  have h5 : k * s * (1 / (k * a)) ≤ 1 := by
    rw [← mul_div_assoc, mul_one, div_le_one ha0]
    nlinarith
  have h6 : s * u ≤ c := by
    have h7 := mul_le_mul_of_nonneg_left h3 (by positivity : 0 ≤ k * s)
    have h8 := mul_le_mul_of_nonneg_left h4 (by positivity : 0 ≤ k * s)
    linarith [mul_le_mul_of_nonneg_right (show s ≤ k * s by nlinarith) hu.1.le]
  have hlog := log_le_log (mul_pos hs0 hu.1) h6
  rw [log_mul hs0.ne' hu.1.ne'] at hlog
  have h := log_le_sub_one_of_pos (inv_pos.mpr hs0)
  rw [log_inv, ← one_div, div_sub_one hs0.ne'] at h
  have hh : (1 - s) / s ≤ 2 * (1 - s) := by
    rw [div_le_iff₀ hs0]
    nlinarith
  linarith

private theorem lift_side (hs : 1 / 2 ≤ s) (ha : s ≤ a) (hb : s ≤ b)
    (hk : 1 < k) (ha1 : k * a ≤ 1) (hb1 : k * b ≤ 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) (hc : 0 < c)
    (he : 2 * c = 1 + k * s * (tail (k * b) (1 - u) - tail (k * a) u))
    (hm : (p ^ a - u ^ (k * a)) / a = ((1 - p) ^ b - (1 - u) ^ (k * b)) / b) :
    (k - 1) * (s * (-log c) / 2 - 6 * (1 - s)) ≤
      u ^ (k * a - 1) / (u ^ (k * a - 1) + (1 - u) ^ (k * b - 1)) *
        (log (p ^ (a - 1)) - log (u ^ (k * a - 1))) := by
  have h0 : 0 < s := by linarith
  have ha' : a ≤ 1 := by nlinarith
  have hb' : b ≤ 1 := by nlinarith
  have hs' := ha.trans ha'
  have hd := depth_floor hs ha hb hk ha1 hb1 hu hc he
  have hlog := log_motion hp hu (hs.trans ha) ha' (hs.trans hb) hb' hk hm
  let l := u ^ (k * a - 1)
  let r := (1 - u) ^ (k * b - 1)
  let w := l / (l + r)
  have hl : 1 ≤ l := by
    simpa [l] using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (sub_nonpos.mpr ha1)
  have hr : 1 ≤ r := by
    simpa [r] using rpow_le_rpow_of_exponent_ge (complement_mem hu).1
      (complement_mem hu).2.le (sub_nonpos.mpr hb1)
  have hw : 0 ≤ w := div_nonneg (by linarith) (by linarith)
  have hw' : w ≤ 1 := (div_le_one (by linarith : 0 < l + r)).mpr (by linarith)
  have hw0 : 0 ≤ w * (-log u) := mul_nonneg hw (neg_nonneg.mpr (log_nonpos hu.1.le hu.2.le))
  have hw1 : (-log c) / 2 - 2 * (1 - s) ≤ w * (-log u) := by
    have h := weighted_floor hu hl hr rfl hb1
    unfold w
    linarith [show s ≤ k * b by nlinarith]
  have h2 : s * (-log c) / 2 - 2 * (1 - s) ≤ a * (w * (-log u)) := by
    nlinarith [mul_le_mul_of_nonneg_left hw1 h0.le, mul_le_mul_of_nonneg_right ha hw0]
  have h3 := mul_le_mul_of_nonneg_left h2 (sub_nonneg.mpr hk.le)
  have h4 : w * (1 - a) ≤ 1 - s :=
    (mul_le_of_le_one_left (sub_nonneg.mpr ha') hw').trans (by linarith)
  have h5 := mul_le_mul_of_nonneg_left hlog (mul_nonneg hw (sub_nonneg.mpr ha'))
  have h6 := mul_le_mul_of_nonneg_right h4 (show 0 ≤ 4 * (k - 1) by linarith)
  change _ ≤ w * _
  rw [log_rpow hp.1, log_rpow hu.1]
  linarith

def liftFit (k : ℝ) (q : Chart) : Chart :=
  ((q.1.1, k * q.1.2), k * q.2.1, k * q.2.2)

private theorem lift_mem {q : Chart} (hq : q ∈ centered m (fun _ ↦ true))
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hk : 1 < k)
    (hl : k * q.2.1 ≤ 1) (hr : k * q.2.2 ≤ 1) :
    liftFit k q ∈ centered m (fun _ ↦ true) := by
  have hk0 : 0 < k := by linarith
  exact ⟨⟨mul_pos hk0 hq.1.1, ⟨by change -1 ≤ k * q.2.1; nlinarith, hl⟩,
    ⟨by change -1 ≤ k * q.2.2; nlinarith, hr⟩⟩, ⟨hq.2.1.1, trivial⟩, trivial, trivial⟩

private theorem lift_point (hS : 0 < S) (hs : 1 / 2 ≤ s) (ha : s ≤ a) (hb : s ≤ b)
    (hk : 1 < k) (ha1 : k * a ≤ 1) (hb1 : k * b ≤ 1)
    (hx : x ∈ Ioo (m - S) (m + S)) (hq : 0 < density x ((m, S * s), a, b)) :
    let q : Chart := ((m, S * s), a, b)
    0 < density x (liftFit k q) ∧
    (k - 1) * (-s * common m S x - 13 * (1 - s)) ≤
      log (density x (liftFit k q)) - log (density x q) := by
  intro q
  have hs0 : 0 < s := by linarith
  have ha0 := hs0.trans_le ha
  have hb0 := hs0.trans_le hb
  have hk0 : 0 < k := by linarith
  have ha' : a < 1 := by nlinarith
  have hb' : b < 1 := by nlinarith
  have hd : q ∈ centered m (fun _ ↦ true) :=
    ⟨⟨mul_pos hS hs0, ⟨by change -1 ≤ a; linarith, ha'.le⟩,
      ⟨by change -1 ≤ b; linarith, hb'.le⟩⟩, ⟨rfl, trivial⟩, trivial, trivial⟩
  have hd' := (lift_mem hd ha0 hb0 hk ha1 hb1).1
  obtain ⟨hl, hr⟩ := (density_pos_iff hd.1).mp hq
  have hL := hl.imp_right fun h ↦ h.resolve_right fun h' ↦ ha'.ne h'.2
  have hR := hr.imp_right fun h ↦ h.resolve_right fun h' ↦ hb'.ne h'.2
  obtain ⟨p, hp, hp'⟩ := interior_witness hd.1 hL hR
  obtain ⟨u, hu, hu'⟩ := interior_witness hd' (x := x)
    (Or.inr (by
      change m - x < k * (S * s) / (k * a)
      rw [mul_div_mul_left _ _ hk0.ne']
      exact hL.resolve_left ha0.not_ge))
    (Or.inr (by
      change x - m < k * (S * s) / (k * b)
      rw [mul_div_mul_left _ _ hk0.ne']
      exact hR.resolve_left hb0.not_ge))
  have h1 := density_on hd.1 hp
  have h2 := density_on hd' hu
  rw [hp'] at h1
  rw [hu'] at h2
  rw [h1, h2]
  refine ⟨weight_pos hd' hu, ?_⟩
  simp only [physical, q, liftFit] at hp' hu'
  have he : (p ^ a - u ^ (k * a)) / a = ((1 - p) ^ b - (1 - u) ^ (k * b)) / b := by
    have h := mul_left_cancel₀ (mul_pos hS hs0).ne'
      (show S * s * (tail b (1 - p) - tail a p) =
        S * s * (k * (tail (k * b) (1 - u) - tail (k * a) u)) by linarith)
    have hka := mul_pos hk0 ha0
    have hkb := mul_pos hk0 hb0
    simp [tail, ha0.ne', hb0.ne', hka.ne', hkb.ne'] at h
    field_simp at h ⊢
    linarith
  have hc := coord_mem false hS hx
  let c := coord false m S x
  have hcl : 2 * c = 1 + k * s * (tail (k * b) (1 - u) - tail (k * a) u) := by
    simp [c, coord, orient]
    field_simp
    linarith
  have hleft := lift_side hs ha hb hk ha1 hb1 hp hu hc.1 hcl he
  have hright := lift_side hs hb ha hk hb1 ha1 (complement_mem hp) (complement_mem hu)
    (complement_mem hc).1 (by rw [sub_sub_cancel]; unfold c at hcl; linarith)
    (by rw [sub_sub_cancel, sub_sub_cancel]; exact he.symm)
  rw [sub_sub_cancel] at hright
  have h3 := hp.1
  have h4 := (complement_mem hp).1
  have h5 := hu.1
  have h6 := (complement_mem hu).1
  have ht := tangent (rpow_pos_of_pos h5 (k * a - 1)) (rpow_pos_of_pos h6 (k * b - 1))
    (rpow_pos_of_pos h3 (a - 1)) (rpow_pos_of_pos h4 (b - 1))
  rw [add_div, mul_div_right_comm, mul_div_right_comm ((1 - u) ^ (k * b - 1))] at ht
  rw [add_comm ((1 - u) ^ (k * b - 1)) (u ^ (k * a - 1))] at hright
  simp only [q, liftFit, weight, log_inv]
  rw [log_mul (show k * (S * s) ≠ 0 by positivity) (by positivity),
    log_mul (show S * s ≠ 0 by positivity) (by positivity),
    log_mul hk0.ne' (by positivity), common_eq]
  linarith [log_le_sub_one_of_pos hk0]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω} {n : ℕ}

/-- Necessary score inequality for a centered global maximizer strictly
below both upper faces, with endpoints inside the true support. -/
theorem interior_score (hS : 0 < S) (hn : 0 < n)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    {q : Chart} (hq : maxFit y m q n w)
    (hs : 1 / 2 ≤ q.1.2 / S) (ha : q.1.2 / S ≤ q.2.1) (hb : q.1.2 / S ≤ q.2.2)
    (ha1 : q.2.1 < 1) (hb1 : q.2.2 < 1) :
    -(q.1.2 / S) * normalizedScore y (common m S) n w ≤ 13 * localScale S n q := by
  let s := q.1.2 / S
  have hs0 : 0 < q.1.2 / S := by linarith
  have ha0 := hs0.trans_le ha
  have hb0 := hs0.trans_le hb
  let k := 1 / max q.2.1 q.2.2
  have hm0 : 0 < max q.2.1 q.2.2 := lt_max_of_lt_left ha0
  have hk : 1 < k := (one_lt_div hm0).mpr (max_lt ha1 hb1)
  have he : k * max q.2.1 q.2.2 = 1 := div_mul_cancel₀ _ hm0.ne'
  have hk0 : 0 < k := by linarith
  have hka := (mul_le_mul_of_nonneg_left (le_max_left q.2.1 q.2.2) hk0.le).trans_eq he
  have hkb := (mul_le_mul_of_nonneg_left (le_max_right q.2.1 q.2.2) hk0.le).trans_eq he
  have ht : param m S ∈ centered m (fun _ ↦ true) := ⟨mem m hS, ⟨rfl, trivial⟩, trivial, trivial⟩
  have hp := (full_compare y hq.1 hq.2 ht (fun i ↦
    (pos hS).mpr ⟨(hx i).1.le, (hx i).2.le⟩)).1
  have heq : ((m, S * s), q.2.1, q.2.2) = q := by
    have hm : q.1.1 = m := hq.1.2.1.1
    unfold s
    rw [mul_div_cancel₀ _ hS.ne', ← hm]
  have hr (i : Fin n) := lift_point hS hs ha hb hk hka hkb (hx i)
    (by rw [heq]; exact hp i)
  change ∀ i : Fin n, 0 < density (y.obs i w) (liftFit k ((m, S * s), q.2.1, q.2.2)) ∧
    (k - 1) * (-s * common m S (y.obs i w) - 13 * (1 - s)) ≤
      log (density (y.obs i w) (liftFit k ((m, S * s), q.2.1, q.2.2))) -
      log (density (y.obs i w) ((m, S * s), q.2.1, q.2.2)) at hr
  rw [heq] at hr
  have hle := (full_compare y hq.1 hq.2 (lift_mem hq.1 ha0 hb0 hk hka hkb)
    (fun i ↦ (hr i).1)).2
  rw [gain, gain, Real.log_prod (fun i _ ↦ (hr i).1.ne'), Real.log_prod (fun i _ ↦ (hp i).ne'),
    add_le_add_iff_right] at hle
  have hsum := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ (hr i).2
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_sub_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    Fin.sum_univ_eq_sum_range (fun i ↦ common m S (y.obs i w))] at hsum
  have h := nonpos_of_mul_nonpos_right (hsum.trans (sub_nonpos.mpr hle)) (sub_pos.mpr hk)
  have hn0 : 0 < √(n : ℝ) := by positivity
  rw [normalizedScore, smul_eq_mul, localScale]
  apply le_of_mul_le_mul_left _ hn0
  rw [show √(n : ℝ) * (-(q.1.2 / S) * ((√(n : ℝ))⁻¹ *
    ∑ i ∈ Finset.range n, common m S (y.obs i w))) =
    -s * ∑ i ∈ Finset.range n, common m S (y.obs i w) by unfold s; field_simp]
  unfold s at *
  nlinarith [congrArg (fun t ↦ t * (1 - q.1.2 / S)) (sq_sqrt (Nat.cast_nonneg n))]

variable [IsProbabilityMeasure P]

/-- Positive physical spacing limits put both fitted endpoints inside
truth. A negative limiting score then forces at least one upper face. -/
theorem negative_boundary (hS : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < e.1 → 0 < e.2 → z < 0 →
      ∀ᶠ j in atTop, (q (N j) w).2.1 = 1 ∨ (q (N j) w).2.2 = 1 := by
  filter_upwards [negative_endpoints y hS q hf, regular_sample y false hS,
    Strong.consistent (mem m hS) y, hf] with w hw hx hc hfit N hn e z he hz hl hr hneg
  have ht : param m S ∈ centered m (fun _ ↦ true) := ⟨mem m hS, ⟨rfl, trivial⟩, trivial, trivial⟩
  let Q := fun j ↦ q (N j) w
  have hq : Tendsto Q atTop (𝓝 (param m S)) := (hc (fun n ↦ q n w) (fun _ ↦ 0)
    tendsto_const_nhds (by
      filter_upwards [hfit] with n h
      exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩)).comp hn.tendsto_atTop
  have hs : Tendsto (fun j ↦ (Q j).1.2 / S) atTop (𝓝 1) := by
    simpa [param, div_self hS.ne'] using hq.fst_nhds.snd_nhds.div_const S
  have ha : Tendsto (fun j ↦ (Q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have hb : Tendsto (fun j ↦ (Q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  have H := hw N hn e z he hz hneg
  have hbad := (H.fst_nhds.const_mul 13).eventually_lt (hs.neg.mul hz)
    (show (13 : ℝ) * 0 < -1 * z by linarith)
  filter_upwards [hn.tendsto_atTop.eventually hfit,
    hn.tendsto_atTop.eventually (eventually_gt_atTop 0),
    hs.eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1)),
    ha.eventually (lt_mem_nhds zero_lt_one), hb.eventually (lt_mem_nhds zero_lt_one),
    H.snd_nhds.fst_nhds.eventually (lt_mem_nhds hl),
    H.snd_nhds.snd_nhds.eventually (lt_mem_nhds hr), hbad] with j hj hn' hs' ha' hb' hL hR hgt
  have h0 : 0 < (N j : ℝ) := by positivity
  have aux {a : ℝ} (h : 0 < a) (h' : 0 < (N j : ℝ) * (S - (Q j).1.2 / a)) :
      (Q j).1.2 / S ≤ a := by
    rw [div_le_iff₀ hS, mul_comm]
    exact ((div_lt_iff₀ h).mp (sub_pos.mp (pos_of_mul_pos_right h' h0.le))).le
  by_contra! hnq
  exact hgt.not_ge (interior_score y hS hn' hx.1 hj hs'.le (aux ha' hL) (aux hb' hR)
    (hj.1.1.2.1.2.lt_of_ne hnq.1) (hj.1.1.2.2.2.lt_of_ne hnq.2))

/-- The larger inward spacing identifies the shape held at one. -/
theorem negative_choice (hS : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < e.1 → 0 < e.2 → z < 0 → ∀ b : Bool, pick (!b) e < pick b e →
      ∀ᶠ j in atTop, shape b (q (N j) w) = 1 ∧ shape (!b) (q (N j) w) < 1 := by
  filter_upwards [negative_boundary y hS q hf, negative_shapes y hS q hf, hf]
    with w hw hs ht N hn e z he hz hl hr hneg b hb
  have h := (hs N hn e z he hz hneg).2
  have h' := hw N hn e z he hz hl hr hneg
  have hfit := hn.tendsto_atTop.eventually ht
  cases b
  · have hp : 0 < (e.1 - e.2) / S := div_pos (sub_pos.mpr hb) hS
    filter_upwards [h.eventually (lt_mem_nhds hp), h', hfit] with j hj hj' hk
    have hlt := sub_pos.mp (pos_of_mul_pos_right hj (Nat.cast_nonneg _))
    have hu := hk.1.1.2.1.2
    exact ⟨hj'.resolve_right (hlt.trans_le hu).ne, hlt.trans_le hu⟩
  · have hp : (e.1 - e.2) / S < 0 := div_neg_of_neg_of_pos (sub_neg.mpr hb) hS
    filter_upwards [h.eventually (gt_mem_nhds hp), h', hfit] with j hj hj' hk
    have hlt := sub_neg.mp (neg_of_mul_neg_right hj (Nat.cast_nonneg _))
    have hu := hk.1.1.2.2.2
    exact ⟨hj'.resolve_left (hlt.trans_le hu).ne, hlt.trans_le hu⟩

end Asymptotics.FKMLGlobal.Uniform
