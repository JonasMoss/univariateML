module
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.Real.Sqrt
import Mathlib.Algebra.Order.BigOperators.Ring.Finset
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Double Pareto, simultaneous exclusion of distant knots

Use the signed exponential spacing coordinates of the double Pareto face
report (2026-12-13), equations (4)–(6). The first spacing, indexed zero in
the report, drops out of this comparison. Here `e i` denotes spacing i+1.
A weighted Cauchy bound handles all knot fractions at once, including the
opposite face. It avoids splitting the proof according to the limit of m/n.

## Deviations

Pathwise recovery assumes a strict limiting winner. Its almost-sure
uniqueness, the distribution of the ordered
sample and the joint law with the regular score are separate obligations.
-/

@[expose] public section
open Filter Real Finset
namespace Asymptotics.DPKnot

/-- Distance removed from the right sum through knot m. -/
noncomputable def mass (e : ℕ → ℝ) (m : ℕ) : ℝ := ∑ i ∈ range m, e i

/-- First weighted spacing sum A. -/
noncomputable def first (e : ℕ → ℝ) (m : ℕ) : ℝ :=
  ∑ i ∈ range m, (i + 1 : ℝ) * e i

/-- Second weighted spacing sum C. -/
noncomputable def second (e : ℕ → ℝ) (m : ℕ) : ℝ :=
  ∑ i ∈ range m, (i + 1 : ℝ) ^ 2 * e i

/-- Full left distance sum L. -/
noncomputable def left (e : ℕ → ℝ) (n m : ℕ) : ℝ :=
  ∑ i ∈ range m, (i + 1 : ℝ) * e i / (n - (i + 1 : ℝ))

variable {e : ℕ → ℝ} {n m : ℕ}

/-- A² ≤ L(nA − C), with no asymptotic error term. -/
theorem weighted_cauchy (he : ∀ i, 0 ≤ e i) (hm : m < n) :
    first e m ^ 2 ≤ left e n m * (n * first e m - second e m) := by
  have hd : ∀ i ∈ range m, 0 < (n : ℝ) - (i + 1 : ℝ) := by
    intro i hi
    apply sub_pos.mpr
    exact_mod_cast Nat.lt_of_le_of_lt (mem_range.mp hi) hm
  unfold first left second
  rw [mul_sum, ← sum_sub_distrib]
  refine sum_sq_le_sum_mul_sum_of_sq_le_mul _ (fun i hi ↦ ?_) (fun i hi ↦ ?_) ?_
  · exact div_nonneg (mul_nonneg (by positivity) (he i)) (hd i hi).le
  · simpa only [show (n : ℝ) * ((i + 1 : ℝ) * e i) - (i + 1 : ℝ) ^ 2 * e i =
      ((i + 1 : ℝ) * e i) * (n - (i + 1 : ℝ)) by ring] using
      mul_nonneg (mul_nonneg (show 0 ≤ (i + 1 : ℝ) by positivity) (he i)) (hd i hi).le
  · intro i hi
    have h := hd i hi
    apply le_of_eq
    field_simp

variable {N M L B A C x : ℝ}

/-- A free-rate profile competitive with the matching face. -/
theorem free_bound (hL : 0 ≤ L) (hB : 0 ≤ B) (hM : B ≤ M)
    (hc : sqrt L + sqrt (M - B) ≤ sqrt M) :
    L * (4 * M - 3 * B) ≤ B ^ 2 := by
  have hR := sub_nonneg.mpr hM
  have hpos := sqrt_nonneg (M - B)
  have hle : sqrt (M - B) ≤ sqrt M := sqrt_le_sqrt (by linarith)
  have h1 : 4 * M - 3 * B ≤ (sqrt M + sqrt (M - B)) ^ 2 := by
    nlinarith [sq_sqrt hR, sq_sqrt (hB.trans hM), mul_le_mul_of_nonneg_right hle hpos]
  have h2 : sqrt L * (sqrt M + sqrt (M - B)) ≤ B := by
    have hh := mul_le_mul_of_nonneg_right (show sqrt L ≤ sqrt M - sqrt (M - B)
      by linarith) (add_nonneg (sqrt_nonneg M) hpos)
    nlinarith [sq_sqrt hR, sq_sqrt (hB.trans hM)]
  have h3 := pow_le_pow_left₀ (by positivity) h2 2
  rw [mul_pow, sq_sqrt hL] at h3
  exact (mul_le_mul_of_nonneg_left h1 hL).trans h3

/-- Held surviving rate. The logarithmic penalty is bounded below by
x/(1+x), leading to a sharper necessary condition than for free rates. -/
theorem held_bound (hx : 0 ≤ x) (hN : 0 ≤ N) (hB : 0 ≤ B)
    (hL : L = N * x ^ 2 / (1 + x)) (hc : N * (log (1 + x) + x / (1 + x)) ≤ B) :
    L * (4 * N - 3 * B) ≤ B ^ 2 := by
  have hp : 0 < 1 + x := by positivity
  have hlog : x / (1 + x) ≤ log (1 + x) := by
    refine le_trans ?_ (one_sub_inv_le_log_of_pos hp)
    field_simp
    linarith
  have h1 : 2 * N * x / (1 + x) ≤ B := by
    rw [show 2 * N * x / (1 + x) = N * (x / (1 + x) + x / (1 + x)) by ring]
    exact (mul_le_mul_of_nonneg_left (add_le_add_left hlog _) hN).trans hc
  have h2 := pow_le_pow_left₀ (by positivity) h1 2
  have hL0 : 0 ≤ L := by rw [hL]; positivity
  calc
    L * (4 * N - 3 * B) ≤ L * (4 * N - 2 * (2 * N * x / (1 + x))) :=
      mul_le_mul_of_nonneg_left (by linarith) hL0
    _ = (2 * N * x / (1 + x)) ^ 2 := by rw [hL]; field_simp; ring
    _ ≤ _ := h2

/-- A single finite-sample witness against either competitive comparison.
The constants have slack so ordinary strong laws suffice. -/
theorem exclude_rank (hm : 0 < M) (hmn : M ≤ N) (hL : 0 ≤ L)
    (hA : 0.49 * M ^ 2 ≤ A) (hC : 0.60 * M * A ≤ C)
    (hB : 0 ≤ B) (hb : B ≤ 1.01 * M) (hcs : A ^ 2 ≤ L * (N * A - C))
    (r : ℝ) (hr : 0.99 * N ≤ r) : B ^ 2 < L * (4 * r - 3 * B) := by
  have ha : 0 < A := lt_of_lt_of_le (by positivity) hA
  have h1 : B ^ 2 ≤ 2.1 * A := by nlinarith [pow_le_pow_left₀ hB hb 2]
  have h2 : A ≤ L * (N - 0.60 * M) := by
    apply le_of_mul_le_mul_right _ ha
    calc
      A * A = A ^ 2 := by ring
      _ ≤ _ := hcs
      _ ≤ L * (N * A - 0.60 * M * A) :=
        mul_le_mul_of_nonneg_left (by linarith) hL
      _ = _ := by ring
  have hl : 0 < L := lt_of_le_of_ne hL (by rintro rfl; simp at h2; linarith)
  exact h1.trans_lt ((mul_le_mul_of_nonneg_left h2 (by norm_num : (0:ℝ) ≤ 2.1)).trans_lt
    (by rw [mul_left_comm]; exact mul_lt_mul_of_pos_left (by linarith) hl))


open Topology

/-- A sequence eventually nonincreasing is eventually below a line of
any strictly positive slope. -/
private theorem small_of_step (f : ℕ → ℝ)
    (h : ∀ᶠ k in atTop, f (k + 1) ≤ f k) :
    ∀ᶠ k in atTop, f k ≤ 0.001 * (k : ℝ) := by
  obtain ⟨K,hK⟩ := eventually_atTop.mp h
  have hh : ∀ k ≥ K, f k ≤ f K := by
    intro k hk
    induction k, hk using Nat.le_induction with
    | base => exact le_rfl
    | succ k hk ih => exact (hK k hk).trans ih
  filter_upwards [eventually_ge_atTop K,
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (1000 * f K))]
      with k hk hk'
  exact (hh k hk).trans (by linarith)

/-- Summation by parts with explicit slack. The only asymptotic assumption
is the ordinary strong law along the chosen spacing path. -/
theorem weighted_bounds
    (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) :
    ∀ᶠ m : ℕ in atTop, 0.999 * (m : ℝ) ≤ mass e m ∧ mass e m ≤ 1.001 * (m : ℝ) ∧
      0.49 * (m : ℝ) ^ 2 ≤ first e m ∧ 0.60 * (m : ℝ) * first e m ≤ second e m := by
  have h0 : ∀ᶠ m : ℕ in atTop, 1000 ≤ (m : ℝ) ∧
      0.999 * (m : ℝ) ≤ mass e m ∧ mass e m ≤ 1.001 * (m : ℝ) := by
    filter_upwards [tendsto_natCast_atTop_atTop.eventually
        (eventually_ge_atTop (1000 : ℝ)), h.eventually (lt_mem_nhds (by norm_num : (0.999:ℝ) < 1)),
        h.eventually (gt_mem_nhds (by norm_num : (1:ℝ) < 1.001))] with m hm ha hb
    have hp : 0 < (m : ℝ) := by linarith
    exact ⟨hm, ((lt_div_iff₀ hp).mp ha).le, ((div_lt_iff₀ hp).mp hb).le⟩
  let D (m : ℕ) := (m : ℝ) * mass e m - first e m
  let F (m : ℕ) := (m : ℝ) ^ 2 * mass e m - second e m
  have hd (m : ℕ) : D (m + 1) = D m + mass e m := by
    simp only [D, first, mass, sum_range_succ, Nat.cast_add, Nat.cast_one]
    ring
  have hf (m : ℕ) : F (m + 1) = F m + (2 * (m : ℝ) + 1) * mass e m := by
    simp only [F, second, mass, sum_range_succ, Nat.cast_add, Nat.cast_one]
    ring
  have hlu := small_of_step (fun m ↦ D m - 0.502 * (m : ℝ) ^ 2) (by
    filter_upwards [h0] with m hm
    rw [hd, Nat.cast_add, Nat.cast_one]
    linarith [hm.1, hm.2.2])
  have hll := small_of_step (fun m ↦ 0.498 * (m : ℝ) ^ 2 - D m) (by
    filter_upwards [h0] with m hm
    rw [hd, Nat.cast_add, Nat.cast_one]
    linarith [hm.1, hm.2.1])
  have hfu := small_of_step (fun m ↦ F m - 0.67 * (m : ℝ) ^ 3) (by
    filter_upwards [h0] with m hm
    rw [hf, Nat.cast_add, Nat.cast_one]
    have hbound := mul_le_mul_of_nonneg_left hm.2.2
      (show 0 ≤ 2 * (m : ℝ) + 1 by positivity)
    linarith [hm.1, sq_nonneg (m : ℝ)])
  filter_upwards [h0, hlu, hll, hfu] with m hm hu hl hv
  have hml := mul_le_mul_of_nonneg_left hm.2.1 (Nat.cast_nonneg m)
  have hmu := mul_le_mul_of_nonneg_left hm.2.2 (Nat.cast_nonneg m)
  have hsq : (m : ℝ) ≤ (m : ℝ) ^ 2 := by nlinarith [hm.1]
  have hcu : (m : ℝ) ^ 2 ≤ (m : ℝ) ^ 3 := by
    nlinarith [mul_le_mul_of_nonneg_left hsq (Nat.cast_nonneg m)]
  dsimp [D, F] at hu hl hv
  have hup : first e m ≤ 0.51 * (m : ℝ) ^ 2 := by linarith [hm.1]
  refine ⟨hm.2.1, hm.2.2, by linarith [hm.1], ?_⟩
  linarith [mul_le_mul_of_nonneg_left hup (Nat.cast_nonneg m),
    mul_le_mul_of_nonneg_left hm.2.1 (sq_nonneg (m : ℝ)), hm.1]

/-- There is one path-dependent rank K beyond which *every* knot loses
against the matching face, simultaneously for both profiles and all n.
In particular the opposite face is covered when m=n−1. -/
theorem localization (he : ∀ i, 0 ≤ e i)
    (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) :
    ∃ K : ℕ, ∀ n m : ℕ, K ≤ m → m < n →
      (sqrt (mass e (n - 1)) < sqrt (left e n m) + sqrt (mass e (n - 1) - mass e m)) ∧
      ∀ x : ℝ, 0 ≤ x → left e n m = n * x ^ 2 / (1 + x) →
        mass e m < n * (log (1 + x) + x / (1 + x)) := by
  obtain ⟨K,hK⟩ := eventually_atTop.mp (weighted_bounds h)
  refine ⟨max K 1000, ?_⟩
  intro n m hk hm
  obtain ⟨hk,hd⟩ := max_le_iff.mp hk
  have hd' : (1000 : ℝ) ≤ m := by exact_mod_cast hd
  have hmn : (m : ℝ) ≤ n := by exact_mod_cast hm.le
  have hm' : m ≤ n-1 := by omega
  obtain ⟨hb, hb', ha, hc⟩ := hK m hk
  have hl : 0 ≤ left e n m := by
    unfold left
    refine sum_nonneg fun i hi ↦ div_nonneg (mul_nonneg (by positivity) (he i)) ?_
    apply sub_nonneg.mpr
    exact_mod_cast (Nat.lt_of_le_of_lt (mem_range.mp hi) hm).le
  have hR : mass e m ≤ mass e (n - 1) :=
    sum_le_sum_of_subset_of_nonneg (range_mono hm') (fun i _ _ ↦ he i)
  have hb0 : 0 ≤ mass e m := by linarith
  have hex := exclude_rank (N := (n : ℝ)) (M := (m : ℝ)) (L := left e n m)
    (B := mass e m) (A := first e m) (C := second e m)
    (by linarith) hmn hl ha hc hb0 (by linarith) (weighted_cauchy he hm)
  constructor
  · by_contra! hle
    have ht := (hK (n - 1) (hk.trans hm')).1
    rw [Nat.cast_sub (by omega : 1 ≤ n), Nat.cast_one] at ht
    exact (hex (r := mass e (n - 1)) (by linarith)).not_ge (free_bound hl hb0 hR hle)
  · intro x hx hx'
    by_contra! hle
    exact (hex (r := (n : ℝ)) (by linarith)).not_ge
      (held_bound hx (Nat.cast_nonneg n) hb0 hx' hle)

#print axioms localization


/-- Limiting log-likelihood gain over the matching face. -/
noncomputable def gain (e : ℕ → ℝ) (m : ℕ) := mass e m - 2 * sqrt (first e m)

@[simp] theorem gain_zero (e : ℕ → ℝ) : gain e 0 = 0 := by simp [gain, mass, first]

/-- The limiting gain cannot compete outside a finite set of indices. -/
theorem gain_tail (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) :
    ∀ᶠ m in atTop, gain e m < 0 := by
  filter_upwards [weighted_bounds h, eventually_gt_atTop 0] with m hw hm
  have hm' : 0 < (m : ℝ) := by exact_mod_cast hm
  have ht : 0.7 * (m : ℝ) ≤ sqrt (first e m) :=
    (le_sqrt (by positivity) (by linarith [hw.2.2.1, sq_nonneg (m : ℝ)])).mpr
      (by linarith [hw.2.2.1])
  unfold gain
  linarith [hw.2.1]

/-- The limiting random optimization attains its maximum on any path
obeying the ordinary law of large numbers. -/
theorem gain_attains (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) :
    ∃ M : ℕ, ∀ m : ℕ, gain e m ≤ gain e M := by
  obtain ⟨K,hK⟩ := eventually_atTop.mp (gain_tail h)
  have hz : 0 ∈ range (K + 1) := mem_range.mpr (Nat.succ_pos K)
  obtain ⟨M, _, hM⟩ := (range (K + 1)).exists_max_image (gain e) ⟨0, hz⟩
  refine ⟨M, fun m ↦ ?_⟩
  rcases le_or_gt m K with hm | hm
  · exact hM m (mem_range.mpr (Nat.lt_succ_iff.mpr hm))
  · exact (show gain e m ≤ gain e 0 by rw [gain_zero]; exact (hK m hm.le).le).trans (hM 0 hz)

/-- Index one (the second sample knot) always loses. If it reaches the
face benchmark, then the next spacing gives a strictly better fit. -/
theorem second_knot_loses (h₁ : 0 < e 0) (h₂ : 0 < e 1) :
    gain e 1 < gain e 0 ∨ gain e 1 < gain e 2 := by
  rw [gain_zero]
  have h1 : gain e 1 = e 0 - 2 * sqrt (e 0) := by simp [gain, mass, first]
  have h2 : gain e 2 = e 0 + e 1 - 2 * sqrt (e 0 + 2 * e 1) := by
    norm_num [gain, mass, first, sum_range_succ]
  rw [h1, h2]
  apply or_iff_not_imp_left.mpr
  intro h
  have hrt : 2 ≤ sqrt (e 0) := by
    apply le_of_mul_le_mul_right _ (sqrt_pos.mpr h₁)
    nlinarith [sq_sqrt h₁.le]
  have hu : sqrt (e 0 + 2 * e 1) < sqrt (e 0) + e 1 / 2 := by
    apply (sqrt_lt (by positivity) (by positivity)).mpr
    nlinarith [sq_sqrt h₁.le, mul_le_mul_of_nonneg_right hrt h₂.le,
      sq_pos_of_pos h₂]
  linarith

#print axioms gain_attains
#print axioms second_knot_loses


/-! ### Fixed knots and transfer

Here n indexes a sample of size n+1 so that its full right sum is exactly
`mass e n`. The free-rate comparison uses Q₀ − Qₘ, which selects the same
maximizers as the log profile, with the same limiting gain.
-/

noncomputable def freeScore (e : ℕ → ℝ) (n m : ℕ) :=
  mass e m - (left e (n + 1) m + 2 * sqrt (left e (n + 1) m * (mass e n - mass e m)))

/-- n+1 times the inverse of the escaping rate when the other rate is held. -/
noncomputable def heldWidth (e : ℕ → ℝ) (n m : ℕ) :=
  let z := left e (n + 1) m
  z / 2 + sqrt ((z / 2) ^ 2 + ((n : ℝ) + 1) * z)

noncomputable def heldScore (e : ℕ → ℝ) (n m : ℕ) :=
  let w := heldWidth e n m / ((n : ℝ) + 1)
  mass e m - ((n : ℝ) + 1) * (log (1 + w) + w / (1 + w))

private theorem count_limit : Tendsto (fun n : ℕ ↦ (n : ℝ) + 1) atTop atTop :=
  tendsto_atTop_mono (fun _ ↦ le_add_of_nonneg_right zero_le_one) tendsto_natCast_atTop_atTop

theorem scaled_left (e : ℕ → ℝ) (m : ℕ) :
    Tendsto (fun n : ℕ ↦ ((n : ℝ) + 1) * left e (n + 1) m) atTop (𝓝 (first e m)) := by
  unfold left first
  simp only [mul_sum, Nat.cast_add, Nat.cast_one]
  apply tendsto_finsetSum
  intro i hi
  have h := tendsto_const_nhds (x := ((i : ℝ) + 1) * e i) |>.div
    (tendsto_const_nhds (x := (1:ℝ)) |>.sub
    ((tendsto_const_nhds (x := (i : ℝ) + 1)).div_atTop count_limit)) (by norm_num)
  rw [sub_zero, div_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop i] with n hn
  have hp : 0 < (n : ℝ) + 1 := by positivity
  have hl : 0 < ((n : ℝ) + 1) - ((i : ℝ) + 1) := by
    have : (i : ℝ) < n := by exact_mod_cast hn
    linarith
  dsimp
  rw [show 1 - ((i : ℝ) + 1) / (n + 1 : ℝ) = (((n : ℝ) + 1) - (i + 1 : ℝ)) / (n + 1 : ℝ) by
    rw [sub_div, div_self hp.ne']]
  field_simp

theorem left_limit (e : ℕ → ℝ) (m : ℕ) :
    Tendsto (fun n : ℕ ↦ left e (n + 1) m) atTop (𝓝 0) := by
  apply ((scaled_left e m).div_atTop count_limit).congr'
  exact Eventually.of_forall fun n ↦ mul_div_cancel_left₀ _ (by positivity)

theorem mass_limit (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) :
    Tendsto (fun n : ℕ ↦ mass e n / (n + 1 : ℝ)) atTop (𝓝 1) := by
  have hn : Tendsto (fun n : ℕ ↦ (n : ℝ) / (n + 1 : ℝ)) atTop (𝓝 1) := by
    have hh := (tendsto_const_nhds (x := (1:ℝ))).sub
      ((tendsto_const_nhds (x := (1:ℝ))).div_atTop count_limit)
    rw [sub_zero] at hh
    apply hh.congr'
    exact Eventually.of_forall fun n ↦ by dsimp; field_simp; ring
  have ht := h.mul hn
  rw [one_mul] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn'
  have hp : 0 < (n : ℝ) := by exact_mod_cast hn'
  field_simp

theorem free_limit (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) (m : ℕ) :
    Tendsto (fun n ↦ freeScore e n m) atTop (𝓝 (gain e m)) := by
  have hr : Tendsto (fun n : ℕ ↦ (mass e n - mass e m) / (n + 1 : ℝ)) atTop (𝓝 1) := by
    simp_rw [sub_div]
    simpa using (mass_limit h).sub ((tendsto_const_nhds (x := mass e m)).div_atTop count_limit)
  have hh := ((scaled_left e m).mul hr).sqrt
  rw [mul_one] at hh
  have hh' := (tendsto_const_nhds (x := mass e m)).sub ((left_limit e m).add (hh.const_mul 2))
  rw [zero_add] at hh'
  apply hh'.congr'
  filter_upwards with n
  unfold freeScore
  rw [mul_comm ((n : ℝ) + 1), mul_assoc, mul_div_cancel₀ _ (show (n : ℝ) + 1 ≠ 0 by positivity)]

theorem held_width_limit (e : ℕ → ℝ) (m : ℕ) :
    Tendsto (fun n ↦ heldWidth e n m) atTop (𝓝 (sqrt (first e m))) := by
  have hl := (left_limit e m).div_const 2
  simpa [heldWidth] using hl.add (((hl.pow 2).add (scaled_left e m)).sqrt)

theorem held_limit (e : ℕ → ℝ) (m : ℕ) :
    Tendsto (fun n ↦ heldScore e n m) atTop (𝓝 (gain e m)) := by
  let y (n : ℕ) := heldWidth e n m
  let w (n : ℕ) := y n / ((n : ℝ) + 1)
  have hy := held_width_limit e m
  have hw : Tendsto w atTop (𝓝 0) := hy.div_atTop count_limit
  have hr := hy.div (hw.const_add 1) (by norm_num)
  rw [add_zero, div_one] at hr
  have hv : Tendsto (fun n : ℕ ↦ ((n : ℝ) + 1) * (log (1 + w n) + w n / (1 + w n)))
      atTop (𝓝 (2 * sqrt (first e m))) := by
    rw [two_mul]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' (hr.add hr) (hy.add hy) ?_ ?_
    · filter_upwards [hw.eventually (lt_mem_nhds (by norm_num : (-1:ℝ) < 0))] with n hn
      have hp : 0 < 1 + w n := by linarith
      have hlo : w n / (1 + w n) ≤ log (1 + w n) := by
        refine le_trans ?_ (one_sub_inv_le_log_of_pos hp)
        field_simp
        linarith
      have hh := mul_le_mul_of_nonneg_left hlo
        (show 0 ≤ (n : ℝ) + 1 by positivity)
      rw [mul_add]
      have heq : ((n : ℝ) + 1) * (w n / (1 + w n)) = heldWidth e n m / (1 + w n) := by
        rw [← mul_div_assoc]
        unfold w y
        rw [mul_div_cancel₀ _ (by positivity)]
      rw [heq] at hh ⊢
      exact add_le_add_left hh _
    · filter_upwards [hw.eventually (lt_mem_nhds (by norm_num : (-1:ℝ) < 0))] with n hn
      have hp : 0 < 1 + w n := by linarith
      have hi : log (1 + w n) ≤ w n := by linarith [log_le_sub_one_of_pos hp]
      have hlo : w n / (1 + w n) ≤ w n := by
        apply (div_le_iff₀ hp).mpr
        nlinarith [sq_nonneg (w n)]
      have hh := mul_le_mul_of_nonneg_left (add_le_add hi hlo)
        (show 0 ≤ (n : ℝ) + 1 by positivity)
      rw [mul_add _ (w n), show ((n : ℝ) + 1) * w n = heldWidth e n m from
        mul_div_cancel₀ _ (by positivity)] at hh
      exact hh
  exact (tendsto_const_nhds (x := mass e m)).sub hv

/-- Both scores have a common strictly negative tail, for every sample
size and on every path satisfying the law of large numbers. -/
theorem scores_tail (he : ∀ i, 0 ≤ e i)
    (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) :
    ∃ K : ℕ, ∀ n m : ℕ, K ≤ m → m ≤ n →
      freeScore e n m < 0 ∧ heldScore e n m < 0 := by
  obtain ⟨K,hK⟩ := localization he h
  refine ⟨K, ?_⟩
  intro n m hk hmn
  obtain ⟨hf,hh⟩ := hK (n + 1) m hk (Nat.lt_succ_iff.mpr hmn)
  rw [Nat.add_sub_cancel] at hf
  simp only [Nat.cast_add, Nat.cast_one] at hh
  have hL : 0 ≤ left e (n + 1) m := by
    unfold left
    refine sum_nonneg fun i hi ↦ div_nonneg (mul_nonneg (by positivity) (he i)) ?_
    apply sub_nonneg.mpr
    exact_mod_cast (Nat.succ_le_of_lt (mem_range.mp hi)).trans (hmn.trans (Nat.le_succ n))
  constructor
  · have hR : mass e m ≤ mass e n :=
      sum_le_sum_of_subset_of_nonneg (range_mono hmn) (fun i _ _ ↦ he i)
    have hb : 0 ≤ mass e m := sum_nonneg fun i _ ↦ he i
    have hs := pow_lt_pow_left₀ hf (sqrt_nonneg _) (by decide : 2 ≠ (0:ℕ))
    unfold freeScore
    rw [sqrt_mul hL]
    nlinarith [sq_sqrt hL, sq_sqrt (sub_nonneg.mpr hR), sq_sqrt (hb.trans hR)]
  · apply sub_neg.mpr
    have hy : 0 ≤ heldWidth e n m := by unfold heldWidth; dsimp; positivity
    apply hh _ (by positivity)
    let L := left e (n + 1) m
    let N := (n : ℝ) + 1
    let Y := heldWidth e n m
    have hN : 0 < N := by unfold N; positivity
    have hY : 0 ≤ Y := hy
    have hl : 0 ≤ L := hL
    have ht : Y ^ 2 = N * L + L * Y := by
      change (L / 2 + sqrt ((L / 2) ^ 2 + N * L)) ^ 2 =
        N * L + L * (L / 2 + sqrt ((L / 2) ^ 2 + N * L))
      nlinarith [sq_sqrt (show 0 ≤ (L / 2) ^ 2 + N * L by positivity)]
    change L = N * (Y / N) ^ 2 / (1 + Y / N)
    apply (eq_div_iff (show 1 + Y / N ≠ 0 by positivity)).mpr
    field_simp
    linarith

/-- Strict comparisons against a finite prefix and against zero suffice
to transfer a discrete maximum even if each sample adds more candidates. -/
private theorem prefix_transfer {s : ℕ → ℕ → ℝ} {M K : ℕ}
    (hM : ∀ m, m ≠ M → gain e m < gain e M)
    (hs : ∀ m, Tendsto (fun n ↦ s n m) atTop (𝓝 (gain e m)))
    (hz : ∀ n, s n 0 = 0)
    (ht : ∀ n m, K ≤ m → m ≤ n → s n m < 0) :
    ∀ᶠ n in atTop, ∀ m ≤ n, m ≠ M → s n m < s n M := by
  have hp : ∀ᶠ n in atTop, ∀ m ∈ range (K + 1), m ≠ M → s n m < s n M := by
    apply (eventually_all_finset _).mpr
    intro m _
    by_cases h : m = M
    · exact Eventually.of_forall fun _ hn ↦ False.elim (hn h)
    · exact ((hs m).eventually_lt (hs M) (hM m h)).mono fun _ hn _ ↦ hn
  filter_upwards [hp] with n hn
  intro m hmn hm
  rcases le_or_gt m K with hmK | hmK
  · exact hn m (mem_range.mpr (Nat.lt_succ_iff.mpr hmK)) hm
  · apply lt_of_lt_of_le (ht n m hmK.le hmn)
    rw [← hz n]
    by_cases h : 0 = M
    · rw [h]
    · exact (hn 0 (mem_range.mpr (Nat.succ_pos K)) h).le

/-- Every maximizing choice in both masks agrees exactly with the limiting
rank eventually, conditional on strictness of its limiting comparisons. -/
theorem joint_selection (he : ∀ i, 0 ≤ e i)
    (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1))
    {M : ℕ} (hM : ∀ m, m ≠ M → gain e m < gain e M) :
    ∀ᶠ n in atTop, M ≤ n ∧ ∀ m ≤ n, m ≠ M →
      freeScore e n m < freeScore e n M ∧ heldScore e n m < heldScore e n M := by
  obtain ⟨K,hK⟩ := scores_tail he h
  have hf := prefix_transfer (s := freeScore e) (K := K) hM (free_limit h)
    (by intro n; simp [freeScore, mass, left]) (fun n m hk hn ↦ (hK n m hk hn).1)
  have hh := prefix_transfer (s := heldScore e) (K := K) hM (held_limit e)
    (by intro n; simp [heldScore, heldWidth, mass, left]) (fun n m hk hn ↦ (hK n m hk hn).2)
  filter_upwards [eventually_ge_atTop M, hf, hh] with n hn hf' hh'
  exact ⟨hn, fun m hmn hm ↦ ⟨hf' m hmn hm, hh' m hmn hm⟩⟩

#print axioms joint_selection


/-! ### Joint pathwise recovery -/

/-- The normalized inverse leaking rate in the free fit. -/
noncomputable def freeWidth (e : ℕ → ℝ) (n m : ℕ) :=
  left e (n + 1) m + sqrt (left e (n + 1) m * (mass e n - mass e m))

/-- The log profile gain since Qₘ/Q₀ = 1 − freeScore/Bₙ. -/
noncomputable def freeGain (e : ℕ → ℝ) (n m : ℕ) :=
  ((n : ℝ) + 1) * (-log (1 - freeScore e n m / mass e n))

theorem free_width_limit (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) (m : ℕ) :
    Tendsto (fun n ↦ freeWidth e n m) atTop (𝓝 (sqrt (first e m))) := by
  have ht := (((left_limit e m).add_const (mass e m)).sub (free_limit h m)).div_const 2
  rw [show (0 + mass e m - gain e m) / 2 = sqrt (first e m) by unfold gain; ring] at ht
  apply ht.congr'
  filter_upwards with n
  unfold freeScore freeWidth
  ring

theorem free_gain_limit (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1)) (m : ℕ) :
    Tendsto (fun n ↦ freeGain e n m) atTop (𝓝 (gain e m)) := by
  let t (n : ℕ) := freeScore e n m / mass e n
  have ht : Tendsto (fun n : ℕ ↦ ((n : ℝ) + 1) * t n) atTop (𝓝 (gain e m)) := by
    have hh := (free_limit h m).div (mass_limit h) one_ne_zero
    rw [div_one] at hh
    apply hh.congr'
    filter_upwards with n
    rw [Pi.div_apply, div_div_eq_mul_div, mul_comm (freeScore e n m), mul_div_assoc]
  have hz : Tendsto t atTop (𝓝 0) := by
    apply (ht.div_atTop count_limit).congr'
    exact Eventually.of_forall fun _ ↦ mul_div_cancel_left₀ _ (by positivity)
  have hu := ht.div (hz.const_sub 1) (by norm_num)
  rw [sub_zero, div_one] at hu
  have hp := hz.eventually (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' ht hu ?_ ?_
  · filter_upwards [hp] with n hn
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    change t n ≤ -log (1 - t n)
    linarith [log_le_sub_one_of_pos (sub_pos.mpr hn)]
  · filter_upwards [hp] with n hn
    rw [Pi.div_apply, mul_div_assoc]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    change -log (1 - t n) ≤ t n / (1 - t n)
    have hpos := sub_pos.mpr hn
    have heq : t n / (1 - t n) = (1 - t n)⁻¹ - 1 := by field_simp; ring
    rw [heq]
    linarith [one_sub_inv_le_log_of_pos hpos]

/-- Joint rank, rescaled signed endpoint, inverse escaping rate and
log-likelihood gain from a knot comparison. e₀ is the initial arrival. -/
noncomputable def report (e : ℕ → ℝ) (e₀ : ℝ) (width score : ℕ → ℕ → ℝ) (n m : ℕ) :=
  (m, e₀ + mass e m + left e (n + 1) m, width n m, score n m)

/-- Pathwise version of (3), simultaneously for all maximizing choices of
both exact profiles on the spacing coupling. -/
theorem joint_recovery (he : ∀ i, 0 ≤ e i)
    (h : Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1))
    {M : ℕ} (hM : ∀ m, m ≠ M → gain e m < gain e M) (e₀ : ℝ)
    (f g : ℕ → ℕ)
    (hf : ∀ n, f n ≤ n ∧ ∀ m ≤ n, freeScore e n m ≤ freeScore e n (f n))
    (hg : ∀ n, g n ≤ n ∧ ∀ m ≤ n, heldScore e n m ≤ heldScore e n (g n)) :
    let z := (M, e₀ + mass e M, sqrt (first e M), gain e M)
    Tendsto (fun n ↦ (report e e₀ (freeWidth e) (freeGain e) n (f n),
      report e e₀ (heldWidth e) (heldScore e) n (g n))) atTop (𝓝 (z,z)) := by
  have hc := (left_limit e M).const_add (e₀ + mass e M)
  rw [add_zero] at hc
  have hr := tendsto_const_nhds (x := M) (f := (atTop : Filter ℕ))
  have h₁ := hr.prodMk_nhds (hc.prodMk_nhds
    ((free_width_limit h M).prodMk_nhds (free_gain_limit h M)))
  have h₂ := hr.prodMk_nhds (hc.prodMk_nhds
    ((held_width_limit e M).prodMk_nhds (held_limit e M)))
  apply (h₁.prodMk_nhds h₂).congr'
  filter_upwards [joint_selection he h hM] with n hn
  have ef : f n = M := by
    by_contra hne
    exact (hn.2 _ (hf n).1 hne).1.not_ge ((hf n).2 M hn.1)
  have eg : g n = M := by
    by_contra hne
    exact (hn.2 _ (hg n).1 hne).2.not_ge ((hg n).2 M hn.1)
  rw [ef, eg]
  rfl

#print axioms joint_recovery

end Asymptotics.DPKnot
