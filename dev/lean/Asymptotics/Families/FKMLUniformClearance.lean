module

public import Asymptotics.Families.FKMLUniformCone
import all Asymptotics.Families.FKMLUniformTrial
import all Asymptotics.Families.FKMLUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint clearance at a free location and scale

Moving a slack endpoint of shape one inward while fixing the opposite
endpoint strictly increases every positive density. This yields an exact
contact result even before taking limits.

## Deviations
The exact argument assumes positive fitted shapes and positive likelihood.
The refined clearance rate on noncontact sides uses a pole balance hypothesis.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone

variable {m d s t a x : ℝ} {b : Bool}

private theorem improves (hs : 0 < s) (ht : 0 < t) (h : t < s) (ha : 0 < a) (hu : a ≤ 1)
    (he : orient b d x + t / a = orient b m x + s / a)
    (hc : orient b d x ≤ t) (hp : 0 < density x (tilt b m s a)) :
    density x (tilt b m s a) < density x (tilt b d t a) := by
  rcases hu.eq_or_lt with rfl|hu
  · have h1 : tilt b m s 1 = param m s := by cases b <;> rfl
    have h2 : tilt b d t 1 = param d t := by cases b <;> rfl
    rw [h1] at hp
    have hx := (pos hs).mp hp
    have hy : x ∈ Icc (d - t) (d + t) := by
      cases b <;> simp [orient] at he hc <;> constructor <;> linarith [hx.1, hx.2]
    rw [h1, h2, value hp, value ((pos ht).mpr hy)]
    exact inv_strictAnti₀ (by positivity) (by linarith)
  have hh := (density_pos_iff (tilt_mem b m hs ha hu.le)).mp hp
  have hl : -orient b m x < s / a ∧ orient b m x ≤ s := by
    cases b
    · simpa [tilt, side, orient, zero_lt_one.not_ge, ha.not_ge, hu.ne,
        ← le_iff_lt_or_eq] using hh
    · simpa [tilt, side, orient, zero_lt_one.not_ge, ha.not_ge, hu.ne,
        ← le_iff_lt_or_eq] using hh.symm
  obtain ⟨p, hp', ep, wp⟩ := inverse b hs ha hu.le hl.1 hl.2
  obtain ⟨q, hq', eq, wq⟩ := inverse b ht ha hu.le (by linarith [hl.1]) hc
  have hpq : p ≤ q := by
    by_contra! he'
    have h1 := mul_le_mul_of_nonneg_left (rpow_le_rpow hq'.1.le he'.le ha.le)
      (show 0 ≤ t / a by positivity)
    have h2 := mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_right h.le ha.le)
      (rpow_nonneg hp'.1.le a)
    linarith [mul_lt_mul_of_pos_left he' ht, mul_lt_mul_of_pos_right h hp'.1]
  have hq := hq'.1
  have hm := rpow_le_rpow_of_nonpos hp'.1 hpq (sub_nonpos.mpr hu.le)
  rw [wp, wq]
  apply inv_strictAnti₀ (by positivity)
  exact mul_lt_mul_of_lt_of_le_of_nonneg_of_pos h (by linarith) (by positivity)
    (by linarith [rpow_pos_of_pos hq (a - 1)])

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  (y : IIDSample P ν) {n : ℕ} {w : Ω} {f : Bool → Bool}

private theorem tight (hn : 0 < n) (hs : 0 < s) (ha : 0 < a) (hu : a ≤ 1)
    (hq : tilt b m s a ∈ freeDomain f) (hp : Positive y n w (tilt b m s a))
    (hm : IsMaxOn (extendedTotal y logE n w) (freeDomain f) (tilt b m s a)) :
    s ≤ radius y m (!b) n w := by
  by_contra! h
  let e := min (s / 2) ((s - radius y m (!b) n w) / (1 + 1 / a))
  have he : 0 < e := lt_min (by positivity) (div_pos (by linarith) (by positivity))
  have he' : e * (1 + 1 / a) ≤ s - radius y m (!b) n w :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have ht : 0 < s - e := by linarith [show e ≤ s / 2 from min_le_left _ _]
  let d := if b then m + e / a else m - e / a
  have hd (x : ℝ) : orient b d x = orient b m x + e / a := by
    cases b <;> simp [orient, d] <;> ring
  have hx (i : Fin n) : orient b d (y.obs i w) ≤ s - e := by
    have hr := (radius_spec y (!b) m hn w).1 i
    rw [hd]
    rw [show -orient (!b) m (y.obs i w) = orient b m (y.obs i w) by
      cases b <;> simp [orient]] at hr
    rw [mul_add, mul_one, ← mul_div_assoc, mul_one] at he'
    linarith
  have hd' : tilt b d (s - e) a ∈ freeDomain f :=
    ⟨tilt_mem b d ht ha hu, ⟨trivial, trivial⟩, hq.2.2⟩
  have hL : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [hL, max_log_iff (show freeDomain f ⊆ domain from inter_subset_left) hq] at hm
  apply (isMaxOn_iff.mp hm _ hd').not_gt
  exact Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ hp i)
    (fun i _ ↦ improves hs ht (by linarith) ha hu
      (by rw [hd, sub_div]; ring) (hx i) (hp i)) ⟨⟨0, hn⟩, Finset.mem_univ _⟩

/-- Exact, finite-sample contact on either side with free location and scale. -/
theorem exact_contact {q : Chart} (hn : 0 < n) (hq : q ∈ freeDomain f)
    (hp : Positive y n w q) (ha : ∀ j, 0 < shape j q)
    (hm : IsMaxOn (extendedTotal y logE n w) (freeDomain f) q) (j : Bool) :
    radius y q.1.1 j n w = reach j q ↔ shape j q = 1 := by
  obtain ⟨i, hi⟩ := (radius_spec y j q.1.1 hn w).2
  have hside : side q.1.2 (shape j q) (radius y q.1.1 j n w) := by
    rw [← hi]
    have h := (density_pos_iff hq.1).mp (hp i)
    cases j <;> simp only [orient, shape, Bool.false_eq_true, ite_false, ite_true, neg_sub]
    · exact h.1
    · exact h.2
  rcases hside with h|h|h
  · exact ((ha j).not_ge h).elim
  · refine iff_of_false h.ne ?_
    intro he
    have he' : tilt (!j) q.1.1 q.1.2 (shape (!j) q) = q := by
      cases j
      · exact Prod.ext rfl (Prod.ext he.symm rfl)
      · exact Prod.ext rfl (Prod.ext rfl he.symm)
    have hu : shape (!j) q ≤ 1 := by
      cases j
      · exact hq.1.2.2.2
      · exact hq.1.2.1.2
    have ht := tight y hn hq.1.1 (ha (!j)) hu (m := q.1.1) (f := f)
      (by rw [he']; exact hq) (by rw [he']; exact hp) (by rw [he']; exact hm)
    rw [Bool.not_not] at ht
    rw [he, div_one] at h
    exact h.not_ge ht
  exact iff_of_true h.1 h.2

/-- On noncontact sides the minimum contributes a spatial pole of strength
`k * c / x` to the endpoint score, with `n * B` the opposite of the remaining
score. Multiplication by the clearance extends the balance to exact contact. -/
theorem clearance_limit {N c x k B : ℕ → ℝ} {v : ℝ}
    (hc : Tendsto (fun i ↦ √(N i) * c i) atTop (𝓝 v))
    (hk : Tendsto k atTop (𝓝 (1 / 2))) (hb : Tendsto B atTop (𝓝 (1 / 2)))
    (ht : ∀ᶠ i in atTop, x i = 0 → c i = 0)
    (hs : ∀ᶠ i in atTop, x i ≠ 0 → k i * c i / x i = N i * B i) :
    Tendsto (fun i ↦ √(N i) * N i * x i) atTop (𝓝 v) := by
  have h := hc.mul (hk.div hb (by norm_num))
  rw [div_self (by norm_num : (1 / 2 : ℝ) ≠ 0), mul_one] at h
  refine h.congr' ?_
  filter_upwards [ht, hs, hb.eventually (lt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2))]
    with i hi hj hB
  by_cases hx : x i = 0
  · simp [hi hx, hx]
  have h' := (div_eq_iff hx).mp (hj hx)
  rw [Pi.div_apply]
  field_simp
  linear_combination √(N i) * h'


/-- Exact contact eventually for any eventual sequence of uniform-truth global fits.
The maximizers need not be unique or measurable. -/
theorem eventual_contact [IsProbabilityMeasure P] {S : ℝ} (hs : 0 < S)
    (s : IIDSample P (Strong.law (param m S))) (f : Bool → Bool) :
    ∀ᵐ w ∂P, ∀ q : ℕ → Chart, (∀ᶠ n in atTop, q n ∈ freeDomain f ∧
      IsMaxOn (extendedTotal s logE n w) (freeDomain f) (q n)) →
    ∀ᶠ n in atTop, ∀ j, radius s (q n).1.1 j n w = reach j (q n) ↔ shape j (q n) = 1 := by
  have ht : param m S ∈ freeDomain f := by
    refine ⟨Uniform.mem m hs, ⟨trivial, trivial⟩, ?_, ?_⟩ <;>
      unfold mask <;> split <;> simp [allowed, param]
  filter_upwards [Strong.consistent ht.1 s, StrongExcludes.observations s (Strong.positive ht.1)]
    with w hc hx q hq
  have h := hc q (fun _ ↦ 0) tendsto_const_nhds (by
    filter_upwards [hq] with k hk
    exact ⟨hk.1.1, by simpa using isMaxOn_iff.mp hk.2 _ ht⟩)
  have ha : 0 < (param m S).2.1 := zero_lt_one
  filter_upwards [hq, eventually_gt_atTop 0, h.snd_nhds.fst_nhds.eventually (lt_mem_nhds ha),
    h.snd_nhds.snd_nhds.eventually (lt_mem_nhds ha)] with k hk hk0 hl hr
  refine exact_contact s hk0 hk.1 ?_ (by rintro (_|_) <;> assumption) hk.2
  have hm := hk.2
  have he : extendedTotal s logE k w = fun z ↦ ∑ i : Fin k, logE (s.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) z) k).symm
  rw [he, max_log_iff (show freeDomain f ⊆ domain from inter_subset_left) hk.1] at hm
  have hpos := (Finset.prod_pos (s := Finset.univ) (fun i : Fin k ↦ fun _ ↦ hx i)).trans_le
    (isMaxOn_iff.mp hm _ ht)
  intro i
  exact (density_pos_iff hk.1.1).mpr ((product_pos_iff (fun j : Fin k ↦ s.obs j w)
    hk.1.1).mp hpos i)

end Asymptotics.FKMLGlobal.Uniform.Cone
