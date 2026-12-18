module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # Moving one spacing and the GB2 contact together

Changing spacing j shifts exactly the marks from j onwards. Moving the
contact by the same amount leaves every penalty in this infinite tail
unchanged. Only a finite sum is needed to compute the change in score.

## Deviations

The original path must satisfy the arrival conditions. The first spacing
is excluded because it sets the origin of the centered experiment.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def Trial.move (p : Trial) (δ : ℝ) : Trial := {p with b := p.b + δ / p.w}

theorem marks_update {x : Path} (j i : ℕ) (t : ℝ) :
    marks (Function.update x j t) i = marks x i + (if j ≤ i then t - x j else 0) := by
  have he (k : ℕ) : Function.update x j t k = x k + (if j = k then t - x j else 0) := by
    by_cases h : j = k
    · subst k
      simp
    · simp [Function.update_of_ne (Ne.symm h), h]
  simp only [marks, OrderedArrivals.times, he, Finset.sum_add_distrib]
  simp

theorem move_score {x : Path} (h : Arrival (marks x)) (p : Trial) {j : ℕ} (hj : 0 < j) (t : ℝ) :
    limit (marks (Function.update x j t)) (some (p.move (t - x j))) =
      limit (marks x) (some p) + (t - x j) - ∑ i ∈ Finset.range j,
        (penalty p.u p.k ((marks x i - marks x 0) / p.w - (p.b + (t - x j) / p.w)) -
         penalty p.u p.k ((marks x i - marks x 0) / p.w - p.b)) := by
  let y := Function.update x j t
  let f (i : ℕ) := penalty p.u p.k ((marks x i - marks x 0) / p.w - p.b)
  let g (i : ℕ) := penalty p.u p.k ((marks y i - marks y 0) / p.w - (p.b + (t - x j) / p.w))
  have hf : Summable f := cost_summable h.strict h.growth p.pos p.left p.right p.unit _
  have hz : marks y 0 = marks x 0 := by simp [y, marks_update, not_le.mpr hj]
  have hzero (i : ℕ) (hi : i ∉ Finset.range j) : g i - f i = 0 := by
    have hi' := not_lt.mp (mt Finset.mem_range.mpr hi)
    unfold g f
    rw [hz, show marks y i = _ from marks_update (x := x) j i t, ite_eq_left hi', sub_eq_zero]
    congr 1
    ring
  have hs : Summable fun i ↦ g i - f i := summable_of_ne_finset_zero hzero
  have hg : ∑' i, g i = (∑' i, f i) + ∑ i ∈ Finset.range j, (g i - f i) := by
    have ht : ∑' i, (g i - f i) = ∑ i ∈ Finset.range j, (g i - f i) := tsum_eq_sum hzero
    rw [← ht, ← hf.tsum_add hs]
    simp
  have hp (i : ℕ) (hi : i ∈ Finset.range j) :
      g i = penalty p.u p.k ((marks x i - marks x 0) / p.w - (p.b + (t - x j) / p.w)) := by
    unfold g
    rw [hz, show marks y i = _ from marks_update (x := x) j i t,
      ite_eq_right (not_le.mpr (Finset.mem_range.mp hi)), add_zero]
  simp only [limit, score, Trial.move]
  rw [hg, Finset.sum_congr rfl (fun i hi ↦ congrArg (· - f i) (hp i hi))]
  unfold f
  have hw := p.pos.ne'
  field_simp
  ring

/-- For a double Pareto trial, moving a sufficiently late spacing a
little leaves the entire score unchanged at fixed contact. -/
theorem far_kink {x : Path} (h : Arrival (marks x)) {p : Trial} (hu : p.u = 0) :
    ∀ᶠ j in atTop, ∀ᶠ t in 𝓝 (x j),
      limit (marks (Function.update x j t)) (some p) = limit (marks x) (some p) := by
  filter_upwards [eventually_gt_atTop 0,
    h.growth.eventually_const_lt (show (1 : ℝ) / 2 < 1 by norm_num),
    tendsto_natCast_atTop_atTop.eventually
      (eventually_gt_atTop (2 * (marks x 0 + p.b * p.w + 1)))] with j hj hhalf hlarge
  have hfar : marks x 0 + p.b * p.w + 1 < marks x j := by
    have hh := (lt_div_iff₀ (Nat.cast_pos.mpr hj)).mp hhalf
    linarith
  filter_upwards [lt_mem_nhds (show x j - 1 < x j by linarith)] with t ht
  simp only [limit, score]
  congr 1
  apply tsum_congr
  intro i
  rw [marks_update, marks_update, ite_eq_right (not_le.mpr hj), add_zero]
  split_ifs with hji
  · have hi := h.strict.monotone hji
    have hz (y : ℝ) (hy : marks x 0 + p.b * p.w < y) :
        penalty p.u p.k ((y - marks x 0) / p.w - p.b) = 0 := by
      have hl : p.b ≤ (y - marks x 0) / p.w := (le_div_iff₀ p.pos).mpr (by linarith)
      simp [hu, penalty, hl]
    rw [hz _ (by linarith), hz _ (by linarith)]
  · rw [add_zero]

end
end Asymptotics.GB2Edge
end
