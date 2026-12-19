module

public import Asymptotics.Families.GB2CubicPerturb
public import Asymptotics.Families.GB2CubicLikelihood

set_option linter.style.header false

/-! # Uniform separation of smoothing and regular parameter fitting

On any fixed cube-root width window, freezing the join and both rates
changes the smoothing gain by a quantity tending to zero in probability,
uniformly over any deterministic neighborhood of size little-oh of the
cube-root step. In particular this applies on every compact root-n set.

## Deviations

The statement compares gains relative to the sharp likelihood at each
choice of regular parameters. Localization of unrestricted fits is a
separate question.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

def Nearby (A B b m L R : ℝ) : Prop := |m| ≤ b ∧ |L-A| ≤ b ∧ |R-B| ≤ b

def errors (s : IIDSample P (law A B)) (n : ℕ) (r b ε : ℝ) :=
  {ω | ∃ m L R u, Nearby A B b m L R ∧ u ∈ Icc 0 r ∧
    ε ≤ |gain s n ω m L R u - gain s n ω 0 A B u|}

theorem uniform_gain (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : IIDSample P (law A B))
    {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0)) (hd0 : ∀ n, 0 ≤ d n) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P (errors s n (step n*T) (step n*T*d n) ε)) atTop (𝓝 0) := by
  obtain ⟨K, _, b, hb, ho⟩ := offset_lip hA hB
  let J := K + (A+B+2) * peak A B * (A+B) * mass
  have hr : Tendsto (fun n ↦ step n * T) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T
  have hrd := hr.mul hd
  rw [zero_mul] at hrd
  have hj := (hd.const_mul (T^3)).mul_const J
  rw [mul_zero, zero_mul] at hj
  let a := (ε/3)/(A+B+2)
  have ha : 0 < a := by unfold a; positivity
  have h := (negligible_centered hA hB hT s hd hd0 ha).add
    (total_tail hA hB hT s hd hd0 (show 0 < ε/6 by positivity))
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0, hr.eventually (gt_mem_nhds hb),
    hrd.eventually (gt_mem_nhds one_pos), hj.eventually (gt_mem_nhds (show 0 < ε/3 by positivity))]
    with n hn hn' hrd' hj'
  refine (measure_mono ?_).trans (measure_union_le _ _)
  rintro ω ⟨m, L, R, u, ⟨hm,hL,hR⟩, hu, he⟩
  by_cases hc : a ≤ |fluctuation s n ω m u - fluctuation s n ω 0 u|
  · exact Or.inl ⟨m,u,hm,hu,hc⟩
  right
  have h₁ := (lt_div_iff₀ (show 0 < A+B+2 by positivity)).mp (lt_of_not_ge hc)
  rw [mul_comm] at h₁
  have h₂ := he.trans (gain_diff hA hB s n ω hrd'.le hm hu hL hR
    (ho _ _ _ _ _ hn'.le hrd'.le hL hR hu))
  rw [mul_pow (step n) T, ← mul_assoc (n : ℝ) (step n ^ 3), step_cube hn, one_mul] at h₂
  change ε/6 ≤ step n*T*d n * total s n ω 0 (step n*T)
  unfold J at hj'
  linarith only [h₁, h₂, hj']

theorem rootN_radius (hT : 0 < T) (M : ℝ) (n : ℕ) :
    step n * T * (sqrt (step n) * (M/T)) = M / sqrt (n : ℝ) := by
  by_cases hn : n = 0
  · subst n; norm_num [step]
  have hp := Nat.pos_of_ne_zero hn
  have h : sqrt (n : ℝ) * (step n * sqrt (step n)) = 1 := by
    rw [← sqrt_sq (step_nonneg n), ← sqrt_mul (sq_nonneg _)]
    rw [sqrt_sq (step_nonneg n), ← sqrt_mul (Nat.cast_nonneg _)]
    rw [show step n ^ 2 * step n = step n ^ 3 by ring, step_cube hp, sqrt_one]
  rw [eq_div_iff (by positivity : sqrt (n : ℝ) ≠ 0)]
  calc
    _ = (sqrt (n : ℝ) * (step n * sqrt (step n))) * M := by field_simp
    _ = M := by rw [h, one_mul]

theorem rootN_gain (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : IIDSample P (law A B))
    {M ε : ℝ} (hM : 0 ≤ M) (hε : 0 < ε) :
    Tendsto (fun n ↦ P (errors s n (step n*T) (M / sqrt (n : ℝ)) ε)) atTop (𝓝 0) := by
  have hd := (tendsto_nhdsWithin_iff.mp step_limit).1.sqrt.mul_const (M/T)
  rw [sqrt_zero, zero_mul] at hd
  simpa only [rootN_radius hT] using uniform_gain hA hB hT s hd (fun _ ↦ by positivity) hε

omit [IsProbabilityMeasure P] in
theorem gain_path (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : IIDSample P (law A B))
    (n : ℕ) (ω : Ω) (p : Window) :
    likelihood hA hB hT s n ω p = gain s n ω 0 A B (step n * width T p) := by
  simp [likelihood, gain, total, D, ratio, bump_eq, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_range, nsmul_eq_mul, Finset.mul_sum]

end
end Asymptotics.GB2Cubic
end
