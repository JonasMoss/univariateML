module

public import Asymptotics.Families.PearsonIVFixedScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Free location and power in Pearson IV at fixed scale and skew

Two distinct observations force at least one standardized residual
away from zero for every location. The resulting linear loss in the
power dominates the logarithmic growth of the density height.
For constant data the normalizer tends to zero and the likelihood
is unbounded.

## Deviations

The optimization domain is m > 1/2, with fixed σ > 0 and finite ν.
The attainment theorem gives no uniqueness assertion.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace FixedScale

variable {n : ℕ} {σ : ℝ} {x : Fin n → ℝ} {p : V}

private theorem height_bound (hp : p ∈ proper) {t : ℝ} (ht : 0 < t) :
    H p ≤ 1 - log (p 1) - log t / 2 + t * p 2 := by
  have hm : 0 < p 2 := by linarith [hp.2]
  have hs := hp.1
  have hw := width_pos hp
  have h : (p 1)^2 ≤ (width p)^2 * (2 * p 2) := by
    rw [width_sq hp, Q_eq hp, div_mul_cancel₀ _ (by positivity)]
    exact le_add_of_nonneg_left (sq_nonneg _)
  have hl := log_le_log (by positivity) h
  have hu := Real.log_le_sub_one_of_pos (mul_pos ht (show 0 < 2 * p 2 by positivity))
  rw [log_mul (by positivity) (by positivity), log_pow, log_pow, Nat.cast_ofNat] at hl
  rw [log_mul ht.ne' (by positivity)] at hu
  linarith [height hp]

private theorem individual (hp : p ∈ proper) (a : ℝ) :
    L a p + log (1 + ((a - p 0) / p 1)^2) * p 2 ≤ H p + π/2 * |p 3| := by
  have h := peak hp (p 0)
  simp only [L, logDensity, tilt, sub_self, zero_div, ne_eq, OfNat.ofNat_ne_zero,
    not_false_eq_true, zero_pow, add_zero, log_one, arctan_zero] at h
  unfold L logDensity tilt
  linarith [(neg_le_abs _).trans (arctan_mul_bound ((a-p 0)/p 1) (p 3))]

private theorem loss (hp : p ∈ proper) {i j : Fin n} (_hij : x i ≠ x j) :
    value x p + log (1 + (|x i - x j| / (2 * p 1))^2) * p 2 ≤
      n * (H p + π/2 * |p 3|) := by
  let f (a : Fin n) := log (1 + ((x a - p 0) / p 1)^2) * p 2
  have hs := hp.1
  have hm : 0 < p 2 := by linarith [hp.2]
  have hnn (a : Fin n) : 0 ≤ f a := mul_nonneg
    (log_nonneg (le_add_of_nonneg_right (sq_nonneg _))) hm.le
  have hm' : ∃ a : Fin n, |x i - x j| ≤ 2 * |x a - p 0| := by
    have h := abs_sub_le (x i) (p 0) (x j)
    rw [abs_sub_comm (p 0)] at h
    rcases le_total |x i - p 0| |x j - p 0| with h'|h'
    · exact ⟨j, by linarith⟩
    exact ⟨i, by linarith⟩
  obtain ⟨a, ha⟩ := hm'
  have hl : log (1 + (|x i - x j| / (2 * p 1))^2) * p 2 ≤ f a := by
    apply mul_le_mul_of_nonneg_right _ hm.le
    apply log_le_log (by positivity)
    apply add_le_add_right
    rw [← sq_abs ((x a - p 0) / p 1), abs_div, abs_of_pos hs]
    exact pow_le_pow_left₀ (by positivity)
      ((div_le_div_iff₀ (by positivity) hs).mpr (by nlinarith)) _
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun a _ ↦ individual hp (x a))
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul] at hsum
  exact (add_le_add_right (hl.trans (Finset.single_le_sum (f := f) (fun k _ ↦ hnn k)
    (Finset.mem_univ a))) _).trans hsum

/-- At fixed skew, every nonconstant sample forces a finite optimum
in location and power. -/
theorem location_power (hn : 0 < n) (hs : 0 < σ) (ν : ℝ) {i j : Fin n} (hij : x i ≠ x j) :
    ∃ q ∈ proper ∩ {q : V | q 1 = σ ∧ q 3 = ν},
      IsMaxOn (value x) (proper ∩ {q : V | q 1 = σ ∧ q 3 = ν}) q := by
  let δ := log (1 + (|x i - x j| / (2 * σ))^2)
  have hδ : 0 < δ := log_pos <| lt_add_of_pos_right _
    (sq_pos_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr hij)) (by positivity)))
  let t := δ / (2 * n)
  have ht : 0 < t := by unfold t; positivity
  let q : V := !₂[0, σ, 1, ν]
  let A := 1 - log σ - log t / 2 + π/2 * |ν|
  let M := (n * A - value x q) / (δ/2)
  have hc (k : Fin 4) (a : ℝ) : IsClosed {u : V | u k = a} :=
    isClosed_eq (EuclideanSpace.proj k : V →L[ℝ] ℝ).continuous continuous_const
  refine attained hn x hs ((hc 1 σ).inter (hc 3 ν)) (fun _ h ↦ h.1)
    (p := q) ⟨⟨hs,show (1:ℝ)/2 < 1 by norm_num⟩,rfl,rfl⟩ (M := M) ?_
  rintro p ⟨hp, h1, h3⟩ h
  have hh := height_bound hp ht
  have hl := loss hp hij
  rw [h1] at hh
  rw [h1,h3] at hl
  change value x p + δ * p 2 ≤ n * (H p + π/2 * |ν|) at hl
  have he : (n:ℝ)*t = δ/2 := by unfold t; field_simp
  rw [show M = (n * A - value x q) / (δ/2) from rfl, le_div_iff₀ (half_pos hδ)]
  unfold A
  linarith [mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ) by positivity),
    congrArg (fun z ↦ z * p 2) he]

theorem location_power_attained (hn : 0 < n) (hs : 0 < σ) (ν : ℝ)
    {i j : Fin n} (hij : x i ≠ x j) :
    ∃ μ m, 1 / 2 < m ∧ ∀ a b, 1 / 2 < b → logLik x a σ b ν ≤ logLik x μ σ m ν := by
  obtain ⟨q, ⟨hq, h1, h3⟩, hu⟩ := location_power hn hs ν hij
  refine ⟨q 0, q 2, hq.2, fun a b hb ↦ ?_⟩
  have h := hu (show !₂[a, σ, b, ν] ∈ proper ∩ {r : V | r 1 = σ ∧ r 3 = ν} from
    ⟨⟨hs,hb⟩,rfl,rfl⟩)
  change logLik x a σ b ν ≤ logLik x (q 0) (q 1) (q 2) (q 3) at h
  rwa [h1,h3] at h

theorem normalizer_vanishes (ν : ℝ) :
    Tendsto (fun m ↦ normalizer m ν) atTop (𝓝 0) := by
  have hi := kernel_integrable (show (1:ℝ)/2 < 1 by norm_num) ν
  rw [show (0:ℝ) = ∫ _ : ℝ, (0:ℝ) by simp]
  refine tendsto_integral_filter_of_dominated_convergence (kernel 1 ν)
    (.of_forall fun m ↦ (kernel_continuous m ν).aestronglyMeasurable) ?_ hi ?_
  · filter_upwards [eventually_ge_atTop (1:ℝ)] with m hm
    apply ae_of_all
    intro z
    unfold kernel
    rw [Real.norm_of_nonneg (exp_pos _).le, exp_le_exp]
    unfold tilt
    linarith [mul_le_mul_of_nonneg_left hm
      (log_nonneg (le_add_of_nonneg_right (sq_nonneg z)))]
  · filter_upwards [show ∀ᵐ z : ℝ ∂volume, z ≠ 0 by rw [ae_iff]; simp] with z hz
    have hl : -log (1 + z^2) < 0 :=
      neg_neg_of_pos (log_pos (lt_add_of_pos_right _ (sq_pos_of_ne_zero hz)))
    have ht : Tendsto (fun m : ℝ ↦ m * -log (1 + z^2)) atTop atBot :=
      tendsto_id.atTop_mul_neg hl tendsto_const_nhds
    simpa only [kernel, tilt, exp_sub, Function.comp_apply, zero_div,
      mul_comm (-log (1 + z^2))] using
      (Real.tendsto_exp_atBot.comp ht).div_const (exp (arctan z * ν))

theorem location_power_unbounded (hn : 0 < n) {a : ℝ} (hx : ∀ i, x i = a)
    (_hs : 0 < σ) (ν B : ℝ) : ∃ m > 1 / 2, B < logLik x a σ m ν := by
  let c := -(B / n) - log σ
  obtain ⟨m, hm, he⟩ := ((eventually_gt_atTop (1/2:ℝ)).and
    ((normalizer_vanishes ν).eventually (eventually_lt_nhds (exp_pos c)))).exists
  have h := log_lt_log (normalizer_pos hm ν) he
  rw [log_exp] at h
  have heq : logLik x a σ m ν = n * (-(log σ + log (normalizer m ν))) := by
    simp [logLik, logDensity, tilt, hx]
    ring
  refine ⟨m, hm, ?_⟩
  rw [heq, ← div_lt_iff₀' (by positivity)]
  unfold c at h
  linarith

theorem location_power_iff (hn : 0 < n) (x : Fin n → ℝ) (hs : 0 < σ) (ν : ℝ) :
    (∃ μ m, 1 / 2 < m ∧ ∀ a b, 1 / 2 < b → logLik x a σ b ν ≤ logLik x μ σ m ν) ↔
      ∃ i j, x i ≠ x j := by
  refine ⟨?_, fun ⟨_, _, h⟩ ↦ location_power_attained hn hs ν h⟩
  rintro ⟨μ, m, _, h⟩
  by_contra! hx
  let i : Fin n := ⟨0, hn⟩
  obtain ⟨b, hb, h'⟩ := location_power_unbounded hn (fun j ↦ hx j i) hs ν
    (logLik x μ σ m ν)
  exact h'.not_ge (h _ b hb)

end FixedScale

end
end Asymptotics.PearsonIV.Mixed
end
