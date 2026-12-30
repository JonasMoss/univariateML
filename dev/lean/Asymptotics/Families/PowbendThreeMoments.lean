module

public import Asymptotics.Families.PowbendJointScale
public import Asymptotics.Families.PowbendSingular
public import Asymptotics.Uniform.CLT
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical power-bend rank moments

Truncate ranks at the integer part of the square root of n. The
discarded first moment is small enough for transfer in L¹. The second
moment of the retained ranks grows as log(n)/(2 Z(3,0)), giving the
critical information constant.

## Deviations

The exponent is exactly three and the true cutoff is zero. No
finite second moment of the untruncated rank is used.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

abbrev μ := law (3,0)

def J := 1 / (2 * Z (3,0))

theorem J_pos : 0 < J := by
  have := critical_Z
  unfold J
  positivity

theorem z3 : 0 < Z (3,0) := critical_Z
theorem z2 : 0 < Z (2,0) := Z_pos (valid (by norm_num) le_rfl)

theorem base (k : ℕ) : weight (2,0) k = 1 / (rank k)^2 := by
  rw [weight_formula]
  simp only [neg_zero,zero_mul, exp_zero,mul_one]
  rw [Real.rpow_neg (rank_pos k).le,Real.rpow_ofNat,one_div]

theorem first_mass (k : ℕ) :
    μ.real {k} * rank k = weight (2,0) k / Z (3,0) := by
  rw [rank_mass (by norm_num : (1:ℝ)<3),show (2:ℝ) = 3-1 by norm_num,lower_power]
  ring

theorem second_mass (k : ℕ) :
    μ.real {k} * rank k ^ 2 = (1 / rank k) / Z (3,0) := by
  rw [rank_mass_sq (by norm_num : (1:ℝ)<3),show (3:ℝ)-1-1 = 1 by norm_num,weight_formula]
  simp [one_div,Real.rpow_neg_one]

def prefixMass (N : ℕ) := ∑ k ∈ Finset.range N, weight (2,0) k

def harmonicSum (N : ℕ) := ∑ k ∈ Finset.range N, 1 / rank k

theorem tail (N : ℕ) :
    0 ≤ Z (2,0) - prefixMass N ∧ Z (2,0) - prefixMass N ≤ 2 / rank N := by
  have hs := summable_weight (valid (by norm_num : (1:ℝ)<2) le_rfl)
  refine ⟨sub_nonneg.mpr (hs.sum_le_tsum _ (fun _ _ ↦ (weight_pos _ _).le)),?_⟩
  apply le_of_tendsto (hs.hasSum.tendsto_sum_nat.sub_const (prefixMass N))
  filter_upwards [eventually_ge_atTop N] with M hM
  have aux : prefixMass M - prefixMass N ≤ 2 / rank N - 2 / rank M := by
    induction M, hM using Nat.le_induction with
    | base => simp
    | succ M _ ih =>
      have he : prefixMass (M+1) = prefixMass M + weight (2,0) M := Finset.sum_range_succ _ _
      have h : 1 / (rank M)^2 ≤ 2 / rank M - 2 / rank (M+1) := by
        have hp := rank_pos M
        have h₁ : 1 ≤ rank M := by unfold rank; exact_mod_cast Nat.succ_pos M
        rw [rank_step]
        field_simp
        linarith
      rw [he,base]
      linarith
  exact aux.trans (sub_le_self _ (div_nonneg two_pos.le (rank_pos _).le))

theorem harmonic_bounds (N : ℕ) :
    log (rank N) ≤ harmonicSum N ∧ harmonicSum N ≤ log (rank N) + 1 - 1/rank N := by
  induction N with
  | zero => simp [rank,harmonicSum]
  | succ N ih =>
    have h := slope_le N
    unfold UnivariateML.Powbend.slope at h
    have hl := log_le_sub_one_of_pos (div_pos (rank_pos N) (rank_pos (N+1)))
    rw [log_div (rank_pos _).ne' (rank_pos _).ne',div_sub_one (rank_pos _).ne',
      show rank N - rank (N+1) = -1 by rw [rank_step]; ring,neg_div] at hl
    rw [show harmonicSum (N+1) = harmonicSum N + 1/rank N from Finset.sum_range_succ _ _]
    constructor <;> linarith

def cut (n : ℕ) := ⌊sqrt (n:ℝ)⌋₊

theorem cut_le (n : ℕ) : (cut n : ℝ) ≤ sqrt (n:ℝ) := Nat.floor_le (sqrt_nonneg _)

theorem cut_ge (n : ℕ) : sqrt (n:ℝ) ≤ rank (cut n) := by
  rw [rank,Nat.cast_add,Nat.cast_one]
  exact (Nat.lt_floor_add_one _).le

theorem log_top : Tendsto (fun n : ℕ ↦ log (n:ℝ)) atTop atTop :=
  tendsto_log_atTop.comp tendsto_natCast_atTop_atTop

theorem rootLog_top : Tendsto (fun n : ℕ ↦ sqrt (log (n:ℝ))) atTop atTop :=
  tendsto_sqrt_atTop.comp log_top

theorem harmonic_limit :
    Tendsto (fun n ↦ harmonicSum (cut n) / log (n:ℝ)) atTop (𝓝 (1 / 2)) := by
  have h := ((tendsto_const_nhds (x := log 2 + 1)).div_atTop log_top).const_add (1/2)
  rw [add_zero] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h ?_ ?_
  · filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ) < n := by exact_mod_cast hn
    have hl := log_le_log (sqrt_pos.mpr (zero_lt_one.trans hn')) (cut_ge n)
    rw [log_sqrt (by positivity)] at hl
    rw [le_div_iff₀ (log_pos hn')]
    linarith [(harmonic_bounds (cut n)).1]
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hle : rank (cut n) ≤ 2 * sqrt (n:ℝ) := by
    rw [rank,Nat.cast_add,Nat.cast_one]
    linarith [cut_le n,show (1:ℝ) ≤ sqrt n from le_sqrt_of_sq_le (by linarith)]
  have hr := rank_pos (cut n)
  have hl := log_le_log hr hle
  rw [log_mul (by norm_num) (by positivity),log_sqrt (by positivity)] at hl
  rw [div_le_iff₀ (log_pos hn'),add_mul,div_mul_cancel₀ _ (log_pos hn').ne']
  linarith [(harmonic_bounds (cut n)).2,one_div_pos.mpr hr]

def kept (n k : ℕ) := if k < cut n then rank k else 0
def average (n : ℕ) := ∫ k, kept n k ∂μ

theorem kept_bounds (n k : ℕ) : 0 ≤ kept n k ∧ kept n k ≤ sqrt (n:ℝ) ∧ kept n k ≤ rank k := by
  unfold kept
  split
  next h =>
    exact ⟨(rank_pos _).le, (show rank k ≤ cut n by unfold rank; exact_mod_cast h).trans
      (cut_le n),le_rfl⟩
  exact ⟨le_rfl,sqrt_nonneg _,(rank_pos _).le⟩

theorem rank_int : Integrable rank μ := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  rw [← Measure.sum_smul_dirac μ]
  apply integrable_sum_dirac (fun i ↦ measure_ne_top _ _)
  have he (k : ℕ) : (μ {k}).toReal * ‖rank k‖ = weight (2,0) k / Z (3,0) := by
    rw [Real.norm_of_nonneg (rank_pos _).le]
    exact first_mass k
  simp_rw [he]
  exact (summable_weight (valid (by norm_num : (1:ℝ)<2) le_rfl)).div_const _

theorem expectation : (∫ k, rank k ∂μ) = mean 3 0 := by
  rw [integral_countable rank_int,mean,show (3:ℝ)-1 = 2 by norm_num]
  simp_rw [smul_eq_mul,first_mass,tsum_div_const]
  rfl

theorem kept_L2 (n : ℕ) : MemLp (kept n) 2 μ := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  exact MemLp.of_bound Measurable.of_discrete.aestronglyMeasurable (sqrt (n:ℝ))
    (ae_of_all _ fun k ↦ (Real.norm_of_nonneg (kept_bounds n k).1).trans_le
      (kept_bounds n k).2.1)

theorem kept_int (n : ℕ) : Integrable (kept n) μ := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  exact (kept_L2 n).integrable (by norm_num)

theorem average_eq (n : ℕ) : average n = prefixMass (cut n) / Z (3,0) := by
  rw [average,integral_countable (kept_int n),tsum_eq_sum (s := Finset.range (cut n)),prefixMass,
    Finset.sum_div]
  · apply Finset.sum_congr rfl
    intro k hk
    rw [smul_eq_mul,kept,ite_eq_left (Finset.mem_range.mp hk),first_mass]
  intro k hk
  simp [kept,show ¬ k < cut n by simpa using hk]

theorem omitted (n : ℕ) :
    0 ≤ mean 3 0 - average n ∧ mean 3 0 - average n ≤ 2 / rank (cut n) / Z (3,0) := by
  rw [mean,show (3:ℝ)-1 = 2 by norm_num,average_eq,← sub_div]
  exact ⟨div_nonneg (tail _).1 z3.le,div_le_div_of_nonneg_right (tail _).2 z3.le⟩

theorem average_bounds (n : ℕ) : 0 ≤ average n ∧ average n ≤ mean 3 0 := by
  unfold average
  exact ⟨integral_nonneg (fun k ↦ (kept_bounds n k).1),sub_nonneg.mp (omitted n).1⟩

theorem retained (n : ℕ) : (∫ k, (kept n k)^2 ∂μ) = harmonicSum (cut n) / Z (3,0) := by
  have hi := (memLp_two_iff_integrable_sq (kept_L2 n).aestronglyMeasurable).mp (kept_L2 n)
  rw [integral_countable hi,tsum_eq_sum (s := Finset.range (cut n)),harmonicSum,Finset.sum_div]
  · apply Finset.sum_congr rfl
    intro k hk
    rw [smul_eq_mul,kept,ite_eq_left (Finset.mem_range.mp hk),second_mass]
  intro k hk
  simp [kept,show ¬ k < cut n by simpa using hk]

theorem retained_limit :
    Tendsto (fun n ↦ harmonicSum (cut n) / Z (3,0) / log (n:ℝ)) atTop (𝓝 J) := by
  convert harmonic_limit.div_const (Z (3,0)) using 1
  · funext n
    exact div_right_comm _ _ _
  unfold J
  ring

theorem var_limit :
    Tendsto (fun n ↦ Var[kept n; μ] / log (n:ℝ)) atTop (𝓝 J) := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  have h : Tendsto (fun n ↦ average n ^ 2 / log (n:ℝ)) atTop (𝓝 0) := by
    refine squeeze_zero' ?_ ?_ ((tendsto_const_nhds (x := mean 3 0 ^ 2)).div_atTop log_top)
    · filter_upwards [log_top.eventually (eventually_gt_atTop 0)] with n hn
      exact div_nonneg (sq_nonneg _) hn.le
    filter_upwards [log_top.eventually (eventually_gt_atTop 0)] with n hn
    exact div_le_div_of_nonneg_right
      (pow_le_pow_left₀ (average_bounds n).1 (average_bounds n).2 _) hn.le
  have ht := retained_limit.sub h
  rw [sub_zero] at ht
  apply ht.congr
  intro n
  rw [variance_eq_sub (kept_L2 n),sub_div]
  simp only [Pi.pow_apply,retained,average]

end
end Asymptotics.Powbend.Three
end
