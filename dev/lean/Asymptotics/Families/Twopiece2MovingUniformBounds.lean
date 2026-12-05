module
public import Asymptotics.Families.Twopiece2HeldUniformDepth
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Twopiece2MovingUniformBounds

/-- A displacement of order 1/n preserves tightness of the reference
power sum, without requiring a uniform bound on the smallest radius. -/
theorem shifted_sum {n : ℕ} {ρ μ c C M : ℝ} (hn : 0<n) (hρ : 0<ρ)
    (hC : 0≤C) (hc : |c-μ|/ρ≤C/n) (x : Fin n → ℝ)
    (hM : (∑ i,(|x i-μ|/ρ)^(n:ℝ))≤M) :
    (∑ i,(|x i-c|/ρ)^(n:ℝ))≤exp (2*C)*(M+1) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let t (i : Fin n) := |x i-μ|/ρ
  let a (i : Fin n) := max (t i) (1/2)
  have ha (i : Fin n) : 0≤a i := (by norm_num : 0≤(1:ℝ)/2).trans (le_max_right _ _)
  have hb (i : Fin n) : |x i-c|/ρ≤a i*(1+2*C/n) := by
    have htriangle : |x i-c|≤|x i-μ|+|c-μ| := by
      rw [abs_sub_comm c μ]
      exact abs_sub_le _ _ _
    have h := div_le_div_of_nonneg_right htriangle hρ.le
    rw [add_div] at h
    have hbase : t i≤a i := le_max_left _ _
    have hscale : C/n≤a i*(2*C/n) := by
      have he := mul_le_mul_of_nonneg_right (le_max_right (t i) (1/2)) (show 0≤2*C/n by positivity)
      change 1/2*(2*C/n)≤a i*(2*C/n) at he
      calc
        C/n = 1/2*(2*C/n) := by ring
        _ ≤ _ := he
    dsimp [t] at hbase
    linarith only [h,hc,hbase,hscale,show a i*(1+2*C/n)=a i+a i*(2*C/n) by ring]
  have he : (1+2*C/n)^(n:ℝ)≤exp (2*C) := by
    calc
      _ ≤ (exp (2*C/n))^(n:ℝ) := rpow_le_rpow (by positivity) (by linarith [Real.add_one_le_exp (2*C/n)]) hn'.le
      _ = _ := by rw [← exp_mul]; congr 1; field_simp [hn'.ne']
  have hsum : (∑ i,a i^(n:ℝ))≤M+1 := by
    calc
      _ ≤ ∑ i,(t i^(n:ℝ)+(1/2:ℝ)^(n:ℝ)) := by
        apply Finset.sum_le_sum
        intro i _
        unfold a
        rw [max_def]
        split <;> linarith [rpow_nonneg (show 0≤t i by dsimp [t]; positivity) (n:ℝ),
          rpow_nonneg (by norm_num : 0≤(1:ℝ)/2) (n:ℝ)]
      _ ≤ _ := by
        rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,rpow_natCast]
        have hp : (n:ℝ)*(1/2:ℝ)^n≤1 := by
          have hnat : ∀ k : ℕ, k≤2^k := by
            intro k
            induction k with
            | zero => simp
            | succ k ih =>
              rw [pow_succ]
              have hp : 0<2^k := by positivity
              omega
          rw [div_pow,one_pow,mul_one_div]
          exact (div_le_one (by positivity)).2 (by exact_mod_cast hnat n)
        linarith only [hM,hp]
  calc
    _ ≤ ∑ i,(a i*(1+2*C/n))^(n:ℝ) :=
      Finset.sum_le_sum fun i _ ↦ rpow_le_rpow (by positivity) (hb i) hn'.le
    _ ≤ ∑ i,a i^(n:ℝ)*exp (2*C) := by
      apply Finset.sum_le_sum
      intro i _
      rw [mul_rpow (ha i) (by positivity)]
      exact mul_le_mul_of_nonneg_left he (rpow_nonneg (ha i) _)
    _ ≤ _ := by
      rw [← Finset.sum_mul]
      simpa [mul_comm] using mul_le_mul_of_nonneg_right hsum (exp_pos _).le

/-- Logarithmic depth and ordinary depth agree to second order. -/
theorem log_depth_bound {r : ℝ} (hr : 0<r) (_hr1 : r≤1) :
    1-r≤ -log r ∧ -log r≤(1-r)/r := by
  constructor
  · linarith [log_le_sub_one_of_pos hr]
  · have h := log_le_sub_one_of_pos (inv_pos.mpr hr)
    rw [log_inv] at h
    convert h using 1
    field_simp [hr.ne']

end Asymptotics.Twopiece2MovingUniformBounds
