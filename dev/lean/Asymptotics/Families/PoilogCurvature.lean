module

public import Asymptotics.Families.PoilogFaceScore
public import UnivariateML.Family.PoilogHeatEquation
import UnivariateML.Family.PoilogPosterior
public import Asymptotics.Local.EmpiricalTaylor

set_option linter.style.header false

/-! # Uniform curvature at the Poisson face

The one-sided second derivative in half-variance has an exponential
count envelope. At the Poisson member the expected curvature is minus
the variance of the fixed-location score.

## Deviations

The curvature mean and the uniform empirical bound use a Poisson
sampling law with fixed log location. The envelope is local in
half-variance.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog
open scoped ENNReal NNReal

namespace Asymptotics.Poilog

noncomputable section

def major (μ : ℝ) (k : ℕ) := Real.exp (|μ| + 2*k + 16)

def precision (μ : ℝ) := Real.exp μ + 2*(Real.exp μ)^2

theorem precision_pos (μ : ℝ) : 0 < precision μ := by unfold precision; positivity

private theorem adjacent (μ : ℝ) (k : ℕ) {j : ℕ} (hj : j ≤ k + 3)
    {h : ℝ} (hh : h ≤ 1) :
    ((j:ℝ)+1)*heat μ (j+1) h ≤ major μ k * heat μ j h := by
  have hj' : (j:ℝ) ≤ k + 3 := by exact_mod_cast hj
  apply (posterior_bound (μ,Real.sqrt (2*h)) j).trans
  apply mul_le_mul_of_nonneg_right _ (heat_pos _ _ _).le
  apply Real.exp_le_exp.mpr
  have hs : (Real.sqrt (2*h))^2 ≤ 2 := by
    rcases le_total h 0 with hl|hl
    · rw [Real.sqrt_eq_zero_of_nonpos (by linarith)]
      norm_num
    · rw [Real.sq_sqrt (by linarith)]
      linarith
  change μ + (2*j+1)*(Real.sqrt (2*h))^2/2 ≤ |μ|+2*k+16
  nlinarith [le_abs_self μ]

private theorem operator_bound (μ : ℝ) (k i : ℕ) (hi : i ≤ k + 2) {h : ℝ} (hh : h ≤ 1)
    (f : ℕ → ℝ) {C : ℝ} (hC : 0 ≤ C)
    (hf : ∀ j, j ≤ i + 2 → ‖f j‖ ≤ C * heat μ j h) :
    ‖operator i f‖ ≤ 4 * (major μ k)^2 * C * heat μ i h := by
  let b := major μ k
  have hb : 0 ≤ b := (Real.exp_pos _).le
  have hi' : (i:ℝ) ≤ k + 2 := by exact_mod_cast hi
  have h₁ : (i:ℝ) ≤ b := by
    unfold b major
    linarith [Real.add_one_le_exp (|μ| + 2*k + 16),abs_nonneg μ, Nat.cast_nonneg (α := ℝ) k]
  have h₂ : 2*(i:ℝ)+1 ≤ 2*b := by
    unfold b major
    linarith [Real.add_one_le_exp (|μ| + 2*k + 16),abs_nonneg μ, Nat.cast_nonneg (α := ℝ) k]
  have hu := adjacent μ k (j := i) (by omega) hh
  have hv := adjacent μ k (j := i+1) (by omega) hh
  rw [Nat.cast_succ,show (i:ℝ)+1+1=i+2 by ring] at hv
  have ht : (i+1:ℝ) * ‖f (i+1)‖ ≤ C * (b * heat μ i h) := by
    apply (mul_le_mul_of_nonneg_left (hf (i+1) (by omega)) (by positivity)).trans
    rw [mul_left_comm]
    exact mul_le_mul_of_nonneg_left hu hC
  have h₃ : (i+1:ℝ) * ((i+2:ℝ) * ‖f (i+2)‖) ≤ (C*b) * (b * heat μ i h) := by
    have hs : (i+2:ℝ) * ‖f (i+2)‖ ≤ C*b*heat μ (i+1) h := by
      apply (mul_le_mul_of_nonneg_left (hf (i+2) le_rfl) (by positivity)).trans
      rw [mul_left_comm,mul_assoc C]
      exact mul_le_mul_of_nonneg_left hv hC
    apply (mul_le_mul_of_nonneg_left hs (by positivity)).trans
    rw [mul_left_comm]
    exact mul_le_mul_of_nonneg_left hu (mul_nonneg hC hb)
  unfold operator
  apply (norm_add_le ..).trans
  apply (add_le_add_left (norm_sub_le ..) _).trans
  simp only [norm_mul,Real.norm_of_nonneg (sq_nonneg _),
    Real.norm_of_nonneg (by positivity : 0 ≤ (2*i+1:ℝ)),
    Real.norm_of_nonneg (by positivity : 0 ≤ (i+1:ℝ)),
    Real.norm_of_nonneg (by positivity : 0 ≤ (i+2:ℝ))]
  have ha := mul_le_mul (pow_le_pow_left₀ (Nat.cast_nonneg _) h₁ 2)
    (hf i (by omega)) (norm_nonneg _) (sq_nonneg b)
  have hb' := mul_le_mul h₂ ht (by positivity) (by positivity)
  change _ ≤ 4*b^2*C*heat μ i h
  linarith only [ha,hb',h₃]

theorem curvature_bound (μ : ℝ) (k : ℕ) {h : ℝ} (hh : h ≤ 1) :
    ‖varCurvature μ k h‖ ≤ 32*(major μ k)^4 := by
  have hs (i : ℕ) (hi : i ≤ k + 2) :
      ‖shifted μ i h‖ ≤ 4*(major μ k)^2 * heat μ i h := by
    have h₀ := operator_bound μ k i hi hh (fun j ↦ heat μ j h) (C := 1)
      zero_le_one (fun j _ ↦ by rw [one_mul,Real.norm_of_nonneg (heat_pos _ _ _).le])
    rw [mul_one] at h₀
    exact h₀
  have h₂ := operator_bound μ k k (by omega) hh (fun j ↦ shifted μ j h)
    (C := 4*(major μ k)^2) (by positivity) hs
  have hd := heat_pos μ k h
  have hv : ‖varScore μ k h‖ ≤ 4*(major μ k)^2 := by
    rw [varScore,norm_div,Real.norm_of_nonneg hd.le,div_le_iff₀ hd]
    exact hs k (by omega)
  unfold varCurvature
  apply (norm_sub_le ..).trans
  rw [norm_div,Real.norm_of_nonneg hd.le,norm_pow]
  have h₁ := (div_le_iff₀ hd).mpr h₂
  nlinarith only [h₁,pow_le_pow_left₀ (norm_nonneg _) hv 2]

theorem major_integrable (μ : ℝ) :
    Integrable (fun k ↦ 32*(major μ k)^4) (law (μ, 0)) := by
  rw [law_zero_scale,integrable_poissonMeasure_iff]
  let r := (Real.exp μ).toNNReal
  let q : ℝ≥0 := r * (Real.exp 8).toNNReal
  have he : (q:ℝ) = r * Real.exp 8 := by simp [q,(Real.exp_pos _).le]
  apply ((hasSum_one_poissonMeasure q).summable.mul_left
    (32*Real.exp ((q:ℝ) - r + 4*(|μ|+16)))).congr
  intro k
  rw [Real.norm_of_nonneg (by unfold major; positivity)]
  change 32 * Real.exp _ * (Real.exp (-(q:ℝ)) * (q:ℝ)^k / k.factorial) =
    Real.exp (-(r:ℝ)) * (r:ℝ)^k / k.factorial * (32 * (major μ k)^4)
  have h : Real.exp ((q:ℝ)-r+4*(|μ|+16)) * Real.exp (-(q:ℝ)) * (Real.exp 8)^k =
      Real.exp (-(r:ℝ)) * (major μ k)^4 := by
    rw [major,← Real.exp_nat_mul,← Real.exp_nat_mul,← Real.exp_add,← Real.exp_add,← Real.exp_add]
    congr 1
    push_cast
    ring
  rw [he,mul_pow]
  rw [he] at h
  rw [show (r:ℝ)*Real.exp 8 - r = (r:ℝ)*(Real.exp 8-1) by ring] at h
  field_simp
  nlinarith only [congrArg (fun t ↦ t*(r:ℝ)^k) h]

private theorem pmf_succ (r : ℝ) (k : ℕ) :
    ((k:ℝ)+1) * UnivariateML.MixedPoisson.pmf r (k+1) =
      r * UnivariateML.MixedPoisson.pmf r k := by
  unfold UnivariateML.MixedPoisson.pmf
  rw [Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,pow_succ]
  field_simp

private theorem curvature_zero (μ : ℝ) (k : ℕ) :
    varCurvature μ k 0 =
      -4*Real.exp μ*(k:ℝ)^2 + (8*(Real.exp μ)^2-4*Real.exp μ)*k +
        (6*(Real.exp μ)^2-Real.exp μ-4*(Real.exp μ)^3) := by
  let r := Real.exp μ
  let Q (i : ℕ) := ((i:ℝ)-r)^2 - r
  have hs (i : ℕ) : shifted μ i 0 = Q i * heat μ i 0 :=
    (div_eq_iff (heat_pos _ _ _).ne').mp (varScore_zero μ i)
  have hm (i : ℕ) : ((i:ℝ)+1)*heat μ (i+1) 0 = r * heat μ i 0 := by
    rw [heat_zero,heat_zero]
    exact pmf_succ r i
  have h1 := hm k
  have h2 := hm (k+1)
  rw [Nat.cast_succ,show (k:ℝ)+1+1=k+2 by ring] at h2
  rw [varCurvature,varScore_zero,operator,hs,hs,hs,
    mul_left_comm (k+1:ℝ) (Q (k+1)),h1,
    mul_left_comm (k+2:ℝ) (Q (k+2)),h2,← mul_assoc (Q (k+2)),
    mul_left_comm (k+1:ℝ) (Q (k+2)*r),h1]
  dsimp [Q,r]
  push_cast
  field_simp [(heat_pos μ k 0).ne']
  ring

theorem curvature_mean (μ : ℝ) :
    (∫ k, varCurvature μ k 0 ∂law (μ, 0)) = -precision μ := by
  rw [law_zero_scale]
  let r := (Real.exp μ).toNNReal
  let P := poissonMeasure r
  have h1 : Integrable (fun k : ℕ ↦ (k:ℝ)) P := by
    simpa using Face.NBinom.integrable_power r 1
  have h2 := Face.NBinom.integrable_power r 2
  obtain ⟨h₁,h₂,_⟩ := Face.NBinom.poisson_raw_moments r
  have hr : (r:ℝ) = Real.exp μ := Real.coe_toNNReal _ (Real.exp_pos _).le
  let a := -4*Real.exp μ
  let b := 8*(Real.exp μ)^2-4*Real.exp μ
  let c := 6*(Real.exp μ)^2-Real.exp μ-4*(Real.exp μ)^3
  simp_rw [curvature_zero]
  change (∫ k : ℕ, (a*(k:ℝ)^2 + b*k) + c ∂P) = _
  have hi : Integrable (fun k : ℕ ↦ a*(k:ℝ)^2 + b*k) P :=
    (h2.const_mul a).add (h1.const_mul b)
  rw [integral_add hi (integrable_const c),integral_add (h2.const_mul a) (h1.const_mul b),
    integral_const_mul,integral_const_mul,h₁,h₂,integral_const,probReal_univ,one_smul,hr]
  dsimp [precision,a,b,c]
  ring

theorem empirical_curvature {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (sample : IIDSample P (law (μ, 0)))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ ρ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧ ∀ t ∈ Icc 0 ρ,
        |empiricalMean sample (fun k ↦ varCurvature μ k t) n ω + precision μ| ≤ ε := by
  obtain ⟨ρ,hρ,_,G,hG,h⟩ := EmpiricalTaylor.uniform_near sample
    (p := (0:ℝ)) (r := 1) one_pos (f := varCurvature μ)
    (fun k ↦ (varCurvature_continuous μ k).continuousOn)
    (fun _ _ ↦ Measurable.of_discrete) (major_integrable μ)
    (fun k t ht ↦ curvature_bound μ k (by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero] at ht
      exact (le_abs_self _).trans ht)) hε
  refine ⟨ρ,hρ,G,hG,fun n ω hw ↦ ⟨(h n ω hw).1,fun t ht ↦ ?_⟩⟩
  have hh := (h n ω hw).2 t (by simpa [Real.dist_eq,abs_of_nonneg ht.1] using ht.2)
  rwa [curvature_mean,sub_neg_eq_add,Real.norm_eq_abs] at hh

end
end Asymptotics.Poilog
end
