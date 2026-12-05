module

public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Face.Exponential
public import UnivariateML.Family.Base8CMP
import all UnivariateML.Family.Base8CMP
import all UnivariateML.Family.CMP
import Mathlib.Analysis.SpecificLimits.Normed
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # CMP geometric seam: probability law and full-rank information -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.CMPGeometric

noncomputable section

open UnivariateML.CMP

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def domain : Set V := {p | (p 0,p 1) ∈ UnivariateML.CMP.domain}
def Z (p : V) := ∑' k, weight (p 0) (p 1) k
def statistic (k : ℕ) : V := !₂[(k:ℝ),-logFactorial k]
def logDensity (k : ℕ) (p : V) := ⟪statistic k,p⟫_ℝ-Real.log (Z p)
def mass (p : V) (k : ℕ) := weight (p 0) (p 1) k/Z p

theorem Z_pos {p : V} (hp : p ∈ domain) : 0 < Z p :=
  UnivariateML.CMP.partition_pos _ hp

theorem mass_pos {p : V} (hp : p ∈ domain) (k : ℕ) : 0<mass p k :=
  div_pos (Real.exp_pos _) (Z_pos hp)

theorem logDensity_eq (k : ℕ) (p : V) :
    logDensity k p = p 0*(k:ℝ)-p 1*logFactorial k-Real.log (Z p) := by
  simp [logDensity,statistic,PiLp.inner_apply,Fin.sum_univ_two]
  ring

theorem exp_logDensity {p : V} (hp : p ∈ domain) (k : ℕ) :
    Real.exp (logDensity k p)=mass p k := by
  rw [logDensity_eq,Real.exp_sub,Real.exp_log (Z_pos hp)]
  rfl

theorem mass_normalized {p : V} (hp : p ∈ domain) : HasSum (mass p) 1 := by
  have hs := summable_weight (η:=p 0) (ν:=p 1) hp
  have h := hs.hasSum.div_const (Z p)
  change HasSum (mass p) (Z p/Z p) at h
  simpa only [div_self (Z_pos hp).ne'] using h

def law (p : V) : Measure ℕ := by
  classical
  exact if p ∈ domain then Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k)
  else Measure.dirac 0

theorem law_eq {p : V} (hp : p ∈ domain) :
    law p = Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k) := by simp [law,hp]

instance (p : V) : IsProbabilityMeasure (law p) := by
  by_cases hp : p ∈ domain
  · rw [law_eq hp]
    exact (mass_normalized hp).isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hp k).le)
  · simp [law,hp]
    infer_instance

theorem singleton {p : V} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  rw [law_eq hp,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_pos hp k).le]

theorem truth_mem {p : V} (hp : p 0<0) (hz : p 1=0) : p ∈ domain := Or.inr ⟨hz,hp⟩

theorem mass_geometric {p : V} (hp : p 0<0) (hz : p 1=0) (k : ℕ) :
    mass p k=(1-Real.exp (p 0))*(Real.exp (p 0))^k := by
  have he (k : ℕ) : weight (p 0) (p 1) k = (Real.exp (p 0))^k := by
    rw [weight,hz,zero_mul,sub_zero,mul_comm,Real.exp_nat_mul]
  unfold mass Z
  simp_rw [he]
  rw [tsum_geometric_of_lt_one (Real.exp_pos _).le (Real.exp_lt_one_iff.mpr hp)]
  rw [div_eq_mul_inv,inv_inv,mul_comm]

/-- All polynomial moments with a sufficiently small exponential tilt
are integrable under the geometric truth. -/
theorem tilted_moment {p : V} (hp : p 0<0) (hz : p 1=0) {r : ℝ}
    (hr : p 0+r<0) (j : ℕ) :
    Integrable (fun k : ℕ ↦ (k:ℝ)^j*Real.exp (r*k)) (law p) := by
  rw [law_eq (truth_mem hp hz),integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  have hs := summable_pow_mul_geometric_of_norm_lt_one j
    (r:=Real.exp (p 0+r)) (by rw [Real.norm_of_nonneg (Real.exp_pos _).le]; exact Real.exp_lt_one_iff.mpr hr)
  convert hs.mul_left (1-Real.exp (p 0)) using 1
  funext k
  rw [ENNReal.toReal_ofReal (mass_pos (truth_mem hp hz) k).le,
    Real.norm_of_nonneg (by positivity),mass_geometric hp hz,Real.exp_add,mul_pow,
    ← Real.exp_nat_mul]
  rw [← Real.exp_nat_mul]
  ring

theorem count_power {p : V} (hp : p 0<0) (hz : p 1=0) (j : ℕ) :
    Integrable (fun k : ℕ ↦ (k:ℝ)^j) (law p) := by
  simpa using tilted_moment hp hz (r:=0) (by simpa using hp) j

theorem statistic_memLp {p : V} (hp : p 0<0) (hz : p 1=0) (i : Fin 2) :
    MemLp (fun k ↦ statistic k i) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  fin_cases i
  · exact count_power hp hz 2
  · refine (count_power hp hz 4).mono' Measurable.of_discrete.aestronglyMeasurable ?_
    filter_upwards with k
    change ‖(-logFactorial k)^2‖≤(k:ℝ)^4
    rw [Real.norm_of_nonneg (sq_nonneg _),neg_sq,show (k:ℝ)^4=((k:ℝ)^2)^2 by ring]
    exact pow_le_pow_left₀ (UnivariateML.Base8CMP.logFactorial_bounds k).1
      (UnivariateML.Base8CMP.logFactorial_bounds k).2 2

def mean (p : V) : V := WithLp.toLp 2 (fun i ↦ ∫ k,statistic k i ∂law p)
def score (p : V) (k : ℕ) : V := statistic k-mean p
def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun k ↦ score p k i,fun k ↦ score p k j;law p]

theorem score_memLp {p : V} (hp : p 0<0) (hz : p 1=0) (i : Fin 2) :
    MemLp (fun k ↦ score p k i) 2 (law p) :=
  (statistic_memLp hp hz i).sub (memLp_const _)

theorem score_coord_mean {p : V} (hp : p 0<0) (hz : p 1=0) (i : Fin 2) :
    (∫ k,score p k i ∂law p)=0 := by
  simp only [score,PiLp.sub_apply,mean]
  rw [integral_sub ((statistic_memLp hp hz i).integrable (by norm_num)) (integrable_const _)]
  simp

theorem score_projection_memLp {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    MemLp (fun k ↦ ⟪score p k,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp hz i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    (∫ k,⟪score p k,v⟫_ℝ ∂law p)=0 := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp hz i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_coord_mean hp hz]

theorem score_projection_variance {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    Var[fun x ↦ ⟪score p x,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  have h := score_memLp hp hz
  rw [← covariance_self (score_projection_memLp hp hz v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i)) (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : V} (hp : p 0<0) (hz : p 1=0) :
    (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score p k,v⟫_ℝ;law p] by
    rw [score_projection_variance hp hz,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp hz v) hzero
  have he (k : ℕ) : ⟪score p k,v⟫_ℝ = 0 := by
    have h : ⟪score p k,v⟫_ℝ = ∫ k,⟪score p k,v⟫_ℝ ∂law p := by
      by_contra hn
      have hnull : law p {k} = 0 :=
        measure_mono_null (fun j hj ↦ by simpa [Set.mem_singleton_iff.mp hj] using hn) hae
      have hreal := singleton (truth_mem hp hz) k
      rw [measureReal_def,hnull,ENNReal.toReal_zero] at hreal
      exact (mass_pos (truth_mem hp hz) k).ne' hreal.symm
    rw [score_projection_mean hp hz] at h
    exact h
  have e1 := he 1
  have e0 := he 0
  have e2 := he 2
  simp [score,statistic,logFactorial,PiLp.sub_apply,PiLp.inner_apply,Fin.sum_univ_two] at e0 e1 e2
  have hv0 : v 0=0 := by linarith
  have hv1 : v 1=0 := by
    have hh : Real.log 2*v 1=0 := by linarith
    exact (mul_eq_zero.mp hh).resolve_left (Real.log_pos (by norm_num)).ne'
  apply hx
  funext i
  fin_cases i
  · exact hv0
  · exact hv1

theorem scoreMoments {p : V} (hp : p 0<0) (hz : p 1=0) :
    ScoreMoments (law p) (score p) (information p) :=
  ⟨information_posDef hp hz,Measurable.of_discrete,score_projection_memLp hp hz,
    score_projection_mean hp hz,score_projection_variance hp hz⟩

end
end Asymptotics.CMPGeometric
end
