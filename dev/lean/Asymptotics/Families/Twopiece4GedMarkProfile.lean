module
public import Asymptotics.Families.Twopiece3FreeUniformProfile
public import Asymptotics.Families.Twopiece3UniformPopulation
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import TauCeti.Probability.Distributions.Exponential.Basic
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
open scoped ENNReal
namespace Asymptotics.Twopiece4GedMarkProfile
open UnivariateML.TwoPieceGED Twopiece3FreeUniformProfile

/-- Log-radius marks give an exact positive-temperature likelihood,
not an approximation by edge distances. -/
noncomputable def mark {n : ℕ} (x : Fin n → ℝ) (m ρ : ℝ) (i : Fin n) :=
  -(n:ℝ)*log (|x i-m|/ρ)

noncomputable def markSum {n : ℕ} (x : Fin n → ℝ) (m ρ τ : ℝ) :=
  ∑ i,exp (-mark x m ρ i/τ)

theorem power_eq_marks {n : ℕ} (x : Fin n → ℝ) {m ρ τ : ℝ}
    (hρ : 0<ρ) (_hτ : 0<τ) (hx : ∀ i,x i≠m) :
    powerSum x m ρ ((n:ℝ)/τ)=markSum x m ρ τ := by
  unfold powerSum markSum mark
  apply Finset.sum_congr rfl
  intro i _
  rw [rpow_def_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr (hx i))) hρ)]
  congr 1
  ring

/-- Exact profile of every held-centre finite fit in the log-radius
point process, including the n-dependent gamma term. -/
theorem exact_profile {n : ℕ} (hn : 0<n) (x : Fin n → ℝ) {m ρ τ : ℝ}
    (hρ : 0<ρ) (hτ : 0<τ) (hx : ∀ i,x i≠m) :
    freeSdProfile x ((n:ℝ)/τ,m)+(n:ℝ)*log (2*ρ)=
      -(n:ℝ)*log (Gamma (1+τ/n))+τ*log τ-τ*log (markSum x m ρ τ)-τ := by
  let i : Fin n := ⟨0,hn⟩
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have h := profile_eq hn x hρ (div_pos hn' hτ) ⟨i,hx i⟩
  rw [h,contrast,power_eq_marks x hρ hτ hx]
  have he : (n:ℝ)/((n:ℝ)/τ)=τ := by field_simp [hn'.ne',hτ.ne']
  have he' : 1/((n:ℝ)/τ)=τ/n := by field_simp [hn'.ne',hτ.ne']
  have hp : 0<markSum x m ρ τ := (exp_pos _).trans_le
    (Finset.single_le_sum (fun j _ ↦ (exp_pos (-mark x m ρ j/τ)).le) (Finset.mem_univ i))
  rw [he,he',log_div hτ.ne' hp.ne']
  ring

/-- The hard trace is exactly the minimum log-radius mark. -/
theorem hard_value {n : ℕ} (_hn : 0<n) (x : Fin n → ℝ) {m ρ : ℝ}
    (hρ : 0<ρ) (hx : ∀ i,x i≠m) (j : Fin n)
    (hj : ∀ i,|x i-m|≤|x j-m|) :
    -(n:ℝ)*log (2*|x j-m|)+(n:ℝ)*log (2*ρ)=mark x m ρ j ∧
      ∀ i,mark x m ρ j≤mark x m ρ i := by
  have hjp : 0 < |x j-m| := abs_pos.mpr (sub_ne_zero.mpr (hx j))
  constructor
  · rw [mark,log_div hjp.ne' hρ.ne',log_mul (by norm_num : (2:ℝ)≠0) hjp.ne',
      log_mul (by norm_num : (2:ℝ)≠0) hρ.ne']
    ring
  · intro i
    unfold mark
    exact mul_le_mul_of_nonpos_left (log_le_log (div_pos (abs_pos.mpr (sub_ne_zero.mpr (hx i))) hρ)
      (div_le_div_of_nonneg_right (hj i) hρ.le)) (neg_nonpos.mpr (Nat.cast_nonneg n))

/-- Factoring out the minimum mark avoids singular log sums as inverse
shape goes to zero, even when the hard trace is included. -/
theorem markSum_factor {n : ℕ} (x : Fin n → ℝ) (m ρ τ : ℝ) (j : Fin n) :
    markSum x m ρ τ=exp (-mark x m ρ j/τ)*
      ∑ i,exp ((mark x m ρ j-mark x m ρ i)/τ) := by
  rw [markSum,Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro i _
  rw [← exp_add]
  congr 1
  ring


/-- A single log-radius mark at held centre is exactly exponential,
with rate 1/n. Thus the sample shape profile is an exponential
rare-arrival experiment with no power-to-exponential approximation. -/
theorem log_mark_law {μ ρ N : ℝ} (hρ : 0<ρ) (hN : 0<N) :
    (Threshold.uniformLaw (μ-ρ) (μ+ρ)).map
      (fun x ↦ -N*log (|x-μ|/ρ))=expMeasure (1/N) := by
  let U := Threshold.uniformLaw (μ-ρ) (μ+ρ)
  let f (x : ℝ) := -N*log (|x-μ|/ρ)
  have hf : Measurable f := by unfold f; fun_prop
  let _ : IsProbabilityMeasure U := Threshold.uniformLaw_probability (show μ-ρ<μ+ρ by linarith)
  let _ : IsProbabilityMeasure (expMeasure (1/N)) := isProbabilityMeasure_expMeasure (one_div_pos.mpr hN)
  let _ : IsProbabilityMeasure (U.map f) := (Measure.isProbabilityMeasure_map_iff hf.aemeasurable).2 inferInstance
  have htail (t : ℝ) : (U.map f) (Ioi t)=(expMeasure (1/N)) (Ioi t) := by
    rw [Measure.map_apply hf measurableSet_Ioi,measure_Ioi_expMeasure (one_div_pos.mpr hN)]
    let r := ρ*exp (-t/N)
    have hr : 0<r := mul_pos hρ (exp_pos _)
    have hcomp (x : ℝ) (hx : x≠μ) : t<f x ↔ |x-μ|<r := by
      have hp : 0 < |x-μ|/ρ := div_pos (abs_pos.mpr (sub_ne_zero.mpr hx)) hρ
      have he : log (|x-μ|/ρ)< -t/N ↔ |x-μ|/ρ<exp (-t/N) := by
        rw [← log_lt_log_iff hp (exp_pos _),log_exp]
      unfold f r
      constructor
      · intro ht
        simpa only [mul_comm] using (div_lt_iff₀ hρ).mp (he.mp (by
          apply (lt_div_iff₀ hN).2
          nlinarith only [ht]))
      · intro ht
        have hl := he.mpr ((div_lt_iff₀ hρ).2 (by simpa only [mul_comm] using ht))
        have hh := (lt_div_iff₀ hN).mp hl
        nlinarith only [hh]
    have hnull : U {μ}=0 := by
      unfold U Threshold.uniformLaw
      rw [smul_apply,Measure.restrict_apply (measurableSet_singleton _)]
      rw [inter_eq_left.mpr (show ({μ}:Set ℝ) ⊆ Ioo (μ-ρ) (μ+ρ) by intro x hx; have h := mem_singleton_iff.mp hx; subst x; constructor <;> linarith)]
      simp
    have hAE : ∀ᵐ x ∂U,x≠μ := by
      rw [ae_iff]
      simpa using hnull
    have he : f ⁻¹' Ioi t =ᵐ[U] Ioo (μ-r) (μ+r) := by
      filter_upwards [hAE] with x hx
      change t<f x ↔ μ-r<x ∧ x<μ+r
      rw [hcomp x hx,abs_lt]
      constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
    rw [measure_congr he]
    by_cases ht : 0≤t
    · rw [ite_eq_left ht]
      have hrρ : r≤ρ := by
        dsimp [r]
        simpa using mul_le_mul_of_nonneg_left
          (exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ht) hN.le)) hρ.le
      unfold U Threshold.uniformLaw
      rw [smul_apply,Measure.restrict_apply measurableSet_Ioo,
        inter_eq_self_of_subset_left (Ioo_subset_Ioo (by linarith) (by linarith)),Real.volume_Ioo]
      have he1 : μ+ρ-(μ-ρ)=2*ρ := by ring
      have he2 : μ+r-(μ-r)=2*r := by ring
      rw [he1,he2,smul_eq_mul,mul_comm,← div_eq_mul_inv,← ENNReal.ofReal_div_of_pos (show 0<2*ρ by positivity)]
      congr 1
      dsimp [r]
      field_simp [hρ.ne',hN.ne']
    · rw [ite_eq_right ht,ENNReal.ofReal_one]
      have hrρ : ρ≤r := by
        dsimp [r]
        simpa using mul_le_mul_of_nonneg_left
          (one_le_exp_iff.mpr (div_nonneg (by linarith) hN.le)) hρ.le
      unfold U Threshold.uniformLaw
      rw [smul_apply,Measure.restrict_apply measurableSet_Ioo,
        inter_eq_self_of_subset_right (Ioo_subset_Ioo (by linarith) (by linarith)),Real.volume_Ioo]
      rw [smul_eq_mul]
      exact ENNReal.inv_mul_cancel (by simp; linarith) ENNReal.ofReal_ne_top
  apply Measure.ext_of_Iic
  intro t
  rw [← compl_Ioi,measure_compl measurableSet_Ioi (measure_ne_top _ _),
    measure_compl measurableSet_Ioi (measure_ne_top _ _),htail]
  change (U.map f) univ - (expMeasure (1/N)) (Ioi t) = (expMeasure (1/N)) univ - (expMeasure (1/N)) (Ioi t)
  rw [measure_univ,measure_univ]

#print axioms log_mark_law
#print axioms exact_profile
#print axioms hard_value
#print axioms markSum_factor
end Asymptotics.Twopiece4GedMarkProfile
