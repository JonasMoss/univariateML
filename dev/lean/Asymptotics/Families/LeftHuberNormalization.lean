module
public import Asymptotics.Families.HuberLaplaceWindow
public import Asymptotics.Families.HuberNormalTailWindow
import Mathlib.Analysis.MeanInequalitiesPow
set_option linter.style.header false
@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftHuberNormalization

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Centering a perturbation supported on a rare window cannot remove
its leading squared L² size. This applies to either Huber endpoint's
log bump, or to its unnormalized square-root density perturbation. -/
theorem rare_centering {g : X→ℝ} (hg : MemLp g 2 ν)
    {S : Set X} (hS : MeasurableSet S) (hsupp : ∀ x∉S,g x=0) :
    (1-ν.real S)*(∫ x,g x^2 ∂ν) ≤
      (∫ x,g x^2 ∂ν)-(∫ x,g x ∂ν)^2 := by
  have hI : Integrable g ν := hg.integrable (by norm_num)
  have hSq := hg.integrable_sq
  have hgi : (∫ x,g x ∂ν) = ∫ x in S,g x ∂ν := by
    rw [← integral_indicator hS]
    congr 1
    funext x
    by_cases hx : x∈S
    · simp [hx]
    · simp [hx,hsupp x hx]
  have hsqi : (∫ x,g x^2 ∂ν) = ∫ x in S,g x^2 ∂ν := by
    rw [← integral_indicator hS]
    congr 1
    funext x
    by_cases hx : x∈S
    · simp [hx]
    · simp [hx,hsupp x hx]
  have h := integral_mul_le_Lp_mul_Lq_of_nonneg (μ := ν.restrict S)
    (p := 2) (q := 2) (f := fun _ : X ↦ (1 : ℝ)) (g := fun x ↦ |g x|)
    (by norm_num [Real.holderConjugate_iff])
    (ae_of_all _ fun _ ↦ zero_le_one) (ae_of_all _ fun _ ↦ abs_nonneg _)
    (memLp_const _) (by simpa [← Real.norm_eq_abs] using (hg.restrict S).norm)
  have h' : (∫ x in S,|g x| ∂ν) ≤ sqrt (ν.real S)*sqrt (∫ x in S,g x^2 ∂ν) := by
    simpa [Real.sqrt_eq_rpow, Real.rpow_natCast, sq_abs, measureReal_def, Measure.restrict_apply_univ] using h
  have hcs : |∫ x,g x ∂ν|≤sqrt (ν.real S)*sqrt (∫ x,g x^2 ∂ν) := by
    rw [hgi,hsqi]
    exact abs_integral_le_integral_abs.trans h'
  have hQ : 0≤∫ x,g x^2 ∂ν := integral_nonneg fun _ ↦ sq_nonneg _
  have hM : 0≤ν.real S := ENNReal.toReal_nonneg
  have hsq := pow_le_pow_left₀ (abs_nonneg _) hcs 2
  rw [sq_abs,mul_pow,sq_sqrt hM,sq_sqrt hQ] at hsq
  linarith

/-- Algebraic Hellinger normalization identity. The square-root
affinity is M/sqrt Z where M=E[g], Z=E[g²], g the unnormalized
square-root likelihood ratio. -/
theorem normalized_affinity {M Z : ℝ} (hM : 0≤M) (hZ : 0<Z) :
    2*(1-M/sqrt Z)=2*(Z-M^2)/(sqrt Z*(sqrt Z+M)) := by
  have hs := sqrt_pos.mpr hZ
  have ht : 0<sqrt Z+M := by positivity
  have he := sq_sqrt hZ.le
  field_simp [hs.ne',ht.ne']
  nlinarith

/-- For a Laplace bump, the unnormalized square-root-ratio decrement
is uniformly comparable to the original bump. The constants hold
on the entire support, not just for fixed observations. -/
theorem laplace_sqrt_bump {a : ℝ} (ha : 0<a) (z : ℝ) :
    exp (-a/4)*HuberLaplaceWindow.bump a z/2 ≤
      1-exp (-HuberLaplaceWindow.bump a z/2) ∧
    1-exp (-HuberLaplaceWindow.bump a z/2) ≤ HuberLaplaceWindow.bump a z/2 := by
  let b := HuberLaplaceWindow.bump a z
  have hb : 0≤b := HuberLaplaceWindow.bump_nonneg ha z
  have hba : b≤a/2 := HuberLaplaceWindow.bump_le_half ha z
  have hE : exp (-a/4)≤exp (-b/2) := exp_le_exp.mpr (by linarith)
  have h := mul_le_mul_of_nonneg_right hE hb
  have h' := mul_le_mul_of_nonneg_right (add_one_le_exp (b/2)) (exp_pos (-b/2)).le
  rw [add_mul,one_mul,← exp_add,show b/2+-b/2=0 by ring,exp_zero] at h'
  constructor
  · change exp (-a/4)*b/2≤1-exp (-b/2)
    linarith
  · change 1-exp (-b/2)≤b/2
    linarith [add_one_le_exp (-b/2)]

/-- The normal-tail square-root-ratio perturbation is at least half the
positive log bump; no cancellation is caused by exponentiation. -/
theorem normal_sqrt_bump {c z : ℝ} :
    (max (|z|-c) 0)^2/4 ≤ exp ((max (|z|-c) 0)^2/4)-1 := by
  linarith [add_one_le_exp ((max (|z|-c) 0)^2/4)]

#print axioms rare_centering
#print axioms normalized_affinity
#print axioms laplace_sqrt_bump
end Asymptotics.LeftHuberNormalization
