module

public import Asymptotics.Families.GandhZeroExpansion
public import Mathlib.Probability.Distributions.Gaussian.Real
public import Asymptotics.Basic.ScoreCovariance

/-!
# Information for the one-sided quantile model

Everything is expressed in the generating standard normal coordinate.
Differentiating its moment generating function twice gives the moments
for the linear score and quadratic expansion, with the same information.

## Deviations

The skew g is fixed and nonzero. The displacement coordinates a and b
are the fractional change of the endpoint at the median and of the scale.
-/

@[expose] public section

open Real MeasureTheory ProbabilityTheory Set
open Asymptotics.GandhZeroExpansion

namespace Asymptotics.GandhZeroMoments

noncomputable section

abbrev N := gaussianReal 0 1

def Mean (f : ℝ → ℝ) (a : ℝ) := Integrable f N ∧ (∫ x, f x ∂N) = a

variable {f f' : ℝ → ℝ} {a a' : ℝ}

theorem Mean.add (h : Mean f a) (h' : Mean f' a') :
    Mean (fun z ↦ f z + f' z) (a + a') :=
  ⟨h.1.add h'.1,by rw [integral_add h.1 h'.1,h.2,h'.2]⟩

theorem Mean.scale (h : Mean f a) (c : ℝ) : Mean (fun z ↦ c * f z) (c * a) :=
  ⟨h.1.const_mul _,by rw [integral_const_mul,h.2]⟩

theorem Mean.congr (h : Mean f a) (hf : ∀ z, f' z = f z) (ha : a' = a) : Mean f' a' :=
  (funext hf).symm ▸ ha.symm ▸ h

def mg (t : ℝ) := exp (t^2/2)

private theorem ii (t : ℝ) : t ∈ interior (integrableExpSet (fun z : ℝ ↦ z) N) := by
  simp [N]

theorem finite (t : ℝ) (k : ℕ) :
    Integrable (fun z ↦ z^k * exp (t*z)) N :=
  integrable_pow_mul_exp_of_mem_interior_integrableExpSet (ii t) k

private theorem mg_deriv (t : ℝ) : HasDerivAt mg (t * mg t) t := by
  convert (((hasDerivAt_id' t).pow 2).div_const 2).exp using 1 <;> try rfl
  simp only [mg,Pi.pow_apply]
  ring

private theorem mg_eq : mgf (fun z : ℝ ↦ z) N = mg := by
  ext t
  simp [N,mg,mgf_fun_id_gaussianReal]

theorem first (t : ℝ) : Mean (fun z ↦ z * exp (t*z)) (t * mg t) := by
  have h := hasDerivAt_mgf (ii t)
  rw [mg_eq] at h
  exact ⟨by simpa using finite t 1,h.unique (mg_deriv t)⟩

theorem second (t : ℝ) : Mean (fun z ↦ z^2 * exp (t*z)) ((1+t^2) * mg t) := by
  have h := hasDerivAt_iteratedDeriv_mgf (ii t) 1
  have hd : deriv mg = fun z ↦ z * mg z := funext fun z ↦ (mg_deriv z).deriv
  rw [mg_eq,iteratedDeriv_one,hd] at h
  refine ⟨finite t 2,h.unique ?_⟩
  convert (hasDerivAt_id' t).mul (mg_deriv t) using 1
  ring

theorem moment (t a b c : ℝ) :
    Mean (fun z ↦ (a + b*z + c*z^2) * exp (t*z)) ((a + b*t + c*(1+t^2)) * mg t) := by
  have h0 : Mean (fun z ↦ exp (t*z)) (mg t) :=
    ⟨by simpa using finite t 0,congrFun mg_eq t⟩
  refine (((h0.scale a).add ((first t).scale b)).add ((second t).scale c)).congr ?_ ?_
  · intro z; ring
  · ring

def W (g z : ℝ) := exp (-g*z)

def A (g z : ℝ) := ((g⁻¹)^2 - 1 - z/g) * (W g z)^2
def B (g z : ℝ) := -2 * (g⁻¹)^2 * W g z
def C (g z : ℝ) := (g⁻¹)^2 + z/g

def info (g a b : ℝ) :=
  (1 + (g⁻¹)^2) * mg (-2*g) * a^2 - 2 * (g⁻¹)^2 * mg (-g) * a*b + (g⁻¹)^2 * b^2

theorem W_sq (g z : ℝ) : W g z ^ 2 = exp ((-2*g)*z) := by
  rw [W,pow_two,← exp_add]
  congr 1; ring

variable {g : ℝ}

theorem center (hg : g ≠ 0) (a b : ℝ) :
    Mean (fun z ↦ linear g z (W g z * a) b) 0 := by
  refine ((moment (-g) (-a) (-a/g) 0).add (moment 0 0 (b/g) 0)).congr ?_ ?_
  · intro z
    simp only [linear,W,zero_mul,exp_zero]
    ring
  · field_simp
    ring

theorem square (hg : g ≠ 0) (a b : ℝ) :
    Mean (fun z ↦ (linear g z (W g z * a) b)^2) (info g a b) := by
  refine (((moment (-2*g) (a^2) (2*a^2/g) (a^2/g^2)).add
    (moment (-g) 0 (-2*a*b/g) (-2*a*b/g^2))).add
    (moment 0 0 0 (b^2/g^2))).congr ?_ ?_
  · intro z
    rw [← W_sq]
    simp only [linear,W,zero_mul,exp_zero]
    ring
  · have he : mg 0 = 1 := by simp [mg]
    rw [he,info]
    field_simp
    ring

theorem meanA (hg : g ≠ 0) : Mean (A g) ((1 + (g⁻¹)^2) * mg (-2*g)) := by
  refine (moment (-2*g) ((g⁻¹)^2-1) (-1/g) 0).congr ?_ ?_
  · intro z; rw [A,W_sq]; ring
  · field_simp
    ring

theorem meanB (g : ℝ) : Mean (B g) (-2 * (g⁻¹)^2 * mg (-g)) := by
  refine (moment (-g) (-2*(g⁻¹)^2) 0 0).congr ?_ ?_
  · intro z; rw [B,W]; ring
  · ring

theorem meanC (g : ℝ) : Mean (C g) ((g⁻¹)^2) := by
  refine (moment 0 ((g⁻¹)^2) (1/g) 0).congr ?_ ?_
  · intro z; simp only [C,zero_mul,exp_zero]; ring
  · simp [mg]

theorem quadratic_eq (g z a b : ℝ) :
    quadratic g z (W g z * a) b = A g z * a^2 + B g z * a*b + C g z * b^2 := by
  unfold quadratic A B C
  ring

def envelope (g K z : ℝ) := cost g z * (K * (1 + W g z))^3

theorem envelope_finite (g K : ℝ) : Integrable (envelope g K) N := by
  have h (t : ℝ) : Integrable (fun z ↦ cost g z * exp (t*z)) N := by
    refine (moment t (100*(1+g^2+(g⁻¹)^2)) 0 100).1.congr (ae_of_all _ fun z ↦ ?_)
    unfold cost
    ring
  refine ((((h 0).add ((h (-g)).const_mul 3)).add
    ((h (-2*g)).const_mul 3)).add (h (-3*g)) |>.const_mul (K^3)).congr
      (ae_of_all _ fun z ↦ ?_)
  have he : exp (-3*g*z) = W g z ^ 3 := by
    rw [pow_succ,W_sq,W,← exp_add]; congr 1; ring
  simp only [Pi.add_apply,zero_mul,exp_zero,he,← W_sq, envelope]
  unfold W
  ring

end
end Asymptotics.GandhZeroMoments
end
