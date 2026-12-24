module
public import Asymptotics.Families.GedCuspL2
public import Asymptotics.Families.GedSubunitLocation
public import Asymptotics.Held.Coordinates
import all Asymptotics.Families.GedCuspL2
import Mathlib.Tactic.FinCases

set_option linter.style.header false
set_option maxHeartbeats 400000
/-! # GED location coordinates and score moments

## Deviations

Fixed width and shape. The score moments require shape greater than one half.
-/
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit

local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 1)

theorem norm_coord (u : U) : ‖u‖=|u 0| := by
  apply (sq_eq_sq₀ (norm_nonneg _) (abs_nonneg _)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,sq_abs]

theorem scalar_inner (a : ℝ) (u : U) : ⟪Held.scalar a,u⟫=a*u 0 := by
  simp [Held.scalar,PiLp.inner_apply,mul_comm]

noncomputable def scoreField (p : Parameter) (x : ℝ) (u : U) : U :=
  Held.scalar (locationScore (u 0,p.2.1,p.2.2) x)

noncomputable def criterion (p : Parameter) (x : ℝ) (u : U) :=
  logDensity x (u 0,p.2.1,p.2.2)

noncomputable def info (p : Parameter) : Matrix (Fin 1) (Fin 1) ℝ :=
  !![locationInformation p]

theorem score_moments {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) :
    ScoreMoments (law p) (fun x ↦ scoreField p x (Held.scalar p.1)) (info p) := by
  let := law_isProbabilityMeasure hp
  have hI := locationInformation_pos hp hv
  have hi : (info p).PosDef := by
    have he : info p=Matrix.diagonal (fun _ : Fin 1 ↦ locationInformation p) := by
      ext i j;fin_cases i;fin_cases j;rfl
    rw [he,Matrix.posDef_diagonal_iff]
    exact fun _ ↦ hI
  refine ⟨hi,Held.measurable_scalar.comp (location_score_measurable p),?_,?_,?_⟩
  · intro u
    simp_rw [scoreField,scalar_inner]
    exact (location_score_memLp hp hv).mul_const _
  · intro u
    simp_rw [scoreField,scalar_inner]
    change (∫ x,locationScore p x*u 0 ∂law p)=0
    rw [integral_mul_const,location_score_centered hp,zero_mul]
  · intro u
    simp_rw [scoreField,scalar_inner]
    rw [variance_mul_const]
    change Var[locationScore p;law p]*(u 0)^2= _
    rw [location_score_variance hp hv,real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [info,Matrix.mulVec,dotProduct,locationInformation]
    ring

end Asymptotics.GedSubunit
end
