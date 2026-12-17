module

public import Asymptotics.Families.NIGLevyBase
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quadratic loss at the Lévy corner

The base log likelihood splits into the score quadratic, a Taylor
remainder and the centered empirical second derivative. This is an
algebraic identity before taking expectations.

## Deviations

Only shape, threshold and noise enter the quadratic. All logarithms
are totalized and the true orientation is positive.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGContinuationIGQuadratic
open NIGIGExpansion (base logModel linear approxLog)
open NIGLevyScore (information score projection_eq)

variable {h : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "op" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

noncomputable def loss (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) :=
  Face.criterion (op (information h)) (normalizedScore s (score h) n ω)

theorem decompose (s : IIDSample P (law h 0))
    {n : ℕ} (hn : 0 < n) {ω : Ω} (v : V) (r : ℝ) :
    ll s n ω (r • v) - base s n ω + loss s n ω (√(n:ℝ) • (r • v)) =
      (∑ i ∈ Finset.range n, (logModel (h+v 0*r) 0 (v 1*r) (v 2*r) (s.obs i ω) -
        approxLog h 0 (v 0) 0 (v 1) (v 2) r (s.obs i ω))) +
      (n:ℝ)*r^2/2 * (empiricalMean s (fun x ↦ second h 0 (v 0) 0 (v 1) (v 2) x) n ω +
        ⟪op (information h) v,v⟫) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hn2 := sq_sqrt hn'.le
  have hnn : √(n:ℝ) ≠ 0 := by positivity
  have hl : loss s n ω (√(n:ℝ) • (r • v)) =
      (n:ℝ)*r^2/2 * ⟪op (information h) v,v⟫ -
      (∑ i ∈ Finset.range n, linear h 0 (v 0) 0 (v 1) (v 2) (s.obs i ω))*r := by
    simp only [loss,Face.criterion,normalizedScore,map_smul,real_inner_smul_left,
      real_inner_smul_right,sum_inner,projection_eq,linear,zero_mul,add_zero]
    field_simp
    linear_combination (r^2 * ⟪op (information h) v,v⟫) * hn2
  rw [hl]
  have he : ll s n ω (r • v) =
      ∑ i ∈ Finset.range n, logModel (h+v 0*r) 0 (v 1*r) (v 2*r) (s.obs i ω) := by
    simp only [ll,PiLp.smul_apply,smul_eq_mul,mul_comm r]
  rw [he]
  simp only [base,approxLog,empiricalMean,smul_eq_mul,Finset.sum_sub_distrib,
    Finset.sum_add_distrib,← Finset.sum_mul,← Finset.sum_div]
  field_simp
  ring

end Asymptotics.NIGLevyExpansion
