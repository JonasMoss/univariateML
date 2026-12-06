module

public import Asymptotics.Families.NSBetaMixedUniform

set_option linter.style.header false

@[expose] public section
open Set Real Filter Topology MeasureTheory
open scoped BigOperators

namespace Asymptotics.NSBetaTwoEdgeInteraction

open NSBetaMixedContrast

/-- Decompose the two-edge problem into the two one-edge contrasts and
the fixed-endpoint nuisance contrast, evaluated at the same nuisance
parameter. The only residual is the width interaction. -/
theorem split_bound {n : ℕ} (d : Fin n→ℝ) (a b A B u v : ℝ)
    (hu : |u|≤1/4) (hv : |v|≤1/4) :
    |(contrast d A B u v-contrast d a b 0 0) -
       ((contrast d A B u 0-contrast d A B 0 0)+
        (contrast d A B 0 v-contrast d A B 0 0)+
        (contrast d A B 0 0-contrast d a b 0 0))| ≤
       4*(n:ℝ)* |A+B-1| * |u| * |v| := by
  rw [show (contrast d A B u v-contrast d a b 0 0) -
       ((contrast d A B u 0-contrast d A B 0 0)+
        (contrast d A B 0 v-contrast d A B 0 0)+
        (contrast d A B 0 0-contrast d a b 0 0)) =
      contrast d A B u v-contrast d A B u 0-contrast d A B 0 v+
        contrast d A B 0 0 by ring,
    endpoint_interaction,abs_mul,abs_mul,abs_neg,abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ)≤n)]
  have H := mul_le_mul_of_nonneg_left (width_interaction_bound hu hv)
    (mul_nonneg (Nat.cast_nonneg n) (abs_nonneg (A+B-1)))
  convert H using 1 <;> ring

/-- The interaction disappears uniformly on bounded scaled windows when
n/(r_left r_right) vanishes. The statement does not make a claim about
independence of the two edge processes. -/
theorem scaled_split_bound {n : ℕ} (d : Fin n→ℝ) (a b A B x y R S M C : ℝ)
    (hR : 0<R) (hS : 0<S) (hM : 0≤M) (hx : |x|≤M) (hy : |y|≤M)
    (hC : |A+B-1|≤C) (hRM : 4*M≤R) (hSM : 4*M≤S) :
    |(contrast d A B (x/R) (y/S)-contrast d a b 0 0) -
       ((contrast d A B (x/R) 0-contrast d A B 0 0)+
        (contrast d A B 0 (y/S)-contrast d A B 0 0)+
        (contrast d A B 0 0-contrast d a b 0 0))| ≤
      4*C*M^2*((n:ℝ)/(R*S)) := by
  have hu : |x/R|≤1/4 := by
    rw [abs_div,abs_of_pos hR]
    apply (div_le_iff₀ hR).mpr
    linarith
  have hv : |y/S|≤1/4 := by
    rw [abs_div,abs_of_pos hS]
    apply (div_le_iff₀ hS).mpr
    linarith
  apply (split_bound d a b A B (x/R) (y/S) hu hv).trans
  rw [abs_div,abs_div,abs_of_pos hR,abs_of_pos hS]
  have hC0 := (abs_nonneg _).trans hC
  have h1 := mul_le_mul_of_nonneg_left hC (show 0≤4*(n:ℝ) by positivity)
  have h2 := div_le_div_of_nonneg_right hx hR.le
  have h3 := div_le_div_of_nonneg_right hy hS.le
  have H := mul_le_mul (mul_le_mul h1 h2 (by positivity) (by positivity))
    h3 (by positivity) (by positivity)
  convert H using 1
  ring_nf

end Asymptotics.NSBetaTwoEdgeInteraction
