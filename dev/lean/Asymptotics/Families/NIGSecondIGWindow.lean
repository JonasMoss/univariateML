module

public import Asymptotics.Families.NIGContinuationIGWindow
public import Asymptotics.Families.NIGContinuationIGLaw
public import Asymptotics.Families.NIGContinuationSampleWindow
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Filter Topology MeasureTheory
open Asymptotics.NIGContinuationIGLaw
open Asymptotics.NIGContinuationSampleWindow
open UnivariateML.NIGCollapse
namespace Asymptotics.NIGSecondIGWindow

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Every fixed root-n window eventually lies to the left of all observations
in the positive IG orientation, almost surely. -/
theorem safe_window {h t R : ℝ} (hh : 0<h) (ht : 0<t) (hR : 0<R)
    (s : IIDSample P (law h t)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ i : ℕ, i<n → 2*R/sqrt (n:ℝ)≤s.obs i ω := by
  have hpos : ∀ᵐ ω ∂P, ∀ i,0<s.obs i ω := by
    rw [ae_all_iff]
    intro i
    exact ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr (positive_side hh ht)
  filter_upwards [hpos,maximum_rootN_small s measurable_inv (inverse_power_integrable hh ht 4)
    (inv_pos.mpr (mul_pos (by norm_num : (0:ℝ)<2) hR))] with ω hp hw
  filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro i hi
  have H := hn i hi
  rw [abs_of_pos (inv_pos.mpr (hp i))] at H
  have hN : 0<sqrt (n:ℝ) := sqrt_pos.mpr (by exact_mod_cast hn0)
  apply (div_le_iff₀ hN).mpr
  have H' := (le_div_iff₀ (show 0<2*R by positivity)).mp
    (show (s.obs i ω)⁻¹≤sqrt (n:ℝ)/(2*R) by simpa [div_eq_mul_inv,mul_comm] using H)
  have H'' := (mul_le_mul_of_nonneg_right H' (hp i).le)
  calc
    2*R = ((s.obs i ω)⁻¹*(2*R))*(s.obs i ω) := by field_simp [(hp i).ne']
    _ ≤ sqrt (n:ℝ)*(s.obs i ω) := H''
    _ = s.obs i ω*sqrt (n:ℝ) := by ring

/-- Uniform sample Bessel remainder over bounded root-n perturbations.
The bound holds for all positive shapes, independently of their variation. -/
theorem uniform_bessel_bound {h t R : ℝ} (hh : 0<h) (ht : 0<t) (hR : 0<R)
    (s : IIDSample P (law h t)) :
    ∃ C>0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ H r m : ℝ, 0<H → 0<r → r≤R/sqrt (n:ℝ) → |m|≤R/sqrt (n:ℝ) →
      |∑ i : Fin n, (log (UnivariateML.NIGBessel.normalized
        ((1/r)*NIGBoundaryIGSeam.Q H r (s.obs i ω-m)))-
        (3*r/(8*NIGBoundaryIGSeam.Q H r (s.obs i ω-m))-
          3*r^2/(16*(NIGBoundaryIGSeam.Q H r (s.obs i ω-m))^2)))|
        ≤ C/sqrt (n:ℝ) := by
  let M := 1+|∫ x,(x⁻¹)^3 ∂law h t|
  have hM : 0<M := by dsimp [M]; positivity
  refine ⟨8*R^3*M,by positivity,?_⟩
  filter_upwards [safe_window hh ht hR s,
    s.empiricalMean_tendsto_ae (measurable_inv.pow_const 3)
      (inverse_power_integrable hh ht 3)] with ω hw hm
  have hb := hm.eventually_lt_const (show (∫ x,(x⁻¹)^3 ∂law h t)<M by
    dsimp [M]; linarith [le_abs_self (∫ x,(x⁻¹)^3 ∂law h t)])
  filter_upwards [hw,hb,eventually_gt_atTop (0:ℕ)] with n hn hsum hn0
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn0
  have hsqrt : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  have hsum' : (∑ i : Fin n,(s.obs i ω)⁻¹^3)≤(n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i∈Finset.range n,(s.obs i ω)⁻¹^3)<M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hnR] at hsum
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i ω)⁻¹^3)]
    linarith
  intro H r m hH hr hwr hm
  calc
    _ ≤ 8*r^3*(∑ i : Fin n,(s.obs i ω)⁻¹^3) :=
      NIGContinuationIGWindow.sample_shifted_bessel_cubic hH hr hwr hm
        (fun i : Fin n ↦ s.obs i ω) (fun i ↦ by simpa [mul_div_assoc] using hn i i.isLt)
    _ ≤ 8*r^3*((n:ℝ)*M) := mul_le_mul_of_nonneg_left hsum' (by positivity)
    _ ≤ 8*(R/sqrt (n:ℝ))^3*((n:ℝ)*M) := by gcongr
    _ = 8*R^3*M/sqrt (n:ℝ) := by
      field_simp
      nlinarith [sq_sqrt hnR.le]

#print axioms uniform_bessel_bound
#print axioms safe_window
end Asymptotics.NIGSecondIGWindow
