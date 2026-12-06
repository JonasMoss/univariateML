module

public import UnivariateML.Generic.NIGBessel
import all UnivariateML.Generic.NIGBessel
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.NIGBoundaryBessel
open UnivariateML.NIGBessel

/-- The square-root expansion has a uniform quadratic error on the
entire nonnegative half-line. -/
theorem sqrt_remainder {x : ℝ} (hx : 0 ≤ x) :
    1+x/2-x^2/8 ≤ sqrt (1+x) ∧ sqrt (1+x) ≤ 1+x/2 := by
  have hs : 1 ≤ sqrt (1+x) := by simpa using sqrt_le_sqrt (show 1≤1+x by linarith)
  have hs2 := sq_sqrt (show 0≤1+x by positivity)
  have he : (sqrt (1+x)-1)^2 ≤ x^2/4 := by
    have hup : sqrt (1+x) ≤ 1+x/2 := by
      apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
      rw [hs2]
      nlinarith
    have h := (sq_le_sq₀ (sub_nonneg.mpr hs) (show 0≤x/2 by positivity)).mpr
      (show sqrt (1+x)-1≤x/2 by linarith)
    nlinarith
  constructor <;> nlinarith

private theorem int_five_halves :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*(sqrt u*u^2)) (Ioi 0) := by
  apply (GammaIntegral_convergent (show (0:ℝ)<7/2 by norm_num)).congr
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
  rw [sqrt_eq_rpow, show (7:ℝ)/2-1 = 1/2+2 by norm_num,
    rpow_add (mem_Ioi.mp hu)]
  norm_num

private theorem gamma_five_halves :
    ∫ u in Ioi (0:ℝ), exp (-u)*(sqrt u*u^2) = (15/4)*(sqrt π/2) := by
  calc
    _ = Gamma (7/2) := by
      rw [Gamma_eq_integral (by norm_num : (0:ℝ)<7/2)]
      apply setIntegral_congr_fun measurableSet_Ioi
      intro u hu
      dsimp only
      rw [sqrt_eq_rpow, show (7:ℝ)/2-1 = 1/2+2 by norm_num,
        rpow_add (mem_Ioi.mp hu)]
      norm_num
    _ = _ := by
      rw [show (7:ℝ)/2 = 5/2+1 by norm_num, Gamma_add_one (by norm_num),
        show (5:ℝ)/2 = 3/2+1 by norm_num, Gamma_add_one (by norm_num),
        show (3:ℝ)/2 = 1/2+1 by norm_num, Gamma_add_one (by norm_num),
        Gamma_one_half_eq]
      ring

/-- First-order normalized Bessel expansion with a global explicit
second-order remainder. This is the large-argument seam required
by both the IG and normal faces. -/
theorem normalized_first_order {z : ℝ} (hz : 0<z) :
    1+3/(8*z)-15/(128*z^2) ≤ normalized z ∧
      normalized z ≤ 1+3/(8*z) := by
  let C := sqrt (2*z)
  let K := sqrt π/2
  let A := 1/(4*z)
  let B := 1/(32*z^2)
  have hC : 0<C := by dsimp [C]; positivity
  have hK : 0<K := by dsimp [K]; positivity
  have hP : 0<K*C := mul_pos hK hC
  have hI := ((int_half.add (int_three_halves.mul_const A)).sub
      (int_five_halves.mul_const B)).mul_const C
  have hJ := (int_half.add (int_three_halves.mul_const A)).mul_const C
  have he (u : ℝ) (hu : 0<u) :
      sqrt (u*(u+2*z)) = sqrt u*C*sqrt (1+u/(2*z)) := by
    rw [sqrt_mul hu.le, mul_assoc, ← sqrt_mul (show 0≤2*z by positivity)]
    congr 1
    field_simp
    rw [add_comm u (2*z)]
  have hlo := setIntegral_mono_on hI (scaled_int hz.le) measurableSet_Ioi (fun u hu ↦ by
    have hu' := mem_Ioi.mp hu
    simp only [Pi.mul_apply, Pi.sub_apply, Pi.add_apply]
    rw [he u hu']
    have h := (sqrt_remainder (show 0≤u/(2*z) by positivity)).1
    have hm := mul_le_mul_of_nonneg_left h
      (show 0≤exp (-u)*sqrt u*C by positivity)
    dsimp [A,B] at *
    convert hm using 1 <;> field_simp <;> ring)
  have hup := setIntegral_mono_on (scaled_int hz.le) hJ measurableSet_Ioi (fun u hu ↦ by
    have hu' := mem_Ioi.mp hu
    simp only [Pi.mul_apply, Pi.add_apply]
    rw [he u hu']
    have h := (sqrt_remainder (show 0≤u/(2*z) by positivity)).2
    have hm := mul_le_mul_of_nonneg_left h
      (show 0≤exp (-u)*sqrt u*C by positivity)
    dsimp [A] at *
    convert hm using 1 <;> field_simp <;> ring)
  let F (u : ℝ) := exp (-u)*sqrt u
  let H (u : ℝ) := exp (-u)*(sqrt u*u)*A
  let J (u : ℝ) := exp (-u)*(sqrt u*u^2)*B
  have hF : IntegrableOn F (Ioi 0) := int_half
  have hH : IntegrableOn H (Ioi 0) := int_three_halves.mul_const A
  have hJ' : IntegrableOn J (Ioi 0) := int_five_halves.mul_const B
  have hiLo : (∫ u in Ioi 0, (F u+H u-J u)*C) =
      ((∫ u in Ioi 0,F u)+(∫ u in Ioi 0,H u)-(∫ u in Ioi 0,J u))*C := by
    rw [integral_mul_const]
    congr 1
    have hsub := integral_sub (hF.add hH) hJ'
    simp only [Pi.add_apply] at hsub
    rw [integral_add hF hH] at hsub
    exact hsub
  have hiUp : (∫ u in Ioi 0,(F u+H u)*C) =
      ((∫ u in Ioi 0,F u)+(∫ u in Ioi 0,H u))*C := by
    rw [integral_mul_const,integral_add hF hH]
  change (∫ u in Ioi 0,(F u+H u-J u)*C) ≤ scaled z at hlo
  change scaled z ≤ (∫ u in Ioi 0,(F u+H u)*C) at hup
  rw [hiLo] at hlo
  rw [hiUp] at hup
  dsimp [F,H,J] at hlo hup
  rw [integral_mul_const,integral_mul_const,gamma_half,gamma_three_halves,gamma_five_halves] at hlo
  rw [integral_mul_const,gamma_half,gamma_three_halves] at hup
  change (K+(3/2*K)*A-(15/4*K)*B)*C ≤ scaled z at hlo
  change scaled z ≤ (K+(3/2*K)*A)*C at hup
  unfold normalized
  change _ ≤ scaled z/(K*C) ∧ scaled z/(K*C) ≤ _
  constructor
  · apply (le_div_iff₀ hP).mpr
    convert hlo using 1
    dsimp [A,B]
    field_simp
    <;> ring
  · apply (div_le_iff₀ hP).mpr
    convert hup using 1
    dsimp [A]
    field_simp
    <;> ring

/-- Logarithmic seam remainder, uniform for every positive argument.
It follows from the normalized expansion and elementary logarithmic
bounds; no formal asymptotic-series interchange is required. -/
theorem log_normalized_first_order {z : ℝ} (hz : 0<z) :
    3/(8*z)-33/(128*z^2) ≤ log (normalized z) ∧
    log (normalized z) ≤ 3/(8*z) := by
  let u := normalized z
  let w := 3/(8*z)
  have hu : 1≤u := (normalized_bounds hz).1
  have hup : u≤1+w := (normalized_first_order hz).2
  have hlo : 1+w-15/(128*z^2)≤u := (normalized_first_order hz).1
  have hpos : 0<u := zero_lt_one.trans_le hu
  have hW : 0≤w := by dsimp [w]; positivity
  have hlog := log_le_sub_one_of_pos hpos
  have hInv := log_le_sub_one_of_pos (inv_pos.mpr hpos)
  rw [log_inv] at hInv
  have he : (u-1)^2≤w^2 :=
    (sq_le_sq₀ (sub_nonneg.mpr hu) hW).mpr (by linarith)
  have hfrac : 1-u⁻¹ ≥ (u-1)-(u-1)^2 := by
    have H : (u-1)-(u-1)^2≤(u-1)/u := by
      apply (le_div_iff₀ hpos).mpr
      nlinarith only [mul_nonneg (sq_nonneg (u-1)) (sub_nonneg.mpr hu)]
    have E : (u-1)/u=1-u⁻¹ := by field_simp
    rwa [E] at H
  have hw2 : w^2=18/(128*z^2) := by dsimp [w]; field_simp; ring
  change w-33/(128*z^2)≤log u ∧ log u≤w
  rw [hw2] at he
  have hsum : 33/(128*z^2)=15/(128*z^2)+18/(128*z^2) := by ring
  rw [hsum]
  constructor <;> linarith

#print axioms log_normalized_first_order
#print axioms sqrt_remainder
#print axioms normalized_first_order
end Asymptotics.NIGBoundaryBessel
end
