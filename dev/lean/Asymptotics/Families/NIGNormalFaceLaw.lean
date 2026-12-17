module

public import Asymptotics.Families.NIGNormalClosed
public import UnivariateML.Family.NIGFaces
import Mathlib.Tactic

set_option linter.style.header false

/-! # Gaussian and inverse Gaussian laws on the zero-shape face

At zero fourth coordinate the skew coordinate A selects the law.
For nonzero A the threshold is the mean minus the standard deviation
divided by A. The distance on the supported side has inverse Gaussian
shape s / |A|³ and rate 1 / (2 s |A|), where s is the standard deviation.

## Deviations

The log identities for the two orientations require strict support.
They make no assertion about the totalized log outside support.
-/

@[expose] public section
open Real ProbabilityTheory UnivariateML.NIGFaces
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGBoundaryNormalSeam

variable {u : V} {x : ℝ}

private theorem face_formula (hb : u 3 = 0)
    (hp : 0 < 1 + u 2 * ((x - u 0) / sqrt (1 + u 1))) :
    let z := (x - u 0) / sqrt (1 + u 1)
    let q := 1 + u 2 * z
    closedLog u x = -log (2 * π) / 2 - 3 * log q / 2 - z^2 / (2*q) - log (1+u 1) / 2 := by
  intro z q
  have hd : D (u 2) 0 z = q^2 := by simp [D,q]
  have hh : sqrt (D (u 2) 0 z) + 1 + u 2*z = 2*q := by
    rw [hd,sqrt_sq hp.le]
    unfold q
    ring
  rw [closedLog,ite_eq_left hb,proxy,hb]
  change smoothSecond (u 2) 0 z - _ = _
  rw [smoothSecond,smoothLog,hh,hd,log_pow]
  simp only [mul_zero,zero_div]
  ring

theorem closedLog_gaussian (hv : 0 < 1 + u 1) (ha : u 2 = 0) (hb : u 3 = 0) (x : ℝ) :
    closedLog u x = log (gaussianPDFReal (u 0) (1 + u 1).toNNReal x) := by
  rw [face_formula hb (x := x) (by simp [ha])]
  dsimp only
  rw [gaussianPDFReal,Real.coe_toNNReal _ hv.le,log_mul (by positivity) (exp_pos _).ne',
    log_inv,log_sqrt (by positivity),log_mul (by positivity) hv.ne',log_exp,ha,
    zero_mul,add_zero,log_one,div_pow,sq_sqrt hv.le,mul_one,div_div,mul_comm (1+u 1) 2]
  ring

private theorem ig_log {s a q z : ℝ} (hs : 0 < s) (ha : 0 < a) (hq : 0 < q)
    (he : (q - 1) ^ 2 = a ^ 2 * z ^ 2) :
    log (igDensity (s/a^3) (1/(2*s*a)) (s*q/a)) =
      -log (2 * π) / 2 - 3 * log q / 2 - z^2 / (2*q) - log (s^2) / 2 := by
  have hh : 2*(s/a^3)*(1/(2*s*a)) = (1/a^2)^2 := by field_simp
  have ht : sqrt (2*(s/a^3)*(1/(2*s*a))) - s/a^3/(2*(s*q/a)) - 1/(2*s*a)*(s*q/a) =
      -(z^2 / (2*q)) := by
    rw [hh,sqrt_sq (by positivity)]
    field_simp
    linear_combination -he
  have hp : s/a^3/(2*π*(s*q/a)^3) = 1/(2*π*q^3*s^2) := by field_simp
  rw [igDensity,ite_eq_left (by positivity),ht,hp,log_mul (by positivity) (exp_pos _).ne',
    log_sqrt (by positivity),log_exp,one_div,log_inv,log_mul (by positivity) (by positivity),
    log_mul (by positivity) (by positivity),log_pow]
  ring

private theorem closedLog_ig (hv : 0 < 1 + u 1) (ha : u 2 ≠ 0) (hb : u 3 = 0)
    (hp : 0 < 1 + u 2 * ((x - u 0) / sqrt (1 + u 1))) :
    let s := sqrt (1 + u 1)
    let q := 1 + u 2 * ((x - u 0) / s)
    closedLog u x = log (igDensity (s/|u 2|^3) (1/(2*s*|u 2|)) (s*q/|u 2|)) := by
  intro s q
  have he : (q-1)^2 = |u 2|^2 * ((x - u 0) / s)^2 := by
    rw [sq_abs,← mul_pow]
    simp [q]
  rw [face_formula hb hp,ig_log (sqrt_pos.mpr hv) (abs_pos.mpr ha) hp he,sq_sqrt hv.le]

theorem closedLog_rightIG (hv : 0 < 1 + u 1) (ha : 0 < u 2) (hb : u 3 = 0)
    (hp : 0 < 1 + u 2 * ((x - u 0) / sqrt (1 + u 1))) :
    let s := sqrt (1 + u 1)
    let m := u 0 - s / u 2
    closedLog u x = log (igDensity (s / |u 2| ^ 3) (1 / (2 * s * |u 2|)) (x - m)) := by
  intro s m
  have hs : 0 < s := sqrt_pos.mpr hv
  have hd : s * (1 + u 2 * ((x - u 0) / s)) / |u 2| = x - m := by
    rw [abs_of_pos ha]
    unfold m
    field_simp
    ring
  rw [← hd]
  exact closedLog_ig hv ha.ne' hb hp

theorem closedLog_leftIG (hv : 0 < 1 + u 1) (ha : u 2 < 0) (hb : u 3 = 0)
    (hp : 0 < 1 + u 2 * ((x - u 0) / sqrt (1 + u 1))) :
    let s := sqrt (1 + u 1)
    let m := u 0 - s / u 2
    closedLog u x = log (igDensity (s / |u 2| ^ 3) (1 / (2 * s * |u 2|)) (m - x)) := by
  intro s m
  have hs : 0 < s := sqrt_pos.mpr hv
  have hd : s * (1 + u 2 * ((x - u 0) / s)) / |u 2| = m - x := by
    rw [abs_of_neg ha]
    unfold m
    field_simp [ha.ne]
    ring
  rw [← hd]
  exact closedLog_ig hv ha.ne hb hp

end Asymptotics.NIGNormalFit
