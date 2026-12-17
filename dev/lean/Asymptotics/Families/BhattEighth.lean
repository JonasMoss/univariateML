module

public import Asymptotics.Families.BhattNormalLogTaylor
import all Asymptotics.Families.BhattNormalLogTaylor
import all Asymptotics.Families.BhattNormalContrast
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false

/-! # Eighth-order log expansion at the normal member of the Bhattacharjee family

Differentiate the Gaussian kernel via its two-term Hermite recurrence.
For the log derivatives use the product rule on A' = A H' with H = log A.
Normalizing by A before bounding avoids an exponential envelope in the residual.

## Deviations

The width and residual here are divided by the Gaussian component standard
deviation. Matching total variance is a separate change of variables.
-/

@[expose] public section
open Real Set Filter Topology
open scoped ContDiff
namespace Asymptotics.BhattEighth
open BhattNormalContrast BhattNormalLogTaylor

private noncomputable def step (k : ℝ) (F G : ℝ → ℝ → ℝ → ℝ) (z t u : ℝ) :=
  (-z*u-t*u^2) * F z t u - k*u^2 * G z t u

private theorem step_deriv {k z t u : ℝ} {F G L : ℝ → ℝ → ℝ → ℝ}
    (hf : HasDerivAt (fun v ↦ F z v u) (L z t u) t)
    (hg : HasDerivAt (fun v ↦ G z v u) (F z t u) t) :
    HasDerivAt (fun v ↦ step k F G z v u) (step (k+1) L F z t u) t := by
  have h := (hasDerivAt_const t (-z*u)).sub ((hasDerivAt_id t).mul_const (u^2))
  convert (h.mul hf).sub (hg.const_mul (k*u^2)) using 1
  · rfl
  · unfold step
    simp only [Pi.sub_apply, id_eq]
    ring

private theorem step_cont {k z : ℝ} {F G : ℝ → ℝ → ℝ → ℝ}
    (hf : Continuous (fun p : ℝ × ℝ ↦ F z p.1 p.2))
    (hg : Continuous (fun p : ℝ × ℝ ↦ G z p.1 p.2)) :
    Continuous (fun p : ℝ × ℝ ↦ step k F G z p.1 p.2) := by
  unfold step
  fun_prop

private theorem k6_eq : kernel6 = step 5 kernel5 kernelDDDD := by
  funext z t u
  unfold step kernel6 kernel5 kernelDDDD
  ring

private theorem k5_cont (z : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ kernel5 z p.1 p.2) := by unfold kernel5 kernel; fun_prop

private theorem k6_cont (z : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ kernel6 z p.1 p.2) := by unfold kernel6 kernel; fun_prop

private noncomputable def kernel7 := step 6 kernel6 kernel5

private theorem kernel6_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernel6 z v u) (kernel7 z t u) t := by
  have h := step_deriv (k := 5) (kernel5_deriv z t u) (kernel4_deriv z t u)
  rw [← k6_eq] at h
  norm_num at h
  exact h

private theorem k7_cont (z : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ kernel7 z p.1 p.2) :=
  step_cont (k := 6) (k6_cont z) (k5_cont z)

private noncomputable def kernel8 := step 7 kernel7 kernel6

private theorem kernel7_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernel7 z v u) (kernel8 z t u) t := by
  have h := step_deriv (k := 6) (kernel6_deriv z t u) (kernel5_deriv z t u)
  norm_num at h
  exact h

private theorem k8_cont (z : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ kernel8 z p.1 p.2) :=
  step_cont (k := 7) (k7_cont z) (k6_cont z)

private noncomputable def kernel9 := step 8 kernel8 kernel7

private theorem kernel8_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernel8 z v u) (kernel9 z t u) t := by
  have h := step_deriv (k := 7) (kernel7_deriv z t u) (kernel6_deriv z t u)
  norm_num at h
  exact h

private theorem k9_cont (z : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ kernel9 z p.1 p.2) :=
  step_cont (k := 8) (k8_cont z) (k7_cont z)

private noncomputable def kernel10 := step 9 kernel9 kernel8

private theorem kernel9_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernel9 z v u) (kernel10 z t u) t := by
  have h := step_deriv (k := 8) (kernel8_deriv z t u) (kernel7_deriv z t u)
  norm_num at h
  exact h

private theorem k10_cont (z : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ kernel10 z p.1 p.2) :=
  step_cont (k := 9) (k9_cont z) (k8_cont z)

private noncomputable def average6 (z t : ℝ) := (∫ u in (-1:ℝ)..1, kernel6 z t u)/2
private noncomputable def average7 (z t : ℝ) := (∫ u in (-1:ℝ)..1, kernel7 z t u)/2
private noncomputable def average8 (z t : ℝ) := (∫ u in (-1:ℝ)..1, kernel8 z t u)/2
private noncomputable def average9 (z t : ℝ) := (∫ u in (-1:ℝ)..1, kernel9 z t u)/2
private noncomputable def average10 (z t : ℝ) := (∫ u in (-1:ℝ)..1, kernel10 z t u)/2

private theorem average6_deriv (z t : ℝ) :
    HasDerivAt (average6 z) (average7 z t) t :=
  differentiate_average (k6_cont z) (k7_cont z) (kernel6_deriv z) t

private theorem average7_deriv (z t : ℝ) :
    HasDerivAt (average7 z) (average8 z t) t :=
  differentiate_average (k7_cont z) (k8_cont z) (kernel7_deriv z) t

private theorem average8_deriv (z t : ℝ) :
    HasDerivAt (average8 z) (average9 z t) t :=
  differentiate_average (k8_cont z) (k9_cont z) (kernel8_deriv z) t

private theorem average9_deriv (z t : ℝ) :
    HasDerivAt (average9 z) (average10 z t) t :=
  differentiate_average (k9_cont z) (k10_cont z) (kernel9_deriv z) t

private noncomputable def R6 (z t : ℝ) := average6 z t / average z t
private noncomputable def R7 (z t : ℝ) := average7 z t / average z t
private noncomputable def R8 (z t : ℝ) := average8 z t / average z t
private noncomputable def R9 (z t : ℝ) := average9 z t / average z t

private theorem R5_deriv (z t : ℝ) :
    HasDerivAt (R5 z) (R6 z t - R5 z t * R1 z t) t :=
  ratio_deriv (average5_hasDeriv z t)

private theorem R6_deriv (z t : ℝ) :
    HasDerivAt (R6 z) (R7 z t - R6 z t * R1 z t) t :=
  ratio_deriv (average6_deriv z t)

private theorem R7_deriv (z t : ℝ) :
    HasDerivAt (R7 z) (R8 z t - R7 z t * R1 z t) t :=
  ratio_deriv (average7_deriv z t)

private theorem R8_deriv (z t : ℝ) :
    HasDerivAt (R8 z) (R9 z t - R8 z t * R1 z t) t :=
  ratio_deriv (average8_deriv z t)

/- Differentiate A' = A H' repeatedly, divide by A and solve for the
highest derivative of H. Each row uses one row of Pascal's triangle. -/
private theorem H5_rec (z t : ℝ) : H5 z t =
    R5 z t -
    4 * R1 z t * H4 z t -
    6 * R2 z t * H3 z t -
    4 * R3 z t * H2 z t -
    1 * R4 z t * R1 z t := by
  unfold H5 H4 H3 H2
  ring

private noncomputable def H6 (z t : ℝ) :=
  R6 z t -
    5 * R1 z t * H5 z t -
    10 * R2 z t * H4 z t -
    10 * R3 z t * H3 z t -
    5 * R4 z t * H2 z t -
    1 * R5 z t * R1 z t

private noncomputable def H7 (z t : ℝ) :=
  R7 z t -
    6 * R1 z t * H6 z t -
    15 * R2 z t * H5 z t -
    20 * R3 z t * H4 z t -
    15 * R4 z t * H3 z t -
    6 * R5 z t * H2 z t -
    1 * R6 z t * R1 z t

private noncomputable def H8 (z t : ℝ) :=
  R8 z t -
    7 * R1 z t * H7 z t -
    21 * R2 z t * H6 z t -
    35 * R3 z t * H5 z t -
    35 * R4 z t * H4 z t -
    21 * R5 z t * H3 z t -
    7 * R6 z t * H2 z t -
    1 * R7 z t * R1 z t

private noncomputable def H9 (z t : ℝ) :=
  R9 z t -
    8 * R1 z t * H8 z t -
    28 * R2 z t * H7 z t -
    56 * R3 z t * H6 z t -
    70 * R4 z t * H5 z t -
    56 * R5 z t * H4 z t -
    28 * R6 z t * H3 z t -
    8 * R7 z t * H2 z t -
    1 * R8 z t * R1 z t

private theorem H5_deriv (z t : ℝ) :
    HasDerivAt (H5 z) (H6 z t) t := by
  have d0 := R5_deriv z t
  have d1 := d0.sub (((R1_deriv z t).const_mul 4).mul (H4_deriv z t))
  have d2 := d1.sub (((R2_deriv z t).const_mul 6).mul (H3_deriv z t))
  have d3 := d2.sub (((R3_deriv z t).const_mul 4).mul (H2_deriv z t))
  have d4 := d3.sub (((R4_deriv z t).const_mul 1).mul (H1_deriv z t))
  convert d4 using 1
  · funext u; exact H5_rec z u
  · unfold H6
    rw [H5_rec]
    ring

private theorem H6_deriv (z t : ℝ) :
    HasDerivAt (H6 z) (H7 z t) t := by
  have d0 := R6_deriv z t
  have d1 := d0.sub (((R1_deriv z t).const_mul 5).mul (H5_deriv z t))
  have d2 := d1.sub (((R2_deriv z t).const_mul 10).mul (H4_deriv z t))
  have d3 := d2.sub (((R3_deriv z t).const_mul 10).mul (H3_deriv z t))
  have d4 := d3.sub (((R4_deriv z t).const_mul 5).mul (H2_deriv z t))
  have d5 := d4.sub (((R5_deriv z t).const_mul 1).mul (H1_deriv z t))
  convert d5 using 1
  · rfl
  · unfold H7
    unfold H6
    ring

private theorem H7_deriv (z t : ℝ) :
    HasDerivAt (H7 z) (H8 z t) t := by
  have d0 := R7_deriv z t
  have d1 := d0.sub (((R1_deriv z t).const_mul 6).mul (H6_deriv z t))
  have d2 := d1.sub (((R2_deriv z t).const_mul 15).mul (H5_deriv z t))
  have d3 := d2.sub (((R3_deriv z t).const_mul 20).mul (H4_deriv z t))
  have d4 := d3.sub (((R4_deriv z t).const_mul 15).mul (H3_deriv z t))
  have d5 := d4.sub (((R5_deriv z t).const_mul 6).mul (H2_deriv z t))
  have d6 := d5.sub (((R6_deriv z t).const_mul 1).mul (H1_deriv z t))
  convert d6 using 1
  · rfl
  · unfold H8
    unfold H7
    ring

private theorem H8_deriv (z t : ℝ) :
    HasDerivAt (H8 z) (H9 z t) t := by
  have d0 := R8_deriv z t
  have d1 := d0.sub (((R1_deriv z t).const_mul 7).mul (H7_deriv z t))
  have d2 := d1.sub (((R2_deriv z t).const_mul 21).mul (H6_deriv z t))
  have d3 := d2.sub (((R3_deriv z t).const_mul 35).mul (H5_deriv z t))
  have d4 := d3.sub (((R4_deriv z t).const_mul 35).mul (H4_deriv z t))
  have d5 := d4.sub (((R5_deriv z t).const_mul 21).mul (H3_deriv z t))
  have d6 := d5.sub (((R6_deriv z t).const_mul 7).mul (H2_deriv z t))
  have d7 := d6.sub (((R7_deriv z t).const_mul 1).mul (H1_deriv z t))
  convert d7 using 1
  · rfl
  · unfold H9
    unfold H8
    ring

/- Propagate polynomial bounds through the same two recurrences.
Since B ≥ 1, the term containing the lower derivative can be bounded by
the same power of B as the higher derivative. -/
private theorem k_bound {z t u k : ℝ} (ht : |t| ≤ 1) (hu : u ∈ Icc (-1 : ℝ) 1)
    {a b c : ℝ} {n : ℕ} (hk : 0 ≤ k) {L F G : ℝ}
    (he : L = (-z * u - t * u ^ 2) * F - k * u ^ 2 * G)
    (hf : |F| ≤ a * (B z) ^ (n + 1) * kernel z t u)
    (hg : |G| ≤ b * (B z) ^ n * kernel z t u)
    (hc : a + k * b = c) :
    |L| ≤ c * (B z) ^ (n + 2) * kernel z t u := by
  have h1 := B_ge_one z
  have h2 := B_pos z
  have h3 := (show 0 < kernel z t u from exp_pos _)
  have hu' : |u|^2 ≤ (B z)^2 :=
    pow_le_pow_left₀ (abs_nonneg _) ((abs_le.mpr hu).trans h1) _
  rw [he]
  refine (abs_sub _ _).trans ?_
  rw [abs_mul,abs_mul,abs_mul,abs_pow,abs_of_nonneg hk]
  refine (add_le_add (mul_le_mul (slope_bound ht hu) hf (abs_nonneg _) h2.le)
    (mul_le_mul (mul_le_mul_of_nonneg_left hu' hk) hg (abs_nonneg _) (by positivity))).trans ?_
  rw [← hc]
  exact le_of_eq (by ring)

private theorem kernel_bounds {z t : ℝ} (ht : |t| ≤ 1) (u : ℝ) (hu : u ∈ Icc (-1 : ℝ) 1) :
    |kernel6 z t u| ≤ 76*(B z)^6*kernel z t u ∧
    |kernel7 z t u| ≤ 232*(B z)^7*kernel z t u ∧
    |kernel8 z t u| ≤ 764*(B z)^8*kernel z t u ∧
    |kernel9 z t u| ≤ 2620*(B z)^9*kernel z t u := by
  have hp : 0 < kernel z t u := exp_pos _
  have k0 : |kernel z t u| ≤ 1*(B z)^0*kernel z t u := by simp [abs_of_pos hp]
  have k1 : |kernelD z t u| ≤ 1*(B z)^1*kernel z t u := by
    rw [kernelD,abs_mul,abs_of_pos hp,one_mul,pow_one]
    exact mul_le_mul_of_nonneg_right (slope_bound ht hu) hp.le
  have k2 : |kernelDD z t u| ≤ 2*(B z)^2*kernel z t u := by
    apply k_bound ht hu (n := 0) (k := 1) (by norm_num) _ k1 k0 (by norm_num)
    unfold kernelDD kernelD; ring
  have k3 : |kernelDDD z t u| ≤ 4*(B z)^3*kernel z t u := by
    apply k_bound ht hu (n := 1) (k := 2) (by norm_num) _ k2 k1 (by norm_num)
    unfold kernelDDD kernelDD kernelD; ring
  have k4 : |kernelDDDD z t u| ≤ 10*(B z)^4*kernel z t u := by
    apply k_bound ht hu (n := 2) (k := 3) (by norm_num) _ k3 k2 (by norm_num)
    unfold kernelDDDD kernelDDD kernelDD; ring
  have k5 : |kernel5 z t u| ≤ 26*(B z)^5*kernel z t u := by
    apply k_bound ht hu (n := 3) (k := 4) (by norm_num) _ k4 k3 (by norm_num)
    unfold kernel5 kernelDDDD kernelDDD; ring
  have k6 : |kernel6 z t u| ≤ 76*(B z)^6*kernel z t u := by
    apply k_bound ht hu (n := 4) (k := 5) (by norm_num) _ k5 k4 (by norm_num)
    unfold kernel6 kernel5 kernelDDDD; ring
  have k7 : |kernel7 z t u| ≤ 232*(B z)^7*kernel z t u := by
    apply k_bound ht hu (n := 5) (k := 6) (by norm_num) _ k6 k5 (by norm_num)
    rfl
  have k8 : |kernel8 z t u| ≤ 764*(B z)^8*kernel z t u := by
    apply k_bound ht hu (n := 6) (k := 7) (by norm_num) _ k7 k6 (by norm_num)
    rfl
  have k9 : |kernel9 z t u| ≤ 2620*(B z)^9*kernel z t u := by
    apply k_bound ht hu (n := 7) (k := 8) (by norm_num) _ k8 k7 (by norm_num)
    rfl
  exact ⟨k6,k7,k8,k9⟩

private theorem bound_mul {x y a b c : ℝ} (hc : 0 ≤ c) (ha : |x| ≤ a) (hb : |y| ≤ b) :
    |c*x*y| ≤ c*a*b := by
  rw [abs_mul,abs_mul,abs_of_nonneg hc]
  exact mul_le_mul (mul_le_mul_of_nonneg_left ha hc) hb (abs_nonneg _)
    (mul_nonneg hc ((abs_nonneg _).trans ha))

private theorem bound_sub {x y a b : ℝ} (ha : |x| ≤ a) (hb : |y| ≤ b) :
    |x-y| ≤ a+b :=
  (abs_sub _ _).trans (add_le_add ha hb)

private theorem R6_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |R6 z t| ≤ 76*(B z)^6 := by
  exact average_ratio_bound (F := kernel6 z t) (z := z) (t := t)
    (by unfold kernel6 kernel; fun_prop)
    (fun u hu ↦ (kernel_bounds (z := z) ht u hu).1)

private theorem R7_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |R7 z t| ≤ 232*(B z)^7 := by
  exact average_ratio_bound (F := kernel7 z t) (z := z) (t := t)
    ((k7_cont z).comp (continuous_const.prodMk continuous_id))
    (fun u hu ↦ (kernel_bounds (z := z) ht u hu).2.1)

private theorem R8_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |R8 z t| ≤ 764*(B z)^8 := by
  exact average_ratio_bound (F := kernel8 z t) (z := z) (t := t)
    ((k8_cont z).comp (continuous_const.prodMk continuous_id))
    (fun u hu ↦ (kernel_bounds (z := z) ht u hu).2.2.1)

private theorem R9_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |R9 z t| ≤ 2620*(B z)^9 := by
  exact average_ratio_bound (F := kernel9 z t) (z := z) (t := t)
    ((k9_cont z).comp (continuous_const.prodMk continuous_id))
    (fun u hu ↦ (kernel_bounds (z := z) ht u hu).2.2.2)

private theorem H2_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H2 z t| ≤ 3*(B z)^2 := by
  obtain ⟨r1,r2,_,_,_⟩ := R_bounds (z := z) ht
  rw [show H2 z t =
      R2 z t -
      1 * R1 z t * R1 z t by
    unfold H2
    ring]
  have a0 := r2
  have a1 := bound_sub a0 (bound_mul (c := 1) (by norm_num) r1 r1)
  exact a1.trans_eq (by ring)

private theorem H3_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H3 z t| ≤ 12*(B z)^3 := by
  obtain ⟨r1,r2,r3,_,_⟩ := R_bounds (z := z) ht
  have h2 := H2_bound (z := z) ht
  rw [show H3 z t =
      R3 z t -
      2 * R1 z t * H2 z t -
      1 * R2 z t * R1 z t by
    unfold H3 H2
    ring]
  have a0 := r3
  have a1 := bound_sub a0 (bound_mul (c := 2) (by norm_num) r1 h2)
  have a2 := bound_sub a1 (bound_mul (c := 1) (by norm_num) r2 r1)
  exact a2.trans_eq (by ring)

private theorem H4_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H4 z t| ≤ 68*(B z)^4 := by
  obtain ⟨r1,r2,r3,r4,_⟩ := R_bounds (z := z) ht
  have h2 := H2_bound (z := z) ht
  have h3 := H3_bound (z := z) ht
  rw [show H4 z t =
      R4 z t -
      3 * R1 z t * H3 z t -
      3 * R2 z t * H2 z t -
      1 * R3 z t * R1 z t by
    unfold H4 H3 H2
    ring]
  have a0 := r4
  have a1 := bound_sub a0 (bound_mul (c := 3) (by norm_num) r1 h3)
  have a2 := bound_sub a1 (bound_mul (c := 3) (by norm_num) r2 h2)
  have a3 := bound_sub a2 (bound_mul (c := 1) (by norm_num) r3 r1)
  exact a3.trans_eq (by ring)

private theorem H6_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H6 z t| ≤ 4592*(B z)^6 := by
  obtain ⟨r1,r2,r3,r4,r5⟩ := R_bounds (z := z) ht
  have r6 := R6_bound (z := z) ht
  have h2 := H2_bound (z := z) ht
  have h3 := H3_bound (z := z) ht
  have h4 := H4_bound (z := z) ht
  have h5 := H5_bound (z := z) ht
  unfold H6
  have a0 := r6
  have a1 := bound_sub a0 (bound_mul (c := 5) (by norm_num) r1 h5)
  have a2 := bound_sub a1 (bound_mul (c := 10) (by norm_num) r2 h4)
  have a3 := bound_sub a2 (bound_mul (c := 10) (by norm_num) r3 h3)
  have a4 := bound_sub a3 (bound_mul (c := 5) (by norm_num) r4 h2)
  have a5 := bound_sub a4 (bound_mul (c := 1) (by norm_num) r5 r1)
  exact a5.trans_eq (by ring)

private theorem H7_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H7 z t| ≤ 50568*(B z)^7 := by
  obtain ⟨r1,r2,r3,r4,r5⟩ := R_bounds (z := z) ht
  have r6 := R6_bound (z := z) ht
  have r7 := R7_bound (z := z) ht
  have h2 := H2_bound (z := z) ht
  have h3 := H3_bound (z := z) ht
  have h4 := H4_bound (z := z) ht
  have h5 := H5_bound (z := z) ht
  have h6 := H6_bound (z := z) ht
  unfold H7
  have a0 := r7
  have a1 := bound_sub a0 (bound_mul (c := 6) (by norm_num) r1 h6)
  have a2 := bound_sub a1 (bound_mul (c := 15) (by norm_num) r2 h5)
  have a3 := bound_sub a2 (bound_mul (c := 20) (by norm_num) r3 h4)
  have a4 := bound_sub a3 (bound_mul (c := 15) (by norm_num) r4 h3)
  have a5 := bound_sub a4 (bound_mul (c := 6) (by norm_num) r5 h2)
  have a6 := bound_sub a5 (bound_mul (c := 1) (by norm_num) r6 r1)
  exact a6.trans_eq (by ring)

private theorem H8_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H8 z t| ≤ 649784*(B z)^8 := by
  obtain ⟨r1,r2,r3,r4,r5⟩ := R_bounds (z := z) ht
  have r6 := R6_bound (z := z) ht
  have r7 := R7_bound (z := z) ht
  have r8 := R8_bound (z := z) ht
  have h2 := H2_bound (z := z) ht
  have h3 := H3_bound (z := z) ht
  have h4 := H4_bound (z := z) ht
  have h5 := H5_bound (z := z) ht
  have h6 := H6_bound (z := z) ht
  have h7 := H7_bound (z := z) ht
  unfold H8
  have a0 := r8
  have a1 := bound_sub a0 (bound_mul (c := 7) (by norm_num) r1 h7)
  have a2 := bound_sub a1 (bound_mul (c := 21) (by norm_num) r2 h6)
  have a3 := bound_sub a2 (bound_mul (c := 35) (by norm_num) r3 h5)
  have a4 := bound_sub a3 (bound_mul (c := 35) (by norm_num) r4 h4)
  have a5 := bound_sub a4 (bound_mul (c := 21) (by norm_num) r5 h3)
  have a6 := bound_sub a5 (bound_mul (c := 7) (by norm_num) r6 h2)
  have a7 := bound_sub a6 (bound_mul (c := 1) (by norm_num) r7 r1)
  exact a7.trans_eq (by ring)

private theorem H9_bound {z t : ℝ} (ht : |t| ≤ 1) :
    |H9 z t| ≤ 9542184*(B z)^9 := by
  obtain ⟨r1,r2,r3,r4,r5⟩ := R_bounds (z := z) ht
  have r6 := R6_bound (z := z) ht
  have r7 := R7_bound (z := z) ht
  have r8 := R8_bound (z := z) ht
  have r9 := R9_bound (z := z) ht
  have h2 := H2_bound (z := z) ht
  have h3 := H3_bound (z := z) ht
  have h4 := H4_bound (z := z) ht
  have h5 := H5_bound (z := z) ht
  have h6 := H6_bound (z := z) ht
  have h7 := H7_bound (z := z) ht
  have h8 := H8_bound (z := z) ht
  unfold H9
  have a0 := r9
  have a1 := bound_sub a0 (bound_mul (c := 8) (by norm_num) r1 h8)
  have a2 := bound_sub a1 (bound_mul (c := 28) (by norm_num) r2 h7)
  have a3 := bound_sub a2 (bound_mul (c := 56) (by norm_num) r3 h6)
  have a4 := bound_sub a3 (bound_mul (c := 70) (by norm_num) r4 h5)
  have a5 := bound_sub a4 (bound_mul (c := 56) (by norm_num) r5 h4)
  have a6 := bound_sub a5 (bound_mul (c := 28) (by norm_num) r6 h3)
  have a7 := bound_sub a6 (bound_mul (c := 8) (by norm_num) r7 h2)
  have a8 := bound_sub a7 (bound_mul (c := 1) (by norm_num) r8 r1)
  exact a8.trans_eq (by ring)

private theorem step_smooth {F G : ℝ → ℝ} {k : ℕ}
    (d : ∀ t : ℝ, HasDerivAt F (G t) t) (h : ContDiff ℝ k G) :
    ContDiff ℝ (k+1) F := by
  rw [contDiff_succ_iff_deriv, show deriv F = G from funext fun t ↦ (d t).deriv]
  exact ⟨fun t ↦ (d t).differentiableAt, by simp, h⟩

private theorem smooth (z : ℝ) : ContDiff ℝ 9 (H z) := by
  have h9 : ContDiff ℝ 0 (average9 z) := contDiff_zero.mpr <|
    continuous_iff_continuousAt.mpr fun t ↦ (average9_deriv z t).continuousAt
  have h8 := step_smooth (k := 0) (average8_deriv z) h9
  have h7 := step_smooth (k := 1) (average7_deriv z) h8
  have h6 := step_smooth (k := 2) (average6_deriv z) h7
  have h5 := step_smooth (k := 3) (average5_hasDeriv z) h6
  have h4 := step_smooth (k := 4) (average4_deriv z) h5
  have h3 := step_smooth (k := 5) (averageDDD_deriv z) h4
  have h2 := step_smooth (k := 6) (averageDD_deriv z) h3
  have h1 := step_smooth (k := 7) (averageD_deriv z) h2
  have h0 := step_smooth (k := 8) (average_deriv z) h1
  exact h0.log (fun t ↦ (average_pos z t).ne')

/- At width zero the odd kernel derivatives integrate to zero, while
the even ones give the corresponding Hermite polynomial divided by
one more than its degree. -/
private theorem high_zero (z : ℝ) :
    H5 z 0 = 0 ∧ H6 z 0 = 720*((z^6+6*z^4+3*z^2-1)/2835) ∧ H7 z 0 = 0 ∧
    H8 z 0 = 40320*(-(3*z^8+24*z^6+36*z^4-8*z^2+2)/113400) := by
  obtain ⟨_,h1,h2,h3,h4⟩ := H_zero_derivs z
  have r2 : R2 z 0 = (z^2-1)/3 := by simpa [H2,h1] using h2
  have r3 : R3 z 0 = 0 := by simpa [H3,h1] using h3
  have r4 : R4 z 0 = (z^4-6*z^2+3)/5 := by
    unfold H4 at h4
    rw [h1,r2] at h4
    linarith
  have r5 : R5 z 0 = 0 := by
    have he : kernel5 z 0 = fun u ↦ (-z^5+10*z^3-15*z) * u^5 := by
      funext u
      simp [kernel5,kernel]
      ring
    unfold R5 average5
    rw [average_zero,he,intervalIntegral.integral_const_mul,integral_pow]
    norm_num
  have r6 : R6 z 0 = (z^6-15*z^4+45*z^2-15)/7 := by
    have he : kernel6 z 0 = fun u ↦ (z^6-15*z^4+45*z^2-15) * u^6 := by
      funext u
      simp [kernel6,kernel]
      ring
    unfold R6 average6
    rw [average_zero,he,intervalIntegral.integral_const_mul,integral_pow]
    norm_num; ring
  have r7 : R7 z 0 = 0 := by
    have he : kernel7 z 0 = fun u ↦ (-z^7+21*z^5-105*z^3+105*z) * u^7 := by
      funext u
      simp [kernel7,kernel6,kernel5,step,kernel]
      ring
    unfold R7 average7
    rw [average_zero,he,intervalIntegral.integral_const_mul,integral_pow]
    norm_num
  have r8 : R8 z 0 = (z^8-28*z^6+210*z^4-420*z^2+105)/9 := by
    have he : kernel8 z 0 = fun u ↦ (z^8-28*z^6+210*z^4-420*z^2+105) * u^8 := by
      funext u
      simp [kernel8,kernel7,kernel6,kernel5,step,kernel]
      ring
    unfold R8 average8
    rw [average_zero,he,intervalIntegral.integral_const_mul,integral_pow]
    norm_num; ring
  have h5 : H5 z 0 = 0 := by simp [H5,h1,r3,r5]
  have h6 : H6 z 0 = 720*((z^6+6*z^4+3*z^2-1)/2835) := by
    rw [H6,h1,h2,h3,h4,h5,r2,r3,r4,r5,r6]
    ring
  have h7 : H7 z 0 = 0 := by simp [H7,h1,h3,h5,r3,r5,r7]
  refine ⟨h5,h6,h7,?_⟩
  rw [H8,h1,h2,h3,h4,h5,h6,h7,r2,r3,r4,r5,r6,r7,r8]
  ring

/-- The first four even log-kernel coefficients, uniformly in the observation.
The remainder is integrable against any law with finite ninth moment. -/
theorem log_taylor_bound {z t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    |H z t - (t^2*((z^2-1)/6) + t^4*(-(z^4+4*z^2-2)/180) +
      t^6*((z^6+6*z^4+3*z^2-1)/2835) + t^8*(-(3*z^8+24*z^6+36*z^4-8*z^2+2)/113400))| ≤
      100000000*(1+|z|)^9*t^9 := by
  have d1 : deriv (H z) = R1 z := funext fun t ↦ (H_deriv z t).deriv
  have d2 : deriv (R1 z) = H2 z := funext fun t ↦ (H1_deriv z t).deriv
  have d3 : deriv (H2 z) = H3 z := funext fun t ↦ (H2_deriv z t).deriv
  have d4 : deriv (H3 z) = H4 z := funext fun t ↦ (H3_deriv z t).deriv
  have d5 : deriv (H4 z) = H5 z := funext fun t ↦ (H4_deriv z t).deriv
  have d6 : deriv (H5 z) = H6 z := funext fun t ↦ (H5_deriv z t).deriv
  have d7 : deriv (H6 z) = H7 z := funext fun t ↦ (H6_deriv z t).deriv
  have d8 : deriv (H7 z) = H8 z := funext fun t ↦ (H7_deriv z t).deriv
  have d9 : deriv (H8 z) = H9 z := funext fun t ↦ (H8_deriv z t).deriv
  have hd := smooth z
  have hw (j : ℕ) (hj : j ≤ 9) (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
      iteratedDerivWithin j (H z) (Icc 0 1) u = iteratedDeriv j (H z) u :=
    iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc (by norm_num))
      (hd.of_le (by exact_mod_cast hj)).contDiffAt hu
  have hb (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
      ‖iteratedDerivWithin 9 (H z) (Icc 0 1) u‖ ≤ 100000000*(B z)^9 := by
    rw [hw 9 le_rfl u hu,Real.norm_eq_abs]
    simp only [iteratedDeriv_succ',iteratedDeriv_zero,d1,d2,d3,d4,d5,d6,d7,d8,d9]
    refine (H9_bound (z := z) (t := u) (by rw [abs_of_nonneg hu.1]; exact hu.2)).trans ?_
    exact mul_le_mul_of_nonneg_right (by norm_num) (pow_nonneg (B_pos _).le _)
  have htay := taylor_mean_remainder_bound (n := 8) hd.contDiffOn ht hb
  obtain ⟨h0,h1,h2,h3,h4⟩ := H_zero_derivs z
  obtain ⟨h5,h6,h7,h8⟩ := high_zero z
  have hp : taylorWithinEval (H z) 8 (Icc 0 1) 0 t =
      t^2*((z^2-1)/6) + t^4*(-(z^4+4*z^2-2)/180) +
      t^6*((z^6+6*z^4+3*z^2-1)/2835) + t^8*(-(3*z^8+24*z^6+36*z^4-8*z^2+2)/113400) := by
    have hz : (0 : ℝ) ∈ Icc 0 1 := by constructor <;> norm_num
    rw [taylor_within_apply]
    simp only [Finset.sum_range_succ,Finset.sum_range_zero,zero_add]
    rw [hw 0 (by decide) 0 hz,hw 1 (by decide) 0 hz,hw 2 (by decide) 0 hz,
      hw 3 (by decide) 0 hz,hw 4 (by decide) 0 hz,hw 5 (by decide) 0 hz,
      hw 6 (by decide) 0 hz,hw 7 (by decide) 0 hz,hw 8 (by decide) 0 hz]
    simp only [iteratedDeriv_succ',iteratedDeriv_zero,d1,d2,d3,d4,d5,d6,d7,d8]
    norm_num [h0,h1,h2,h3,h4,h5,h6,h7,h8,smul_eq_mul]
    ring
  rw [hp,Real.norm_eq_abs] at htay
  norm_num [Nat.factorial] at htay ⊢
  have h' : 0 ≤ 100000000*(B z)^9*t^9 := by have := ht.1; have := B_pos z; positivity
  exact htay.trans (div_le_self h' (show 1 ≤ (40320:ℝ) by norm_num))

end Asymptotics.BhattEighth
