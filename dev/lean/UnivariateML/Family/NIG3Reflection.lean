module

public import UnivariateML.Family.NIG2Mixture
public import UnivariateML.Family.NIG2Boundary

import Mathlib.Analysis.MeanInequalities
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false

/-! Reflection and a pointwise bound at reflection-fixed all-free NIG parameters. -/

@[expose] public section

namespace UnivariateML.NIG3Reflection

open Real Set Finset Filter MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse UnivariateML.NIG2Mixture

noncomputable section

/-- Reflection reverses tilt and location. -/
def reflect (p : Param) : Param := (p.1,-p.2.1,p.2.2.1,-p.2.2.2)

/-- The reflected parameter is feasible exactly when the original one is feasible. -/
theorem reflect_mem_feasible (p : Param) : reflect p ∈ feasible ↔ p ∈ feasible := by
  simp [reflect, feasible]

/-- Reflection preserves the joint likelihood when negation permutes the observations. -/
theorem joint_reflect {n : ℕ} (x : Fin n → ℝ) (e : Equiv.Perm (Fin n))
    (hs : ∀ i, x (e i) = -x i) (p : Param) : joint x (reflect p) = joint x p := by
  unfold joint likelihood reflect
  calc
    _ = ∏ i, density p.1 p.2.1 p.2.2.1 (x (e i)-p.2.2.2) := by
      apply prod_congr rfl
      intro i _
      change density p.1 (-p.2.1) p.2.2.1 (x i - -p.2.2.2) = _
      rw [hs, show x i - -p.2.2.2 = -(-x i - p.2.2.2) by ring, density_reflect]
    _ = _ := Equiv.prod_comp e (fun i ↦ density p.1 p.2.1 p.2.2.1 (x i-p.2.2.2))

/-- A moving maximizer has a second, distinct maximizer obtained by reflection. -/
theorem reflected_maximizers {n : ℕ} (x : Fin n → ℝ) (e : Equiv.Perm (Fin n))
    (hs : ∀ i, x (e i) = -x i) {p : Param} (hp : p ∈ feasible)
    (hmax : IsMaxOn (joint x) feasible p) (hm : reflect p ≠ p) :
    ∃ q ∈ feasible, q ≠ p ∧ IsMaxOn (joint x) feasible q := by
  refine ⟨reflect p,(reflect_mem_feasible p).2 hp,hm,?_⟩
  intro q hq
  rw [show joint x (reflect p) = joint x p from joint_reflect x e hs p]
  exact hmax hq

/-- The centered mixture is bounded by the largest centered normal density
at any positive variance. -/
theorem fixed_density_le {a d y : ℝ} (ha : 0 < a) (hd : 0 < d) (hy : y ≠ 0) :
    density a 0 d y ≤ 1/(|y| *√(2*π*exp 1)) := by
  have hb : |(0:ℝ)| < a := by simpa using ha
  have hγ : 0 < √(a^2-(0:ℝ)^2) := by simpa [sqrt_sq_eq_abs] using ha.ne'
  let ν := mixingLaw d (√(a^2-(0:ℝ)^2))
  let : IsProbabilityMeasure ν := mixingLaw_probability hd hγ
  let v := |y|^2
  have hv : 0 < v := by dsimp [v]; positivity
  have he : |y|^2 = v+(0:ℝ)^2*v^2 := by simp [v]
  have hk (w : ℝ) : NIGNormal.kernel |y| 0 w ≤ NIGNormal.kernel |y| 0 v := by
    by_cases hw : w = v
    · simp [hw]
    · exact (NIGNormal.kernel_unique_max 0 hv he hw).le
  rw [← gaussianMixture_eq_density hd hb]
  unfold NIGNormal.gaussianMixture
  simp only [zero_mul, exp_zero, one_mul]
  have hi : (∫ w, NIGNormal.kernel |y| 0 w ∂ν) ≤ NIGNormal.kernel |y| 0 v := by
    calc
      _ ≤ ∫ _ : ℝ, NIGNormal.kernel |y| 0 v ∂ν :=
        integral_mono_of_nonneg (Eventually.of_forall fun w ↦ by
          unfold NIGNormal.kernel
          split <;> positivity) (integrable_const _) (Eventually.of_forall hk)
      _ = _ := by simp
  refine hi.trans_eq ?_
  rw [NIGNormal.kernel, ite_eq_left hv]
  have hvd : |y|^2/(2*v) = (1:ℝ)/2 := by dsimp [v]; field_simp [abs_ne_zero.mpr hy]
  have hl : log (2*π*v) = log (2*π) + 2*log |y| := by
    rw [log_mul (by positivity) hv.ne', show v = |y|^2 from rfl, log_pow]
    norm_num
  have hs : 0 < 2*π*exp 1 := by positivity
  have ht : 0 < |y| *√(2*π*exp 1) := by positivity
  apply Real.log_injOn_pos (show 0 < exp _ by positivity) (show 0 < 1/(|y| *√(2*π*exp 1)) by positivity)
  rw [log_exp, log_div (by norm_num) ht.ne', log_one, zero_sub,
    log_mul (abs_ne_zero.mpr hy) (sqrt_pos.2 hs).ne',
    log_sqrt hs.le, log_mul (by positivity) (exp_pos _).ne', log_exp, hvd, hl]
  ring

/-- At a reflection-fixed feasible parameter the joint density is bounded by
the product of the centered normal pointwise maxima. -/
theorem fixed_likelihood_le {n : ℕ} (x : Fin n → ℝ) (hx : ∀ i, x i ≠ 0)
    {p : Param} (hp : p ∈ feasible) (hf : reflect p = p) :
    joint x p ≤ ∏ i, 1/(|x i| *√(2*π*exp 1)) := by
  rcases p with ⟨a,b,d,m⟩
  have hβ : -b = b := congrArg (fun p : Param ↦ p.2.1) hf
  have hμ : -m = m := congrArg (fun p : Param ↦ p.2.2.2) hf
  have hb : b = 0 := by linarith
  have hm : m = 0 := by linarith
  subst b
  subst m
  have ha : 0 < a := (abs_nonneg _).trans_lt hp.2
  have hd : 0 < d := hp.1
  unfold joint likelihood
  simp only [sub_zero]
  apply prod_le_prod₀
  · intro i _
    unfold density NIGBessel.prefactor
    have hq : 0 < NIGExponent.q d (x i) := by unfold NIGExponent.q; positivity
    have hs := (NIGBessel.scaled_small_bounds (show 0 ≤ a*NIGExponent.q d (x i) by positivity)).1
    positivity
  · exact fun i _ ↦ fixed_density_le ha hd (hx i)

/-- The 1001 positive radii of the symmetric sample. -/
def radius (i : Fin 1001) : ℝ :=
  if i.val = 1000 then 4 else 1+(i.val : ℝ)/1000000

private theorem radius_pos (i : Fin 1001) : 0 < radius i := by
  unfold radius
  split <;> positivity

private theorem radius_injective : Function.Injective radius := by
  intro i j h
  have hb (i : Fin 1001) : (i.val : ℝ) < 1001 := by exact_mod_cast i.isLt
  unfold radius at h
  split at h <;> split at h
  · exact Fin.ext (by omega)
  · have := hb j
    linarith
  · have := hb i
    linarith
  · exact Fin.ext (by exact_mod_cast (show (i.val : ℝ) = j.val by linarith))

/-- The two copies of the radii with opposite signs. -/
def signedRadius : Fin 1001 ⊕ Fin 1001 → ℝ
  | .inl i => radius i
  | .inr i => -radius i

/-- The explicit sample consisting of the positive and negative outer
radius four and the thousand pairs of inner radii in the written example. -/
def symmetricSample (i : Fin 2002) : ℝ := signedRadius ((finSumFinEquiv (m := 1001) (n := 1001)).symm i)

/-- Swap the two members of each symmetric pair. -/
def swapSigns : Equiv.Perm (Fin 2002) :=
  (finSumFinEquiv (m := 1001) (n := 1001)).symm.trans ((Equiv.sumComm _ _).trans (finSumFinEquiv (m := 1001) (n := 1001)))

/-- The written counterexample sample has no repeated levels. -/
theorem symmetricSample_injective : Function.Injective symmetricSample := by
  have hinj : Function.Injective signedRadius := by
    intro i j h
    cases i with
    | inl i =>
      cases j with
      | inl j => exact congrArg Sum.inl (radius_injective h)
      | inr j => exfalso
                 have hi := radius_pos i
                 have hj := radius_pos j
                 change radius i = -radius j at h
                 linarith
    | inr i =>
      cases j with
      | inl j => exfalso
                 have hi := radius_pos i
                 have hj := radius_pos j
                 change -radius i = radius j at h
                 linarith
      | inr j => exact congrArg Sum.inr (radius_injective (neg_injective h))
  exact hinj.comp (finSumFinEquiv (m := 1001) (n := 1001)).symm.injective

/-- The paired observation has the opposite sign. -/
theorem swapSigns_neg (i : Fin 2002) : symmetricSample (swapSigns i) = -symmetricSample i := by
  simp only [symmetricSample, swapSigns, Equiv.trans_apply, Equiv.symm_apply_apply]
  cases (finSumFinEquiv (m := 1001) (n := 1001)).symm i <;> simp [signedRadius]

/-- Every observation of the explicit symmetric sample is nonzero. -/
theorem sample_ne_zero (i : Fin 2002) : symmetricSample i ≠ 0 := by
  unfold symmetricSample
  cases (finSumFinEquiv (m := 1001) (n := 1001)).symm i with
  | inl j => exact (radius_pos j).ne'
  | inr j => exact neg_ne_zero.mpr (radius_pos j).ne'

/-- Every atom of the explicit sample has multiplicity at most one, so both
mass inequalities are strict. -/
theorem symmetricSample_strict_mass (z : ℝ) :
    3*multiplicity symmetricSample z < 2002 ∧ 2*multiplicity symmetricSample z < 2002 := by
  classical
  have hm : multiplicity symmetricSample z ≤ 1 := by
    apply Finset.card_le_one.mpr
    intro i hi j hj
    exact symmetricSample_injective ((mem_filter.mp hi).2.trans (mem_filter.mp hj).2.symm)
  omega

/-- The proposed interior parameter, in shape, tilt, scale, location order. -/
def symmetricWitness : Param := (10,999/100,1/100,-1)

/-- The proposed witness belongs to the all-free parameter cone. -/
theorem symmetricWitness_feasible : symmetricWitness ∈ feasible := by
  norm_num [symmetricWitness,feasible]

private theorem witness_density_neg {r : ℝ} (hr : 1 ≤ r) (hR : r ≤ 1001/1000) :
    25 < density 10 (999/100) (1/100) (-r+1) := by
  let y := -r+1
  let Q := NIGExponent.q (1/100) y
  have hQ : 0 < Q := by unfold Q NIGExponent.q; positivity
  have hQ2 : Q^2 = (1/100)^2+y^2 := sq_sqrt (by positivity)
  have hy : -(1/1000:ℝ) ≤ y ∧ y ≤ 0 := by dsimp [y]; constructor <;> linarith
  have hQb : Q ≤ 101/10000 := by
    apply (sq_le_sq₀ hQ.le (by norm_num)).1
    nlinarith only [hQ2, mul_nonneg (show 0 ≤ -y by linarith [hy.2])
      (show 0 ≤ y+1/1000 by linarith [hy.1])]
  have hP : 30 < NIGBessel.prefactor 10 (1/100) Q := by
    unfold NIGBessel.prefactor
    apply (lt_div_iff₀ (by positivity)).2
    have hs := (NIGBessel.scaled_small_bounds (show 0 ≤ 10*Q by positivity)).1
    have hq : Q^2 ≤ (101/10000:ℝ)^2 := (sq_le_sq₀ hQ.le (by norm_num)).2 hQb
    calc
      30*(π*Q^2) ≤ 30*((315/100:ℝ)*(101/10000)^2) := by
        gcongr
        linarith [pi_lt_d2]
      _ < 1/100 := by norm_num
      _ ≤ (1/100)*NIGBessel.scaled (10*Q) := by linarith
  have hE : NIGExponent.exponent 10 (999/100) (1/100) y ≤ 1/8 := by
    change 10*Q-(999/100)*y-(1/100)*√((10:ℝ)^2-(999/100)^2) ≤ 1/8
    linarith only [hQb,hy.1,sqrt_nonneg ((10:ℝ)^2-(999/100)^2)]
  unfold density
  change 25 < NIGBessel.prefactor 10 (1/100) Q *
    exp (-NIGExponent.exponent 10 (999/100) (1/100) y)
  have he : 7/8 ≤ exp (-NIGExponent.exponent 10 (999/100) (1/100) y) := by
    exact (by linarith only [hE] : (7/8:ℝ) ≤ 1-NIGExponent.exponent 10 (999/100) (1/100) y)
      |>.trans (one_sub_le_exp_neg _)
  calc
    (25:ℝ) < 30*(7/8) := by norm_num
    _ ≤ _ := mul_le_mul hP.le he (by norm_num) (by positivity [hP])

private theorem witness_density_pos {r : ℝ} (hr : 1 ≤ r) (hR : r ≤ 1001/1000) :
    1/250 < density 10 (999/100) (1/100) (r+1) := by
  let y := r+1
  let Q := NIGExponent.q (1/100) y
  have hy : 2 ≤ y ∧ y ≤ 2001/1000 := by dsimp [y]; constructor <;> linarith
  have hQ : 0 < Q := by unfold Q NIGExponent.q; positivity
  have hQ2 : Q^2 = (1/100)^2+y^2 := sq_sqrt (by positivity)
  have hQb : Q ≤ 2002/1000 := by
    apply (sq_le_sq₀ hQ.le (by norm_num)).1
    nlinarith only [hQ2, mul_nonneg (show 0 ≤ y by linarith [hy.1])
      (show 0 ≤ 2001/1000-y by linarith [hy.2])]
  have hP : 1/230 < NIGBessel.prefactor 10 (1/100) Q := by
    have h1 : (1/230:ℝ) < √(10*(1/100)^2/(2*π*Q^3)) := by
      apply (lt_sqrt (by norm_num)).2
      apply (lt_div_iff₀ (by positivity)).2
      calc
        _ ≤ (1/230:ℝ)^2*(2*(315/100)*(2002/1000)^3) := by
          gcongr
          linarith [pi_lt_d2]
        _ < _ := by norm_num
    refine h1.trans_le ?_
    have hs := (NIGBessel.scaled_jensen_bounds (show 0 < 10*Q by positivity)).1
    have he : √(10*(1/100)^2/(2*π*Q^3)) = (1/100)/(π*Q^2) * (√π/2*√(2*(10*Q))) := by
      apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
      rw [← sq]
      simp only [mul_pow, div_pow, sq_sqrt pi_pos.le,
        sq_sqrt (show 0 ≤ 2*(10*Q) by positivity)]
      field_simp [pi_ne_zero,hQ.ne']
    rw [he]
    unfold NIGBessel.prefactor
    rw [div_mul_eq_mul_div]
    exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hs (by norm_num)) (by positivity)
  have hE : NIGExponent.exponent 10 (999/100) (1/100) y ≤ 1/20 := by
    change 10*Q-(999/100)*y-(1/100)*√((10:ℝ)^2-(999/100)^2) ≤ 1/20
    linarith only [hQb,hy.1,sqrt_nonneg ((10:ℝ)^2-(999/100)^2)]
  unfold density
  change (1/250:ℝ) < NIGBessel.prefactor 10 (1/100) Q *
    exp (-NIGExponent.exponent 10 (999/100) (1/100) y)
  have he : 19/20 ≤ exp (-NIGExponent.exponent 10 (999/100) (1/100) y) := by
    exact (by linarith only [hE] : (19/20:ℝ) ≤ 1-NIGExponent.exponent 10 (999/100) (1/100) y)
      |>.trans (one_sub_le_exp_neg _)
  calc
    (1/250:ℝ) < (1/230)*(19/20) := by norm_num
    _ ≤ _ := mul_le_mul hP.le he (by norm_num) (by positivity [hP])

/-- A pair of inner observations contributes more than one tenth to the
joint likelihood at the proposed parameter. -/
theorem symmetricWitness_inner_pair {r : ℝ} (hr : 1 ≤ r) (hR : r ≤ 1001/1000) :
    (1/10:ℝ) < density 10 (999/100) (1/100) (-r+1) *
      density 10 (999/100) (1/100) (r+1) := by
  have hneg := witness_density_neg hr hR
  have hpos := witness_density_pos hr hR
  calc
    (1/10:ℝ) = 25*(1/250) := by norm_num
    _ < _ := mul_lt_mul'' hneg hpos (by norm_num) (by norm_num)

private theorem sample_prod_pairs (f : ℝ → ℝ) :
    (∏ i, f (symmetricSample i)) = ∏ i : Fin 1001, f (-radius i)*f (radius i) := by
  let e := (finSumFinEquiv (m := 1001) (n := 1001))
  change (∏ i : Fin 2002, f (signedRadius (e.symm i))) = _
  rw [← Equiv.prod_comp e (fun i ↦ f (signedRadius (e.symm i)))]
  simp only [Equiv.symm_apply_apply, Fintype.prod_sum_type, signedRadius, prod_mul_distrib]
  exact mul_comm _ _

private theorem radius_ge_one (i : Fin 1001) : 1 ≤ radius i := by
  unfold radius
  split
  · norm_num
  · have hi : 0 ≤ (i.val : ℝ) := Nat.cast_nonneg _
    linarith

private theorem radius_inner (i : Fin 1000) : radius i.castSucc ≤ 1001/1000 := by
  have hi : (i.val : ℝ) < 1000 := by exact_mod_cast i.isLt
  unfold radius
  rw [Fin.val_castSucc, ite_eq_right (Nat.ne_of_lt i.isLt)]
  linarith

private theorem witness_outer_density {y : ℝ} (hy : |y| ≤ 5) :
    (1/3:ℝ)^120 < density 10 (999/100) (1/100) y := by
  let Q := NIGExponent.q (1/100) y
  have hQ : 0 < Q := by unfold Q NIGExponent.q; positivity
  have hQ2 : Q^2 = (1/100)^2+y^2 := sq_sqrt (by positivity)
  have hy2 := (sq_le_sq₀ (abs_nonneg y) (by norm_num : (0:ℝ) ≤ 5)).2 hy
  rw [sq_abs] at hy2
  have hQb : Q^2 ≤ 36 := by linarith
  have hQs : Q ≤ 6 := (sq_le_sq₀ hQ.le (by norm_num)).1 (by norm_num; exact hQb)
  have hP : (1/3:ℝ)^10 < NIGBessel.prefactor 10 (1/100) Q := by
    unfold NIGBessel.prefactor
    apply (lt_div_iff₀ (by positivity)).2
    have hs := (NIGBessel.scaled_small_bounds (show 0 ≤ 10*Q by positivity)).1
    calc
      _ ≤ (1/3:ℝ)^10*((315/100)*36) := by
        gcongr
        linarith [pi_lt_d2]
      _ < 1/100 := by norm_num
      _ ≤ (1/100)*NIGBessel.scaled (10*Q) := by linarith
  have hE : NIGExponent.exponent 10 (999/100) (1/100) y ≤ 110 := by
    change 10*Q-(999/100)*y-(1/100)*√((10:ℝ)^2-(999/100)^2) ≤ 110
    linarith only [hQs,(abs_le.mp hy).1,sqrt_nonneg ((10:ℝ)^2-(999/100)^2)]
  have he : (1/3:ℝ)^110 ≤ exp (-110) := by
    rw [exp_neg, show (110:ℝ) = (110:ℕ)*1 by norm_num, exp_nat_mul, one_div, inv_pow]
    exact inv_anti₀ (pow_pos (exp_pos _) _) (pow_le_pow_left₀ (exp_pos _).le exp_one_lt_three.le _)
  change (1/3:ℝ)^120 < NIGBessel.prefactor 10 (1/100) Q * exp (-NIGExponent.exponent 10 (999/100) (1/100) y)
  rw [show (120:ℕ) = 10+110 by rfl, pow_add]
  exact mul_lt_mul_of_lt_of_le_of_pos_of_nonneg hP
    (he.trans (exp_le_exp.mpr (by linarith only [hE]))) (by positivity) (by positivity)

private theorem witness_gt_uniform_pair_bound :
    (3/40:ℝ)^1001 < joint symmetricSample symmetricWitness := by
  unfold joint likelihood symmetricWitness
  change (3/40:ℝ)^1001 < ∏ i, density 10 (999/100) (1/100) (symmetricSample i - -1)
  rw [sample_prod_pairs (fun t ↦ density 10 (999/100) (1/100) (t - -1)), Fin.prod_univ_castSucc]
  have hinner : (1/10:ℝ)^1000 ≤ ∏ i : Fin 1000,
      density 10 (999/100) (1/100) (-radius i.castSucc - -1) *
      density 10 (999/100) (1/100) (radius i.castSucc - -1) := by
    rw [show (1/10:ℝ)^1000 = ∏ _ : Fin 1000, (1/10:ℝ) by simp]
    exact prod_le_prod₀ (fun _ _ ↦ by norm_num) (fun i _ ↦ by
      simpa only [sub_neg_eq_add] using
        (symmetricWitness_inner_pair (radius_ge_one i.castSucc) (radius_inner i)).le)
  have hout : (1/3:ℝ)^240 < density 10 (999/100) (1/100) (-radius (Fin.last 1000) - -1) *
      density 10 (999/100) (1/100) (radius (Fin.last 1000) - -1) := by
    have hleft := witness_outer_density (y := -3) (by norm_num)
    have hright := witness_outer_density (y := 5) (by norm_num)
    rw [show (240:ℕ) = 120+120 by rfl, pow_add]
    rw [show radius (Fin.last 1000) = 4 by simp [radius],
      show -(4:ℝ) - -1 = -3 by norm_num, show (4:ℝ) - -1 = 5 by norm_num]
    exact mul_lt_mul'' hleft hright (by positivity) (by positivity)
  have hratio : (3:ℝ)^240 ≤ (4/3:ℝ)^1000 := by
    calc
      _ ≤ (3:ℝ)^250 := pow_le_pow_right₀ (by norm_num) (by norm_num)
      _ ≤ ((4/3:ℝ)^4)^250 := pow_le_pow_left₀ (by norm_num) (by norm_num) _
      _ = _ := by rw [← pow_mul]
  have hbound : (3/40:ℝ)^1000 ≤ (1/10:ℝ)^1000*(1/3:ℝ)^240 := by
    rw [show (1/3:ℝ)^240 = ((3:ℝ)^240)⁻¹ by rw [one_div, inv_pow], ← div_eq_mul_inv]
    apply (le_div_iff₀ (show 0 < (3:ℝ)^240 by positivity)).2
    calc
      (3/40:ℝ)^1000*3^240 ≤ (3/40:ℝ)^1000*(4/3)^1000 :=
        mul_le_mul_of_nonneg_left hratio (by positivity)
      _ = _ := by rw [← mul_pow, show (3/40:ℝ)*(4/3) = 1/10 by norm_num]
  calc
    _ < (3/40:ℝ)^1000 := by rw [pow_succ]; exact mul_lt_of_lt_one_right (by positivity) (by norm_num)
    _ ≤ _ := hbound
    _ ≤ _ := mul_le_mul hinner hout.le (by positivity) ((by positivity : 0 ≤ (1/10:ℝ)^1000).trans hinner)

private theorem one_div_normal_constant : 1/(2*π*exp 1) ≤ (1/15:ℝ) := by
  have he : (5/2:ℝ) ≤ exp 1 := by linarith [exp_one_gt_d9]
  have hd : (15:ℝ) ≤ 2*π*exp 1 := by
    calc
      _ = 2*3*(5/2:ℝ) := by norm_num
      _ ≤ _ := by gcongr; exact pi_gt_three.le
  exact one_div_le_one_div_of_le (by norm_num) hd

/-- The explicit witness exceeds the entire reflection-fixed likelihood bound. -/
theorem symmetricWitness_beats_fixed :
    (∏ i, 1/(|symmetricSample i| *√(2*π*exp 1))) < joint symmetricSample symmetricWitness := by
  apply lt_of_le_of_lt _ witness_gt_uniform_pair_bound
  refine le_trans ?_ (pow_le_pow_left₀ (show (0:ℝ) ≤ 1/15 by norm_num)
    (show (1/15:ℝ) ≤ 3/40 by norm_num) _)
  rw [sample_prod_pairs (fun t ↦ 1/(|t| *√(2*π*exp 1))),
    show (1/15:ℝ)^1001 = ∏ _ : Fin 1001, (1/15:ℝ) by simp]
  apply prod_le_prod₀ (fun _ _ ↦ by positivity)
  intro i _
  have hr := radius_pos i
  rw [abs_neg,abs_of_pos hr,← mul_div_mul_comm, one_mul, ← sq, mul_pow,
    sq_sqrt (by positivity)]
  apply le_trans _ one_div_normal_constant
  apply one_div_le_one_div_of_le (by positivity)
  exact le_mul_of_one_le_left (by positivity)
    (one_le_pow₀ (radius_ge_one i))

/-- The explicit witness exceeds every normal boundary likelihood on the sample. -/
theorem symmetricWitness_beats_normal {κ c : ℝ} (hκ : 0 < κ) :
    (∏ i, √(κ/(2*π))*exp (-(κ*(symmetricSample i-c)^2/2))) <
      joint symmetricSample symmetricWitness := by
  apply lt_of_le_of_lt _ witness_gt_uniform_pair_bound
  refine le_trans ?_ (pow_le_pow_left₀ (show (0:ℝ) ≤ 1/15 by norm_num)
    (show (1/15:ℝ) ≤ 3/40 by norm_num) _)
  rw [sample_prod_pairs (fun t ↦ √(κ/(2*π))*exp (-(κ*(t-c)^2/2))),
    show (1/15:ℝ)^1001 = ∏ _ : Fin 1001, (1/15:ℝ) by simp]
  apply prod_le_prod₀ (fun _ _ ↦ by positivity)
  intro i _
  let r := radius i
  have hr := radius_ge_one i
  have hr2 : 1 ≤ r^2+c^2 := by
    have hs : (1:ℝ) ≤ r^2 := one_le_pow₀ hr
    linarith only [hs,sq_nonneg c]
  have he : κ ≤ exp (κ-1) := by linarith only [add_one_le_exp (κ-1)]
  have hx : exp (-(κ*(r^2+c^2))) ≤ exp (-κ) := by
    apply exp_le_exp.mpr
    nlinarith only [mul_le_mul_of_nonneg_left hr2 hκ.le]
  calc
    _ = κ/(2*π)*exp (-(κ*(r^2+c^2))) := by
      rw [mul_mul_mul_comm, ← sq, sq_sqrt (by positivity), ← exp_add]
      congr 2
      ring
    _ ≤ (exp (κ-1)/(2*π))*exp (-κ) := by
      exact mul_le_mul (div_le_div_of_nonneg_right he (by positivity)) hx (by positivity) (by positivity)
    _ = 1/(2*π*exp 1) := by
      rw [div_mul_eq_mul_div, ← exp_add, show κ-1+ -κ = -1 by ring, exp_neg]
      field_simp
    _ ≤ _ := one_div_normal_constant

private def igB (u r : ℝ) := 1-r^2/u^2

private theorem igB_pos {u r : ℝ} (hr : 0 < r) (h : r < u) :
    0 < igB u r := by
  have hu := hr.trans h
  have hs := (sq_lt_sq₀ hr.le hu.le).2 h
  exact sub_pos.mpr ((div_lt_one (by positivity)).2 hs)

private theorem ig_pair_le {u r h t : ℝ} (hr : 0 < r) (hru : r < u)
    (hh : 0 < h) (ht : 0 ≤ t) :
    NIGFaces.igDensity h t (u-r)*NIGFaces.igDensity h t (u+r) ≤
      (h/u^3/(2*π))*exp (-(h/u^3*(r^2/igB u r))) /
        (igB u r * √(igB u r)) := by
  have hu := hr.trans hru
  have hb := igB_pos hr hru
  have hm := sub_pos.mpr hru
  have hp := add_pos hu hr
  have hden : (u-r)*(u+r) = u^2*igB u r := by
    unfold igB
    field_simp [hu.ne']
    ring
  have hpre : √(h/(2*π*(u-r)^3))*√(h/(2*π*(u+r)^3)) =
      (h/u^3/(2*π))/(igB u r * √(igB u r)) := by
    apply (sq_eq_sq₀ (by positivity) (by positivity)).1
    rw [mul_pow, sq_sqrt (by positivity), sq_sqrt (by positivity), div_pow, mul_pow,
      sq_sqrt hb.le]
    have hden' : igB u r = (u-r)*(u+r)/u^2 := (eq_div_iff (by positivity)).2 (by rw [mul_comm]; exact hden.symm)
    rw [hden']
    field_simp [hu.ne',hb.ne',hm.ne',hp.ne',pi_ne_zero]
  have htbound : 2*√(2*h*t)-2*t*u ≤ h/u := by
    apply (le_div_iff₀ hu).2
    have hs := sq_sqrt (show 0 ≤ 2*t*u^2 by positivity)
    have hmul : √(2*t*u^2) = u*√(2*t) := by
      rw [mul_comm (2*t), sqrt_mul (sq_nonneg u), sqrt_sq hu.le]
    rw [hmul] at hs
    have heq : √(2*h*t) = √h * √(2*t) := by
      rw [show 2*h*t = h*(2*t) by ring, sqrt_mul hh.le]
    rw [heq]
    nlinarith only [sq_nonneg (√h-u*√(2*t)), sq_sqrt hh.le, hs]
  have hex : (√(2*h*t)-h/(2*(u-r))-t*(u-r)) +
      (√(2*h*t)-h/(2*(u+r))-t*(u+r)) ≤ -(h/u^3*(r^2/igB u r)) := by
    have he : h/u-h/(2*(u-r))-h/(2*(u+r)) = -(h/u^3*(r^2/igB u r)) := by
      have hb' : igB u r = (u-r)*(u+r)/u^2 := (eq_div_iff (by positivity)).2 (by rw [mul_comm]; exact hden.symm)
      rw [hb']
      field_simp [hu.ne',hm.ne',hp.ne']
      ring
    linarith only [htbound,he]
  simp only [NIGFaces.igDensity, ite_eq_left hm, ite_eq_left hp]
  rw [mul_mul_mul_comm, hpre, ← exp_add, div_mul_eq_mul_div]
  exact div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_left (exp_le_exp.mpr hex) (by positivity)) (by positivity)

private theorem normal_constant_le_sixteenth : 1/(2*π*exp 1) ≤ (1/16:ℝ) := by
  have he : (8/3:ℝ) ≤ exp 1 := by linarith [exp_one_gt_d9]
  apply one_div_le_one_div_of_le (by norm_num)
  calc
    _ = 2*3*(8/3:ℝ) := by norm_num
    _ ≤ _ := by gcongr; exact pi_gt_three.le

private theorem ig_inner_denom {u : ℝ} (hu : 4 < u) (i : Fin 1000) :
    (5/6:ℝ) ≤ igB u (radius i.castSucc) * √(igB u (radius i.castSucc)) := by
  let r := radius i.castSucc
  have hr := radius_pos i.castSucc
  have hr' := radius_inner i
  have hs : r^2 ≤ (1001/1000:ℝ)^2 := (sq_le_sq₀ hr.le (by norm_num)).2 hr'
  have hu2 : (4:ℝ)^2 ≤ u^2 := (sq_le_sq₀ (by norm_num) (by linarith)).2 hu.le
  have hb : 9/10 ≤ igB u r := by
    unfold igB
    have hq : r^2/u^2 ≤ 1/10 := (div_le_iff₀ (by positivity)).2 (by linarith only [hs,hu2])
    linarith
  have hc : 15/16 ≤ √(igB u r) := (le_sqrt (by norm_num) (by linarith)).2 (by linarith)
  exact (by norm_num : (5/6:ℝ) ≤ (9/10)*(15/16)).trans
    (mul_le_mul hb hc (by norm_num) (by linarith))

private theorem all_radii_le_four (i : Fin 1001) : radius i ≤ 4 := by
  have hi : (i.val : ℝ) < 1001 := by exact_mod_cast i.isLt
  unfold radius
  split <;> linarith

private theorem ig_outer_compensated {u : ℝ} (hu : 4 < u) :
    let B i := igB u (radius i)
    let D := (∑ i : Fin 1001, (radius i)^2/B i)/1001
    1 ≤ D^1001 * (B (Fin.last 1000) * √(B (Fin.last 1000))) := by
  intro B D
  have hb (i) : 0 < B i := igB_pos (radius_pos i) ((all_radii_le_four i).trans_lt hu)
  let b := B (Fin.last 1000)
  have hb₀ : 0 < b := hb _
  have hD : 0 < D := by
    exact div_pos (sum_pos (fun i _ ↦ by positivity [hb i, radius_pos i]) univ_nonempty) (by norm_num)
  let w : ℝ := 3/2002
  have hbase : (1-w)+w*b⁻¹ ≤ D := by
    have hinn : (1000:ℝ) ≤ ∑ i : Fin 1000, (radius i.castSucc)^2/B i.castSucc := by
      rw [show (1000:ℝ) = ∑ _ : Fin 1000, (1:ℝ) by simp]
      apply sum_le_sum
      intro i _
      have hB : B i.castSucc ≤ 1 := by unfold B igB; exact sub_le_self _ (by positivity)
      have hs : 1 ≤ (radius i.castSucc)^2 := one_le_pow₀ (radius_ge_one _)
      exact (le_div_iff₀ (hb _)).2 (by simpa using hB.trans hs)
    have hlast : radius (Fin.last 1000) = 4 := by simp [radius]
    dsimp [D]
    rw [Fin.sum_univ_castSucc, hlast]
    apply (le_div_iff₀ (by norm_num)).2
    rw [div_eq_mul_inv]
    have hinv : 0 ≤ b⁻¹ := by positivity
    change ((1-w)+w*b⁻¹)*1001 ≤
      (∑ i : Fin 1000, (radius i.castSucc)^2/B i.castSucc) + 4^2*b⁻¹
    dsimp [w]
    linarith only [hinn,hinv]
  have hw : 0 ≤ w := by norm_num [w]
  have hw' : 0 ≤ 1-w := by norm_num [w]
  have hgm := Real.geom_mean_le_arith_mean2_weighted hw' hw (p₁ := 1) zero_le_one
    (inv_nonneg.mpr hb₀.le) (by ring)
  simp only [one_rpow,one_mul,mul_one] at hgm
  have hpow : (b⁻¹)^w ≤ D := hgm.trans hbase
  have hp := pow_le_pow_left₀ (Real.rpow_nonneg (inv_nonneg.mpr hb₀.le) _) hpow 1001
  rw [← rpow_natCast, ← rpow_mul (inv_nonneg.mpr hb₀.le)] at hp
  have hr : (b⁻¹)^(w*(1001:ℝ)) = (b*√b)⁻¹ := by
    rw [show w*(1001:ℝ) = 1+1/2 by norm_num [w], inv_rpow hb₀.le, rpow_add hb₀,
      rpow_one, ← sqrt_eq_rpow]
  change (b⁻¹)^(w*(1001:ℝ)) ≤ D^1001 at hp
  rw [hr] at hp
  exact (inv_le_iff_one_le_mul₀ (by positivity : 0 < b*√b)).1 hp

private theorem right_ig_uniform {u h t : ℝ} (hh : 0 < h) (ht : 0 ≤ t) :
    (∏ i, NIGFaces.igDensity h t (symmetricSample i+u)) ≤ (3/40:ℝ)^1001 := by
  rw [sample_prod_pairs (fun r ↦ NIGFaces.igDensity h t (r+u))]
  by_cases hu : 4 < u
  · let B i := igB u (radius i)
    let D := (∑ i : Fin 1001, (radius i)^2/B i)/1001
    let v := h/u^3
    have hv : 0 < v := by dsimp [v]; positivity
    have hb (i) : 0 < B i := igB_pos (radius_pos i) ((all_radii_le_four i).trans_lt hu)
    have hd : 0 < D := by
      exact div_pos (sum_pos (fun i _ ↦ by positivity [hb i,radius_pos i]) univ_nonempty) (by norm_num)
    have hden : 0 < ∏ i : Fin 1001, B i * √(B i) := prod_pos (fun i _ ↦ by positivity [hb i])
    have hpair : (∏ i : Fin 1001, NIGFaces.igDensity h t (-radius i+u) *
        NIGFaces.igDensity h t (radius i+u)) ≤
        ((v/(2*π))*exp (-(v*D)))^1001/(∏ i : Fin 1001, B i * √(B i)) := by
      calc
        _ ≤ ∏ i : Fin 1001, (v/(2*π))*exp (-(v*((radius i)^2/B i)))/(B i*√(B i)) := by
          apply prod_le_prod₀ (fun i _ ↦ by unfold NIGFaces.igDensity; split <;> split <;> positivity)
          intro i _
          simpa only [sub_eq_add_neg, add_comm] using
            ig_pair_le (radius_pos i) ((all_radii_le_four i).trans_lt hu) hh ht
        _ = _ := by
          rw [prod_div_distrib, prod_mul_distrib, prod_const, card_univ, Fintype.card_fin,
            ← exp_sum, mul_pow, ← exp_nat_mul]
          have he : (∑ i : Fin 1001, -(v*(radius i^2/B i))) = (1001:ℝ)* -(v*D) := by
            simp only [← neg_mul, ← Finset.mul_sum]
            dsimp [D]
            ring
          rw [he]
          rfl
    refine hpair.trans ?_
    have hscale : (v/(2*π))*exp (-(v*D)) ≤ (1/(2*π*exp 1))/D := by
      have he : v*D ≤ exp (v*D-1) := by linarith only [add_one_le_exp (v*D-1)]
      apply (le_div_iff₀ hd).2
      calc
        _ = (v*D)*exp (-(v*D))/(2*π) := by ring
        _ ≤ exp (v*D-1)*exp (-(v*D))/(2*π) := by gcongr
        _ = _ := by rw [← exp_add, show v*D-1 + -(v*D) = -1 by ring, exp_neg]; field_simp
    have hnum : ((v/(2*π))*exp (-(v*D)))^1001 ≤
        ((1/16:ℝ)^1001)/(D^1001) := by
      rw [← div_pow]
      exact pow_le_pow_left₀ (by positivity) (hscale.trans
        (div_le_div_of_nonneg_right normal_constant_le_sixteenth hd.le)) _
    apply (div_le_iff₀ hden).2
    refine hnum.trans ?_
    apply (div_le_iff₀ (pow_pos hd _)).2
    rw [Fin.prod_univ_castSucc]
    have hinner : (5/6:ℝ)^1000 ≤ ∏ i : Fin 1000, B i.castSucc * √(B i.castSucc) := by
      calc
        _ = ∏ _ : Fin 1000, (5/6:ℝ) := by rw [prod_const, card_univ, Fintype.card_fin]
        _ ≤ _ := prod_le_prod₀ (fun _ _ ↦ by norm_num) (fun i _ ↦ ig_inner_denom hu i)
    have hout : 1 ≤ D^1001*(B (Fin.last 1000)*√(B (Fin.last 1000))) :=
      ig_outer_compensated hu
    calc
      (1/16:ℝ)^1001 = (3/40:ℝ)^1001*(5/6)^1001 := by
        rw [← mul_pow, show (3/40:ℝ)*(5/6) = 1/16 by norm_num]
      _ ≤ (3/40:ℝ)^1001*(5/6)^1000 := by
        rw [pow_succ (5/6:ℝ) 1000]
        gcongr
        norm_num
      _ ≤ _ := by
        calc
          _ ≤ (3/40:ℝ)^1001*(∏ i : Fin 1000, B i.castSucc*√(B i.castSucc)) := by gcongr
          _ ≤ ((3/40:ℝ)^1001*(∏ i : Fin 1000, B i.castSucc*√(B i.castSucc))) *
              (D^1001*(B (Fin.last 1000)*√(B (Fin.last 1000)))) :=
            le_mul_of_one_le_right (mul_nonneg (by positivity)
              (prod_nonneg fun i _ ↦ mul_nonneg (hb i.castSucc).le (sqrt_nonneg _))) hout
          _ = _ := by
            let A := (3/40:ℝ)^1001
            let C := ∏ i : Fin 1000, B i.castSucc*√(B i.castSucc)
            let F := B (Fin.last 1000)*√(B (Fin.last 1000))
            let G := D^1001
            change (A*C)*(G*F) = (A*(C*F))*G
            calc
              _ = A*(C*(G*F)) := mul_assoc A C (G*F)
              _ = A*(C*(F*G)) := congrArg (fun x ↦ A*(C*x)) (mul_comm G F)
              _ = A*((C*F)*G) := congrArg (fun x ↦ A*x) (mul_assoc C F G).symm
              _ = _ := (mul_assoc A (C*F) G).symm
  · have hz : NIGFaces.igDensity h t (-radius (Fin.last 1000)+u) = 0 := by
      have he : radius (Fin.last 1000) = 4 := by simp [radius]
      rw [NIGFaces.igDensity, he, ite_eq_right (by linarith only [le_of_not_gt hu])]
    rw [Fin.prod_univ_castSucc, hz, zero_mul, mul_zero]
    positivity

/-- The witness exceeds the likelihood on either oriented threshold IG face. -/
theorem symmetricWitness_beats_threshold_ig {s h t z : ℝ} (hs : s = 1 ∨ s = -1)
    (hh : 0 < h) (ht : 0 ≤ t) :
    (∏ i, NIGFaces.igDensity h t (s*(symmetricSample i-z))) <
      joint symmetricSample symmetricWitness := by
  refine (le_trans ?_ (le_refl ((3/40:ℝ)^1001))).trans_lt witness_gt_uniform_pair_bound
  rcases hs with rfl | rfl
  · simpa only [one_mul, sub_eq_add_neg] using right_ig_uniform (u := -z) hh ht
  · rw [← Equiv.prod_comp swapSigns
      (fun i ↦ NIGFaces.igDensity h t (-1*(symmetricSample i-z)))]
    simpa only [swapSigns_neg, neg_one_mul, neg_sub, sub_neg_eq_add, add_comm] using
      right_ig_uniform (u := z) hh ht

end
end UnivariateML.NIG3Reflection
end
