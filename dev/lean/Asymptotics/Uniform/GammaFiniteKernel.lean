module

public import Asymptotics.Uniform.GammaShape
import Mathlib.Analysis.SpecialFunctions.FrullaniIntegral
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Integral.ExpDecay
import Mathlib.Tactic

set_option linter.style.header false

/-! # The digamma gap as a Laplace transform

Here `k a = log a - ψ a` and `m a = a ^ 2 ψ' a - a` are `scoreGap` and `curv`.

* `binetDeriv`: the function `g t = 1 / t ^ 2 - 1 / (4 sinh (t / 2) ^ 2)`, the derivative of
  `1 / (1 - exp (-t)) - 1 / t`. It is positive, antitone and integrable on `(0, ∞)`.
* `mul_scoreGap_eq`: `a k a = 1 / 2 + ∫ g t exp (-a t) dt`.
* `curv_sub_eq`: `m a - a k a = a ∫ t g t exp (-a t) dt`.
* `antitoneOn_curv`: the function `m` is antitone.
* `kernelDeriv`: the function `n ^ 2 g (n t) - g t`, which is nonnegative and antitone.

These are the facts at the end of Step 4 of `dev/research/uniform-wilks/gamma-finite.md`.
-/

public section

open Filter Set MeasureTheory Topology UnivariateML.Gamma

namespace Asymptotics.Uniform.GammaCorner

/-- The derivative of `1 / (1 - exp (-t)) - 1 / t`. -/
@[expose] noncomputable def binetDeriv (t : ℝ) : ℝ := (t ^ 2)⁻¹ - (4 * Real.sinh (t / 2) ^ 2)⁻¹

private noncomputable def q (t : ℝ) : ℝ :=
  1 / 2 + Real.cosh (t / 2) / (2 * Real.sinh (t / 2)) - t⁻¹

theorem measurable_binetDeriv : Measurable binetDeriv := by
  unfold binetDeriv
  fun_prop

private theorem sinh_half_pos {t : ℝ} (ht : 0 < t) : 0 < Real.sinh (t / 2) :=
  Real.sinh_pos_iff.mpr (by linarith)

private theorem nonneg_of_deriv {f f' : ℝ → ℝ} (hf : ∀ x, HasDerivAt f (f' x) x)
    (h0 : f 0 = 0) (h : ∀ x > 0, 0 ≤ f' x) {x : ℝ} (hx : 0 ≤ x) : 0 ≤ f x := by
  have hm : MonotoneOn f (Ici 0) := by
    refine monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun x _ ↦ (hf x).continuousAt.continuousWithinAt)
      (fun x _ ↦ (hf x).differentiableAt.differentiableWithinAt) fun x hx ↦ ?_
    rw [interior_Ici] at hx
    rw [(hf x).deriv]
    exact h x hx
  rw [← h0]
  exact hm self_mem_Ici hx hx

private theorem sinh_le_mul_cosh {u : ℝ} (hu : 0 ≤ u) : Real.sinh u ≤ u * Real.cosh u := by
  have h := nonneg_of_deriv (f := fun u ↦ u * Real.cosh u - Real.sinh u)
    (f' := fun u ↦ u * Real.sinh u) (fun x ↦ by
      refine (((hasDerivAt_id x).mul (Real.hasDerivAt_cosh x)).sub
        (Real.hasDerivAt_sinh x)).congr_deriv ?_
      simp) (by simp) (fun x hx ↦ mul_nonneg hx.le (Real.sinh_nonneg_iff.mpr hx.le)) hu
  linarith

private theorem cosh_sub_one_le {u : ℝ} (hu : 0 ≤ u) : Real.cosh u - 1 ≤ u * Real.sinh u := by
  have h := nonneg_of_deriv (f := fun u ↦ u * Real.sinh u - Real.cosh u + 1)
    (f' := fun u ↦ u * Real.cosh u) (fun x ↦ by
      refine ((((hasDerivAt_id x).mul (Real.hasDerivAt_sinh x)).sub
        (Real.hasDerivAt_cosh x)).add_const 1).congr_deriv ?_
      simp) (by simp) (fun x hx ↦ mul_nonneg hx.le (Real.cosh_pos x).le) hu
  linarith

private theorem three_sinh_le {v : ℝ} (hv : 0 ≤ v) :
    3 * Real.sinh v ≤ v * (2 + Real.cosh v) := by
  have h1 {x : ℝ} (hx : 0 ≤ x) : 0 ≤ 2 - 2 * Real.cosh x + x * Real.sinh x :=
    nonneg_of_deriv (f := fun x ↦ 2 - 2 * Real.cosh x + x * Real.sinh x)
      (f' := fun x ↦ x * Real.cosh x - Real.sinh x) (fun x ↦ by
        refine ((((Real.hasDerivAt_cosh x).const_mul 2).const_sub 2).add
          ((hasDerivAt_id x).mul (Real.hasDerivAt_sinh x))).congr_deriv ?_
        simp
        ring) (by simp) (fun x hx ↦ sub_nonneg.mpr (sinh_le_mul_cosh hx.le)) hx
  have h := nonneg_of_deriv (f := fun v ↦ v * (2 + Real.cosh v) - 3 * Real.sinh v)
    (f' := fun x ↦ 2 - 2 * Real.cosh x + x * Real.sinh x) (fun x ↦ by
      refine (((hasDerivAt_id x).mul ((Real.hasDerivAt_cosh x).const_add 2)).sub
        ((Real.hasDerivAt_sinh x).const_mul 3)).congr_deriv ?_
      simp
      ring) (by simp) (fun x hx ↦ h1 hx.le) hv
  linarith

theorem binetDeriv_pos {t : ℝ} (ht : 0 < t) : 0 < binetDeriv t := by
  have h1 : t / 2 < Real.sinh (t / 2) := Real.self_lt_sinh_iff.mpr (by linarith)
  rw [binetDeriv, sub_pos]
  refine inv_strictAnti₀ (by positivity) ?_
  nlinarith

/-! ## Monotonicity -/

/-- `t ^ 3 g' t = 2 cube (t / 2) - 2`. -/
private noncomputable def cube (u : ℝ) : ℝ := u ^ 3 * Real.cosh u / Real.sinh u ^ 3

private theorem antitoneOn_cube : AntitoneOn cube (Ioi 0) := by
  have hd (u : ℝ) (hu : 0 < u) : HasDerivAt cube
      (u ^ 2 * (3 * Real.cosh u * Real.sinh u - u * (2 * Real.cosh u ^ 2 + 1)) /
        Real.sinh u ^ 4) u := by
    have hs := Real.sinh_pos_iff.mpr hu
    refine ((((hasDerivAt_id u).pow 3).mul (Real.hasDerivAt_cosh u)).div
      ((Real.hasDerivAt_sinh u).pow 3) (by simpa using hs.ne')).congr_deriv ?_
    have hcs := Real.cosh_sq u
    have e : Real.cosh u ^ 2 = Real.sinh u ^ 2 + 1 := hcs
    simp only [id, Pi.mul_apply, Pi.pow_apply]
    push_cast
    rw [div_eq_div_iff (by positivity) (by positivity)]
    generalize Real.sinh u = S at *
    generalize Real.cosh u = C at *
    linear_combination (-(u ^ 3 * S ^ 6)) * e
  refine antitoneOn_of_deriv_nonpos (convex_Ioi _)
    (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
    fun x hx ↦ ?_
  have hx0 : 0 < x := interior_subset hx
  rw [(hd x hx0).deriv]
  have h1 := three_sinh_le (v := 2 * x) (by linarith)
  rw [Real.sinh_two_mul, Real.cosh_two_mul] at h1
  have hcs := Real.cosh_sq x
  refine div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos (sq_nonneg x) ?_)
    (by positivity)
  nlinarith

private theorem cube_le_one {u : ℝ} (hu : 0 < u) : cube u ≤ 1 := by
  have h1 : Tendsto (fun u : ℝ ↦ Real.sinh u / u) (𝓝[>] 0) (𝓝 1) := by
    have h := (Real.hasDerivAt_sinh 0).tendsto_slope_zero_right
    simp only [zero_add, Real.sinh_zero, sub_zero, Real.cosh_zero, smul_eq_mul] at h
    refine h.congr fun x ↦ ?_
    ring
  have h2 : Tendsto cube (𝓝[>] 0) (𝓝 1) := by
    have h3 := ((Real.continuous_cosh.tendsto 0).mono_left
      (nhdsWithin_le_nhds (s := Ioi 0))).div (h1.pow 3) (by norm_num)
    rw [Real.cosh_zero, one_pow, div_one] at h3
    refine h3.congr fun x ↦ ?_
    rw [cube, Pi.div_apply, div_pow, div_div_eq_mul_div]
    ring
  refine ge_of_tendsto h2 ?_
  filter_upwards [Ioo_mem_nhdsGT hu] with x hx
  exact antitoneOn_cube hx.1 hu hx.2.le

private theorem hasDerivAt_binetDeriv {t : ℝ} (ht : 0 < t) :
    HasDerivAt binetDeriv ((2 * cube (t / 2) - 2) / t ^ 3) t := by
  have hs := sinh_half_pos ht
  have h1 : HasDerivAt (fun t : ℝ ↦ Real.sinh (t / 2)) (Real.cosh (t / 2) * (1 / 2)) t :=
    (Real.hasDerivAt_sinh _).comp t ((hasDerivAt_id t).div_const 2)
  refine ((((hasDerivAt_id t).pow 2).inv (by simpa using ht.ne')).sub
    (((h1.pow 2).const_mul 4).inv (by simp; positivity))).congr_deriv ?_
  simp only [id, Pi.pow_apply, cube]
  push_cast
  field_simp
  ring

theorem antitoneOn_binetDeriv : AntitoneOn binetDeriv (Ioi 0) := by
  refine antitoneOn_of_deriv_nonpos (convex_Ioi _)
    (fun x hx ↦ (hasDerivAt_binetDeriv hx).continuousAt.continuousWithinAt)
    (fun x hx ↦
      (hasDerivAt_binetDeriv (interior_subset hx)).differentiableAt.differentiableWithinAt)
    fun x hx ↦ ?_
  have hx0 : 0 < x := interior_subset hx
  rw [(hasDerivAt_binetDeriv hx0).deriv]
  exact div_nonpos_of_nonpos_of_nonneg (by linarith [cube_le_one (half_pos hx0)]) (by positivity)

/-- The derivative of the kernel `n q (n t) - q t` of the renewal equation. -/
@[expose] noncomputable def kernelDeriv (n : ℕ) (t : ℝ) : ℝ :=
  n ^ 2 * binetDeriv (n * t) - binetDeriv t

theorem measurable_kernelDeriv (n : ℕ) : Measurable (kernelDeriv n) := by
  have := measurable_binetDeriv
  unfold kernelDeriv
  fun_prop

theorem kernelDeriv_nonneg {n : ℕ} (hn : 1 ≤ n) {t : ℝ} (ht : 0 < t) : 0 ≤ kernelDeriv n t := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hd (u : ℝ) (hu : 0 < u) : HasDerivAt (fun u ↦ u / Real.sinh u)
      ((Real.sinh u - u * Real.cosh u) / Real.sinh u ^ 2) u := by
    refine ((hasDerivAt_id u).div (Real.hasDerivAt_sinh u)
      (Real.sinh_pos_iff.mpr hu).ne').congr_deriv ?_
    simp
  have hm : AntitoneOn (fun u ↦ u / Real.sinh u) (Ioi 0) := by
    refine antitoneOn_of_deriv_nonpos (convex_Ioi _)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      fun x hx ↦ ?_
    have hx0 : 0 < x := interior_subset hx
    rw [(hd x hx0).deriv]
    exact div_nonpos_of_nonpos_of_nonneg (by linarith [sinh_le_mul_cosh hx0.le]) (sq_nonneg _)
  have hnt : 0 < n * t := by positivity
  have e (s : ℝ) (hs : 0 < s) : binetDeriv s = (1 - (s / 2 / Real.sinh (s / 2)) ^ 2) / s ^ 2 := by
    have := sinh_half_pos hs
    rw [binetDeriv]
    field_simp
    ring
  have h1 := hm (show t / 2 ∈ Ioi 0 from half_pos ht) (show n * t / 2 ∈ Ioi 0 from half_pos hnt)
    (by nlinarith)
  have h2 : 0 < n * t / 2 / Real.sinh (n * t / 2) := div_pos (half_pos hnt) (sinh_half_pos hnt)
  have h3 := pow_le_pow_left₀ h2.le h1 2
  rw [kernelDeriv, e _ hnt, e _ ht]
  have e2 (X : ℝ) : (n : ℝ) ^ 2 * (X / (n * t) ^ 2) = X / t ^ 2 := by field_simp
  rw [e2, ← sub_div]
  exact div_nonneg (by linarith) (sq_nonneg t)

theorem antitoneOn_kernelDeriv {n : ℕ} (hn : 1 ≤ n) : AntitoneOn (kernelDeriv n) (Ioi 0) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hd (x : ℝ) (hx : 0 < x) : HasDerivAt (kernelDeriv n)
      ((2 * cube (n * x / 2) - 2 * cube (x / 2)) / x ^ 3) x := by
    have h1 := (hasDerivAt_binetDeriv (show 0 < n * x by positivity)).comp x
      ((hasDerivAt_id x).const_mul (n : ℝ))
    refine ((h1.const_mul ((n : ℝ) ^ 2)).sub (hasDerivAt_binetDeriv hx)).congr_deriv ?_
    field_simp
    ring
  refine antitoneOn_of_deriv_nonpos (convex_Ioi _)
    (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
    fun x hx ↦ ?_
  have hx0 : 0 < x := interior_subset hx
  rw [(hd x hx0).deriv]
  have h1 := antitoneOn_cube (show x / 2 ∈ Ioi 0 from half_pos hx0)
    (show n * x / 2 ∈ Ioi 0 from half_pos (by positivity)) (by nlinarith)
  exact div_nonpos_of_nonpos_of_nonneg (by linarith) (by positivity)

/-! ## The Laplace transform -/

private theorem q_mem {t : ℝ} (ht : 0 < t) : 1 / 2 ≤ q t ∧ q t ≤ 1 ∧ q t ≤ 1 / 2 + t / 4 ∧
    1 - t⁻¹ ≤ q t := by
  have hs := sinh_half_pos ht
  have hc := Real.cosh_pos (t / 2)
  have h1 := sinh_le_mul_cosh (half_pos ht).le
  have h2 := cosh_sub_one_le (half_pos ht).le
  have h3 : t / 2 < Real.sinh (t / 2) := Real.self_lt_sinh_iff.mpr (by linarith)
  have h4 : Real.cosh (t / 2) - Real.sinh (t / 2) ≤ 1 := by
    rw [Real.cosh_sub_sinh]
    exact Real.exp_le_one_iff.mpr (by linarith)
  have h5 := (Real.sinh_lt_cosh (t / 2)).le
  have e : q t = 1 / 2 + (t / 2 * Real.cosh (t / 2) - Real.sinh (t / 2)) /
      (t * Real.sinh (t / 2)) := by
    rw [q]
    field_simp
    ring
  have h6 : 0 < t * Real.sinh (t / 2) := mul_pos ht hs
  refine ⟨?_, ?_, ?_, ?_⟩
  · rw [e]
    linarith [div_nonneg (sub_nonneg.mpr h1) h6.le]
  · rw [e]
    have : (t / 2 * Real.cosh (t / 2) - Real.sinh (t / 2)) / (t * Real.sinh (t / 2)) ≤ 1 / 2 := by
      rw [div_le_iff₀ h6]
      nlinarith
    linarith
  · rw [e]
    have : (t / 2 * Real.cosh (t / 2) - Real.sinh (t / 2)) / (t * Real.sinh (t / 2)) ≤ t / 4 := by
      rw [div_le_iff₀ h6]
      nlinarith
    linarith
  · have : 1 / 2 ≤ Real.cosh (t / 2) / (2 * Real.sinh (t / 2)) := by
      rw [le_div_iff₀ (by positivity)]
      linarith
    rw [q]
    linarith

private theorem hasDerivAt_q {t : ℝ} (ht : 0 < t) : HasDerivAt q (binetDeriv t) t := by
  have hs := sinh_half_pos ht
  have h0 := (hasDerivAt_id t).div_const 2
  have h1 : HasDerivAt (fun t : ℝ ↦ Real.sinh (t / 2)) (Real.cosh (t / 2) * (1 / 2)) t :=
    (Real.hasDerivAt_sinh _).comp t h0
  have h2 : HasDerivAt (fun t : ℝ ↦ Real.cosh (t / 2)) (Real.sinh (t / 2) * (1 / 2)) t :=
    (Real.hasDerivAt_cosh _).comp t h0
  refine (((h2.div (h1.const_mul 2) (by positivity)).const_add (1 / 2)).sub
    (hasDerivAt_inv ht.ne')).congr_deriv ?_
  have hcs := Real.cosh_sq (t / 2)
  rw [binetDeriv]
  field_simp
  rw [hcs]
  ring

private theorem q_zero : q 0 = 1 / 2 := by simp [q]

private theorem tendsto_q_zero : Tendsto q (𝓝[>] 0) (𝓝 (1 / 2)) := by
  have h : Tendsto (fun t : ℝ ↦ 1 / 2 + t / 4) (𝓝[>] 0) (𝓝 (1 / 2)) := by
    have : Continuous fun t : ℝ ↦ 1 / 2 + t / 4 := by fun_prop
    simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h ?_ ?_ <;>
    filter_upwards [self_mem_nhdsWithin] with t ht
  exacts [(q_mem ht).1, (q_mem ht).2.2.1]

private theorem tendsto_q_atTop : Tendsto q atTop (𝓝 1) := by
  have h : Tendsto (fun t : ℝ ↦ 1 - t⁻¹) atTop (𝓝 1) := by
    simpa using tendsto_inv_atTop_zero.const_sub (1 : ℝ)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' h tendsto_const_nhds ?_ ?_ <;>
    filter_upwards [eventually_gt_atTop 0] with t ht
  exacts [(q_mem ht).2.2.2, (q_mem ht).2.1]

private theorem continuousWithinAt_q : ContinuousWithinAt q (Ici 0) 0 := by
  rw [← continuousWithinAt_Ioi_iff_Ici, ContinuousWithinAt, q_zero]
  exact tendsto_q_zero

theorem integrableOn_binetDeriv : IntegrableOn binetDeriv (Ioi 0) :=
  integrableOn_Ioi_deriv_of_nonneg continuousWithinAt_q (fun _ hx ↦ hasDerivAt_q hx)
    (fun _ hx ↦ (binetDeriv_pos hx).le) tendsto_q_atTop

theorem integrableOn_binetDeriv_exp {a : ℝ} (ha : 0 ≤ a) :
    IntegrableOn (fun t ↦ binetDeriv t * Real.exp (-(a * t))) (Ioi 0) := by
  refine integrableOn_binetDeriv.mono' (by
    have := measurable_binetDeriv
    exact (by fun_prop :
      Measurable fun t ↦ binetDeriv t * Real.exp (-(a * t))).aestronglyMeasurable)
    ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with t (ht : 0 < t)
  rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (binetDeriv_pos ht).le (Real.exp_pos _).le)]
  exact mul_le_of_le_one_right (binetDeriv_pos ht).le
    (Real.exp_le_one_iff.mpr (by nlinarith))

private theorem integrableOn_exp {a : ℝ} (ha : 0 < a) :
    IntegrableOn (fun t : ℝ ↦ Real.exp (-(a * t))) (Ioi 0) := by
  simpa using exp_neg_integrableOn_Ioi 0 ha

private theorem integral_exp {a : ℝ} (ha : 0 < a) :
    ∫ t in Ioi (0 : ℝ), Real.exp (-(a * t)) = a⁻¹ := by
  have := integral_exp_mul_Ioi (neg_neg_of_pos ha) 0
  simpa using this

private theorem measurable_q : Measurable q := by
  unfold q
  fun_prop

private theorem integrableOn_q {a : ℝ} (ha : 0 < a) :
    IntegrableOn (fun t ↦ q t * Real.exp (-(a * t))) (Ioi 0) := by
  refine (integrableOn_exp ha).mono' (by
    have := measurable_q
    exact (by fun_prop : Measurable fun t ↦ q t * Real.exp (-(a * t))).aestronglyMeasurable) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with t (ht : 0 < t)
  have h := q_mem ht
  rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (by linarith) (Real.exp_pos _).le)]
  exact mul_le_of_le_one_left (Real.exp_pos _).le h.2.1

private noncomputable def lap (a : ℝ) : ℝ := ∫ t in Ioi (0 : ℝ), q t * Real.exp (-(a * t))

private theorem mul_lap {a : ℝ} (ha : 0 < a) :
    a * lap a = 1 / 2 + ∫ t in Ioi (0 : ℝ), binetDeriv t * Real.exp (-(a * t)) := by
  have he (t : ℝ) :
      HasDerivAt (fun t : ℝ ↦ Real.exp (-(a * t))) (-(a * Real.exp (-(a * t)))) t := by
    refine (((hasDerivAt_id t).const_mul a).neg.exp).congr_deriv ?_
    simp only [id, Pi.neg_apply]
    ring
  have hi := (integrableOn_binetDeriv_exp ha.le).sub ((integrableOn_q ha).const_mul a)
  have h := integral_Ioi_of_hasDerivAt_of_tendsto
    (f := fun t ↦ q t * Real.exp (-(a * t)))
    (f' := fun t ↦ binetDeriv t * Real.exp (-(a * t)) - a * (q t * Real.exp (-(a * t))))
    (a := 0) (m := 0)
    (continuousWithinAt_q.mul (by fun_prop)) (fun t ht ↦ by
      refine ((hasDerivAt_q ht).mul (he t)).congr_deriv ?_
      ring) hi (by
      have h1 : Tendsto (fun t : ℝ ↦ Real.exp (-(a * t))) atTop (𝓝 0) :=
        Real.tendsto_exp_neg_atTop_nhds_zero.comp (tendsto_id.const_mul_atTop ha)
      simpa using tendsto_q_atTop.mul h1)
  rw [integral_sub (integrableOn_binetDeriv_exp ha.le) ((integrableOn_q ha).const_mul a),
    integral_const_mul] at h
  simp only [q_zero, mul_zero, neg_zero, Real.exp_zero, mul_one] at h
  rw [lap]
  linarith

private theorem lap_sub {a : ℝ} (ha : 0 < a) :
    lap a - lap (a + 1) = a⁻¹ - Real.log ((a + 1) / a) := by
  have ha1 : 0 < a + 1 := by linarith
  have e (t : ℝ) (ht : t ∈ Ioi (0 : ℝ)) :
      t⁻¹ • (Real.exp (-(a * t)) - Real.exp (-((a + 1) * t))) = Real.exp (-(a * t)) -
        (q t * Real.exp (-(a * t)) - q t * Real.exp (-((a + 1) * t))) := by
    have ht0 : 0 < t := ht
    have h1 : Real.exp (-((a + 1) * t)) = Real.exp (-(a * t)) * Real.exp (-(t / 2)) ^ 2 := by
      rw [← Real.exp_nat_mul, ← Real.exp_add]
      congr 1
      push_cast
      ring
    have hs := sinh_half_pos ht0
    have h2 : Real.exp (-(t / 2)) = Real.cosh (t / 2) - Real.sinh (t / 2) :=
      (Real.cosh_sub_sinh _).symm
    have hcs := Real.cosh_sq (t / 2)
    rw [h1, h2, q, smul_eq_mul]
    generalize Real.exp (-(a * t)) = E
    generalize Real.sinh (t / 2) = S at hs hcs
    generalize Real.cosh (t / 2) = C at hcs
    field_simp
    have hC : C ^ 3 = C * (S ^ 2 + 1) := by rw [← hcs]; ring
    ring_nf
    rw [hC, hcs]
    ring
  have hi : IntegrableOn (fun t : ℝ ↦ t⁻¹ • (Real.exp (-(a * t)) - Real.exp (-((a + 1) * t))))
      (Ioi 0) :=
    ((integrableOn_exp ha).sub ((integrableOn_q ha).sub (integrableOn_q ha1))).congr_fun
      (fun t ht ↦ (e t ht).symm) measurableSet_Ioi
  have h := Frullani.integral_Ioi_eq (f := fun x : ℝ ↦ Real.exp (-x)) (L := 1) (R := 0)
    ((Continuous.locallyIntegrable (by fun_prop :
      Continuous fun x : ℝ ↦ Real.exp (-x))).locallyIntegrableOn _) ha ha1
    (by
      have : Continuous fun x : ℝ ↦ Real.exp (-x) := by fun_prop
      simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds)
    Real.tendsto_exp_neg_atTop_nhds_zero hi
  rw [setIntegral_congr_fun measurableSet_Ioi e,
    integral_sub (g := fun t ↦ q t * Real.exp (-(a * t)) - q t * Real.exp (-((a + 1) * t)))
      (integrableOn_exp ha) ((integrableOn_q ha).sub (integrableOn_q ha1)),
    integral_sub (integrableOn_q ha) (integrableOn_q ha1), integral_exp ha] at h
  rw [lap, lap]
  simp only [sub_zero, smul_eq_mul, mul_one] at h
  linarith

private theorem scoreGap_eq_lap {a : ℝ} (ha : 0 < a) : scoreGap a = lap a := by
  have hstep (x : ℝ) (hx : 0 < x) : scoreGap x - lap x = scoreGap (x + 1) - lap (x + 1) := by
    have h1 := lap_sub hx
    rw [Real.log_div (by linarith) hx.ne'] at h1
    have h2 := digamma_add_one hx
    rw [scoreGap, scoreGap, h2]
    linarith
  have hper (N : ℕ) : scoreGap (a + N) - lap (a + N) = scoreGap a - lap a := by
    induction N with
    | zero => simp
    | succ N ih =>
      rw [← ih, hstep (a + N) (by positivity)]
      push_cast
      ring_nf
  have hN : Tendsto (fun N : ℕ ↦ a + N) atTop atTop :=
    tendsto_atTop_add_const_left _ _ tendsto_natCast_atTop_atTop
  have hl : Tendsto (fun N : ℕ ↦ lap (a + N)) atTop (𝓝 0) := by
    refine squeeze_zero (g := fun N : ℕ ↦ (a + N)⁻¹) (fun N ↦ ?_) (fun N ↦ ?_)
      (tendsto_inv_atTop_zero.comp hN)
    · refine setIntegral_nonneg measurableSet_Ioi fun t ht ↦ ?_
      exact mul_nonneg (by linarith [(q_mem ht).1]) (Real.exp_pos _).le
    · have h0 : 0 < a + N := by positivity
      rw [← integral_exp h0]
      refine setIntegral_mono_on (integrableOn_q h0) (integrableOn_exp h0) measurableSet_Ioi
        fun t ht ↦ ?_
      exact mul_le_of_le_one_left (Real.exp_pos _).le (q_mem ht).2.1
  have h := ((scoreGap_tendsto_atTop.comp hN).sub hl).congr fun N ↦ hper N
  have := tendsto_nhds_unique h tendsto_const_nhds
  linarith

/-- **The digamma gap as a Laplace transform.** -/
theorem mul_scoreGap_eq {a : ℝ} (ha : 0 < a) :
    a * scoreGap a = 1 / 2 + ∫ t in Ioi (0 : ℝ), binetDeriv t * Real.exp (-(a * t)) := by
  rw [scoreGap_eq_lap ha, mul_lap ha]

private theorem mul_exp_le {a t : ℝ} (ha : 0 < a) : t * Real.exp (-(a * t)) ≤ a⁻¹ := by
  have h1 := Real.add_one_le_exp (a * t)
  rw [Real.exp_neg, ← div_eq_mul_inv, div_le_iff₀ (Real.exp_pos _), ← div_eq_inv_mul,
    le_div_iff₀ ha]
  linarith

theorem integrableOn_mul_binetDeriv {a : ℝ} (ha : 0 < a) :
    IntegrableOn (fun t ↦ t * binetDeriv t * Real.exp (-(a * t))) (Ioi 0) := by
  refine (integrableOn_binetDeriv.const_mul a⁻¹).mono' (by
    have := measurable_binetDeriv
    exact (by fun_prop :
      Measurable fun t ↦ t * binetDeriv t * Real.exp (-(a * t))).aestronglyMeasurable) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with t (ht : 0 < t)
  have hg := (binetDeriv_pos ht).le
  rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
  have := mul_le_mul_of_nonneg_right (mul_exp_le (t := t) ha) hg
  linarith

/-- **The curvature as a Laplace transform.** -/
theorem curv_sub_eq {a : ℝ} (ha : 0 < a) : curv a - a * scoreGap a =
    a * ∫ t in Ioi (0 : ℝ), t * binetDeriv t * Real.exp (-(a * t)) := by
  have hm := measurable_binetDeriv
  have h1 := (hasDerivAt_integral_of_dominated_loc_of_deriv_le (μ := volume.restrict (Ioi 0))
    (F := fun a t ↦ binetDeriv t * Real.exp (-(a * t)))
    (F' := fun a t ↦ -(t * binetDeriv t * Real.exp (-(a * t))))
    (bound := fun t ↦ (a / 2)⁻¹ * binetDeriv t) (x₀ := a) (s := Ioi (a / 2))
    (Ioi_mem_nhds (by linarith))
    (Eventually.of_forall fun b ↦
      (by fun_prop : Measurable fun t ↦ binetDeriv t * Real.exp (-(b * t))).aestronglyMeasurable)
    (integrableOn_binetDeriv_exp ha.le)
    (by fun_prop : Measurable fun t ↦
      -(t * binetDeriv t * Real.exp (-(a * t)))).aestronglyMeasurable
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with t (ht : 0 < t) b (hb : a / 2 < b)
      have hg := (binetDeriv_pos ht).le
      have hb0 : 0 < b := by linarith
      rw [norm_neg, Real.norm_eq_abs, abs_of_nonneg (by positivity)]
      have h2 := mul_exp_le (t := t) hb0
      have h3 : b⁻¹ ≤ (a / 2)⁻¹ := inv_anti₀ (by linarith) hb.le
      have := mul_le_mul_of_nonneg_right (h2.trans h3) hg
      linarith)
    (integrableOn_binetDeriv.const_mul _)
    (ae_of_all _ fun t b _ ↦ by
      refine ((((hasDerivAt_id b).mul_const t).neg.exp).const_mul (binetDeriv t)).congr_deriv ?_
      simp only [id, Pi.neg_apply]
      ring)).2
  have h2 := (hasDerivAt_id a).mul (hasDerivAt_scoreGap ha)
  have h3 := h2.unique ((h1.const_add (1 / 2)).congr_of_eventuallyEq (by
    filter_upwards [Ioi_mem_nhds ha] with b hb
    exact mul_scoreGap_eq hb))
  rw [integral_neg] at h3
  simp only [id, one_mul] at h3
  have e : a * (-curv a / a ^ 2) = -curv a / a := by field_simp
  rw [e] at h3
  have h4 : a * (scoreGap a + -curv a / a) = a * scoreGap a - curv a := by
    field_simp
    ring
  rw [h3] at h4
  linarith

/-- **The function `m` is antitone.** -/
theorem antitoneOn_curv : AntitoneOn curv (Ioi 0) := by
  have e (a : ℝ) (ha : 0 < a) : curv a = 1 / 2 + ∫ t in Ioi (0 : ℝ),
      (binetDeriv t * Real.exp (-(a * t)) + a * (t * binetDeriv t * Real.exp (-(a * t)))) := by
    rw [integral_add (integrableOn_binetDeriv_exp ha.le)
      ((integrableOn_mul_binetDeriv ha).const_mul a), integral_const_mul]
    linarith [curv_sub_eq ha, mul_scoreGap_eq ha]
  intro a ha b hb hab
  have ha0 : 0 < a := ha
  have hb0 : 0 < b := hb
  rw [e a ha, e b hb]
  refine add_le_add_right (setIntegral_mono_on
    ((integrableOn_binetDeriv_exp hb0.le).add ((integrableOn_mul_binetDeriv hb).const_mul b))
    ((integrableOn_binetDeriv_exp ha0.le).add ((integrableOn_mul_binetDeriv ha).const_mul a))
    measurableSet_Ioi fun t (ht : 0 < t) ↦ ?_) _
  have hat : 0 < a * t := mul_pos ha0 ht
  have h1 := Real.add_one_le_exp (b * t - a * t)
  have h2 : Real.exp (-(a * t)) = Real.exp (b * t - a * t) * Real.exp (-(b * t)) := by
    rw [← Real.exp_add]
    congr 1
    ring
  have h3 : (1 + b * t) * Real.exp (-(b * t)) ≤ (1 + a * t) * Real.exp (-(a * t)) := by
    rw [h2, ← mul_assoc]
    refine mul_le_mul_of_nonneg_right ?_ (Real.exp_pos _).le
    have h4 : a * t ≤ b * t := by gcongr
    have h5 := mul_le_mul_of_nonneg_left h1 (show 0 ≤ 1 + a * t by linarith)
    nlinarith
  have h4 := mul_le_mul_of_nonneg_left h3 (binetDeriv_pos ht).le
  simp only [Pi.add_apply]
  linarith

end Asymptotics.Uniform.GammaCorner

end
