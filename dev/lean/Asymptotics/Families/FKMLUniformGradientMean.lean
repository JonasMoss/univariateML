module

public import Asymptotics.Families.FKMLUniformGradient
import all Asymptotics.Families.FKMLUniformScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mean of the FKML secant coefficient

The derivative of (2u−1) log(u) log(1−u) gives the information identity.

## Deviations
The empirical estimate is pathwise on compact subsets of the open interval.
A constant envelope controls observations in both tails.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Secant

local notation "U₀" => (uniformLaw 0 1)
local instance : IsProbabilityMeasure U₀ := uniformLaw_probability zero_lt_one

private def F (x : ℝ) := (2 * x - 1) * (log x * log (1 - x))

private theorem at_zero : Tendsto (fun x ↦ log x * log (1 - x)) (𝓝[>] 0) (𝓝 0) := by
  have he : Tendsto (fun x ↦ -(x * log x) / (1 - x)) (𝓝[>] (0 : ℝ)) (𝓝 0) := by
    have h := (continuous_mul_log.continuousAt (x := 0)).neg.div
      (continuousAt_const.sub continuousAt_id) (by norm_num : (1 : ℝ) - id 0 ≠ 0)
    simpa using! h.tendsto.mono_left nhdsWithin_le_nhds
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he ?_ ?_
  · filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (gt_mem_nhds zero_lt_one)] with x hx hx1
    exact mul_nonneg_of_nonpos_of_nonpos (log_nonpos (le_of_lt hx) (le_of_lt hx1))
      (log_nonpos (sub_nonneg.mpr (le_of_lt hx1)) (sub_le_self _ (le_of_lt hx)))
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
    (gt_mem_nhds zero_lt_one)] with x hx hx1
  have hp : 0 < x := hx
  have hq : 0 < 1 - x := sub_pos.mpr hx1
  have h := log_le_sub_one_of_pos (inv_pos.mpr hq)
  rw [log_inv, ← one_div, div_sub_one hq.ne', sub_sub_cancel] at h
  have hh := mul_le_mul_of_nonpos_left h (log_nonpos hp.le (le_of_lt hx1))
  rw [← mul_div_assoc, mul_comm (log x) x] at hh
  rw [neg_div]
  linarith

private theorem deriv_F {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt F (4 * limit x + 4 * (left x * right x)) x := by
  have hx0 := hx.1
  have hx1 := sub_pos.mpr hx.2
  have h := (((hasDerivAt_id' x).const_mul 2).sub_const 1).mul
    (((hasDerivAt_id' x).log hx0.ne').mul (((hasDerivAt_id' x).const_sub 1).log hx1.ne'))
  convert h using 1
  · rfl
  simp only [Pi.mul_apply, limit, kernel, rpow_zero, left, right]
  field_simp
  ring

private theorem cont_F : ContinuousOn F (Icc 0 1) := by
  intro x hx
  rcases hx.1.eq_or_lt with rfl|hl
  · rw [continuousWithinAt_Icc_iff_Ici zero_lt_one, ← continuousWithinAt_Ioi_iff_Ici]
    have h : ContinuousAt (fun x : ℝ ↦ 2 * x - 1) 0 := by fun_prop
    simpa [F, ContinuousWithinAt] using! (h.tendsto.mono_left nhdsWithin_le_nhds).mul at_zero
  rcases hx.2.eq_or_lt with rfl|hr
  · rw [continuousWithinAt_Icc_iff_Iic zero_lt_one, ← continuousWithinAt_Iio_iff_Iic]
    have h : ContinuousAt (fun x : ℝ ↦ 2 * x - 1) 1 := by fun_prop
    have ht : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
      rw [tendsto_nhdsWithin_iff]
      have hc : ContinuousAt (fun x : ℝ ↦ 1 - x) 1 := by fun_prop
      exact ⟨by simpa using! hc.tendsto.mono_left nhdsWithin_le_nhds,
        by filter_upwards [self_mem_nhdsWithin] with x hx; exact sub_pos.mpr hx⟩
    simpa [F, ContinuousWithinAt, mul_comm (log (1-_)) (log _)] using!
      (h.tendsto.mono_left nhdsWithin_le_nhds).mul (at_zero.comp ht)
  exact (deriv_F ⟨hl, hr⟩).continuousAt.continuousWithinAt

theorem measurable_limit : Measurable limit := by
  unfold limit kernel
  simp only [rpow_zero]
  fun_prop

private theorem unit_ae : ∀ᵐ x ∂U₀, x ∈ Ioo (0 : ℝ) 1 := by
  simpa [uniformLaw] using ae_restrict_mem (μ := volume) (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))

theorem integrable_limit : Integrable limit U₀ := by
  refine (integrable_const (6 : ℝ)).mono' measurable_limit.aestronglyMeasurable ?_
  filter_upwards [unit_ae] with x hx
  exact limit_bound hx

theorem mean : (∫ x, limit x ∂U₀) = r / 4 := by
  have hl := left_moments.1
  have hr := right_moments.1
  have hi : Integrable (fun x ↦ left x * right x) U₀ := hl.integrable_mul hr
  have hu : U₀ = volume.restrict (Ioc (0 : ℝ) 1) := by
    simp [uniformLaw, restrict_Ioo_eq_restrict_Ioc]
  let D := fun x ↦ 4 * limit x + 4 * (left x * right x)
  have hd : IntervalIntegrable D volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioc_of_le zero_le_one, IntegrableOn, ← hu]
    exact (integrable_limit.const_mul 4).add (hi.const_mul 4)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le zero_le_one cont_F
    (fun x hx ↦ deriv_F hx) hd
  rw [intervalIntegral.integral_of_le zero_le_one, ← hu, integral_add
    (integrable_limit.const_mul 4) (hi.const_mul 4), integral_const_mul, integral_const_mul] at h
  have hc := cross
  rw [covariance_eq_sub hl hr, left_moments.2.1, right_moments.2.1] at hc
  simp [F] at h
  simp only [Pi.mul_apply] at hc
  linarith

theorem continuous_limit {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 1) : ContinuousAt limit x := by
  have hh := hx.1
  have hg := sub_pos.mpr hx.2
  unfold limit kernel
  simp only [rpow_zero]
  fun_prop (disch := positivity)

theorem continuous_kernel {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 1)
    {C D U V R Q X : ℕ → ℝ}
    (hc : Tendsto C atTop (𝓝 0)) (hd : Tendsto D atTop (𝓝 0))
    (hu : Tendsto U atTop (𝓝 x)) (hv : Tendsto V atTop (𝓝 (1 - x)))
    (hr : Tendsto R atTop (𝓝 (1 - x))) (hq : Tendsto Q atTop (𝓝 x))
    (ht : Tendsto X atTop (𝓝 x)) :
    Tendsto (fun j ↦ kernel (C j) (D j) (U j) (V j) (R j) (Q j) (X j))
      atTop (𝓝 (limit x)) := by
  have hh := hx.1
  have hg := sub_pos.mpr hx.2
  unfold limit kernel
  have hp := hr.rpow hd (.inl hg.ne')
  have hm := hr.log hg.ne'
  have hn := hq.log hh.ne'
  have hl := hu.log hh.ne'
  have hk (a : ℝ) := tendsto_const_nhds (x := a) (f := (atTop : Filter ℕ))
  exact ((((hk 1).div ((hk 2).mul ((hk 2).add hd)) (by norm_num)).neg.add
    ((((hk 1).add hd).mul ((hr.neg.mul hm).div ht hh.ne')).div_const 4)).add
      ((hm.mul hn).div ((hk 2).mul ((hk 1).add hp)) (by norm_num))).add
    ((((hu.neg.mul hl).add (hu.sub ht)).div hv hg.ne').div
      (((hk 1).sub (hc.const_mul 2)).mul (((hk 1).add hp).pow 2)) (by norm_num))

theorem uniform {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, ∀ {c d U V R q x u : ℝ}, Eqns c d U V R q x → u ∈ Ioo 0 1 →
    c ≤ δ → d ≤ δ → |x - u| ≤ δ →
    kernel c d U V R q x ≤ limit u + ε * (1 - log u - log (1 - u)) := by
  by_contra! hh
  let a := fun n : ℕ ↦ 1 / ((n : ℝ) + 1)
  have ha : Tendsto a atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  choose c d U V R q x u h hu hc hd hx hb using
    fun n : ℕ ↦ hh (a n) (by unfold a; positivity)
  have ht (n : ℕ) : u n ∈ Icc (exp (-12/ε)) (1 - exp (-12/ε)) := by
    have h1 := (hu n).1
    have h2 := sub_pos.mpr (hu n).2
    have h3 := (abs_le.mp (limit_bound (hu n))).1
    have h4 := (abs_le.mp (kernel_bound (h n)
      ((hd n).trans ((div_le_one (by positivity : 0 < (n : ℝ) + 1)).mpr (by simp))))).2
    have h5 := log_nonpos h1.le (hu n).2.le
    have h6 := log_nonpos h2.le (sub_le_self 1 h1.le)
    constructor
    · rw [← le_log_iff_exp_le h1, div_le_iff₀ he]
      nlinarith [hb n]
    rw [le_sub_comm, ← le_log_iff_exp_le h2, div_le_iff₀ he]
    nlinarith [hb n]
  obtain ⟨w, hw, N, hn, hl⟩ := isCompact_Icc.tendsto_subseq ht
  have hw' : w ∈ Ioo (0 : ℝ) 1 := ⟨lt_of_lt_of_le (exp_pos _) hw.1,
    lt_of_le_of_lt hw.2 (sub_lt_self _ (exp_pos _))⟩
  have hc' := (tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ha
    (fun i ↦ (h i).hc) hc).comp hn.tendsto_atTop
  have hd' := (tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ha
    (fun i ↦ (h i).hd) hd).comp hn.tendsto_atTop
  have close {X Y : ℕ → ℝ} {v : ℝ} (hy : Tendsto Y atTop (𝓝 v))
      (hxy : ∀ i, |X i - Y i| ≤ a (N i) + a (N i)) : Tendsto X atTop (𝓝 v) := by
    have h0 := ha.comp hn.tendsto_atTop
    have hh := h0.add h0
    rw [zero_add] at hh
    have hh' := tendsto_of_tendsto_of_tendsto_of_le_of_le
      tendsto_const_nhds hh (fun i ↦ abs_nonneg _) hxy
    have h1 := tendsto_zero_iff_norm_tendsto_zero.mpr
      (show Tendsto (fun i ↦ ‖X i - Y i‖) atTop (𝓝 0) by simpa using hh')
    simpa using h1.add hy
  have ann (i : ℕ) : 0 ≤ a i := by unfold a; positivity
  have hxt : Tendsto (x ∘ N) atTop (𝓝 w) := close hl
    (fun i ↦ (hx _).trans (le_add_of_nonneg_right (ann _)))
  have hxt' := hxt.const_sub 1
  have hm := continuous_kernel (C := c ∘ N) (D := d ∘ N) (U := U ∘ N) (V := V ∘ N)
    (R := R ∘ N) (Q := q ∘ N) hw' hc' hd'
    (close hxt (fun i ↦ (h _).close.1.trans (add_le_add (hc _) (hd _))))
    (close hxt' (fun i ↦ (h _).close.2.1.trans (add_le_add (hc _) (hd _))))
    (close hxt' (fun i ↦ (h _).close.2.2.1.trans
      ((hd _).trans (le_add_of_nonneg_right (ann _)))))
    (close hxt (fun i ↦ (h _).close.2.2.2.trans
      ((hd _).trans (le_add_of_nonneg_right (ann _))))) hxt
  have hlim := (continuous_limit hw').tendsto.comp hl
  have hz := le_of_tendsto_of_tendsto (hlim.add_const ε) hm
    (Eventually.of_forall fun i ↦ (le_trans ?_ (hb (N i)).le))
  · linarith
  have h1 := hu (N i)
  simp only [Function.comp_apply]
  nlinarith [log_nonpos h1.1.le h1.2.le,
    log_nonpos (sub_nonneg.mpr h1.2.le) (sub_le_self 1 h1.1.le)]

end Asymptotics.FKMLGlobal.Uniform.Cone.Secant
