module

public import Asymptotics.Families.GB2CubicShift
public import Asymptotics.Families.GB2CubicWindow
public import Asymptotics.Chaining.SumModulus
public import Asymptotics.Chaining.EnergyPeeling

set_option linter.style.header false

/-! # Moving smoothing kernels on the cube-root scale

Translate and dilate a width kernel over the unit rectangle. Second and
fourth increment moments of orders r³ and r⁵ give a fourth moment
modulus on rectangles of any size. On the cube-root width scale, a shift
that is little-oh of that scale has a negligible effect on the centered
sum, uniformly in the width. On the ball m² + t³ ≤ U/n the moment
coefficient is of order U², which gives a summable bound over dyadic U.

## Deviations

Only the centered sums are controlled. The kernel enters through its
moment bounds, its vanishing at width zero and continuity of the sums.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped NNReal ENNReal
namespace Asymptotics.GB2Cubic
open Chaining
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {K : ℝ → ℝ → ℝ} {a b T : ℝ}

/-- The width kernel at width `r * wid p`, translated by `r * loc p`. -/
def shifted (K : ℝ → ℝ → ℝ) (r : ℝ) (p : Box) (x : ℝ) := K (r * wid p) (x - r * loc p)

/-- The centered sum of the kernel at width `u`, translated by `m`. -/
def kernelSum (K : ℝ → ℝ → ℝ) (ν : Measure ℝ) (sample : IIDSample P ν) (n : ℕ) (ω : Ω)
    (m u : ℝ) :=
  ∑ i ∈ Finset.range n, (K u (sample.obs i ω - m) - ∫ x, K u (x-m) ∂ν)

def kernelMoment (a b r : ℝ) (n : ℕ) : ℝ :=
  16 * n * (r^5 * b) + 3 * (n : ℝ)^2 * (r^3 * a)^2

structure MovingKernel (sample : IIDSample P ν) (K : ℝ → ℝ → ℝ) (a b : ℝ) : Prop where
  nonneg : 0 ≤ b
  zero : ∀ x, K 0 x = 0
  meas : ∀ r, 0 < r → ∀ p, Measurable (shifted K r p)
  four : ∀ r, 0 < r → ∀ p, MemLp (shifted K r p) 4 ν
  second : ∀ r, 0 < r → ∀ p q,
    (∫ x, (shifted K r p x - shifted K r q x)^2 ∂ν) ≤ r^3 * a * dist p q ^ 2
  fourth : ∀ r, 0 < r → ∀ p q,
    (∫ x, (shifted K r p x - shifted K r q x)^4 ∂ν) ≤ r^5 * b * dist p q ^ 4
  cont : ∀ r, 0 < r → ∀ n ω, Continuous (fun p ↦ localEmpiricalSum sample (shifted K r) n p ω)

variable {sample : IIDSample P ν}

private theorem MovingKernel.tail [IsProbabilityMeasure ν] (h : MovingKernel sample K a b) :
    ∃ C : ℝ≥0∞, C ≠ ∞ ∧ ∀ (n : ℕ) (r : ℝ), 0 < r → ∀ δ : ℝ, 0 ≤ δ → ∀ c : ℝ, 0 < c →
      P {ω | ∃ p q : Box, dist p q ≤ δ ∧ c ≤ |localEmpiricalSum sample (shifted K r) n p ω -
        localEmpiricalSum sample (shifted K r) n q ω|} ≤
          ENNReal.ofReal δ * (ENNReal.ofReal (kernelMoment a b r n) * C) /
            ENNReal.ofReal (c^4) := by
  obtain ⟨C, hC, hm⟩ := planar_modulus compact_rectangle P
  refine ⟨C, hC, fun n r hr ↦ ?_⟩
  exact hm _ _ (sum_kolmogorov sample (shifted K r) (h.meas r hr) (h.four r hr)
    (mul_nonneg (pow_pos hr 5).le h.nonneg) (h.second r hr) (h.fourth r hr) n) (h.cont r hr n)

private theorem moment_limit (a b T : ℝ) :
    Tendsto (fun n ↦ kernelMoment a b (step n * T) n) atTop (𝓝 (3 * (T^3 * a)^2)) := by
  have hs := (tendsto_nhdsWithin_iff.mp step_limit).1
  have h := ((hs.pow 2).mul_const (16 * T^5 * b)).add_const (3 * (T^3 * a)^2)
  simp only [zero_pow (by decide : 2 ≠ 0), zero_mul, zero_add] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  unfold kernelMoment
  calc
    _ = step n ^ 2 * (16 * T^5 * b) * ((n:ℝ)*step n^3) +
        3 * (T^3 * a)^2 * ((n:ℝ)*step n^3)^2 := by rw [step_cube hn]; ring
    _ = _ := by ring

omit [IsProbabilityMeasure P] in
private theorem represent {r m u : ℝ} (sample : IIDSample P ν) (n : ℕ) (ω : Ω)
    (hr : 0 < r) (hm : |m| / r ≤ 1) (hu : u ∈ Icc 0 r) :
    ∃ p q : Box, dist p q = |m|/r ∧
      localEmpiricalSum sample (shifted K r) n p ω = kernelSum K ν sample n ω m u ∧
      localEmpiricalSum sample (shifted K r) n q ω = kernelSum K ν sample n ω 0 u := by
  have hw : u/r ∈ Icc 0 1 := ⟨div_nonneg hu.1 hr.le, (div_le_one hr).mpr hu.2⟩
  have hx : |m/r| ≤ 1 := by rwa [abs_div, abs_of_pos hr]
  refine ⟨point (m/r) (u/r) hx hw, point 0 (u/r) (by norm_num) hw, ?_, ?_, ?_⟩
  · rw [point_dist, sub_zero, abs_div, abs_of_pos hr]
  · simp [localEmpiricalSum, shifted, point, wid, loc, pair, kernelSum, mul_div_cancel₀ _ hr.ne']
  · simp [localEmpiricalSum, shifted, point, wid, loc, pair, kernelSum, mul_div_cancel₀ _ hr.ne']

theorem MovingKernel.negligible [IsProbabilityMeasure ν] (h : MovingKernel sample K a b)
    (hT : 0 < T) {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0)) (hd0 : ∀ n, 0 ≤ d n)
    {c : ℝ} (hc : 0 < c) :
    Tendsto (fun n ↦ P {ω | ∃ m u, |m| ≤ step n * T * d n ∧ u ∈ Icc 0 (step n * T) ∧
      c ≤ |kernelSum K ν sample n ω m u - kernelSum K ν sample n ω 0 u|}) atTop (𝓝 0) := by
  obtain ⟨C, hC, ht⟩ := h.tail
  have hf := (moment_limit a b T).eventually (gt_mem_nhds (lt_add_one (3 * (T^3 * a)^2)))
  let U := 3 * (T^3 * a)^2 + 1
  have hu : Continuous (fun x ↦ ENNReal.ofReal x * (ENNReal.ofReal U * C) /
      ENNReal.ofReal (c^4)) :=
    (ENNReal.continuous_div_const _ (by positivity)).comp
      ((ENNReal.continuous_mul_const (by finiteness)).comp ENNReal.continuous_ofReal)
  have hl := (hu.tendsto 0).comp hd
  simp only [ENNReal.ofReal_zero, zero_mul, ENNReal.zero_div, Function.comp_def] at hl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0, hd.eventually (gt_mem_nhds one_pos), hf]
    with n hn hdn hfn
  have hr := mul_pos (step_pos hn) hT
  refine (measure_mono ?_).trans ((ht n _ hr _ (hd0 n) _ hc).trans ?_)
  · rintro ω ⟨m, u, hm, hu, he⟩
    have hmr := (div_le_iff₀ hr).mpr (hm.trans_eq (mul_comm _ _))
    obtain ⟨p, q, hp, h₁, h₂⟩ := represent sample n ω hr (hmr.trans hdn.le) hu
    exact ⟨p, q, hp.le.trans hmr, by rwa [h₁, h₂]⟩
  · exact ENNReal.div_le_div (mul_le_mul' le_rfl
      (mul_le_mul' (ENNReal.ofReal_le_ofReal hfn.le) le_rfl)) le_rfl

private theorem moment_bound (hb : 0 ≤ b) {n : ℕ} {r U : ℝ} (hr : 0 < r) (hr' : r ≤ 1)
    (hu : 1 ≤ U) (he : n * r ^ 3 = U) : kernelMoment a b r n ≤ (16 * b + 3 * a ^ 2)*U^2 := by
  have hh : n * r^5 ≤ U^2 := calc
    _ = n * r^3 * r^2 := by ring
    _ ≤ U * 1 := by rw [he]; gcongr; nlinarith
    _ ≤ U^2 := by nlinarith
  unfold kernelMoment
  rw [show 3*(n:ℝ)^2*(r^3*a)^2 = 3*U^2*a^2 by rw [← he]; ring]
  linarith only [mul_le_mul_of_nonneg_right hh hb]

private theorem MovingKernel.layer_tail [IsProbabilityMeasure ν] (h : MovingKernel sample K a b)
    {c : ℝ} (hc : 0 < c) :
    ∃ L : ℝ, 0 ≤ L ∧ ∀ n : ℕ, 0 < n → ∀ U : ℝ, 1 ≤ U → U/n ≤ 1 →
      P {ω | ∃ z : ℝ × Ici (0:ℝ), z.1^2 + (z.2:ℝ)^3 ≤ U/n ∧
        c*U ≤ |kernelSum K ν sample n ω z.1 z.2|} ≤ ENNReal.ofReal (L/U) := by
  obtain ⟨C,hC,ht⟩ := h.tail
  let D := Metric.diam rectangle
  have hd : 0 ≤ D := Metric.diam_nonneg
  let V := 16 * b + 3 * a ^ 2
  have hV : 0 ≤ V := add_nonneg (mul_nonneg (by norm_num) h.nonneg) (by positivity)
  refine ⟨D * (V * C.toReal) / c^4,by positivity,?_⟩
  intro n hn U hu hb
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hu' := one_pos.trans_le hu
  let r := (U/n)^((3:ℝ)⁻¹)
  have hr : 0 < r := by unfold r; positivity
  have he : r^3 = U/n := by
    unfold r
    rw [← rpow_mul_natCast (by positivity)]
    norm_num
  have hr' : r ≤ 1 := le_of_not_gt fun h' ↦ (not_lt_of_ge (he.le.trans hb))
    (one_lt_pow₀ h' (by decide))
  have hnr : n * r^3 = U := by rw [he,mul_div_cancel₀ _ hn'.ne']
  refine (measure_mono ?_).trans ((ht n r hr D hd _ (mul_pos hc hu')).trans ?_)
  · rintro ω ⟨⟨m,t⟩,hz,he'⟩
    change m^2 + (t:ℝ)^3 ≤ U/n at hz
    have ht : 0 ≤ (t:ℝ) := t.property
    have hm : |m| ≤ r := by
      apply le_of_sq_le_sq _ hr.le
      rw [sq_abs]
      nlinarith only [hz,he,pow_nonneg ht 3,mul_le_mul_of_nonneg_left hr' (sq_nonneg r)]
    have ht' : (t:ℝ) ≤ r := le_of_not_gt fun htt ↦
      (not_lt_of_ge (show (t:ℝ)^3 ≤ r^3 by linarith [sq_nonneg m]))
        (pow_lt_pow_left₀ htt hr.le (by decide))
    obtain ⟨p,_,_,hp,_⟩ := represent sample n ω hr ((div_le_one hr).mpr hm) ⟨ht,ht'⟩
    obtain ⟨_,q,_,_,hq⟩ := represent (m := 0) sample n ω hr (by simp) ⟨le_rfl,hr.le⟩
    refine ⟨p,q,Metric.dist_le_diam_of_mem compact_rectangle.isBounded p.property q.property,?_⟩
    rw [hp,hq]
    simpa [kernelSum,h.zero] using he'
  · have hm : kernelMoment a b r n ≤ V*U^2 := moment_bound h.nonneg hr hr' hu hnr
    refine (ENNReal.div_le_div (mul_le_mul' le_rfl (mul_le_mul'
      (ENNReal.ofReal_le_ofReal hm) le_rfl)) le_rfl).trans ?_
    calc
      _ = ENNReal.ofReal (D * (V*U^2 * C.toReal) / (c*U)^4) := by
        rw [ENNReal.ofReal_div_of_pos (by positivity), ENNReal.ofReal_mul hd,
          ENNReal.ofReal_mul (by positivity : 0 ≤ V*U^2), ENNReal.ofReal_toReal hC]
      _ ≤ _ := by
        apply ENNReal.ofReal_le_ofReal
        rw [show D * (V*U^2 * C.toReal) / (c*U)^4 = D * (V*C.toReal) / c^4 / U^2 by field_simp]
        gcongr
        nlinarith

theorem MovingKernel.layer_bound [IsProbabilityMeasure ν] (h : MovingKernel sample K a b)
    {c : ℝ} (hc : 0 < c) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ z : ℝ × Ici (0:ℝ), z.1^2 + (z.2:ℝ)^3 ≤ 1/2 ∧
        2*c * max M (n*(z.1^2 + (z.2:ℝ)^3)) ≤ |kernelSum K ν sample n ω z.1 z.2|} < η := by
  obtain ⟨L,hL,ht⟩ := h.layer_tail hc
  exact energy_peeling (D := fun z : ℝ × Ici (0:ℝ) ↦ z.1^2 + (z.2:ℝ)^3)
    (E := fun n ω z ↦ |kernelSum K ν sample n ω z.1 z.2|) one_pos hc hL ht hη

end
end Asymptotics.GB2Cubic
end
