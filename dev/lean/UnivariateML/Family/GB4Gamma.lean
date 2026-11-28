module

public import UnivariateML.Family.GB4Modal
public import UnivariateML.Generic.GB4PotentialLimit

set_option linter.style.header false

/-! Both log transformed-gamma seams of the all-free GB2 family. -/

@[expose] public section

open Real Filter Set MeasureTheory Topology

namespace UnivariateML.GB4Gamma

open GB4Modal

noncomputable section

/-- The centered potential of a log transformed gamma with power `a`
and gamma shape `p`. -/
def gammaLoss (a p d : ℝ) : ℝ := p * (exp (a * d) - 1 - a * d)

/-- Integral of the mode-centered log transformed-gamma kernel. -/
def gammaIntegral (a p : ℝ) : ℝ :=
  exp (p - p * log p) / a * Real.Gamma p

private theorem gamma_integral_eq {a p : ℝ} (ha : 0 < a) (hp : 0 < p) :
    (∫ d, exp (-gammaLoss a p d)) = gammaIntegral a p := by
  let f (d : ℝ) := p * exp (a * d)
  let k (x : ℝ) := exp (-x) * x ^ (p - 1)
  let z := exp (p - p * log p) / a
  have df (x : ℝ) : HasDerivAt f (a * f x) x := by
    convert ((((hasDerivAt_id x).const_mul a).exp).const_mul p) using 1
    · rfl
    · dsimp [f]
      ring
  have hmono : StrictMono f := by
    intro x y hxy
    exact mul_lt_mul_of_pos_left (exp_lt_exp.mpr (mul_lt_mul_of_pos_left hxy ha)) hp
  have hr : f '' univ = Ioi 0 := by
    ext y
    constructor
    · rintro ⟨x, _, rfl⟩
      exact mul_pos hp (exp_pos _)
    · intro hy
      have hy' : 0 < y := hy
      refine ⟨log (y / p) / a, mem_univ _, ?_⟩
      dsimp [f]
      rw [mul_div_cancel₀ _ ha.ne', exp_log (div_pos hy' hp), mul_div_cancel₀ _ hp.ne']
  have h := integral_image_eq_integral_abs_deriv_smul
    MeasurableSet.univ (fun x _ ↦ (df x).hasDerivWithinAt)
    hmono.injective.injOn (fun x ↦ z * k x)
  rw [hr, Measure.restrict_univ, integral_const_mul, ← Real.Gamma_eq_integral hp] at h
  change (∫ d, exp (-gammaLoss a p d)) = z * Real.Gamma p
  refine Eq.trans ?_ h.symm
  apply integral_congr_ae
  apply ae_of_all
  intro d
  have hf : 0 < f d := mul_pos hp (exp_pos _)
  change exp (-gammaLoss a p d) = |a * f d| • (z * k (f d))
  rw [abs_of_pos (mul_pos ha hf), smul_eq_mul]
  symm
  dsimp only [f, k, z, gammaLoss]
  rw [rpow_def_of_pos hf, log_mul hp.ne' (exp_pos _).ne', log_exp]
  rw [show a * (p * exp (a * d)) * (exp (p - p * log p) / a *
      (exp (-(p * exp (a * d))) * exp ((log p + a * d) * (p - 1)))) =
      p * (exp (a * d) * exp (p - p * log p) *
        exp (-(p * exp (a * d))) * exp ((log p + a * d) * (p - 1))) by
        field_simp [ha.ne']]
  conv_lhs => arg 1; rw [← exp_log hp]
  repeat rw [← exp_add]
  congr 1
  ring

private theorem gamma_loss_pos {a p d : ℝ} (ha : 0 < a) (hp : 0 < p) (hd : d ≠ 0) :
    0 < gammaLoss a p d := by
  have h := Real.add_one_lt_exp (mul_ne_zero ha.ne' hd)
  exact mul_pos hp (by linarith only [h])

private theorem gamma_loss_limit {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {a₀ p₀ t : ℝ}
    (ha : Tendsto a l (𝓝 a₀)) (hp : Tendsto p l (𝓝 p₀)) (hq : Tendsto q l atTop)
    (hd : Tendsto d l (𝓝 t))
    (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j) :
    Tendsto (fun j ↦ modalLoss (v j) (a j) (p j) (q j) (d j)) l
      (𝓝 (gammaLoss a₀ p₀ t)) := by
  let U (j : ι) := modalLoss (v j) (a j) (p j) (q j)
  let S (j : ι) (x : ℝ) :=
    a j * p j * (exp (a j * x) - 1) / (1 + p j * (q j)⁻¹ * exp (a j * x))
  let T (x : ℝ) := a₀ * p₀ * (exp (a₀ * x) - 1)
  have hh : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ Continuous (S j) ∧
      ∀ x, HasDerivAt (U j) (S j x) x := by
    filter_upwards [hpos] with j hj
    have hden (x : ℝ) : 0 < 1 + p j * (q j)⁻¹ * exp (a j * x) := by
      have := hj.2.1
      have := hj.2.2
      positivity
    obtain ⟨hc, hz, _⟩ := modal_loss_convex (v j) hj.1 hj.2.1 hj.2.2
    refine ⟨hc, hz, ?_, fun x ↦ ?_⟩
    · unfold S
      exact (by fun_prop : Continuous (fun x : ℝ ↦ a j * p j * (exp (a j * x) - 1))).div
        (by fun_prop) (fun x ↦ (hden x).ne')
    · apply (GB2CModal.modal_potential_deriv (v j) hj.1 hj.2.1 hj.2.2 x).congr_deriv
      dsimp [S]
      field_simp [hj.1.ne', hj.2.2.ne', (hden x).ne',
        (add_pos (mul_pos hj.1 hj.2.2) (mul_pos (mul_pos hj.1 hj.2.1) (exp_pos _))).ne']
  have hT : Continuous T := by unfold T; fun_prop
  have hder (x : ℝ) : HasDerivAt (gammaLoss a₀ p₀) (T x) x := by
    have h := (hasDerivAt_id x).const_mul a₀
    convert ((h.exp.sub_const 1).sub h).const_mul p₀ using 1
    · rfl
    · dsimp [T]
      ring
  apply GB4PotentialLimit.tendsto_of_slope hd hh (by simp [gammaLoss]) hT hder
  intro x
  have he := (ha.mul_const x).rexp
  have hi := tendsto_inv_atTop_zero.comp hq
  have h := ((ha.mul hp).mul (he.sub_const 1)).div
    (((hp.mul hi).mul he).const_add 1) (by simp)
  simp only [mul_zero, zero_mul, add_zero, div_one] at h
  exact h

/-- At positive limiting power and one finite positive shape, divergence of
the opposite shape yields the normalized log transformed-gamma density at
all moving offsets. -/
theorem gamma_trace {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {a₀ p₀ t : ℝ} (ha₀ : 0 < a₀) (hp₀ : 0 < p₀)
    (ha : Tendsto a l (𝓝 a₀)) (hp : Tendsto p l (𝓝 p₀)) (hq : Tendsto q l atTop)
    (hd : Tendsto d l (𝓝 t)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l
      (𝓝 (exp (-gammaLoss a₀ p₀ t) / gammaIntegral a₀ p₀)) := by
  have hpos := (ha.eventually (Ioi_mem_nhds ha₀)).and
    ((hp.eventually (Ioi_mem_nhds hp₀)).and (hq.eventually (eventually_gt_atTop 0)))
  let U (j : ι) := modalLoss (v j) (a j) (p j) (q j)
  have hfixed (x : ℝ) : Tendsto (fun j ↦ U j x) l (𝓝 (gammaLoss a₀ p₀ x)) :=
    gamma_loss_limit ha hp hq tendsto_const_nhds hpos
  let δ := min (gammaLoss a₀ p₀ (-1) / 2) (gammaLoss a₀ p₀ 1 / 2)
  have hL := gamma_loss_pos ha₀ hp₀ (show (-1 : ℝ) ≠ 0 by norm_num)
  have hR := gamma_loss_pos ha₀ hp₀ one_ne_zero
  have hδ : 0 < δ := lt_min (half_pos hL) (half_pos hR)
  have hl := (hfixed (-1)).eventually
    (Ioi_mem_nhds ((min_le_left _ _).trans_lt (half_lt_self hL) :
      δ < gammaLoss a₀ p₀ (-1)))
  have hr := (hfixed 1).eventually
    (Ioi_mem_nhds ((min_le_right _ _).trans_lt (half_lt_self hR) :
      δ < gammaLoss a₀ p₀ 1))
  have ht : ∀ᵐ x ∂volume,
      Tendsto (fun j ↦ exp (-U j x)) l (𝓝 (exp (-gammaLoss a₀ p₀ x))) :=
    ae_of_all _ fun x ↦ (hfixed x).neg.rexp
  have hI := reciprocal_peak_limit hδ hpos (hl.mono fun _ h ↦ h.le)
    (hr.mono fun _ h ↦ h.le) ht
  rw [gamma_integral_eq ha₀ hp₀] at hI
  have hI₀ : 0 < gammaIntegral a₀ p₀ :=
    mul_pos (div_pos (exp_pos _) ha₀) (Gamma_pos_of_pos hp₀)
  have hm := (gamma_loss_limit (v := v) ha hp hq hd hpos).neg.rexp
  exact (hm.div hI hI₀.ne').congr (fun j ↦ density_eq_kernel (v j) (a j) (p j) (q j) (d j))

/-- Reflection gives the inverse transformed-gamma seam when the lower
beta shape diverges and the upper shape converges to a positive value. -/
theorem inverse_gamma_trace {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {a₀ q₀ t : ℝ} (ha₀ : 0 < a₀) (hq₀ : 0 < q₀)
    (ha : Tendsto a l (𝓝 a₀)) (hp : Tendsto p l atTop) (hq : Tendsto q l (𝓝 q₀))
    (hd : Tendsto d l (𝓝 t)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l
      (𝓝 (exp (-gammaLoss a₀ q₀ (-t)) / gammaIntegral a₀ q₀)) := by
  apply (gamma_trace (v := fun j ↦ -v j) ha₀ hq₀ ha hq hp hd.neg).congr'
  filter_upwards [hp.eventually (eventually_gt_atTop 0), hq.eventually (Ioi_mem_nhds hq₀)]
    with j hpj hqj
  rw [mode_reflect _ _ hpj hqj, ← neg_add, density_reflect]

end
end UnivariateML.GB4Gamma
end
