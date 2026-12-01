module

public import Asymptotics.ExpFamily.Coordinates
public import Mathlib.Probability.Distributions.Gaussian.Real
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Normal maximum likelihood in mean–variance coordinates -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Normal

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def statistic (c x : ℝ) : V := !₂[x - c, -(x - c)^2]

private theorem statistic_inner (c x : ℝ) (p : V) :
    ⟪statistic c x, p⟫ = p 0 * (x - c) - p 1 * (x - c)^2 := by
  simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, conj_trivial]
  change p 0 * (x - c) + p 1 * (-(x - c)^2) = _
  ring

private def naturalDomain : Set V := {p | 0 < p 1}

@[expose] def domain : Set V := {p | 0 < p 1}

private noncomputable def partition (p : V) : ℝ :=
  (p 0)^2 / (4 * p 1) + (Real.log Real.pi - Real.log (p 1)) / 2

noncomputable def toReported (c : ℝ) (p : V) : V :=
  !₂[c + p 0 / (2 * p 1), 1 / (2 * p 1)]

noncomputable def toNatural (c : ℝ) (r : V) : V :=
  !₂[(r 0 - c) / r 1, 1 / (2 * r 1)]

private theorem reported_inverse (c : ℝ) {r : V} (hr : r ∈ domain) :
    toReported c (toNatural c r) = r := by
  have hr' : 0 < r 1 := hr
  ext i
  fin_cases i
  · change c + ((r 0 - c) / r 1) / (2 * (1 / (2 * r 1))) = r 0
    field_simp
    ring
  · change 1 / (2 * (1 / (2 * r 1))) = r 1
    field_simp

@[expose] noncomputable def logDensity (x : ℝ) (r : V) : ℝ :=
  -(x - r 0)^2 / (2 * r 1) - Real.log (2 * Real.pi * r 1) / 2

private theorem density_eq (c x : ℝ) {p : V} (hp : p ∈ naturalDomain) :
    ⟪statistic c x, p⟫ - partition p = logDensity x (toReported c p) := by
  have hb : 0 < p 1 := hp
  rw [statistic_inner, partition, logDensity]
  change p 0 * (x - c) - p 1 * (x - c)^2 -
    ((p 0)^2 / (4 * p 1) + (Real.log Real.pi - Real.log (p 1)) / 2) =
      -(x - (c + p 0 / (2 * p 1)))^2 / (2 * (1 / (2 * p 1))) -
        Real.log (2 * Real.pi * (1 / (2 * p 1))) / 2
  rw [show 2 * Real.pi * (1 / (2 * p 1)) = Real.pi / p 1 by field_simp,
    Real.log_div Real.pi_pos.ne' hb.ne']
  field_simp
  ring

theorem exp_logDensity (x : ℝ) {r : V} (hr : 0 < r 1) :
    Real.exp (logDensity x r) =
      gaussianPDFReal (r 0) (Real.toNNReal (r 1)) x := by
  have h : 0 < 2 * Real.pi * r 1 := by
    have : 0 < r 1 := hr
    positivity
  rw [logDensity, Real.exp_sub, gaussianPDFReal_def]
  simp only [Real.coe_toNNReal _ hr.le]
  rw [← Real.log_sqrt h.le, Real.exp_log (Real.sqrt_pos.mpr h), div_eq_mul_inv, mul_comm]

/-- The origin can be chosen at the true mean when computing information.
The observation law still ranges over all means and positive variances. -/
noncomputable def model (c : ℝ) : Model ℝ 2 where
  base := volume
  statistic := statistic c
  measurable_statistic := by
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · change Measurable (fun x : ℝ ↦ x - c)
      fun_prop
    · change Measurable (fun x : ℝ ↦ -(x - c)^2)
      fun_prop
  domain := naturalDomain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change 0 < x 1 at hx
    change 0 < y 1 at hy
    change 0 < a * x 1 + b * y 1
    rcases ha.eq_or_lt with he | ha'
    · subst a
      have : b = 1 := by linarith
      simpa [this] using hy
    · positivity
  partition := partition
  normalized p hp := by
    have hb : 0 < (toReported c p) 1 := by
      change 0 < 1 / (2 * p 1)
      have : 0 < p 1 := hp
      positivity
    simp_rw [density_eq c _ hp, exp_logDensity _ hb]
    apply lintegral_gaussianPDFReal_eq_one
    exact (Real.toNNReal_pos.mpr hb).ne'

theorem law_eq (c : ℝ) {p : V} (hp : p ∈ (model c).domain) :
    (model c).law p = gaussianReal ((toReported c p) 0)
      (Real.toNNReal ((toReported c p) 1)) := by
  have hb : 0 < (toReported c p) 1 := by
    change 0 < 1 / (2 * p 1)
    have : 0 < p 1 := hp
    positivity
  let v : ℝ≥0 := Real.toNNReal ((toReported c p) 1)
  have hv : v ≠ 0 := by
    intro hz
    have hh : (v : ℝ) = 0 := congrArg (fun x : ℝ≥0 ↦ (x : ℝ)) hz
    exact hb.ne' ((Real.coe_toNNReal _ hb.le).symm.trans hh)
  change (model c).law p = gaussianReal ((toReported c p) 0) v
  rw [gaussianReal_of_var_ne_zero _ hv]
  change volume.withDensity
    (fun x ↦ ENNReal.ofReal (Real.exp (⟪statistic c x, p⟫ - partition p))) = _
  simp_rw [density_eq c _ hp, exp_logDensity _ hb]
  rw [gaussianPDF_def]

private noncomputable def precision (v : ℝ) : ℝ := 1 / (2 * v)

private noncomputable def centered (v : ℝ) : V := !₂[0, precision v]

private theorem partition_second (c v : ℝ) (hv : 0 < v) (h : V) :
    Var[(model c).projection h; (model c).law (centered v)] =
      v * (h 0)^2 + (2 * v^2) * (h 1)^2 := by
  let b := precision v
  let u := h 0
  let w := h 1
  have hb : 0 < b := by dsimp [b, precision]; positivity
  rw [← ((model c).directional_partition_moments (p := centered v) hb h).2.2]
  have hline : (fun t : ℝ ↦ (model c).partition (centered v + t • h)) =
      (fun t : ℝ ↦ (t * u)^2 / (4 * (b + t * w)) +
        (Real.log Real.pi - Real.log (b + t * w)) / 2) := by
    funext t
    change ((0 : ℝ) + t * u)^2 / (4 * (b + t * w)) +
      (Real.log Real.pi - Real.log (b + t * w)) / 2 = _
    rw [zero_add]
  rw [hline]
  let num (t : ℝ) := (t * u)^2
  let den (t : ℝ) := 4 * (b + t * w)
  let g (t : ℝ) := b + t * w
  have hg (t : ℝ) : HasDerivAt g w t := by
    simpa [g] using ((hasDerivAt_id t).mul_const w).const_add b
  have hn (t : ℝ) : HasDerivAt num (2 * (t * u) * u) t := by
    simpa [num, Pi.pow_def] using ((hasDerivAt_id t).mul_const u).pow 2
  have hd (t : ℝ) : HasDerivAt den (4 * w) t := (hg t).const_mul 4
  have hp : ∀ᶠ t in 𝓝 (0 : ℝ), 0 < g t :=
    continuousAt_const.eventually_lt ((hg 0).continuousAt)
      (by simpa [g] using hb)
  rw [iteratedDeriv_succ, iteratedDeriv_one]
  have he : deriv (fun t : ℝ ↦ num t / den t +
      (Real.log Real.pi - Real.log (g t)) / 2) =ᶠ[𝓝 0]
      (fun t ↦ ((2 * (t * u) * u) * den t - num t * (4 * w)) / (den t)^2 -
        (w / g t) / 2) := by
    filter_upwards [hp] with t ht
    have hdn : den t ≠ 0 := mul_ne_zero (by norm_num) ht.ne'
    convert (((hn t).fun_div (hd t) hdn).add
      (((hasDerivAt_const t (Real.log Real.pi)).sub ((hg t).log ht.ne')).div_const 2)).deriv using 1
    ring
  change deriv (deriv (fun t : ℝ ↦ num t / den t +
    (Real.log Real.pi - Real.log (g t)) / 2)) 0 = _
  rw [he.deriv_eq]
  have hd0 : den 0 ≠ 0 := by simpa [den] using mul_ne_zero (by norm_num : (4 : ℝ) ≠ 0) hb.ne'
  have hg0 : g 0 ≠ 0 := by simpa [g] using hb.ne'
  have htop := (((((hasDerivAt_id (0 : ℝ)).mul_const u).const_mul 2).mul_const u).mul
    (hd 0)).sub ((hn 0).mul_const (4 * w))
  have hraw := ((htop.fun_div ((hd 0).pow 2) (pow_ne_zero _ hd0)).fun_sub
    (((hasDerivAt_const 0 w).fun_div (hg 0) hg0).div_const 2)).deriv
  have hfin : deriv (fun t ↦ (2 * (t * u) * u * den t - num t * (4 * w)) / den t^2 -
      w / g t / 2) 0 = _ := hraw
  rw [hfin]
  simp [num, den, g]
  dsimp [b, precision, u, w]
  field_simp
  ring

private noncomputable def naturalInformation (v : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![v, 2 * v^2]

private theorem natural_posDef {v : ℝ} (hv : 0 < v) : (naturalInformation v).PosDef := by
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  fin_cases i <;> dsimp [naturalInformation] <;> positivity

private theorem centered_information (c v : ℝ) (hv : 0 < v) :
    (model c).information (centered v) = naturalInformation v := by
  have hb : centered v ∈ (model c).domain := by change 0 < 1 / (2 * v); positivity
  apply (model c).information_eq_of_variance hb (natural_posDef hv).isHermitian
  intro h
  rw [partition_second c v hv, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [naturalInformation, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  ring

private noncomputable def jacobian (v : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![v, -(2 * v^2)]

private theorem reported_derivative (c v : ℝ) (hv : 0 < v) :
    HasFDerivAt (toReported c) (op (jacobian v)) (centered v) := by
  let q := centered v
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have hq : 2 * q 1 = v⁻¹ := by
    change 2 * (1 / (2 * v)) = v⁻¹
    field_simp
  have h₁ := ((pr 1).hasFDerivAt (x := q)).const_mul (2 : ℝ)
  have hi : HasFDerivAt (fun z : V ↦ (2 * z 1)⁻¹)
      (-((2 * q 1)^2)⁻¹ • ((2 : ℝ) • pr 1)) q :=
    (hasDerivAt_inv (show 2 * q 1 ≠ 0 by rw [hq]; positivity)).comp_hasFDerivAt q h₁
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hh := (((pr 0).hasFDerivAt (x := q)).mul hi).const_add c
    have hf : (fun z : V ↦ (toReported c z) 0) = fun z ↦ c + z 0 * (2 * z 1)⁻¹ := by
      funext z
      exact congrArg (c + ·) (div_eq_mul_inv _ _)
    change HasFDerivAt (fun z : V ↦ (toReported c z) 0) ((pr 0).comp (op (jacobian v))) q
    rw [hf]
    convert hh using 1
    · rfl
    ext z : 1
    change (op (jacobian v) z) 0 = _
    rw [show (op (jacobian v) z) 0 =
      (jacobian v *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, hq, show q 0 = 0 from rfl, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  · apply HasFDerivAt.hasFDerivWithinAt
    have hf : (fun z : V ↦ (toReported c z) 1) = fun z ↦ (2 * z 1)⁻¹ := by
      funext z
      exact one_div _
    change HasFDerivAt (fun z : V ↦ (toReported c z) 1) ((pr 1).comp (op (jacobian v))) q
    rw [hf]
    convert hi using 1
    ext z : 1
    change (op (jacobian v) z) 1 = _
    rw [show (op (jacobian v) z) 1 =
      (jacobian v *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, hq, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
    ring

/-- Fisher information in the order mean, variance. -/
noncomputable def information (v : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![v⁻¹, (2 * v^2)⁻¹]

private theorem jacobian_isUnit {v : ℝ} (hv : 0 < v) : IsUnit (jacobian v) := by
  rw [jacobian, Matrix.isUnit_iff_isUnit_det, Matrix.det_diagonal, Fin.prod_univ_two]
  exact isUnit_iff_ne_zero.mpr (by
    change v * -(2 * v^2) ≠ 0
    exact mul_ne_zero hv.ne' (neg_ne_zero.mpr (by positivity)))

private theorem target_information (c v : ℝ) (hv : 0 < v) :
    Reparam.targetInformation (jacobian v) ((model c).information (centered v)) =
      information v := by
  have hi : (jacobian v)⁻¹ = Matrix.diagonal ![v⁻¹, (-(2 * v^2))⁻¹] := by
    apply Matrix.inv_eq_left_inv
    rw [jacobian, Matrix.diagonal_mul_diagonal, ← Matrix.diagonal_one]
    congr 1
    funext i
    fin_cases i <;> simp <;> field_simp
  rw [Reparam.targetInformation, centered_information c v hv, hi, Matrix.diagonal_transpose,
    naturalInformation, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal, information]
  congr 1
  funext i
  fin_cases i <;> simp <;> field_simp

private theorem measurable_coordinates {f g : V → ℝ} (hf : Measurable f) (hg : Measurable g) :
    Measurable (fun p ↦ (!₂[f p, g p] : V)) := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact hf
  · exact hg

/-- At any true mean and positive true variance, measurable sequences
maximizing with probability tending to one are consistent and efficient. -/
theorem mle_limit_model {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain)
    (sample : IIDSample P ((model (r 0)).law (toNatural (r 0) r)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information (r 1)) := by
  let c := r 0
  let v := r 1
  have hv : 0 < v := hr
  have hcenter : toNatural c r = centered v := by
    ext i
    fin_cases i
    · change (r 0 - r 0) / r 1 = 0
      simp
    · rfl
  let p := toNatural c r
  have hp : p ∈ (model c).domain := by change 0 < 1 / (2 * v); positivity
  have hmin : (model c).MinimalAt p := by
    change ((model c).information (toNatural c r)).PosDef
    rw [hcenter, centered_information _ _ hv]
    exact natural_posDef hv
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ a : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ toReported c)
      (fun q ↦ sampleLogLikelihood sample (model c).logDensity n ω q + a) (model c).domain := by
    apply ae_of_all
    intro ω
    refine ⟨0, ?_⟩
    intro q hq
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toReported c q)) =
      (∑ i ∈ Finset.range n, (model c).logDensity (sample.obs i ω) q) + 0
    rw [add_zero]
    exact Finset.sum_congr rfl fun i _ ↦ (density_eq c _ hq).symm
  have hm (i : Fin 2) : Measurable (fun p : V ↦ p i) :=
    (EuclideanSpace.proj (𝕜 := ℝ) i).continuous.measurable
  have hφ : MapsTo (toReported c) (model c).domain domain := by
    intro q hq
    change 0 < 1 / (2 * q 1)
    have : 0 < q 1 := hq
    positivity
  have hψ : MapsTo (toNatural c) domain (model c).domain := by
    intro q hq
    change 0 < 1 / (2 * q 1)
    have : 0 < q 1 := hq
    positivity
  have hd : HasFDerivAt (toReported c) (op (jacobian v)) p := by
    change HasFDerivAt (toReported c) (op (jacobian v)) (toNatural c r)
    rw [hcenter]
    exact reported_derivative c v hv
  have h := (model c).mle_limit_reparam hp hmin sample hφ hψ
    (fun _ ↦ reported_inverse c)
    (measurable_coordinates (measurable_const.add ((hm 0).div ((hm 1).const_mul 2)))
      (measurable_const.div ((hm 1).const_mul 2)))
    (measurable_coordinates (((hm 0).sub_const c).div (hm 1))
      (measurable_const.div ((hm 1).const_mul 2)))
    (jacobian_isUnit hv) hd hl m hmax
  change Consistent P m.estimate (toReported c (toNatural c r)) ∧
    Efficient P m.estimate (toReported c (toNatural c r))
      (Reparam.targetInformation (jacobian v) ((model c).information (toNatural c r))) at h
  rw [reported_inverse c hr, hcenter, target_information c v hv] at h
  exact h

/-- The normal theorem for observations with Mathlib's Gaussian law. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (gaussianReal (r 0) (Real.toNNReal (r 1))))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information (r 1)) := by
  have hp : toNatural (r 0) r ∈ (model (r 0)).domain := by
    change 0 < 1 / (2 * r 1)
    have : 0 < r 1 := hr
    positivity
  have h := law_eq (r 0) hp
  rw [reported_inverse _ hr] at h
  revert hmax sample
  rw [← h]
  exact fun sample hmax ↦ mle_limit_model hr sample m hmax

end Asymptotics.ExpFamily.Normal

end
