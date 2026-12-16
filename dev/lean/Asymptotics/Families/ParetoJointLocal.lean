module

public import Asymptotics.Families.ParetoClanFractionalJoint

set_option linter.style.header false

/-!
# Mixed rates with one nuisance coordinate in the Pareto family

Any one-coordinate chart compatible with the root-n nuisance displacement
admits the same local transfer. Its inverse carries the scaled contrast
back to the log likelihood in outward displacement and physical units.
Projection of the nuisance Gaussian gives the second limit coordinate.

## Deviations

The fits use the truth and are local. The agreement with a global
maximizer requires a separate argument. Only the lower exponents in
(1, 2] are treated here.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.ParetoJointLocal

open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore ParetoClanFractionalScore

local notation "F" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- The projection onto the sole free nuisance coordinate converts the
one-dimensional matrix covariance into a real variance. -/
theorem project_product {X : ℕ → Ω → ℝ × ℝ} {L : Measure ℝ}
    [IsProbabilityMeasure L] {I : Matrix (Fin 1) (Fin 1) ℝ} (hI : I.PosDef)
    (h : TendstoInDistribution X atTop (fun z : ℝ × F ↦ (-z.1, z.2 0))
      (fun _ ↦ P) (L.prod (multivariateGaussian 0 I⁻¹))) :
    TendstoInDistribution X atTop id (fun _ ↦ P)
      ((L.map (fun x ↦ -x)).prod (gaussianReal 0 (I⁻¹ 0 0).toNNReal)) := by
  have hv := measurePreserving_eval_multivariateGaussian (μ := (0 : F))
    (Matrix.posDef_inv_iff.mpr hI).posSemidef (i := (0 : Fin 1))
  have he : (L.prod (multivariateGaussian 0 I⁻¹)).map (fun z : ℝ × F ↦ (-z.1, z.2 0)) =
      (L.map (fun x ↦ -x)).prod (gaussianReal 0 (I⁻¹ 0 0).toNNReal) := by
    change (L.prod (multivariateGaussian 0 I⁻¹)).map
      (Prod.map (fun a : ℝ ↦ -a) (fun z : F ↦ z 0)) = _
    rw [← Measure.map_prod_map L _ continuous_neg.measurable
      (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable, hv.map_eq, PiLp.zero_apply]
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  have ht := h.tendsto
  rw! [he] at ht
  rw! [Measure.map_id]
  exact ht

theorem inverse_entry (I : Matrix (Fin 1) (Fin 1) ℝ) (hI : I.PosDef) :
    I⁻¹ 0 0 = (I 0 0)⁻¹ := by
  have h := congrArg (fun A : Matrix (Fin 1) (Fin 1) ℝ ↦ A 0 0)
    (Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit))
  simp only [Matrix.mul_apply, Fin.sum_univ_one, Matrix.one_apply_eq] at h
  exact (inv_eq_of_mul_eq_one_right h).symm

variable (e : Fin 1 ↪ Fin 4) (q : ℝ → GB2.Parameter)
  (hcoord : ∀ (n : ℕ) (v : F),
    scaledNuisance p e n v = q (p (e 0) + (sqrt (n : ℝ))⁻¹ * v 0))

@[expose] noncomputable def outward {n : ℕ} (d : Fin n → ℝ) (z : ℝ × ℝ) :=
  localLogLikelihood (q z.2) d z.1

private noncomputable def unscale (p : GB2.Parameter) (n : ℕ) (r : ℝ) (z : ℝ × F) :=
  (z.1 / r, p (e 0) + (sqrt (n : ℝ))⁻¹ * z.2 0)

include hcoord

private theorem local_of_scaled {n : ℕ} (hn : 0 < n) {r : ℝ} (hr : 0 < r)
    (d : Fin n → ℝ) (z : ℝ × F)
    (hm : IsLocalMax (fun u : ℝ × F ↦
      localLogLikelihood (scaledNuisance p e n u.2) d (u.1 / r) -
        localLogLikelihood p d 0) z) :
    IsLocalMax (outward q d) (unscale e p n r z) := by
  let g (x : ℝ × ℝ) : ℝ × F := (r * x.1, !₂[sqrt (n : ℝ) * (x.2 - p (e 0))])
  have hs := (sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0 < (n : ℝ))).ne'
  have hcont : Continuous g := by
    apply Continuous.prodMk (by fun_prop)
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    exact continuous_const.mul (continuous_snd.sub continuous_const)
  have hleft : g (unscale e p n r z) = z := by
    apply Prod.ext
    · exact mul_div_cancel₀ _ hr.ne'
    · ext i
      fin_cases i
      change sqrt (n : ℝ) * ((p (e 0) + (sqrt (n : ℝ))⁻¹ * z.2 0) - p (e 0)) = z.2 0
      rw [add_sub_cancel_left, ← mul_assoc, mul_inv_cancel₀ hs, one_mul]
  have hright (x : ℝ × ℝ) : unscale e p n r (g x) = x := by
    apply Prod.ext
    · exact mul_div_cancel_left₀ _ hr.ne'
    · change p (e 0) + (sqrt (n : ℝ))⁻¹ * (sqrt (n : ℝ) * (x.2 - p (e 0))) = x.2
      rw [← mul_assoc, inv_mul_cancel₀ hs, one_mul, add_sub_cancel]
  have ht : Tendsto g (𝓝 (unscale e p n r z)) (𝓝 z) := by
    simpa only [hleft] using hcont.tendsto (unscale e p n r z)
  have he : ∀ᶠ u : ℝ × F in 𝓝 z,
      localLogLikelihood (scaledNuisance p e n u.2) d (u.1 / r) -
        localLogLikelihood p d 0 ≤
      localLogLikelihood (scaledNuisance p e n z.2) d (z.1 / r) -
        localLogLikelihood p d 0 := hm
  refine show ∀ᶠ x in 𝓝 (unscale e p n r z), outward q d x ≤ outward q d (unscale e p n r z) from ?_
  filter_upwards [ht.eventually he] with x hx
  rw [sub_le_sub_iff_right, hcoord, hcoord] at hx
  change outward q d (unscale e p n r (g x)) ≤ outward q d (unscale e p n r z) at hx
  rwa [hright] at hx

private theorem local_law (s : IIDSample P (distanceLaw p)) {r : ℕ → ℝ}
    (hr : Tendsto r atTop atTop) {z : ℕ → Ω → ℝ × F}
    {Q : Measure (ℝ × F)} [IsProbabilityMeasure Q]
    (hfit : TendstoInDistribution z atTop id (fun _ ↦ P) Q)
    (hm : Tendsto (fun n ↦ P {ω | ¬ IsLocalMax (fun u : ℝ × F ↦
      localLogLikelihood (scaledNuisance p e n u.2)
          (fun i : Fin n ↦ s.obs i ω) (u.1 / r n) -
        localLogLikelihood p (fun i : Fin n ↦ s.obs i ω) 0) (z n ω)}) atTop (𝓝 0))
    (hf : Tendsto (fun n ↦ P {ω | ¬ (scaledNuisance p e n (z n ω).2 ∈ GB2.domain ∧
      ∀ i : Fin n, 0 < s.obs i ω + (z n ω).1 / r n)}) atTop (𝓝 0)) :
    ∃ x : ℕ → Ω → ℝ × ℝ,
      Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧ (∀ i : Fin n, 0 < s.obs i ω + (x n ω).1) ∧
        IsLocalMax (outward q (fun i : Fin n ↦ s.obs i ω)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦ (r n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - p (e 0))))
        atTop (fun y : ℝ × F ↦ (y.1, y.2 0)) (fun _ ↦ P) Q := by
  refine ⟨fun n ω ↦ unscale e p n (r n) (z n ω), ?_, ?_⟩
  · have h := hm.add hf
    rw [zero_add] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0, hr.eventually (eventually_gt_atTop 0)] with n hn hrn
    refine le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hw
    by_contra hc
    simp only [Set.mem_union, Set.mem_ofPred_eq, not_or, not_not] at hc
    have hd := hc.2.1
    have hv : 0 < scaledNuisance p e n (z n ω).2 (e 0) := by
      generalize e 0 = j
      fin_cases j
      · exact hd.1
      · exact hd.2.1
      · exact hd.2.2.1
      · exact hd.2.2.2
    have he : 0 < p (e 0) + (sqrt (n : ℝ))⁻¹ * (z n ω).2 0 := by
      simpa [scaledNuisance, Held.includeCoordinates_apply] using hv
    exact hw ⟨he, hc.2.2, local_of_scaled e q hcoord hn hrn _ _ hc.1⟩
  · let f (y : ℝ × F) := (y.1, y.2 0)
    have hc : Continuous f :=
      continuous_fst.prodMk ((PiLp.continuous_apply 2 _ 0).comp continuous_snd)
    have h := hfit.continuous_comp hc
    refine ⟨?_, hc.measurable.aemeasurable, ?_⟩
    · intro n
      have hv := h.forall_aemeasurable n
      exact ((hv.fst.div_const _).const_mul _).prodMk
        ((((hv.snd.const_mul _).const_add _).sub_const _).const_mul _)
    · apply h.tendsto.congr'
      filter_upwards [eventually_gt_atTop 0, hr.eventually (eventually_gt_atTop 0)] with n hn hrn
      apply Subtype.ext
      apply Measure.map_congr
      exact ae_of_all _ fun ω ↦ by
        have hs := (sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0 < (n : ℝ))).ne'
        simp only [Function.comp_def, f, unscale, mul_div_cancel₀ _ hrn.ne',
          add_sub_cancel_left, ← mul_assoc, mul_inv_cancel₀ hs, one_mul]

/-- Critical endpoint and regular nuisance in outward coordinates. -/
theorem critical_local (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    (s : IIDSample P (ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ x : ℕ → Ω → ℝ × ℝ,
      Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧ (∀ i : Fin n, 0 < s.obs i ω + (x n ω).1) ∧
        IsLocalMax (outward q (fun i : Fin n ↦ s.obs i ω)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦
        (Endpoint.criticalRate n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - p (e 0))))
        atTop (fun y : ℝ × F ↦ (y.1, y.2 0)) (fun _ ↦ P)
        ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  obtain ⟨hfit, hm⟩ := ParetoClanCriticalFit.joint_fit_limit hp ha e s
  exact local_law e q hcoord s Endpoint.criticalRate_atTop hfit hm
    (ParetoClanCriticalFit.feasible_fit_probability hp ha e s)

/-- Poisson score root and independent Gaussian nuisance in outward coordinates. -/
theorem fractional_local (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (ha2 : p 0 * p 1 < 2)
    (s : IIDSample P (ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2))) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    ∃ x : ℕ → Ω → ℝ × ℝ,
      Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧ (∀ i : Fin n, 0 < s.obs i ω + (x n ω).1) ∧
        IsLocalMax (outward q (fun i : Fin n ↦ s.obs i ω)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦
        (rate p n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - p (e 0))))
        atTop (fun y : ℝ × F ↦ (y.1, y.2 0)) (fun _ ↦ P)
        (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  obtain ⟨hfit, hm⟩ := ParetoClanFractionalJoint.joint_fit_limit hp ha ha2 e s
  exact local_law e q hcoord (r := rate p) s (Edge.scale_tendsto (edge_law hp)) hfit hm
    (ParetoClanFractionalJoint.feasible_fit_probability hp ha ha2 e s)

end Asymptotics.ParetoJointLocal
end
