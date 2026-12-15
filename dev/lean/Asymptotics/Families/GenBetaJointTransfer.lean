module

public import Asymptotics.Families.GenBetaJointLocal
public import Asymptotics.Families.GenBetaJointAgreement
public import Asymptotics.Families.GenBetaJointBasic

set_option linter.style.header false

/-!
# Transfer of beta mixed-rate laws to consistent global fits

In the common chart, a global maximizer must beat the feasible local fit.
Both are close to truth with high probability. Strict concavity on the
slice therefore identifies them on a single event before rescaling.

## Deviations

The moving endpoint shape is held in (1, 2]. The global estimator must
be consistent and exactly maximizing with probability tending to one.
The endpoint is reported in negative log scale.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GenBetaJointTransfer

open GenBetaPowerLocal GenBetaMoving GenBetaJointAgreement GenBetaJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : V} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

@[expose] noncomputable def chart (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) (z : ℝ × F) : ℝ × V :=
  (z.1 - t, nuisance p e z.2)

private theorem dominates (t : ℝ) (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    {n : ℕ} {ω : Ω} {x y : ℝ × F} (hx : nuisance p e x.2 ∈ positiveDomain)
    (hf : ∀ i : Fin n, x.1 < (physicalSample 0 p s).obs i ω)
    (hm : IsMaxOn (extendedTotal s (criterion (chart t p e)) n ω) (region (chart t p e)) y) :
    (∀ i : Fin n, y.1 - t < (physicalSample 0 p s).obs i ω) ∧
    (∑ i : Fin n, logKernel (nuisance p e x.2) ((physicalSample 0 p s).obs i ω - x.1)) ≤
      ∑ i : Fin n, logKernel (nuisance p e y.2) ((physicalSample 0 p s).obs i ω - (y.1 - t)) := by
  have h : extendedTotal s (criterion (chart t p e)) n ω (x.1 + t, x.2) ≤
      extendedTotal s (criterion (chart t p e)) n ω y :=
    hm (show (x.1 + t, x.2) ∈ region (chart t p e) from hx)
  have ho (i : ℕ) : (physicalSample 0 p s).obs i ω = exp (s.obs i ω) := zero_add _
  simp only [ho] at hf ⊢
  rw [total_eq, total_eq] at h
  have hx' : ∀ i : Fin n, (chart t p e (x.1 + t, x.2)).1 < exp (s.obs i ω) := by
    simpa only [chart, add_sub_cancel_right] using hf
  rw [ite_eq_left hx'] at h
  by_cases hy : ∀ i : Fin n, (chart t p e y).1 < exp (s.obs i ω)
  · rw [ite_eq_left hy, EReal.coe_le_coe_iff] at h
    exact ⟨hy, by simpa only [chart, add_sub_cancel_right] using h⟩
  · rw [ite_eq_right hy] at h
    exact False.elim ((EReal.bot_lt_coe _).not_ge h)

private theorem both {A B : ℕ → Ω → Prop}
    (ha : Tendsto (fun n ↦ P {ω | ¬ A n ω}) atTop (𝓝 0))
    (hb : Tendsto (fun n ↦ P {ω | ¬ B n ω}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (A n ω ∧ B n ω)}) atTop (𝓝 0) := by
  have h := ha.add hb
  rw [zero_add] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
  intro n
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  exact fun _ hw ↦ not_and_or.mp hw

private theorem close {b : ℝ × F} {x : ℕ → Ω → ℝ × F} (hx : Consistent P x b)
    {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun n ↦ P {ω | ¬ dist (x n ω) b < δ}) atTop (𝓝 0) := by
  simpa only [not_lt] using tendstoInMeasure_iff_dist.mp hx δ hδ

variable [IsProbabilityMeasure P]

/-- Tightness of both normalized coordinates gives joint consistency. -/
theorem consistent_of_joint_limit {b : F} {x : ℕ → Ω → ℝ × F}
    {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → ℝ × F}
    (hx : TendstoInDistribution (fun n ω ↦
      (r n * (x n ω).1, sqrt (n : ℝ) • ((x n ω).2 - b))) atTop Z (fun _ ↦ P) Q) :
    Consistent P x (0, b) := by
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n : ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨B, hB, ht⟩ := boundedInProbability_of_limit hx η hη
  filter_upwards [ht, hr.eventually (eventually_gt_atTop (B / ε)),
    hs.eventually (eventually_gt_atTop (B / ε))] with n hn hrn hsn
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  have hr0 := (div_nonneg hB hε.le).trans hrn.le
  change ε ≤ ‖x n ω - (0, b)‖ at hw
  change B < ‖(r n * (x n ω).1, sqrt (n : ℝ) • ((x n ω).2 - b))‖
  simp only [Prod.norm_def, Prod.fst_sub, Prod.snd_sub, sub_zero, le_max_iff] at hw
  rw [Prod.norm_def, norm_mul, norm_smul, Real.norm_of_nonneg hr0,
    Real.norm_of_nonneg (sqrt_nonneg _), lt_max_iff]
  rcases hw with h | h
  · exact Or.inl (((div_lt_iff₀ hε).mp hrn).trans_le (mul_le_mul_of_nonneg_left h hr0))
  · exact Or.inr (((div_lt_iff₀ hε).mp hsn).trans_le
      (mul_le_mul_of_nonneg_left h (sqrt_nonneg _)))

/-- A consistent exact global fit has the joint local law. -/
theorem transfer (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω (ℝ × F))
    (hm : ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m)
    (hc : Consistent P m.estimate (t, Held.freeTruth e p))
    {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    {x : ℕ → Ω → ℝ × F}
    (hl : Tendsto (fun n ↦ P {ω | ¬ (nuisance p e (x n ω).2 ∈ positiveDomain ∧
      (∀ i : Fin n, (x n ω).1 < (physicalSample 0 p s).obs i ω) ∧ IsLocalMax (fun u : ℝ × F ↦
        ∑ i ∈ Finset.range n, logKernel (nuisance p e u.2)
          ((physicalSample 0 p s).obs i ω - u.1)) (x n ω))}) atTop (𝓝 0))
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → ℝ × F}
    (hx : TendstoInDistribution (fun n ω ↦
      (r n * (x n ω).1, sqrt (n : ℝ) • ((x n ω).2 - Held.freeTruth e p)))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦ (r n * ((m.estimate n ω).1 - t),
      sqrt (n : ℝ) • ((m.estimate n ω).2 - Held.freeTruth e p)))
      atTop Z (fun _ ↦ P) Q := by
  let y := fun n ω ↦ ((m.estimate n ω).1 - t, (m.estimate n ω).2)
  have hy : Consistent P y (0, Held.freeTruth e p) := by
    rw [Consistent, tendstoInMeasure_iff_dist] at hc ⊢
    intro ε hε
    simpa only [y, Prod.dist_eq, Real.dist_eq, sub_zero] using hc ε hε
  obtain ⟨δ, hδ, G, hG, hg⟩ := agreement hp hq e he (physicalSample 0 p s)
  have heq : Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0) := by
    unfold ExactMaximum at hm
    have h := both (A := fun n ω ↦ ω ∈ G n) hG
      (both (both (close (consistent_of_joint_limit hr hx) hδ) (close hy hδ)) (both hl hm))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    rintro ω hne ⟨hω, ⟨h₁, h₂⟩, ⟨hd, hf, hloc⟩, _, hmax⟩
    obtain ⟨hfy, hle⟩ := dominates t e s (x := x n ω) hd hf hmax
    exact hne (hg n ω hω _ _ h₁ h₂ hf hfy hloc hle)
  exact OneSidedCurvature.transfer heq
    (fun n _ u ↦ (r n * u.1, sqrt (n : ℝ) • (u.2 - Held.freeTruth e p))) hx
    (fun n ↦ (((m.measurable_estimate n).fst.aemeasurable.sub_const t).const_mul (r n)).prodMk
      (((m.measurable_estimate n).snd.aemeasurable.sub_const (Held.freeTruth e p)).const_smul
        (sqrt (n : ℝ))))

/-- The critical threshold limit is Gaussian and independent of the root-n nuisance fit. -/
theorem critical_limit (hp : p ∈ positiveDomain) (ha : p 2 = 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω (ℝ × F))
    (hm : ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m)
    (hc : Consistent P m.estimate (t, Held.freeTruth e p)) :
    TendstoInDistribution (fun n ω ↦ (Endpoint.criticalRate n * ((m.estimate n ω).1 - t),
      sqrt (n : ℝ) • ((m.estimate n ω).2 - Held.freeTruth e p)))
      atTop (Prod.map (fun u ↦ -(p 0)⁻¹ * u) id) (fun _ ↦ P)
      ((gaussianReal 0 (GenBetaFreeCriticalJoint.coefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (GenBetaFreeNuisance.freeInformation p e)⁻¹)) := by
  have hq : 1 < p 2 := by linarith
  obtain ⟨x, hl, hx⟩ := GenBetaJointLocal.critical_local ⟨hp, hq.ne'⟩ ha e (physicalSample 0 p s)
  exact transfer hp hq e he t s m hm hc Endpoint.criticalRate_atTop hl hx

/-- The fractional threshold limit is a scaled Poisson score root independent
of the Gaussian nuisance fit. -/
theorem fractional_limit (hp : p ∈ positiveDomain) (ha : 1 < p 2) (ha2 : p 2 < 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω (ℝ × F))
    (hm : ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m)
    (hc : Consistent P m.estimate (t, Held.freeTruth e p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    TendstoInDistribution (fun n ω ↦
      (GenBetaFreeFractionalJoint.rate p n * ((m.estimate n ω).1 - t),
      sqrt (n : ℝ) • ((m.estimate n ω).2 - Held.freeTruth e p)))
      atTop (Prod.map (fun u ↦ -(p 0)⁻¹ * u) id) (fun _ ↦ P)
      (L.prod (multivariateGaussian 0 (GenBetaFreeNuisance.freeInformation p e)⁻¹)) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 2)))
  obtain ⟨x, hl, hx⟩ := GenBetaJointLocal.fractional_local ⟨hp, ha.ne'⟩ ha ha2 e
    (physicalSample 0 p s)
  exact transfer hp ha e he t s m hm hc (r := GenBetaFreeFractionalJoint.rate p)
    (Edge.scale_tendsto (NSBetaEdge.edge hp.2.2 hp.2.1).1) hl hx

end Asymptotics.GenBetaJointTransfer
end
