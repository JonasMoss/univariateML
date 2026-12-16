module

public import Asymptotics.Families.GPDUnitProfile
public import Asymptotics.Families.GPDUnitSelection
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

/-!
# Joint global limit at uniform GPD truth

The two endpoint shortfalls agree on the n scale. The finer clearance,
projected exponent and exact contact indicator depend on the same
Gaussian draw, independent of the exponential maximum gap.

## Deviations

The threshold is held and subtracted from the observations. The true
width is any positive c. The regular coordinate is α = -1/ξ, with the
totalized chart used outside the negative region. That region contains
the estimate with probability tending to one. The theorem applies to
every measurable exact selection. Existence is given by scaled_fits_exist.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GPDJoint

open Threshold UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {c : ℝ}

private theorem gap_identity (hc : 0 < c) (s : IIDSample P (scaledTruthLaw c 1))
    (n : ℕ) (w : Ω) :
    sampleMin (distanceSample (normalizeSample hc s)) n w = 1 - sampleMax s n w / c := by
  rcases n.eq_zero_or_pos with rfl | hn
  · simp [sampleMin, sampleMax, reflectedSample, mapSample, distanceSample, normalizeSample]
  apply eq_of_forall_lt_iff
  intro t
  rw [lt_sampleMin_iff _ hn, lt_sub_comm, div_lt_iff₀ hc, sampleMax_lt_iff s hn]
  exact forall_congr' fun i ↦ forall_congr' fun _ ↦ by
    change t < 1 - s.obs i w / c ↔ _
    rw [lt_sub_comm, div_lt_iff₀ hc]

private theorem depth_zero (m : EstimatorSequence Ω (ℝ × ℝ))
    {n : ℕ} (hn : 0 < n) (w : Ω) :
    rootNError (shapeEstimate (normalizeEstimator c m)) 1 n w = 0 ↔
      (m.estimate n w).2 = -1 := by
  rw [rootNError, smul_eq_mul, mul_eq_zero, or_iff_right (by positivity : sqrt (n : ℝ) ≠ 0),
    sub_eq_zero]
  change -1 / (m.estimate n w).2 = 1 ↔ _
  by_cases h : (m.estimate n w).2 = 0
  · simp [h]
  rw [div_eq_iff h, one_mul, eq_comm]

/-- Maximum gap, fitted shortfall, exponent depth, clearance and contact.
The last coordinate records exact zero clearance for all positive n. -/
noncomputable def uniformReport (c : ℝ) (s : IIDSample P (scaledTruthLaw c 1))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (w : Ω) : ℝ × ℝ × ℝ × ℝ × ℝ :=
  let M := sampleMax s n w
  let e := endpointEstimate m n w
  let b := (n : ℝ) * sqrt n * (e - M) / c
  (n * (c - M) / c, n * (c - e) / c, rootNError (shapeEstimate m) 1 n w,
    b, if b = 0 then 1 else 0)

private noncomputable def recover (p : (ℝ × ℝ × ℝ × ℝ × ℝ) × ℝ) :=
  (p.1.1, p.1.1 - p.2 * p.1.2.2.2.1, p.1.2.1, p.1.2.2.2.1, p.1.2.2.2.2)

variable [IsProbabilityMeasure P]

/-- At any positive width, joint convergence for every exact global
selection and the two exact selection probabilities in physical coordinates. -/
theorem uniform_joint_limit_scaled (hc : 0 < c) (s : IIDSample P (scaledTruthLaw c 1))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hf : ScaledGlobalFits s m) :
    let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
    TendstoInDistribution (uniformReport c s m) atTop
      (fun u : ℝ × ℝ ↦ (u.1, u.1, max (-u.2) 0, max (-u.2) 0,
        if -u.2 ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P)
        ((expMeasure 1).prod (gaussianReal 0 1)) ∧
    Tendsto (fun n ↦ P {w | (m.estimate n w).2 = -1}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | endpointEstimate m n w = sampleMax s n w}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | ¬ (endpointEstimate m n w = sampleMax s n w ↔
      (m.estimate n w).2 = -1)}) atTop (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
  let S := normalizeSample hc s
  let A := normalizeEstimator c m
  let D := distanceSample S
  let b := fun (n : ℕ) w ↦ (n : ℝ) * sqrt n *
    (endpointEstimate A n w - (1 - sampleMin D n w))
  have he (n : ℕ) (w : Ω) : endpointEstimate A n w = endpointEstimate m n w / c := by
    unfold A endpointEstimate normalizeEstimator chart
    dsimp
    ring
  have hb (n : ℕ) (w : Ω) :
      b n w = n * sqrt n * (endpointEstimate m n w - sampleMax s n w) / c := by
    unfold b D S
    rw [he, gap_identity hc s]
    ring
  have hzero (n : ℕ) (hn : 0 < n) (w : Ω) :
      b n w = 0 ↔ endpointEstimate m n w = sampleMax s n w := by
    rw [hb]
    simp [hc.ne', hn.ne', sub_eq_zero, (by positivity : sqrt (n : ℝ) ≠ 0)]
  obtain ⟨hl, ht, hb', heq⟩ := uniform_of_profile S A
    (Unit.profile S A (normalized_global_fits hc s m hf))
  refine ⟨?_, ht.congr' ?_, hb'.congr' ?_, heq.congr' ?_⟩
  · have hv : TendstoInMeasure P (fun (n : ℕ) _ ↦ (sqrt (n : ℝ))⁻¹) atTop (fun _ ↦ 0) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ (Real.tendsto_sqrt_atTop.comp
          tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
    have hu := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
      (g := recover) (by unfold recover; fun_prop) hv (fun _ ↦ aemeasurable_const)
    refine hu.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun u ↦ ?_)
    · change recover (report (n * sampleMin D n w) (rootNError (shapeEstimate A) 1 n w)
        0 (b n w), (sqrt n)⁻¹) = uniformReport c s m n w
      have hgap : n * sampleMin D n w = n * (c - sampleMax s n w) / c := by
        unfold D S
        rw [gap_identity hc s]
        field_simp
      simp only [recover, report, uniformReport, hgap, hb]
      refine Prod.ext rfl (Prod.ext ?_ rfl)
      dsimp
      rcases n.eq_zero_or_pos with rfl | hn
      · simp
      field_simp
      ring
    · simp [recover, limit]
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact congrArg P (Set.ext fun w ↦ depth_zero m hn w)
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact congrArg P (Set.ext fun w ↦ hzero n hn w)
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact congrArg P (Set.ext fun w ↦ not_congr
      (iff_congr (hzero n hn w) (depth_zero m hn w)))

/-- The joint report in the actual scale and shape coordinates. -/
noncomputable def physicalReport (c : ℝ) (s : IIDSample P (scaledTruthLaw c 1))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (w : Ω) : ℝ × ℝ × ℝ × ℝ × ℝ × ℝ :=
  let r := uniformReport c s m n w
  (r.1, r.2.1, sqrt n * ((m.estimate n w).1 - c) / c,
    sqrt n * ((m.estimate n w).2 + 1), r.2.2.2.1, r.2.2.2.2)

private noncomputable def physicalMap
    (q : ((ℝ × ℝ × ℝ × ℝ × ℝ) × ℝ) × (ℝ × ℝ)) :=
  let r := q.1.1
  let u := q.1.2
  let ξ := q.2.2
  (r.1, r.2.1, ξ * (u * r.2.1 + r.2.2.1), -ξ * r.2.2.1, r.2.2.2.1, r.2.2.2.2)

omit [IsProbabilityMeasure P] in
private theorem physical_eq (hc : 0 < c) (s : IIDSample P (scaledTruthLaw c 1))
    (m : EstimatorSequence Ω (ℝ × ℝ)) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hξ : (m.estimate n w).2 ≠ 0) :
    physicalReport c s m n w = physicalMap ((uniformReport c s m n w, (sqrt n)⁻¹),
      (normalizeEstimator c m).estimate n w) := by
  simp only [physicalReport, physicalMap, uniformReport, rootNError, smul_eq_mul,
    endpointEstimate, shapeEstimate, chart, normalizeEstimator]
  refine Prod.ext rfl (Prod.ext rfl (Prod.ext ?_ (Prod.ext ?_ rfl)))
  · have ht : 0 < sqrt (n : ℝ) := by positivity
    dsimp
    field_simp
    rw [sq_sqrt (by positivity : 0 ≤ (n : ℝ))]
    ring
  · dsimp
    field_simp
    ring

/-- In units of true width the regular scale and shape errors have
opposite limits. The two vanish together on the contact branch. -/
theorem uniform_physical_joint (hc : 0 < c) (s : IIDSample P (scaledTruthLaw c 1))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hf : ScaledGlobalFits s m) :
    let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
    TendstoInDistribution (physicalReport c s m) atTop
      (fun u : ℝ × ℝ ↦ (u.1, u.1, -max (-u.2) 0, max (-u.2) 0, max (-u.2) 0,
        if -u.2 ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P)
        ((expMeasure 1).prod (gaussianReal 0 1)) := by
  let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
  have h := (uniform_joint_limit_scaled hc s m hf).1
  have hv : TendstoInMeasure P (fun (n : ℕ) _ ↦ (sqrt (n : ℝ))⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ (Real.tendsto_sqrt_atTop.comp
        tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
  have hu := h.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := id) continuous_id hv (fun _ ↦ aemeasurable_const)
  have hfit := global_consistency_one_le le_rfl _ _ (normalized_global_fits hc s m hf)
  have hl := hu.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := physicalMap) (by unfold physicalMap; fun_prop) hfit
    (fun n ↦ ((normalizeEstimator c m).measurable_estimate n).aemeasurable)
  have hm (n : ℕ) : AEMeasurable (physicalReport c s m n) P := by
    have hr := h.forall_aemeasurable n
    have ha := (((m.measurable_estimate n).fst.sub_const c).const_mul (sqrt n)).div_const c
    have hb := ((m.measurable_estimate n).snd.add_const 1).const_mul (sqrt n)
    exact hr.fst.prodMk (hr.snd.fst.prodMk
      (ha.aemeasurable.prodMk (hb.aemeasurable.prodMk hr.snd.snd.snd)))
  refine (limit_of_sub_tendstoInMeasure hl hm ?_).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun _ ↦ by simp [physicalMap, unchart])
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hξ := (Face.highProbability_tendsto hfit).snd_nhds.eventually
    (Iio_mem_nhds (show (unchart 1 1).2 < 0 by norm_num [unchart]))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (Face.highProbability_iff.mp hξ) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro w hw hh
  change (m.estimate n w).2 < 0 at hh
  simp only [mem_ofPred_eq, id_eq, physical_eq hc s m hn w hh.ne, sub_self, norm_zero] at hw
  exact hε.not_ge hw

end Asymptotics.Endpoint.GPDJoint

end
