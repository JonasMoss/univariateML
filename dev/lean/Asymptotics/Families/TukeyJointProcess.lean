module

public import Asymptotics.Edge.Joint
public import Asymptotics.Families.TukeyCriticalShapeJoint
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

/-!
# Independence of fast Tukey endpoints and the regular shape score

For any fixed shape in (0,1), both inverse-distance products with the
fixed-endpoint shape score are integrable. Thus any two endpoint processes
built from summands bounded by inverse distance times a factor smaller
than the root-n scale have independent limits jointly with that score.

## Deviations

Marginal limits and bounds on the summands are hypotheses. This gives the
joint input to a likelihood approximation and does not establish the
estimator law on its own.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular

/-- A logarithmic loss in the uniform-quantile coordinate can be absorbed
by half the gap between the endpoint exponent and the integrability cutoff. -/
theorem subuniform_shape_cross_integrable {l : ℝ} (hl : 0 < l) (h1 : l < 1) :
    Integrable (fun x : ℝ ↦ |x⁻¹| * |physicalFixedEndpointShapeScore l hl x|)
      (law (subuniformParam l)) := by
  let U := Threshold.uniformLaw 0 1
  let q := subuniformQuantileLevel l hl
  have hU : U = volume.restrict (Ioo (0 : ℝ) 1) := by simp [U, Threshold.uniformLaw]
  have hq : HasLaw q U (law (subuniformParam l)) :=
    ⟨(subuniformQuantileLevel_measurable hl).aemeasurable, subuniformQuantileLevel_law hl h1⟩
  let d := (1 - l) / 2
  have hd : 0 < d := by unfold d; linarith
  let B (u : ℝ) := u ^ (-l - d) + (1 - u) ^ (-l - d)
  have hB : Integrable B U := by
    have h := intervalIntegral.intervalIntegrable_rpow' (a := 0) (b := 1) (r := -l - d)
      (by unfold d; linarith)
    have h' : IntervalIntegrable (fun u : ℝ ↦ (1 - u) ^ (-l - d)) volume 0 1 := by
      simpa using h.symm.comp_sub_left 1
    rw [hU, ← IntegrableOn, ← integrableOn_Ioc_iff_integrableOn_Ioo,
      ← intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0 : ℝ) ≤ 1)]
    exact h.add h'
  obtain ⟨C,hC,hbound⟩ := fixedEndpointShapeScore_bound hl h1
  let K := C * (1 + 2 * d⁻¹)
  have hK : 0 < K := by unfold K; positivity
  have hm := physicalFixedEndpointShapeScore_measurable hl
  apply (hq.integrable_comp (hB.const_mul K)).mono' (by fun_prop)
  filter_upwards [subuniform_support hl h1] with x hx
  let u := q x
  have hu : u ∈ Ioo (0 : ℝ) 1 := (subuniform_quantile_inverse hl hx).1
  have he : physical (subuniformParam l) u = x := (subuniform_quantile_inverse hl hx).2
  have hv : 0 < 1 - u := sub_pos.mpr hu.2
  let m := min u (1 - u)
  have hm0 : 0 < m := lt_min hu.1 hv
  have hm1 : m ≤ 1 := (min_le_left _ _).trans hu.2.le
  have hmi : x⁻¹ ≤ m ^ (-l) := by
    rw [rpow_neg hm0.le]
    apply (inv_le_inv₀ hx.1 (rpow_pos_of_pos hm0 _)).mpr
    rw [subuniform_physical_formula hl] at he
    have hv1 : (1 - u) ^ l ≤ 1 := by
      simpa using rpow_le_rpow hv.le (by linarith [hu.1] : 1 - u ≤ 1) hl.le
    exact (rpow_le_rpow hm0.le (min_le_left _ _) hl.le).trans (by linarith)
  have hlog (t : ℝ) (hmt : m ≤ t) (ht : t ≤ 1) : |log t| ≤ d⁻¹ * m ^ (-d) := by
    have ht0 := hm0.trans_le hmt
    rw [abs_of_nonpos (log_nonpos ht0.le ht)]
    apply (le_inv_mul_iff₀ hd).mpr
    have h := log_le_sub_one_of_pos (rpow_pos_of_pos ht0 (-d))
    rw [log_rpow ht0] at h
    linarith [rpow_le_rpow_of_nonpos hm0 hmt (neg_nonpos.mpr hd.le)]
  have hscore : |fixedEndpointShapeScore l u| ≤ K * m ^ (-d) := by
    apply (hbound u hu).trans
    unfold K
    rw [mul_assoc]
    apply mul_le_mul_of_nonneg_left _ hC.le
    have hmd : 1 ≤ m ^ (-d) := one_le_rpow_of_pos_of_le_one_of_nonpos hm0 hm1 (neg_nonpos.mpr hd.le)
    linarith [hlog u (min_le_left _ _) hu.2.le,
      hlog (1 - u) (min_le_right _ _) (by linarith [hu.1])]
  have hmB : m ^ (-l - d) ≤ B u := by
    unfold m B
    rcases le_total u (1 - u) with h|h
    · rw [min_eq_left h]
      exact le_add_of_nonneg_right (rpow_nonneg hv.le _)
    · rw [min_eq_right h]
      exact le_add_of_nonneg_left (rpow_nonneg hu.1.le _)
  change ‖|x⁻¹| * |fixedEndpointShapeScore l u|‖ ≤ K * B u
  rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _)),
    abs_of_pos (inv_pos.mpr hx.1)]
  calc
    _ ≤ m ^ (-l) * (K * m ^ (-d)) := mul_le_mul hmi hscore (abs_nonneg _) (rpow_nonneg hm0.le _)
    _ = K * m ^ (-l - d) := by rw [sub_eq_add_neg, rpow_add hm0]; ring
    _ ≤ _ := mul_le_mul_of_nonneg_left hmB hK.le

/-- Reflection gives the second cross moment with the very same score. -/
theorem subuniform_shape_right_cross_integrable {l : ℝ} (hl : 0 < l) (h1 : l < 1) :
    Integrable (fun x : ℝ ↦ |(2 - x)⁻¹| * |physicalFixedEndpointShapeScore l hl x|)
      (law (subuniformParam l)) := by
  let ν := law (subuniformParam l)
  let g := physicalFixedEndpointShapeScore l hl
  have hr : ν.map (fun x : ℝ ↦ 2 - x) = ν := subuniform_reflect_law hl h1
  have hi : Integrable (fun x : ℝ ↦ |x⁻¹| * |g x|) (ν.map (fun x : ℝ ↦ 2 - x)) := by
    rw [hr]
    exact subuniform_shape_cross_integrable hl h1
  have hm : Measurable g := physicalFixedEndpointShapeScore_measurable hl
  have H := (integrable_map_measure (by fun_prop)
    (by fun_prop : Measurable (fun x : ℝ ↦ 2 - x)).aemeasurable).mp hi
  apply H.congr
  filter_upwards [subuniform_support hl h1] with x hx
  change |(2 - x)⁻¹| * |physicalFixedEndpointShapeScore l hl (2 - x)| = _
  rw [physicalFixedEndpointShapeScore_reflect hl h1 hx]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E F : Type*}
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [CompleteSpace E] [SecondCountableTopology E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
  [CompleteSpace F] [SecondCountableTopology F]
  {Q : Measure E} [IsProbabilityMeasure Q] {R : Measure F} [IsProbabilityMeasure R]

open Edge.Joint in
/-- The marginal process limits alone determine the joint law with the
Gaussian shape score under inverse-distance envelopes at either fast rate.
This covers triangular processes and allows asymmetric endpoint rates. -/
theorem subuniform_processes_shape_joint {l : ℝ} (hl : 0 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l)))
    {f : ℕ → ℝ → E} {g : ℕ → ℝ → F} {u v : ℕ → ℝ}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n))
    (hfa : ∀ n, ∀ᵐ x ∂law (subuniformParam l), ‖f n x‖ ≤ |u n| * |x⁻¹|)
    (hgb : ∀ n, ∀ᵐ x ∂law (subuniformParam l), ‖g n x‖ ≤ |v n| * |(2 - x)⁻¹|)
    (hu : Tendsto (fun n : ℕ ↦ Real.sqrt n * |u n|) atTop (𝓝 0))
    (hv : Tendsto (fun n : ℕ ↦ Real.sqrt n * |v n|) atTop (𝓝 0))
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (rows s g) atTop id (fun _ ↦ P) R) :
    let H := physicalFixedEndpointShapeScore l hl
    TendstoInDistribution (fun n w ↦ (rows s f n w, rows s g n w, normalizedScore s H n w))
      atTop id (fun _ ↦ P) (Q.prod (R.prod
        (gaussianReal 0 Var[H;law (subuniformParam l)].toNNReal))) := by
  let ν := law (subuniformParam l)
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  have he := subuniform_edge_law hl h1
  have ha : Integrable (fun x : ℝ ↦ x⁻¹) ν := by
    have h : ((1 : ℕ) : ℝ) < 1 / l := by rw [Nat.cast_one, lt_div_iff₀ hl, one_mul]; exact h1
    simpa only [pow_one] using Edge.inverse_moment_integrable he.1 he.2 1 h
  have hb : Integrable (fun x : ℝ ↦ (2 - x)⁻¹) ν := by
    have hmap : ν.map (fun x : ℝ ↦ 2 - x) = ν := subuniform_reflect_law hl h1
    have h : Integrable (fun x : ℝ ↦ x⁻¹) (ν.map (fun x : ℝ ↦ 2 - x)) := by rwa [hmap]
    exact (integrable_map_measure (by fun_prop)
      (by fun_prop : Measurable (fun x : ℝ ↦ 2 - x)).aemeasurable).mp h
  have hHi := (physicalFixedEndpointShapeScore_moments hl h1).1.integrable (by norm_num)
  apply inverse_endpoints_score s (by norm_num : (0 : ℝ) < 2) (subuniform_support hl h1)
    hf hg (physicalFixedEndpointShapeScore_measurable hl) _ hb hHi _ _ _ hgb hu hv hX hY
    (physicalFixedEndpointShapeScore_clt hl h1 s)
  · simpa only [sub_zero] using ha
  · simpa only [sub_zero, Real.norm_eq_abs] using subuniform_shape_cross_integrable hl h1
  · simpa only [Real.norm_eq_abs] using subuniform_shape_right_cross_integrable hl h1
  · simpa only [sub_zero] using hfa

open Edge.Joint in
/-- For a compact chart, clipped and compensated endpoint log paths
require only their individual limits. The displacements `zL` and `zR`
can be tied or constrained in the chart. -/
theorem subuniform_clipped_log_joint {K : Type*} [MetricSpace K] [CompactSpace K]
    {L R : Measure C(K, ℝ)} [IsProbabilityMeasure L] [IsProbabilityMeasure R]
    {l : ℝ} (hl : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (zL zR : C(K, ℝ)) {δ : ℝ} (hδ : 0 < δ) (hδ1 : δ ≤ 1) (M : ℝ)
    {u : ℕ → ℝ} (hu : Tendsto (fun n : ℕ ↦ Real.sqrt n * |u n|) atTop (𝓝 0))
    (hL : TendstoInDistribution (rows s (fun n x ↦ clippedLog zL hδ M (u n) x))
      atTop id (fun _ ↦ P) L)
    (hR : TendstoInDistribution (rows s (fun n x ↦ clippedLog zR hδ M (u n) (2 - x)))
      atTop id (fun _ ↦ P) R) :
    let H := physicalFixedEndpointShapeScore l hl
    TendstoInDistribution (fun n w ↦
      (rows s (fun k x ↦ clippedLog zL hδ M (u k) x) n w,
       rows s (fun k x ↦ clippedLog zR hδ M (u k) (2 - x)) n w,
       normalizedScore s H n w))
      atTop id (fun _ ↦ P) (L.prod (R.prod
        (gaussianReal 0 Var[H;law (subuniformParam l)].toNNReal))) := by
  let c (z : C(K, ℝ)) := (δ⁻¹ + 2 * |M|) * ‖z‖
  have hc (z : C(K, ℝ)) :
      Tendsto (fun n : ℕ ↦ Real.sqrt n * |c z * u n|) atTop (𝓝 0) := by
    have ht := hu.const_mul |c z|
    rw [mul_zero] at ht
    apply ht.congr
    intro n
    rw [abs_mul (c z) (u n)]
    ring
  apply subuniform_processes_shape_joint hl h1 s
    (fun n ↦ clippedLog_measurable zL hδ M (u n))
    (fun n ↦ (clippedLog_measurable zR hδ M (u n)).comp
      (by fun_prop : Measurable fun x : ℝ ↦ 2 - x)) _ _ (hc zL) (hc zR) hL hR
  · intro n
    filter_upwards [subuniform_support hl h1] with x hx
    exact clippedLog_bound zL hδ hδ1 M (u n) hx.1 hx.2.le
  · intro n
    filter_upwards [subuniform_support hl h1] with x hx
    exact clippedLog_bound zR hδ hδ1 M (u n) (sub_pos.mpr hx.2) (by linarith [hx.1])

end Asymptotics.TukeyLambdaRegular
end
