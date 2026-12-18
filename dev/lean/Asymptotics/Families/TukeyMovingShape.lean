module

public import Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all UnivariateML.Family.LocScaleTukeyLambda
import all Asymptotics.Families.TukeyHeldScaleSelection

/-!
# The mixed endpoint and shape derivative for Tukey lambda

Separate the logarithmic singularity of the shape score at fixed endpoints.
The remaining part and its logarithmic depth derivative vanish jointly
as the shape varies and the observation approaches the support boundary.

## Deviations

The shape is strictly between zero and one. Local bounds and a uniform
sample interaction limit are proved, without sample localization or an
estimator convergence claim.
-/

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular
namespace MovingShape

variable {ι : Type*} {F : Filter ι} {u l : ι → ℝ} {a b : ℝ}
variable {g h : ι → ℝ → ℝ}

/-- Along a moving sequence of quantile levels, a finite limit and a vanishing
logarithmic derivative. The derivative holds the sequence index fixed. -/
private def Flat (F : Filter ι) (u : ι → ℝ) (g : ι → ℝ → ℝ) (a : ℝ) : Prop :=
  Tendsto (fun i ↦ g i (u i)) F (𝓝 a) ∧
    ∃ d : ι → ℝ, (∀ᶠ i in F, HasDerivAt (g i) (d i) (u i)) ∧
      Tendsto (fun i ↦ u i * d i) F (𝓝 0)

private theorem Flat.const {f : ι → ℝ} (hf : Tendsto f F (𝓝 a)) :
    Flat F u (fun i _ ↦ f i) a := by
  refine ⟨hf, fun _ ↦ 0, .of_forall fun i ↦ hasDerivAt_const _ _, ?_⟩
  simp [tendsto_const_nhds]

private theorem Flat.add (hg : Flat F u g a) (hh : Flat F u h b) :
    Flat F u (fun i t ↦ g i t + h i t) (a+b) := by
  obtain ⟨hg, d, hd, hd'⟩ := hg
  obtain ⟨hh, e, he, he'⟩ := hh
  refine ⟨hg.add hh, fun i ↦ d i + e i, ?_, ?_⟩
  · filter_upwards [hd, he] with i hi hj using hi.add hj
  · simpa only [mul_add, add_zero] using hd'.add he'

private theorem Flat.sub (hg : Flat F u g a) (hh : Flat F u h b) :
    Flat F u (fun i t ↦ g i t - h i t) (a-b) := by
  obtain ⟨hg, d, hd, hd'⟩ := hg
  obtain ⟨hh, e, he, he'⟩ := hh
  refine ⟨hg.sub hh, fun i ↦ d i - e i, ?_, ?_⟩
  · filter_upwards [hd, he] with i hi hj using hi.sub hj
  · simpa only [mul_sub, sub_zero] using hd'.sub he'

private theorem Flat.mul (hg : Flat F u g a) (hh : Flat F u h b) :
    Flat F u (fun i t ↦ g i t * h i t) (a*b) := by
  obtain ⟨hg, d, hd, hd'⟩ := hg
  obtain ⟨hh, e, he, he'⟩ := hh
  refine ⟨hg.mul hh, fun i ↦ d i * h i (u i) + g i (u i) * e i, ?_, ?_⟩
  · filter_upwards [hd, he] with i hi hj using hi.mul hj
  · have ht := (hd'.mul hh).add (hg.mul he')
    rw [zero_mul, mul_zero, add_zero] at ht
    exact ht.congr fun i ↦ by ring

private theorem Flat.div (hg : Flat F u g a) (hh : Flat F u h b) (hb : b ≠ 0) :
    Flat F u (fun i t ↦ g i t / h i t) (a/b) := by
  obtain ⟨hg, d, hd, hd'⟩ := hg
  obtain ⟨hh, e, he, he'⟩ := hh
  refine ⟨hg.div hh hb, fun i ↦ (d i * h i (u i) - g i (u i) * e i) / h i (u i)^2, ?_, ?_⟩
  · filter_upwards [hd, he, hh.eventually_ne hb] with i hi hj hk using hi.div hj hk
  · have ht := ((hd'.mul hh).sub (hg.mul he')).div (hh.pow 2) (pow_ne_zero 2 hb)
    rw [zero_mul, mul_zero, sub_zero, zero_div] at ht
    exact ht.congr fun i ↦ by simp only [Pi.div_apply]; ring

private theorem Flat.u_rpow (hu : Tendsto u F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) :
    Flat F u (fun i t ↦ t ^ l i) 0 := by
  have ht := (tendsto_nhdsWithin_iff.mp hu).1
  have hp : Tendsto (fun i ↦ u i ^ l i) F (𝓝 0) := by
    simpa [zero_rpow ha.ne'] using ht.rpow hl (.inr ha)
  refine ⟨hp, fun i ↦ l i * u i ^ (l i - 1), ?_, ?_⟩
  · filter_upwards [hu.eventually self_mem_nhdsWithin] with i hi
    exact hasDerivAt_rpow_const (.inl (ne_of_gt hi))
  · have h := hl.mul hp
    rw [mul_zero] at h
    apply h.congr'
    filter_upwards [hu.eventually self_mem_nhdsWithin] with i hi
    rw [rpow_sub_one (ne_of_gt hi)]
    field_simp [ne_of_gt hi]

private theorem Flat.v_rpow (hu : Tendsto u F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a)) :
    Flat F u (fun i t ↦ (1-t) ^ l i) 1 := by
  have ht := (tendsto_nhdsWithin_iff.mp hu).1
  have hv := tendsto_const_nhds (x:=(1:ℝ)) |>.sub ht
  rw [sub_zero] at hv
  refine ⟨by simpa using hv.rpow hl (.inl one_ne_zero),
    fun i ↦ l i * (1-u i) ^ (l i - 1) * (-1), ?_, ?_⟩
  · filter_upwards [hv.eventually_ne one_ne_zero] with i hi
    have hd : HasDerivAt (fun t : ℝ ↦ 1-t) (-1) (u i) := by
      simpa [Pi.sub_def] using (hasDerivAt_const (u i) (1:ℝ)).sub (hasDerivAt_id (u i))
    exact (hasDerivAt_rpow_const (p:=l i) (x:=1-u i) (.inl hi)).comp _ hd
  · have h := ht.mul ((hl.mul (hv.rpow (hl.sub_const 1) (.inl one_ne_zero))).mul_const (-1))
    rwa [zero_mul] at h


private theorem Flat.u_rpow_log (hu : Tendsto u F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a))
    (ha : 0 < a) : Flat F u (fun i t ↦ t ^ l i * log t) 0 := by
  have ht := (tendsto_nhdsWithin_iff.mp hu).1
  have hp := (Flat.u_rpow hu hl ha).1
  have hq : Tendsto (fun i ↦ u i ^ l i * log (u i)) F (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    have hc := ((tendsto_log_mul_rpow_nhdsGT_zero (half_pos ha)).comp hu).norm
    rw [norm_zero] at hc
    refine squeeze_zero' (.of_forall fun _ ↦ norm_nonneg _) ?_ hc
    filter_upwards [hu.eventually self_mem_nhdsWithin,
      ht.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1)),
      hl.eventually (lt_mem_nhds (half_lt_self ha))] with i hi hj hk
    simp only [Function.comp_apply, Real.norm_eq_abs, abs_mul,
      abs_of_nonneg (rpow_nonneg (le_of_lt hi) _)]
    rw [mul_comm]
    exact mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hi hj.le hk.le) (abs_nonneg _)
  refine ⟨hq, fun i ↦ l i * u i ^ (l i - 1) * log (u i) + u i ^ l i * (u i)⁻¹, ?_, ?_⟩
  · filter_upwards [hu.eventually self_mem_nhdsWithin] with i hi
    exact (hasDerivAt_rpow_const (.inl (ne_of_gt hi))).mul (hasDerivAt_log (ne_of_gt hi))
  · have h := (hl.mul hq).add hp
    rw [mul_zero, add_zero] at h
    apply h.congr'
    filter_upwards [hu.eventually self_mem_nhdsWithin] with i hi
    rw [rpow_sub_one (ne_of_gt hi)]
    field_simp [ne_of_gt hi]

private theorem Flat.v_log_secant (hu : Tendsto u F (𝓝[>] 0)) :
    Flat F u (fun _ t ↦ log (1-t) / t) (-1) := by
  have ht := (tendsto_nhdsWithin_iff.mp hu).1
  have hv := tendsto_const_nhds (x:=(1:ℝ)) |>.sub ht
  rw [sub_zero] at hv
  have hd (x : ℝ) (hx : 1-x ≠ 0) :
      HasDerivAt (fun t : ℝ ↦ log (1-t)) (-1 / (1-x)) x := by
    have h : HasDerivAt (fun t : ℝ ↦ 1-t) (-1) x := by
      simpa [Pi.sub_def] using (hasDerivAt_const x (1:ℝ)).sub (hasDerivAt_id x)
    exact h.log hx
  have h0 : HasDerivAt (fun t : ℝ ↦ log (1-t)) (-1) 0 := by simpa using hd 0 (by norm_num)
  have hs : Tendsto (fun i ↦ log (1-u i) / u i) F (𝓝 (-1)) := by
    simpa [Function.comp_def, smul_eq_mul, div_eq_mul_inv, mul_comm] using
      h0.tendsto_slope_zero_right.comp hu
  refine ⟨hs, fun i ↦ (-1/(1-u i) * u i - log (1-u i)*1) / (u i)^2, ?_, ?_⟩
  · filter_upwards [hu.eventually self_mem_nhdsWithin, hv.eventually_ne one_ne_zero] with i hi hj
    exact (hd (u i) hj).div (hasDerivAt_id _) (ne_of_gt hi)
  · have h := ((tendsto_const_nhds (x:=(-1:ℝ))).div hv one_ne_zero).sub hs
    rw [div_one, sub_self] at h
    apply h.congr'
    filter_upwards [hu.eventually self_mem_nhdsWithin] with i hi
    simp only [Pi.div_apply]
    field_simp [ne_of_gt hi]

private theorem shape_score_remainder {s t : ℝ} (hs : 0 < s) (ht : t ∈ Ioo (0 : ℝ) 1) :
    let w := t^(1-s)
    let c := (1-t)^(s-1)
    let b := (1-t)^(s-2)
    let d := 1 + w*c
    let m := w * (log (1-t) / t)
    let p := w * log t
    fixedEndpointShapeScore s t + 1/s + log t/s =
      (p*c - c*t*m)/d - (s-1)/s *
        ((c + d*c + t*b)*p + (1-t*w*b)*(m*(1-t)^s))/(d*d) := by
  intro w c b d m p
  have hu := ht.1
  have hv := sub_pos.mpr ht.2
  have hw : 0 < w := rpow_pos_of_pos hu _
  have hc : 0 < c := rpow_pos_of_pos hv _
  have hd : 0 < d := by unfold d; positivity
  have hn : t^(s-1) = 1/w := by
    rw [show s-1 = -(1-s) by ring, rpow_neg hu.le, one_div]
  have hq : t^(s-2) = (1/w)/t := by
    rw [show s-2 = s-1-1 by ring, rpow_sub_one hu.ne', hn]
  have hr : t^s = t/w := by
    rw [show s = 1 - (1-s) by ring, rpow_sub hu, rpow_one]
  have hD : jumpWeightDenom s t = d/w := by
    unfold jumpWeightDenom
    rw [hn]
    change 1/w + c = _
    unfold d
    field_simp
  unfold fixedEndpointShapeScore shapeLogWeight jumpWeightSlope shapeVelocity
  rw [hD, hq, hn, hr]
  change -1/s - (1/w * log t + c * log (1-t)) / (d/w) +
      (s-1) * (1/w/t-b) * (t/w * log t - (1-t)^s * log (1-t)) /
        (s*(d/w)^2) + 1/s + log t/s = _
  unfold p m
  field_simp
  unfold d
  ring

private theorem shape_score_flat (hu : Tendsto u F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a))
    (ha : 0 < a) (ha' : a < 1) :
    Flat F u (fun i t ↦ fixedEndpointShapeScore (l i) t + 1/l i + log t/l i) 0 := by
  have ht := (tendsto_nhdsWithin_iff.mp hu).1
  have hu' : Flat F u (fun _ t ↦ t) 0 :=
    ⟨ht, fun _ ↦ 1, .of_forall fun _ ↦ hasDerivAt_id _, by simpa using ht⟩
  have h1 : Flat F u (fun _ _ ↦ 1) 1 := Flat.const tendsto_const_nhds
  have hκ : Flat F u (fun i _ ↦ (l i - 1)/l i) ((a-1)/a) :=
    Flat.const ((hl.sub_const 1).div hl ha.ne')
  have hw := Flat.u_rpow hu (tendsto_const_nhds.sub hl) (sub_pos.mpr ha')
  have hp := Flat.u_rpow_log hu (tendsto_const_nhds.sub hl) (sub_pos.mpr ha')
  have hc := Flat.v_rpow hu (hl.sub_const 1)
  have hb := Flat.v_rpow hu (hl.sub_const 2)
  have hd := h1.add (hw.mul hc)
  have hm := hw.mul (Flat.v_log_secant hu)
  have hA := ((hp.mul hc).sub ((hc.mul hu').mul hm)).div hd (by norm_num)
  have hB := (((hc.add (hd.mul hc)).add (hu'.mul hb)).mul hp).add
    ((h1.sub ((hu'.mul hw).mul hb)).mul (hm.mul (Flat.v_rpow hu hl)))
  have h := hA.sub ((hκ.mul hB).div (hd.mul hd) (by norm_num))
  simp only [zero_mul, mul_zero, add_zero, sub_zero, zero_div] at h
  obtain ⟨ht', d, hd', hd''⟩ := h
  have hs := hl.eventually (Ioi_mem_nhds ha)
  have huI := (hu.eventually self_mem_nhdsWithin).and (ht.eventually (Iio_mem_nhds
    (by norm_num : (0 : ℝ)<1)))
  refine ⟨?_, d, ?_, hd''⟩
  · apply ht'.congr'
    filter_upwards [hs,huI] with i hi hj using (shape_score_remainder hi hj).symm
  · filter_upwards [hs,huI,hd'] with i hi hj hk
    apply hk.congr_of_eventuallyEq
    filter_upwards [Ioo_mem_nhds hj.1 hj.2] with t ht using shape_score_remainder hi ht

variable {x : ι → ℝ}

private theorem edge_quantile (hl : Tendsto l F (𝓝 a)) (ha : a < 1)
    (hl0 : ∀ i, 0 < l i) (hx : Tendsto x F (𝓝[>] 0)) :
    let q := fun i ↦ subuniformQuantileLevel (l i) (hl0 i) (x i)
    Tendsto q F (𝓝[>] 0) ∧ Tendsto (fun i ↦ x i / q i ^ l i) F (𝓝 1) := by
  intro q
  have hx' := (tendsto_nhdsWithin_iff.mp hx).1
  have hI : ∀ᶠ i in F, x i ∈ Ioo (0 : ℝ) 2 :=
    (hx.eventually self_mem_nhdsWithin).and (hx'.eventually (Iio_mem_nhds (by norm_num)))
  have he : ∀ᶠ i in F, q i ∈ Ioo (0 : ℝ) 1 ∧ q i ≤ q i ^ l i ∧
      q i ^ l i ≤ x i ∧ x i ≤ q i ^ l i + q i := by
    filter_upwards [hI, hl.eventually (Iio_mem_nhds ha)] with i hi hj
    obtain ⟨hu, h⟩ := subuniform_quantile_inverse (hl0 i) hi
    change q i ∈ Ioo (0 : ℝ) 1 at hu
    change physical (subuniformParam (l i)) (q i) = x i at h
    rw [subuniform_physical_formula (hl0 i)] at h
    have hv := sub_pos.mpr hu.2
    have hv' : 1 - q i ≤ 1 := by linarith [hu.1]
    have hq : q i ≤ q i ^ l i := by
      simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (le_of_lt hj)
    have hq' : 1 - q i ≤ (1-q i) ^ l i := by
      simpa using rpow_le_rpow_of_exponent_ge hv hv' (le_of_lt hj)
    have hq'' : (1-q i) ^ l i ≤ 1 := rpow_le_one hv.le hv' (hl0 i).le
    exact ⟨hu, hq, by linarith, by linarith⟩
  have hq : Tendsto q F (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, he.mono fun i hi ↦ hi.1.1⟩
    exact squeeze_zero' (he.mono fun i hi ↦ hi.1.1.le)
      (he.mono fun i hi ↦ hi.2.1.trans hi.2.2.1) hx'
  refine ⟨hq, ?_⟩
  have hw := (Flat.u_rpow hq (tendsto_const_nhds.sub hl) (sub_pos.mpr ha)).1
  have h := (tendsto_const_nhds (x:=(1:ℝ))).add hw
  rw [add_zero] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h ?_ ?_
  · filter_upwards [he] with i hi using (one_le_div (rpow_pos_of_pos hi.1.1 _)).mpr hi.2.2.1
  · filter_upwards [he] with i hi
    rw [rpow_sub hi.1.1, rpow_one]
    apply (div_le_iff₀ (rpow_pos_of_pos hi.1.1 _)).mpr
    rw [add_mul, one_mul, div_mul_cancel₀ _ (rpow_pos_of_pos hi.1.1 _).ne']
    exact hi.2.2.2

private theorem edge_jacobian (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) (ha' : a < 1)
    (hl0 : ∀ i, 0 < l i) (hx : Tendsto x F (𝓝[>] 0)) :
    let q := fun i ↦ subuniformQuantileLevel (l i) (hl0 i) (x i)
    Tendsto (fun i ↦ x i / (l i * jumpWeightDenom (l i) (q i)) / q i) F (𝓝 (1/a)) := by
  intro q
  obtain ⟨hq, hr⟩ := edge_quantile hl ha' hl0 hx
  have hw := (Flat.u_rpow hq (tendsto_const_nhds.sub hl) (sub_pos.mpr ha')).1
  have hc := (Flat.v_rpow hq (hl.sub_const 1)).1
  have hd := hl.mul (tendsto_const_nhds (x:=(1:ℝ)) |>.add (hw.mul hc))
  rw [zero_mul, add_zero, mul_one] at hd
  apply (hr.div hd ha.ne').congr'
  filter_upwards [hq.eventually self_mem_nhdsWithin] with i hi
  change 0 < q i at hi
  change (x i / q i ^ l i) / (l i * (1 + q i ^ (1-l i) * (1-q i) ^ (l i-1))) = _
  rw [rpow_sub hi, rpow_one, jumpWeightDenom, rpow_sub_one hi.ne']
  generalize hp : q i ^ l i = p
  have hp' : 0 < p := hp ▸ rpow_pos_of_pos hi _
  simp only [div_eq_mul_inv]
  field_simp

/-- Joint boundary limits for the actual physical fixed-endpoint shape score
and its mixed derivative. The shape sequence may approach the truth from
either side, at any speed relative to the distance to the endpoint. -/
theorem left_shape_limits (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) (ha' : a < 1)
    (hl0 : ∀ i, 0 < l i) (hx : Tendsto x F (𝓝[>] 0)) :
    Tendsto (fun i ↦ physicalFixedEndpointShapeScore (l i) (hl0 i) (x i) +
      1/l i + log (x i)/(l i)^2) F (𝓝 0) ∧
    Tendsto (fun i ↦ x i * deriv (physicalFixedEndpointShapeScore (l i) (hl0 i)) (x i))
      F (𝓝 (-1/a^2)) := by
  let q := fun i ↦ subuniformQuantileLevel (l i) (hl0 i) (x i)
  obtain ⟨hq, hr⟩ := edge_quantile hl ha' hl0 hx
  obtain ⟨hg, d, hd, hd'⟩ := shape_score_flat hq hl ha ha'
  constructor
  · have h := hg.add ((hr.log one_ne_zero).div (hl.pow 2) (pow_ne_zero _ ha.ne'))
    rw [log_one, zero_div, add_zero] at h
    apply h.congr'
    filter_upwards [hq.eventually self_mem_nhdsWithin,
      hx.eventually self_mem_nhdsWithin] with i hi hj
    change fixedEndpointShapeScore (l i) (q i) + 1/l i + log (q i)/l i +
      log (x i / q i ^ l i)/(l i)^2 = fixedEndpointShapeScore (l i) (q i) + _
        + log (x i)/(l i)^2
    rw [log_div (ne_of_gt hj) (rpow_pos_of_pos hi _).ne', log_rpow hi]
    field_simp [(hl0 i).ne']
    ring
  · have h := (hd'.sub (tendsto_const_nhds.div hl ha.ne' (a:=1))).mul
      (edge_jacobian hl ha ha' hl0 hx)
    rw [show (0 - 1/a) * (1/a) = -1/a^2 by ring] at h
    apply h.congr'
    filter_upwards [hd, hq.eventually self_mem_nhdsWithin, hx.eventually self_mem_nhdsWithin,
      (tendsto_nhdsWithin_iff.mp hx).1.eventually (Iio_mem_nhds (by norm_num : (0 : ℝ) < 2))]
      with i hi hq' hx' hx''
    have hqpos : 0 < q i := hq'
    have hs : HasDerivAt (fixedEndpointShapeScore (l i))
        (d i - (q i)⁻¹/l i) (q i) := by
      have hsub := (hi.sub ((hasDerivAt_log hqpos.ne').div_const (l i))).sub_const (1/l i)
      exact hsub.congr_of_eventuallyEq (.of_forall fun _ ↦ by simp)
    have hc := hs.comp (x i) (subuniform_inverse_deriv (hl0 i) ⟨hx',hx''⟩)
    change HasDerivAt (physicalFixedEndpointShapeScore (l i) (hl0 i))
      ((d i - (q i)⁻¹/l i) * (1 / (l i * jumpWeightDenom (l i) (q i)))) (x i) at hc
    rw [hc.deriv]
    change (q i * d i - 1/l i) * (x i / (l i * jumpWeightDenom (l i) (q i)) / q i) = _
    field_simp

/-- Reflection keeps the shape score and reverses the mixed derivative. -/
theorem shape_reflect {s y : ℝ} (hs : 0 < s) (hy : y ∈ Ioo (0 : ℝ) 2) :
    physicalFixedEndpointShapeScore s hs (2-y) = physicalFixedEndpointShapeScore s hs y ∧
    deriv (physicalFixedEndpointShapeScore s hs) (2-y) =
      -deriv (physicalFixedEndpointShapeScore s hs) y := by
  have he (z : ℝ) (hz : z ∈ Ioo (0 : ℝ) 2) :
      physicalFixedEndpointShapeScore s hs (2-z) = physicalFixedEndpointShapeScore s hs z := by
    let q := subuniformQuantileLevel s hs z
    obtain ⟨hu, hx⟩ := subuniform_quantile_inverse hs hz
    change q ∈ Ioo (0 : ℝ) 1 at hu
    change physical (subuniformParam s) q = z at hx
    rw [subuniform_physical_formula hs] at hx
    have hq : subuniformQuantileLevel s hs (2-z) = 1-q := by
      apply clampedCDF_graph hs (show 1-q ∈ Icc (0 : ℝ) 1 from
        ⟨sub_nonneg.mpr hu.2.le, sub_le_self _ hu.1.le⟩)
      rw [UnivariateML.LocScaleTukeyLambda.quantile, sub_sub_cancel]
      congr 1
      linarith
    unfold physicalFixedEndpointShapeScore
    rw [hq, fixedEndpointShapeScore_reflect]
  have h : (fun z ↦ physicalFixedEndpointShapeScore s hs (2-z)) =ᶠ[𝓝 y]
      physicalFixedEndpointShapeScore s hs :=
    by filter_upwards [Ioo_mem_nhds hy.1 hy.2] with z hz using he z hz
  have hd := h.deriv_eq
  rw [deriv_comp_const_sub] at hd
  exact ⟨he y hy, neg_eq_iff_eq_neg.mp hd⟩

/-- Same singularity at the upper endpoint, opposite derivative sign. -/
theorem right_shape_limits (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) (ha' : a < 1)
    (hl0 : ∀ i, 0 < l i) (hx : Tendsto x F (𝓝[>] 0)) :
    Tendsto (fun i ↦ physicalFixedEndpointShapeScore (l i) (hl0 i) (2-x i) +
      1/l i + log (x i)/(l i)^2) F (𝓝 0) ∧
    Tendsto (fun i ↦ x i * deriv (physicalFixedEndpointShapeScore (l i) (hl0 i)) (2-x i))
      F (𝓝 (1/a^2)) := by
  obtain ⟨hg, hd⟩ := left_shape_limits hl ha ha' hl0 hx
  have hI : ∀ᶠ i in F, x i ∈ Ioo (0 : ℝ) 2 :=
    (hx.eventually self_mem_nhdsWithin).and
      ((tendsto_nhdsWithin_iff.mp hx).1.eventually (Iio_mem_nhds (by norm_num)))
  constructor
  · apply hg.congr'
    filter_upwards [hI] with i hi
    rw [(shape_reflect (hl0 i) hi).1]
  · have h := hd.neg
    rw [neg_div, neg_neg] at h
    apply h.congr'
    filter_upwards [hI] with i hi
    rw [(shape_reflect (hl0 i) hi).2, mul_neg]

private theorem shape_contDiff {s t : ℝ} (hs : 0 < s) (ht : t ∈ Ioo (0 : ℝ) 1) :
    ContDiffAt ℝ 1 (Function.uncurry fixedEndpointShapeScore) (s,t) := by
  have hv := sub_pos.mpr ht.2
  have hu := ht.1
  have hd := jumpWeightDenom_pos (l:=s) ht
  unfold Function.uncurry fixedEndpointShapeScore shapeVelocity shapeLogWeight
    jumpWeightSlope jumpWeightDenom
  unfold jumpWeightDenom at hd
  fun_prop (disch := first | positivity | simp_all)

private theorem shape_deriv_continuous {s t : ℝ} (hs : 0 < s) (ht : t ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun p : ℝ × ℝ ↦ deriv (fixedEndpointShapeScore p.1) p.2) (s,t) := by
  let G (q : ℝ × ℝ) := fixedEndpointShapeScore q.1
  have hg : ContDiffAt ℝ 1 (Function.uncurry G) ((s,t),t) :=
    (shape_contDiff hs ht).comp ((s,t),t) (f := fun y : (ℝ × ℝ) × ℝ ↦ (y.1.1,y.2)) (by fun_prop)
  exact ((hg.fderiv (g := Prod.snd) contDiffAt_snd (show 0 + 1 ≤ 1 by norm_num)).clm_apply
    contDiffAt_const).continuousAt

private noncomputable def envelope (s : ℝ) (hs : 0 < s) (y : ℝ) :=
  |physicalFixedEndpointShapeScore s hs y + 1/s + log y/s^2| +
    |y * deriv (physicalFixedEndpointShapeScore s hs) y|

private theorem envelope_limit (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) (ha' : a < 1)
    (hl0 : ∀ i, 0 < l i) (hx : ∀ i, x i ∈ Ioc (0 : ℝ) 1)
    (hu : Tendsto (fun i ↦ subuniformQuantileLevel (l i) (hl0 i) (x i)) F (𝓝 b))
    (hb : b ∈ Icc (0 : ℝ) 1) [F.NeBot] :
    ∃ w, Tendsto (fun i ↦ envelope (l i) (hl0 i) (x i)) F (𝓝 w) := by
  let q := fun i ↦ subuniformQuantileLevel (l i) (hl0 i) (x i)
  have hx' (i) : x i ∈ Ioo (0 : ℝ) 2 := ⟨(hx i).1, (hx i).2.trans_lt (by norm_num)⟩
  have hq (i) : q i ∈ Ioo (0 : ℝ) 1 := (subuniform_quantile_inverse (hl0 i) (hx' i)).1
  have hy : Tendsto x F (𝓝 (b^a+1-(1-b)^a)) := by
    apply (((hu.rpow hl (.inr ha)).add_const 1).sub
      ((tendsto_const_nhds.sub hu).rpow hl (.inr ha))).congr
    intro i
    rw [← subuniform_physical_formula (hl0 i)]
    exact (subuniform_quantile_inverse (hl0 i) (hx' i)).2
  have h1 : b < 1 := by
    have h := le_of_tendsto hy (.of_forall fun i ↦ (hx i).2)
    rcases hb.2.eq_or_lt with h'|h'
    · rw [h', one_rpow, sub_self, zero_rpow ha.ne'] at h
      linarith
    · exact h'
  rcases hb.1.eq_or_lt with h0|h0
  · rw [← h0, zero_rpow ha.ne', sub_zero, one_rpow, zero_add, sub_self] at hy
    obtain ⟨hg, hd⟩ := left_shape_limits hl ha ha' hl0
      (show Tendsto x F (𝓝[>] 0) from tendsto_nhdsWithin_iff.mpr
        ⟨hy, .of_forall fun i ↦ (hx i).1⟩)
    exact ⟨_, hg.abs.add hd.abs⟩
  have hpos : 0 < b^a+1-(1-b)^a := by
    linarith [rpow_pos_of_pos h0 a, rpow_le_one (sub_pos.mpr h1).le
      (sub_le_self (1:ℝ) h0.le) ha.le]
  have H := hl.prodMk_nhds hu
  have hg := ((shape_contDiff ha ⟨h0,h1⟩).continuousAt.tendsto.comp H).add
    ((tendsto_const_nhds (x:=(1:ℝ))).div hl ha.ne')
  have hg' := hg.add ((hy.log hpos.ne').div (hl.pow 2) (pow_ne_zero _ ha.ne'))
  have hd := (shape_deriv_continuous ha ⟨h0,h1⟩).tendsto.comp H
  have hD : Tendsto (fun i ↦ jumpWeightDenom (l i) (q i)) F (𝓝 (jumpWeightDenom a b)) :=
    (hu.rpow (hl.sub_const 1) (.inl h0.ne')).add
      ((tendsto_const_nhds.sub hu).rpow (hl.sub_const 1) (.inl (sub_pos.mpr h1).ne'))
  have hj := (tendsto_const_nhds (x:=(1:ℝ))).div (hl.mul hD)
    (mul_pos ha (jumpWeightDenom_pos ⟨h0,h1⟩)).ne'
  refine ⟨_, (hg'.abs.add (hy.mul (hd.mul hj)).abs).congr ?_⟩
  intro i
  have hdiff : DifferentiableAt ℝ (fixedEndpointShapeScore (l i)) (q i) :=
    ((shape_contDiff (hl0 i) (hq i)).differentiableAt (by norm_num)).comp (q i)
      (f:=fun t ↦ (l i,t)) (by fun_prop)
  have hder := hdiff.hasDerivAt.comp (x i) (subuniform_inverse_deriv (hl0 i) (hx' i))
  unfold envelope
  rw [show deriv (physicalFixedEndpointShapeScore (l i) (hl0 i)) (x i) = _ from hder.deriv]
  rfl

private theorem left_envelope {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ s ∈ Icc p r, ∀ hs : 0 < s, ∀ y ∈ Ioc (0 : ℝ) 1, envelope s hs y ≤ C := by
  by_contra! h
  choose l hl hl0 x hx hn using fun n : ℕ ↦ h (n+1) (by positivity)
  let q := fun i ↦ subuniformQuantileLevel (l i) (hl0 i) (x i)
  have hk (i) : (l i, q i) ∈ Icc p r ×ˢ Icc (0 : ℝ) 1 := by
    have hxi : x i ∈ Ioo (0 : ℝ) 2 := ⟨(hx i).1, (hx i).2.trans_lt (by norm_num)⟩
    exact ⟨hl i, Ioo_subset_Icc_self (subuniform_quantile_inverse (hl0 i) hxi).1⟩
  obtain ⟨⟨a,b⟩, hab, f, hf, ht⟩ := (isCompact_Icc.prod isCompact_Icc).tendsto_subseq hk
  obtain ⟨w, hw⟩ := envelope_limit (l:=l ∘ f) (x:=x ∘ f) ht.fst_nhds (hp.trans_le hab.1.1)
    (hab.1.2.trans_lt hr) (fun i ↦ hl0 (f i)) (fun i ↦ hx (f i)) ht.snd_nhds hab.2
  have hlarge : Tendsto (fun i ↦ (f i : ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp hf.tendsto_atTop
  obtain ⟨i, hi, hi'⟩ := ((hlarge.eventually (eventually_gt_atTop w)).and
    (hw.eventually (Iio_mem_nhds (show w < w+1 by linarith)))).exists
  have hi'' : envelope (l (f i)) (hl0 (f i)) (x (f i)) < w+1 := hi'
  linarith [hn (f i)]

/-- One common envelope on every compact shape interval in (0,1), at every
strictly feasible observation. In particular the mixed derivative is bounded
by a constant times the reciprocal of the smaller clearance. -/
theorem uniform_shape_envelope {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ s ∈ Icc p r, ∀ hs : 0 < s, ∀ y ∈ Ioo (0 : ℝ) 2,
      let d := min y (2-y)
      |physicalFixedEndpointShapeScore s hs y + 1/s + log d/s^2| +
        |d * deriv (physicalFixedEndpointShapeScore s hs) y| ≤ C := by
  obtain ⟨C,hC,h⟩ := left_envelope hp hr
  refine ⟨C,hC,?_⟩
  intro s hs hs0 y hy
  dsimp
  rcases le_total y 1 with hle | hge
  · rw [min_eq_left (by linarith : y ≤ 2-y)]
    exact h s hs hs0 y ⟨hy.1,hle⟩
  · have he := h s hs hs0 (2-y) ⟨sub_pos.mpr hy.2,by linarith⟩
    unfold envelope at he
    rw [(shape_reflect hs0 hy).1, (shape_reflect hs0 hy).2, mul_neg, abs_neg] at he
    rw [min_eq_right (by linarith : 2-y ≤ y)]
    exact he

theorem physical_shape_deriv {s z : ℝ} (hs : 0 < s) (hs' : s < 1) (hz : z ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (fun t ↦ log (density z (subuniformParam t)))
      (physicalFixedEndpointShapeScore s hs z) s := by
  obtain ⟨hu, hx⟩ := subuniform_quantile_inverse hs hz
  have he := subuniformFixedEndpoint_score hs hs' hu
  rw [hx] at he
  exact he

theorem physical_shape_differentiable {s z : ℝ} (hs : 0 < s) (hz : z ∈ Ioo (0 : ℝ) 2) :
    DifferentiableAt ℝ (physicalFixedEndpointShapeScore s hs) z := by
  let q := subuniformQuantileLevel s hs z
  have hq : q ∈ Ioo (0 : ℝ) 1 := (subuniform_quantile_inverse hs hz).1
  have hdiff : DifferentiableAt ℝ (fixedEndpointShapeScore s) q :=
    ((shape_contDiff hs hq).differentiableAt (by norm_num)).comp q
      (f:=fun t ↦ (s,t)) (by fun_prop)
  exact hdiff.comp z (subuniform_inverse_deriv hs hz).differentiableAt

/-- The two displacement variables enter via the restandardized observation.
The scale Jacobian cancels from this mixed likelihood difference. -/
theorem shape_interaction {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ s ∈ Icc p r, ∀ t ∈ Icc p r, ∀ δ > 0, ∀ x ∈ Icc δ (2-δ), ∀ y ∈ Icc δ (2-δ),
      |(log (density y (subuniformParam t)) - log (density x (subuniformParam t))) -
       (log (density y (subuniformParam s)) - log (density x (subuniformParam s)))| ≤
        C/δ * |y-x| * |t-s| := by
  obtain ⟨C,hC,h⟩ := uniform_shape_envelope hp hr
  refine ⟨C,hC,?_⟩
  intro s hs t ht δ hδ x hx y hy
  have hI : Icc δ (2-δ) ⊆ Ioo (0 : ℝ) 2 := Icc_subset_Ioo hδ (by linarith)
  let g (a : ℝ) := log (density y (subuniformParam a)) - log (density x (subuniformParam a))
  have hg (a) (ha : a ∈ Icc p r) : HasDerivAt g
      (physicalFixedEndpointShapeScore a (hp.trans_le ha.1) y -
        physicalFixedEndpointShapeScore a (hp.trans_le ha.1) x) a :=
    (physical_shape_deriv (hp.trans_le ha.1) (ha.2.trans_lt hr) (hI hy)).sub
      (physical_shape_deriv (hp.trans_le ha.1) (ha.2.trans_lt hr) (hI hx))
  have hb (a) (ha : a ∈ Icc p r) : ‖deriv g a‖ ≤ C/δ * |y-x| := by
    rw [(hg a ha).deriv, ← Real.norm_eq_abs (y-x)]
    apply (convex_Icc δ (2-δ)).norm_image_sub_le_of_norm_deriv_le
      (fun z hz ↦ physical_shape_differentiable _ (hI hz)) _ hx hy
    intro z hz
    have h' := h a ha (hp.trans_le ha.1) z (hI hz)
    have hd : δ ≤ min z (2-z) := le_min hz.1 (by linarith [hz.2])
    dsimp at h'
    rw [abs_mul, abs_of_pos (hδ.trans_le hd)] at h'
    rw [Real.norm_eq_abs, le_div_iff₀ hδ, mul_comm]
    exact (mul_le_mul_of_nonneg_right hd (abs_nonneg _)).trans
      ((le_add_of_nonneg_left (abs_nonneg _)).trans h')
  simpa only [Real.norm_eq_abs] using (convex_Icc p r).norm_image_sub_le_of_norm_deriv_le
    (f:=g) (fun a ha ↦ (hg a ha).differentiableAt) hb hs ht

/-- Finite-sample uniform bound for the interaction on every common clearance
box. A common distance scale is unnecessary. If the reciprocal clearances
sum to order n, shape changes of order n⁻¹ᐟ² and moves of order o(n⁻¹ᐟ²)
therefore have a negligible interaction. -/
theorem sample_shape_interaction {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ s ∈ Icc p r, ∀ t ∈ Icc p r, ∀ (n : ℕ) (δ x y : Fin n → ℝ) (K : ℝ),
      (∀ i, 0 < δ i) → (∀ i, x i ∈ Icc (δ i) (2-δ i)) → (∀ i, y i ∈ Icc (δ i) (2-δ i)) →
      (∀ i, |y i - x i| ≤ K) →
      |∑ i, ((log (density (y i) (subuniformParam t)) - log (density (x i) (subuniformParam t))) -
        (log (density (y i) (subuniformParam s)) - log (density (x i) (subuniformParam s))))| ≤
        C * K * |t-s| * ∑ i, (δ i)⁻¹ := by
  obtain ⟨C,hC,h⟩ := shape_interaction hp hr
  refine ⟨C,hC,?_⟩
  intro s hs t ht n δ x y K hδ hx hy hK
  rw [Finset.mul_sum]
  refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦ ?_)
  apply (h s hs t ht (δ i) (hδ i) (x i) (hx i) (y i) (hy i)).trans
  calc
    _ ≤ C/δ i * K * |t-s| := mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_left (hK i) (div_nonneg hC.le (hδ i).le)) (abs_nonneg _)
    _ = _ := by ring

/-- Exact likelihood interaction for the left and right outward displacements.
At scale ratio b each standardized observation moves by a convex combination
of the two signed displacements, divided by b. -/
theorem two_endpoint_interaction {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ s ∈ Icc p r, ∀ t ∈ Icc p r, ∀ (n : ℕ) (x : Fin n → ℝ) (L R c : ℝ),
      let b := 1 + (L+R)/2
      let y := fun i ↦ (x i + L)/b
      1/2 ≤ b → b ≤ 2 → 0 < c → c ≤ 1 →
      (∀ i, x i ∈ Ioo (0 : ℝ) 2) → (∀ i, c * x i ≤ x i + L) →
      (∀ i, c * (2-x i) ≤ 2-x i + R) →
      |∑ i, ((log (density (y i) (subuniformParam t)) - log (density (x i) (subuniformParam t))) -
        (log (density (y i) (subuniformParam s)) - log (density (x i) (subuniformParam s))))| ≤
        C/c * max |L| |R| * |t-s| * ∑ i, (min (x i) (2-x i))⁻¹ := by
  obtain ⟨C,hC,h⟩ := sample_shape_interaction hp hr
  refine ⟨4*C,by positivity,?_⟩
  intro s hs t ht n x L R c b y hb hb' hc hc' hx hL hR
  let d := fun i ↦ min (x i) (2-x i)
  let δ := fun i ↦ c/2 * d i
  let m := max |L| |R|
  have hb0 : 0 < b := by linarith
  have hd (i) : 0 < d i := lt_min (hx i).1 (sub_pos.mpr (hx i).2)
  have hδ (i) : 0 < δ i := mul_pos (by positivity) (hd i)
  have hx' (i) : x i ∈ Icc (δ i) (2-δ i) := by
    have hle : δ i ≤ d i := mul_le_of_le_one_left (hd i).le (by linarith)
    exact ⟨hle.trans (min_le_left _ _), by linarith [hle.trans (min_le_right _ _)]⟩
  have hy (i) : y i ∈ Icc (δ i) (2-δ i) := by
    have hle : δ i * b ≤ c * d i := by
      apply (mul_le_mul_of_nonneg_left hb' (hδ i).le).trans_eq
      unfold δ
      ring
    constructor
    · exact (le_div_iff₀ hb0).mpr
        (hle.trans ((mul_le_mul_of_nonneg_left (min_le_left _ _) hc.le).trans (hL i)))
    · apply (div_le_iff₀ hb0).mpr
      have hh := hle.trans ((mul_le_mul_of_nonneg_left (min_le_right _ _) hc.le).trans (hR i))
      linarith [show 2*b = 2+L+R by unfold b; ring]
  have hm : 0 ≤ m := (abs_nonneg _).trans (le_max_left _ _)
  have hmL : -m ≤ L ∧ L ≤ m := abs_le.mp (le_max_left _ _)
  have hmR : -m ≤ R ∧ R ≤ m := abs_le.mp (le_max_right _ _)
  have hK (i) : |y i - x i| ≤ 2*m := by
    have he : y i - x i = ((2-x i)*L - x i*R)/(2*b) := by
      unfold y
      field_simp
      unfold b
      ring
    rw [he, abs_div, abs_of_pos (by positivity : 0 < 2*b)]
    apply (div_le_iff₀ (by positivity : 0 < 2*b)).mpr
    have hi := (hx i).1.le
    have hj := (sub_pos.mpr (hx i).2).le
    have hmb := mul_le_mul_of_nonneg_left hb hm
    apply abs_le.mpr
    constructor
    · linarith [mul_le_mul_of_nonneg_left hmL.1 hj, mul_le_mul_of_nonneg_left hmR.2 hi]
    · linarith [mul_le_mul_of_nonneg_left hmL.2 hj, mul_le_mul_of_nonneg_left hmR.1 hi]
  apply (h s hs t ht n δ x y (2*m) hδ hx' hy hK).trans_eq
  change C * (2*m) * |t-s| * ∑ i, (c/2 * d i)⁻¹ = 4*C/c * m * |t-s| * ∑ i, (d i)⁻¹
  simp_rw [mul_inv, ← Finset.mul_sum]
  field_simp
  ring

open MeasureTheory in
/-- Uniform decoupling on every box with a common clearance ratio. The
fast and slow rates need only have product larger than the sample size:
the bound on n times the product of the two displacements tends to zero.
In particular this includes both critical and fractional endpoint rates. -/
theorem two_endpoint_interaction_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p r s c : ℝ} (hp : 0 < p) (hr : r < 1) (hs : s ∈ Icc p r)
    (hc : 0 < c) (hc' : c ≤ 1) (sample : IIDSample P (law (subuniformParam s)))
    {w : ℕ → ℝ} (hw : Tendsto w atTop (𝓝 0)) :
    ∀ᵐ ω ∂P, ∀ ε > 0, ∀ᶠ n : ℕ in atTop, ∀ t ∈ Icc p r, ∀ L R : ℝ,
      let b := 1 + (L+R)/2
      let x := fun i : Fin n ↦ sample.obs i ω
      let y := fun i ↦ (x i + L)/b
      1/2 ≤ b → b ≤ 2 → (n : ℝ) * max |L| |R| * |t-s| ≤ w n →
      (∀ i, c * x i ≤ x i + L) → (∀ i, c * (2-x i) ≤ 2-x i + R) →
      |∑ i, ((log (density (y i) (subuniformParam t)) - log (density (x i) (subuniformParam t))) -
        (log (density (y i) (subuniformParam s)) - log (density (x i) (subuniformParam s))))| <
        ε := by
  let f := fun z ↦ (nearestEdge z)⁻¹
  have hs0 := hp.trans_le hs.1
  have hs1 := hs.2.trans_lt hr
  let := boundedCap_probability hs1 (subuniformParam_cap hs0 hs1)
  have he := foldedEdge_law hs0 hs1
  have hi : Integrable f (law (subuniformParam s)) := by
    have h : ((1 : ℕ) : ℝ) < 1/s := by rw [Nat.cast_one, lt_div_iff₀ hs0, one_mul]; exact hs1
    have hinv : Integrable (fun z : ℝ ↦ z⁻¹) ((law (subuniformParam s)).map nearestEdge) := by
      simpa only [pow_one] using Edge.inverse_moment_integrable he.1 he.2 1 h
    exact (integrable_map_measure (by fun_prop) nearestEdge_measurable.aemeasurable).mp hinv
  have hX : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω ∈ Ioo (0 : ℝ) 2 := by
    apply ae_all_iff.mpr
    intro i
    exact ((sample.law i).ae_iff (p:=fun z ↦ z ∈ Ioo (0 : ℝ) 2) measurableSet_Ioo.mem).mpr
      (subuniform_support hs0 hs1)
  obtain ⟨C,hC,h⟩ := two_endpoint_interaction hp hr
  filter_upwards [sample.empiricalMean_tendsto_ae nearestEdge_measurable.inv hi, hX] with ω hω hx
  intro ε hε
  have hsmall := (hw.const_mul (C/c)).mul hω.abs
  rw [mul_zero, zero_mul] at hsmall
  filter_upwards [hsmall.eventually (Iio_mem_nhds hε), eventually_gt_atTop 0] with n hn hn'
  intro t ht L R b x y hb hb' hw' hL hR
  apply (h s hs t ht n x L R c hb hb' hc hc' (fun i ↦ hx i) hL hR).trans_lt
  apply lt_of_le_of_lt _ hn
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  calc
    _ = C/c * (n * max |L| |R| * |t-s|) * empiricalMean sample f n ω := by
      unfold empiricalMean
      rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range (fun i ↦ f (sample.obs i ω))]
      change C/c * max |L| |R| * |t-s| * ∑ i, f (x i) =
        C/c * (n * max |L| |R| * |t-s|) * ((n : ℝ)⁻¹ * ∑ i, f (x i))
      field_simp
    _ ≤ C/c * w n * |empiricalMean sample f n ω| :=
      mul_le_mul (mul_le_mul_of_nonneg_left hw' (by positivity)) (le_abs_self _)
        (by
          unfold empiricalMean
          rw [smul_eq_mul]
          apply mul_nonneg (by positivity)
          apply Finset.sum_nonneg
          intro i _
          exact inv_nonneg.mpr (nearestEdge_bounds (hx i)).1)
        (mul_nonneg (by positivity) (le_trans (by positivity) hw'))

end MovingShape
end Asymptotics.TukeyLambdaRegular
end
