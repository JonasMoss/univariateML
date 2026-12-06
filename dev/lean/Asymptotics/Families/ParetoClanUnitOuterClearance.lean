module

public import Asymptotics.Families.ParetoClanUnitNegativeBranch
public import Asymptotics.Families.ParetoClanUnitJointBounds
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.ParetoClanUnitOuterClearance
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore ParetoClanUnitJointContrast
open ParetoClanUnitJointProfile ParetoClanUnitJointBounds
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

set_option maxHeartbeats 400000 in
/-- At unit exponent the infinite inverse mean is harmless after the
extra root-n factor in the endpoint score. -/
theorem inverse_mean_negligible {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (s : IIDSample P (distanceLaw p)) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {w | ε≤(sqrt (n:ℝ))⁻¹*empiricalMean s (fun x ↦ x⁻¹) n w}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  let he := ParetoClanFractionalScore.edge_law hp
  let hd := ParetoClanFractionalScore.edge_density hp
  let c := ParetoClanFractionalScore.cdfCoefficient p
  have hc : 0<c := he.coefficient_pos
  have hi : Integrable (fun x : ℝ ↦ x^(-(3/4:ℝ))) (distanceLaw p) :=
    SupportFractionalInverseMoment.integrable_rpow_neg he hd (by norm_num : 0≤(3/4:ℝ))
      (by change (3/4:ℝ)<p 0*p 1; rw [ha]; norm_num)
  let f (x : ℝ) := x^(-(3/4:ℝ))
  have hfm : Measurable f := by unfold f; fun_prop
  let K := (∫ x,f x ∂distanceLaw p)+1
  have hK : 0<K := by
    have H : 0≤∫ x,f x ∂distanceLaw p :=
      integral_nonneg_of_ae (he.distance_pos.mono fun x hx ↦ rpow_nonneg hx.le _)
    dsimp [K]; linarith
  have hLL : Tendsto (fun n ↦ P {w | K<empiricalMean s f n w}) atTop (𝓝 0) := by
    have H : Tendsto (fun n ↦ P ({w | empiricalMean s f n w≤K}ᶜ)) atTop (𝓝 0) := by
      apply nullEvent_failure
      · intro n
        apply nullMeasurableSet_le _ aemeasurable_const
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hfm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      · filter_upwards [s.empiricalMean_tendsto_ae hfm hi] with w hw
        exact (hw.eventually (Iio_mem_nhds (show (∫ x,f x ∂distanceLaw p)<K by dsimp [K]; linarith))).mono fun _ h ↦ h.le
    simpa only [compl_setOf,not_le] using H
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨η',hη',hη''⟩ : ∃ η' : ℝ,0<η' ∧ ENNReal.ofReal η'+ENNReal.ofReal η'<η := by
    by_cases h : η=⊤
    · exact ⟨1,one_pos,by simp [h]⟩
    · refine ⟨η.toReal/3,by positivity [ENNReal.toReal_pos hη.ne' h],?_⟩
      rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
      calc
        _ < ENNReal.ofReal η.toReal := (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos hη.ne' h)).mpr (by linarith [ENNReal.toReal_pos hη.ne' h])
        _ = η := ENNReal.ofReal_toReal h
  let l := η'/2
  have hl : 0<l := half_pos hη'
  let b := l/c
  have hb : 0<b := div_pos hl hc
  have hsmall := (Edge.scaled_tail he l hl).eventually
    (Iio_mem_nhds (show l^(ParetoClanFractionalScore.exponent p)<η' by
      rw [show ParetoClanFractionalScore.exponent p=1 from ha,rpow_one]; dsimp [l]; linarith))
  have hpow : Tendsto (fun n : ℕ ↦ (n:ℝ)^(-(1/4:ℝ))) atTop (𝓝 0) :=
    (tendsto_rpow_neg_atTop (by norm_num : (1/4:ℝ)>0)).comp tendsto_natCast_atTop_atTop
  have hDet : Tendsto (fun n : ℕ ↦ K*b^(-(1/4:ℝ))*(n:ℝ)^(-(1/4:ℝ))) atTop (𝓝 0) := by
    simpa only [mul_zero] using hpow.const_mul (K*b^(-(1/4:ℝ)))
  filter_upwards [SupportEdgeSpacing.small_minimum_bound he s hl,hsmall,
    hLL.eventually (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hη')),
    hDet.eventually (Iio_mem_nhds hε),eventually_gt_atTop (0:ℕ)] with n hMin hSm hLLn hD hn
  let A := {w | Edge.scale c (ParetoClanFractionalScore.exponent p) n*Threshold.sampleMin s n w≤l}
  let B := {w | K<empiricalMean s f n w}
  have hA : P A<ENNReal.ofReal η' := by
    apply (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mp
    rw [ENNReal.toReal_ofReal hη'.le]
    exact hMin.trans_lt hSm
  have hB : P B<ENNReal.ofReal η' := hLLn
  have hsub : {w | ε≤(sqrt (n:ℝ))⁻¹*empiricalMean s (fun x ↦ x⁻¹) n w}⊆A∪B := by
    intro w hw
    by_contra hbad
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hm : b/n<Threshold.sampleMin s n w := by
      have H : l<Edge.scale c (ParetoClanFractionalScore.exponent p) n*Threshold.sampleMin s n w :=
        lt_of_not_ge fun h ↦ hbad (Or.inl h)
      rw [Edge.scale,show ParetoClanFractionalScore.exponent p=1 from ha,inv_one,rpow_one] at H
      apply (div_lt_iff₀ hn').mpr
      have H' := (div_lt_iff₀ hc).mpr (show l<((n:ℝ)*Threshold.sampleMin s n w)*c by linarith)
      dsimp [b]
      linarith
    have hobs (i : Fin n) : b/n<s.obs i w := hm.trans_le (by
      have H := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)
      rw [← Threshold.sampleMin_eq_fin s hn] at H
      exact H.1 i)
    have hbound (i : Fin n) : (s.obs i w)⁻¹≤(b/n)^(-(1/4:ℝ))*f (s.obs i w) := by
      have hx : 0<s.obs i w := (div_pos hb hn').trans (hobs i)
      have H := Real.rpow_le_rpow_of_nonpos (div_pos hb hn') (hobs i).le (by norm_num : -(1/4:ℝ)≤0)
      have he : (s.obs i w)⁻¹=(s.obs i w)^(-(1/4:ℝ))*f (s.obs i w) := by
        unfold f
        rw [← rpow_add hx,show -(1/4:ℝ)+ -(3/4:ℝ)= -1 by norm_num,rpow_neg_one]
      rw [he]
      exact mul_le_mul_of_nonneg_right H (rpow_nonneg hx.le _)
    have hmean : empiricalMean s (fun x ↦ x⁻¹) n w≤(b/n)^(-(1/4:ℝ))*empiricalMean s f n w := by
      unfold empiricalMean
      rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹) n,
        ← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ f (s.obs i w)) n]
      have H := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hbound i))
        (inv_nonneg.mpr hn'.le)
      rw [← Finset.mul_sum] at H
      simp only [smul_eq_mul]
      linarith [show (n:ℝ)⁻¹*((b/n)^(-(1/4:ℝ))*∑ i : Fin n,f (s.obs i w))=
        (b/n)^(-(1/4:ℝ))*((n:ℝ)⁻¹*∑ i : Fin n,f (s.obs i w)) by ring]
    have hK' : empiricalMean s f n w≤K := le_of_not_gt fun h ↦ hbad (Or.inr h)
    have H := mul_le_mul_of_nonneg_left (hmean.trans (mul_le_mul_of_nonneg_left hK' (rpow_nonneg (div_nonneg hb.le hn'.le) _)))
      (inv_nonneg.mpr (sqrt_nonneg (n:ℝ)))
    have he : (sqrt (n:ℝ))⁻¹*((b/n)^(-(1/4:ℝ))*K)=K*b^(-(1/4:ℝ))*(n:ℝ)^(-(1/4:ℝ)) := by
      rw [div_rpow hb.le hn'.le,Real.sqrt_eq_rpow,← rpow_neg hn'.le]
      rw [show b^(-(1/4:ℝ))/(n:ℝ)^(-(1/4:ℝ)) =
        b^(-(1/4:ℝ))*(n:ℝ)^(-(-(1/4:ℝ))) by rw [div_eq_mul_inv, ← rpow_neg hn'.le (-(1/4:ℝ))]]
      change (n:ℝ)^(-(1/2:ℝ))*(b^(-(1/4:ℝ))*(n:ℝ)^(-(-(1/4:ℝ)))*K)=_
      calc
        _ = K*b^(-(1/4:ℝ))*((n:ℝ)^(-(1/2:ℝ))*(n:ℝ)^(-(-(1/4:ℝ)))) := by ring
        _ = _ := by rw [← rpow_add hn',show -(1/2:ℝ)+ -(-(1/4:ℝ))= -(1/4:ℝ) by norm_num]
    rw [he] at H
    exact (not_lt_of_ge hw) (H.trans_lt hD)
  exact ((measure_mono hsub).trans (measure_union_le _ _)).trans_lt
    ((add_le_add hA.le hB.le).trans_lt hη'')

end Asymptotics.ParetoClanUnitOuterClearance
