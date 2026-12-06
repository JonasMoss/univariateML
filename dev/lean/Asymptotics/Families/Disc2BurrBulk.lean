module

public import Asymptotics.Families.Disc2BurrGlobalRate
import all Asymptotics.Families.Disc2BurrMixedRate
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrBulk
open Disc2BurrGlobalRate Disc2BurrMixedRate
local notation "sp" => UnivariateML.BurrHeld.softplus

/-- Positive widths too small to overcome the first contact are excluded
even when the endpoint and tail shape are optimized. This separates the
sharp branch from the smooth branch in the local experiment. -/
theorem width_gap {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) {p : Burr.Chart}
    (hp : admissible d p) (hw : 0<p.2.2)
    (hf : IsMaxOn (value d) {p | admissible d p} p) :
    1<(n:ℝ)*p.1*p.2.2 := by
  let A := p.1
  let b := p.2.1
  let w := p.2.2
  let z := Twopiece4GedProfilePath.first hn d
  obtain ⟨j,hj⟩ := Twopiece4GedProfilePath.first_witness hn d
  have hj' : z=d j := hj
  have hA : 0<A := hp.1
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have H := hf (show admissible d (A,z,0) from ⟨hA,le_rfl,fun _ ↦ Twopiece4GedProfilePath.first_le hn d⟩)
  change value d (A,z,0)≤value d p at H
  have He : (n:ℝ)*A*z≤edge d A b w := by
    simp [value,hw.ne',A,b,w] at H
    linarith
  have hsp : 0<sp ((b-d j)/w) := by
    unfold UnivariateML.BurrHeld.softplus
    exact log_pos (by linarith [exp_pos ((b-d j)/w)])
  have hs : sp ((b-d j)/w)≤∑ i,sp ((b-d i)/w) :=
    Finset.single_le_sum (f:=fun i : Fin n ↦ sp ((b-d i)/w)) (fun i _ ↦ BurrParetoEdge.softplus_nonneg _) (Finset.mem_univ j)
  have hS : 0<∑ i,sp ((b-d i)/w) := hsp.trans_le hs
  have hL : 0<(1+A*w)*∑ i,sp ((b-d i)/w) := mul_pos (by positivity) hS
  have hb : z<b := by
    unfold edge at He
    by_contra! H'
    have hh := mul_le_mul_of_nonneg_left H' (mul_nonneg hnR.le hA.le)
    linarith
  by_contra! H'
  change (n:ℝ)*A*w≤1 at H'
  have h1 : (n:ℝ)*A*(b-z)≤(b-z)/w := by
    apply (le_div_iff₀ hw).mpr
    nlinarith only [mul_le_mul_of_nonneg_right H' (sub_nonneg.mpr hb.le)]
  have h2 := BurrParetoEdge.softplus_ge ((b-d j)/w)
  rw [← hj'] at h2 hs
  have h3 := mul_pos (mul_pos hA hw) hS
  unfold edge at He
  nlinarith only [He,h1,h2,hs,h3]

/-- The reciprocal rate differs from the sample mean by at most the
nonnegative endpoint displacement, on both branches. -/
theorem inverse_correction {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (hd : ∀ i,0≤d i)
    {p : Burr.Chart} (hp : admissible d p)
    (hf : IsMaxOn (value d) {p | admissible d p} p) :
    |(n:ℝ)*(p.1⁻¹-(∑ i,d i)/(n:ℝ))|≤(n:ℝ)*p.2.1 := by
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have hA := hp.1
  have hb := fit_endpoint_nonneg hn d hd hp hf
  rcases eq_or_lt_of_le hp.2.1 with hw|hw
  · have hmax : IsMaxOn (fun A : ℝ ↦ (n:ℝ)*log A-A*(∑ i,d i)+(n:ℝ)*A*p.2.1)
        (Ioi 0) p.1 := by
      intro A hA'
      have H := hf (show admissible d (A,p.2.1,0) from ⟨hA',le_rfl,fun _ ↦ hp.2.2 hw.symm⟩)
      change value d (A,p.2.1,0)≤value d p at H
      simpa [value,hw.symm] using H
    have hder : HasDerivAt (fun A : ℝ ↦ (n:ℝ)*log A-A*(∑ i,d i)+(n:ℝ)*A*p.2.1)
        ((n:ℝ)*p.1⁻¹-(∑ i,d i)+(n:ℝ)*p.2.1) p.1 := by
      convert ((((Real.hasDerivAt_log hA.ne').const_mul (n:ℝ)).sub
        ((hasDerivAt_id p.1).mul_const (∑ i,d i))).add
        (((hasDerivAt_id p.1).const_mul (n:ℝ)).mul_const p.2.1)) using 1
      · rfl
      · simp
    have H := (hmax.isLocalMax (Ioi_mem_nhds hA)).hasDerivAt_eq_zero hder
    have he : (n:ℝ)*(p.1⁻¹-(∑ i,d i)/(n:ℝ))= -(n:ℝ)*p.2.1 := by
      rw [mul_sub,show (n:ℝ)*((∑ i,d i)/(n:ℝ))=∑ i,d i by field_simp]
      linarith
    rw [he,neg_mul,abs_neg,abs_of_nonneg (mul_nonneg hnR.le hb)]
  · have hmax : IsMaxOn (fun A : ℝ ↦ (n:ℝ)*log A-A*(∑ i,d i)+edge d A p.2.1 p.2.2)
        (Ioi 0) p.1 := by
      intro A hA'
      have H := hf (show admissible d (A,p.2.1,p.2.2) from ⟨hA',hw.le,fun h ↦ False.elim (hw.ne' h)⟩)
      change value d (A,p.2.1,p.2.2)≤value d p at H
      simpa [value,hw.ne'] using H
    have H := profile_rate hn d hA hw hmax (finite_edge_nonneg d hd hp hw hf)
    have hD : 0≤(∑ i,d i)-(n:ℝ)*p.1⁻¹ ∧
        (∑ i,d i)-(n:ℝ)*p.1⁻¹≤(n:ℝ)*p.2.1 := by
      constructor
      · apply nonneg_of_mul_nonneg_right _ hA
        rw [mul_sub,show p.1*((n:ℝ)*p.1⁻¹)=n by field_simp]
        exact H.2.1
      · apply (le_of_mul_le_mul_left _ hA)
        rw [mul_sub,show p.1*((n:ℝ)*p.1⁻¹)=n by field_simp]
        exact H.2.2
    rw [mul_sub,show (n:ℝ)*((∑ i,d i)/(n:ℝ))=∑ i,d i by field_simp]
    exact abs_le.mpr ⟨by linarith [hD.2],by linarith [hD.1,mul_nonneg hnR.le hb]⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem inverse_tight {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)) := by
  obtain ⟨J,hJ,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let F (n : ℕ) := J n∩{w | fitEvent s m n w}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter hJ hf
  have ht := endpoint_tight ha s m hf
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  refine ⟨R,hR,?_⟩
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hF.eventually (Iio_mem_nhds hη2)] with n hRt hn hFn
  let S := {w | R<‖(n:ℝ)*(m.estimate n w).2.1‖}
  have hsub : {w | R<‖(n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)‖}⊆S∪(F n)ᶜ := by
    intro w hw
    by_contra H
    simp only [mem_union,mem_compl_iff,not_or,not_not] at H
    have hf' := H.2.2
    have hd : ∀ i : Fin n,0≤s.obs i w := fun i ↦ (hobs n w H.2.1).1 i |>.le
    have hc := inverse_correction hn (fun i : Fin n ↦ s.obs i w) hd hf'.1 hf'.2
    have hm : (∑ i : Fin n,s.obs i w)/(n:ℝ)=empiricalMean s id n w := by
      unfold empiricalMean
      rw [← Fin.sum_univ_eq_sum_range]
      simp [smul_eq_mul,div_eq_mul_inv,mul_comm]
    rw [hm] at hc
    change R<‖(n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)‖ at hw
    rw [Real.norm_eq_abs] at hw
    apply H.1
    change R<‖(n:ℝ)*(m.estimate n w).2.1‖
    rw [Real.norm_eq_abs]
    exact hw.trans_le (hc.trans (le_abs_self _))
  calc
    _≤P (S∪(F n)ᶜ) := measure_mono hsub
    _≤P S+P (F n)ᶜ := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hRt hFn
    _=η := ENNReal.add_halves _

theorem bulk_inverse_negligible {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n : ℕ ↦ fun w ↦ sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w))
      atTop (fun _ ↦ 0) := by
  have hb := inverse_tight ha s m hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := hb η hη
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hsqrt.eventually (eventually_gt_atTop (R/ε))]
    with n hRn hn hlarge
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  apply (measure_mono ?_).trans_lt hRn
  intro w hw
  let A := (m.estimate n w).1⁻¹-empiricalMean s id n w
  change ε≤‖sqrt (n:ℝ)*A-0‖ at hw
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos hs] at hw
  change R<‖(n:ℝ)*A‖
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos hnR]
  have hlarge' := (div_lt_iff₀ hε).mp (show R/ε<sqrt (n:ℝ) from hlarge)
  have H := mul_le_mul_of_nonneg_left hw hs.le
  rw [← mul_assoc,show sqrt (n:ℝ)*sqrt (n:ℝ)=(n:ℝ) by rw [← sq,sq_sqrt hnR.le]] at H
  linarith only [hlarge',H]

theorem bulk_inverse_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ (m.estimate n w).1⁻¹) a⁻¹)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (Threshold.exponential_mean_limit ha s)
  · intro n
    exact (((m.measurable_estimate n).fst.inv.sub_const (a⁻¹)).const_mul _).aemeasurable
  apply (bulk_inverse_negligible ha s m hm).congr
  · intro n
    exact ae_of_all _ fun w ↦ by simp [rootNError,smul_eq_mul]; ring
  · exact ae_of_all _ fun _ ↦ rfl

theorem bulk_rate_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ (m.estimate n w).1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  let μ := gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal
  let Q := gaussianReal 0 (a^2).toNNReal
  let e : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1⁻¹,fun n ↦ (m.measurable_estimate n).fst.inv⟩
  have h := bulk_inverse_limit ha s m hm
  have hd := Reparam.delta_method ((hasDerivAt_id a⁻¹).inv (inv_ne_zero ha.ne')).hasFDerivAt
    measurable_inv (m:=e) h
  have he (x : ℝ) : (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) x = -(a ^ 2) * x := by
    simp [ContinuousLinearMap.smulRight_apply, inv_pow, div_eq_mul_inv, mul_comm]
  have hz : HasLaw (fun x : ℝ ↦ -(a ^ 2) * x) Q μ := by
    refine ⟨by fun_prop,?_⟩
    dsimp [μ,Q]
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    have hpos : 0≤(a^2)⁻¹ := by positivity
    simp [Real.toNNReal_of_nonneg,hpos,sq_nonneg]
    field_simp
  have hmap : μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1:ℝ→L[ℝ]ℝ)
      (-(1:ℝ)/(a⁻¹)^2)) (id x))=Q := by simp only [id_eq,he]; exact hz.map_eq
  refine ⟨fun n ↦ (((m.measurable_estimate n).fst.sub_const a).const_mul _).aemeasurable,
    measurable_id.aemeasurable,?_⟩
  have H := hd.tendsto
  have htarget : (⟨μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1:ℝ→L[ℝ]ℝ)
      (-(1:ℝ)/(a⁻¹)^2)) (id x)),inferInstance⟩ : ProbabilityMeasure ℝ)=⟨Q.map id,inferInstance⟩ :=
    Subtype.ext (hmap.trans Measure.map_id.symm)
  change Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ e.estimate n) (a⁻¹)⁻¹ n),
    inferInstance⟩ : ProbabilityMeasure ℝ)) atTop (@nhds (ProbabilityMeasure ℝ) _ (⟨μ.map (fun x ↦
     (ContinuousLinearMap.smulRight (1:ℝ→L[ℝ]ℝ) (-(1:ℝ)/(a⁻¹)^2)) (id x)),inferInstance⟩)) at H
  rw [htarget] at H
  apply H.congr
  intro n
  apply Subtype.ext
  apply Measure.map_congr
  exact ae_of_all _ fun w ↦ by simp [e,rootNError]


#print axioms width_gap
#print axioms inverse_correction
#print axioms bulk_rate_limit
end Asymptotics.Disc2BurrBulk
end
