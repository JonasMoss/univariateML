module

public import Asymptotics.Families.GenBetaMovingLocal
public import Asymptotics.Families.LocalRootDensityRatio
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaMoving

open GenBetaPowerLocal
local notation "V" => GenBetaPowerLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 4)

theorem weighted_uniform {K : Set V} (hK : IsCompact K) (hne : K.Nonempty)
    (hKD : K⊆{p | p∈positiveDomain ∧ 2<p 2}) (k : ℝ) (hk : -2≤k) :
    ∃ C>0,∀ y p, p∈K → weightedDensity p k y≤C := by
  have hD : K⊆positiveDomain := fun p hp ↦ (hKD hp).1
  have hrate : ContinuousOn tailRate K := by
    unfold tailRate
    exact ((PiLp.continuous_apply 2 _ 0).mul (PiLp.continuous_apply 2 _ 1)).continuousOn
  obtain ⟨q,hq,hqmin⟩ := hK.exists_isMinOn hne hrate
  let m := tailRate q
  have hm : 0<m := mul_pos (hD hq).1 (hD hq).2.1
  obtain ⟨B,hB⟩ := hK.bddAbove_image (continuousOn_leftUpper.mono hD)
  obtain ⟨D,hD'⟩ := hK.bddAbove_image (continuousOn_rightUpper.mono hD)
  refine ⟨exp (max B (D+(1+k)^2/(2*m))),exp_pos _,?_⟩
  intro y p hp
  have he := hKD hp
  apply exp_le_exp.mpr
  by_cases hy : y≤0
  · have h := (left_density_bounds he.1 hy).2
    have hh := hB (mem_image_of_mem _ hp)
    have hz : 0<p 2+k := by linarith [he.2]
    nlinarith [mul_nonpos_of_nonneg_of_nonpos hz.le hy,le_max_left B (D+(1+k)^2/(2*m))]
  · have hy' := (le_of_not_ge hy)
    have h := (right_density_bounds he.1 hy').2
    have hh := hD' (mem_image_of_mem _ hp)
    have hE : y^2/2≤exp y := by linarith [quadratic_le_exp_of_nonneg hy']
    have hmin : m≤tailRate p := hqmin hp
    have hquad : (1+k)*y-m*exp y≤(1+k)^2/(2*m) := by
      apply (le_div_iff₀ (by positivity : 0<2*m)).mpr
      nlinarith [sq_nonneg (m*y-(1+k)),mul_nonneg hm.le (show 0≤m*exp y-m*y^2/2 by nlinarith)]
    nlinarith [mul_le_mul_of_nonneg_right hmin (exp_pos y).le,le_max_right B (D+(1+k)^2/(2*m))]

theorem density_uniform {K : Set V} (hK : IsCompact K) (hne : K.Nonempty)
    (hKD : K⊆{p | p∈positiveDomain ∧ 2<p 2}) :
    ∃ C>0,∀ x t p, p∈K → t<x →
      density t p x≤C*(x-t) ∧ density t p x≤C*(x-t)⁻¹^2 := by
  obtain ⟨B,hB,hb⟩ := weighted_uniform hK hne hKD (-2) (by norm_num)
  obtain ⟨D,hD,hd⟩ := weighted_uniform hK hne hKD 1 (by norm_num)
  refine ⟨max B D,lt_of_lt_of_le hB (le_max_left _ _),?_⟩
  intro x t p hp hx
  have hgap := sub_pos.mpr hx
  have h1 := hb (log (x-t)) p hp
  have h2 := hd (log (x-t)) p hp
  have he1 : density t p x=weightedDensity p (-2) (log (x-t))*(x-t) := by
    rw [density,ite_eq_left hx,weightedDensity,← exp_log hgap,← exp_add]
    congr 1
    simp only [log_exp]
    ring
  have he2 : density t p x=weightedDensity p 1 (log (x-t))*(x-t)⁻¹^2 := by
    rw [density,ite_eq_left hx,weightedDensity,← exp_log hgap,← exp_neg,← exp_nat_mul,← exp_add]
    congr 1
    simp only [log_exp]
    push_cast
    ring
  exact ⟨he1.le.trans (mul_le_mul_of_nonneg_right (h1.trans (le_max_left _ _)) hgap.le),
    he2.le.trans (mul_le_mul_of_nonneg_right (h2.trans (le_max_right _ _)) (sq_nonneg _))⟩


noncomputable def logKernel (p : V) (d : ℝ) :=
  log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*d+
    (p 2-1)*log (1-exp (-(p 0*d)))

theorem density_eq_kernel {p : V} {x t : ℝ} (hx : t<x) :
    density t p x = exp (logKernel p (x-t)) := by
  rw [density,ite_eq_left hx,logDensity,add_sub_cancel_right]
  unfold logKernel Kumar.base
  rw [exp_log (sub_pos.mpr hx)]

theorem continuousOn_density_param {K : Set V} (hK : IsCompact K) (hne : K.Nonempty)
    (hKD : K⊆{p | p∈positiveDomain ∧ 2<p 2}) (x : ℝ) :
    ContinuousOn (fun z : W ↦ density (z 0) (tail z) x) (tail ⁻¹' K) := by
  obtain ⟨C,hC,hb⟩ := density_uniform hK hne hKD
  intro z hz
  by_cases hx : z 0<x
  · have hpos : ∀ᶠ w : W in 𝓝[tail ⁻¹' K] z, w 0<x :=
      (PiLp.continuous_apply 2 _ 0).continuousWithinAt.eventually (Iio_mem_nhds hx)
    have hshape : tail z∈positiveDomain := (hKD hz).1
    have hcont : ContinuousAt (fun w : W ↦ exp (logKernel (tail w) (x-w 0))) z := by
      have ha := ((PiLp.continuous_apply 2 _ 0).comp tail_continuous).continuousAt (x:=z)
      have hb := ((PiLp.continuous_apply 2 _ 1).comp tail_continuous).continuousAt (x:=z)
      have hc := ((PiLp.continuous_apply 2 _ 2).comp tail_continuous).continuousAt (x:=z)
      have hd : ContinuousAt (fun w : W ↦ x-w 0) z := (continuous_const.sub (PiLp.continuous_apply 2 _ 0)).continuousAt
      have hB := ((continuousOn_logBeta (tail z) hshape).continuousAt
        (isOpen_positiveDomain.mem_nhds hshape)).comp tail_continuous.continuousAt
      have hbase : 0<1-exp (-((tail z) 0*(x-z 0))) :=
        sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hshape.1 (sub_pos.mpr hx))))
      have he : ContinuousAt (fun w : W ↦ exp (-((tail w) 0*(x-w 0)))) z :=
        Real.continuous_exp.continuousAt.comp (ha.mul hd).neg
      have hlog := ((continuousAt_const (y:=(1:ℝ))).sub he).log hbase.ne'
      apply Real.continuous_exp.continuousAt.comp
      exact ((((ha.log hshape.1.ne').sub hB).sub ((ha.mul hb).mul hd)).add
        ((hc.sub (continuousAt_const (y:=(1:ℝ)))).mul hlog))
    apply hcont.continuousWithinAt.congr_of_eventuallyEq
    · filter_upwards [hpos] with w hw
      exact density_eq_kernel (p:=tail w) hw
    · exact density_eq_kernel (p:=tail z) hx
  · have hz0 : density (z 0) (tail z) x=0 := by simp [density,hx]
    rw [ContinuousWithinAt,hz0]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun w : W ↦ C*max 0 (x-w 0)) (𝓝[tail ⁻¹' K] z) (𝓝 0) from by
        have h : Continuous (fun w : W ↦ C*max 0 (x-w 0)) := by fun_prop
        have hh := h.continuousWithinAt (s:=tail ⁻¹' K) (x:=z)
        simpa [ContinuousWithinAt,max_eq_left (sub_nonpos.mpr (le_of_not_gt hx))] using hh)
      (Eventually.of_forall fun _ ↦ density_nonneg _ _ _)
    filter_upwards [self_mem_nhdsWithin] with w hw
    by_cases h : w 0<x
    · rw [max_eq_right (sub_pos.mpr h).le]
      exact (hb x (w 0) (tail w) hw h).1
    · simp [density,h,mul_nonneg hC.le (le_max_left _ _)]

theorem continuous_density {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    Continuous (density t p) := by
  obtain ⟨C,hC,hb⟩ := density_uniform (K:={p}) isCompact_singleton
    (singleton_nonempty _) (singleton_subset_iff.mpr ⟨hp,hreg⟩)
  apply continuous_iff_continuousAt.mpr
  intro x
  by_cases hx : t<x
  · have hcont : ContinuousAt (fun w : ℝ ↦ exp (logKernel p (w-t))) x := by
      have hd : ContinuousAt (fun w : ℝ ↦ w-t) x := (continuous_id.sub continuous_const).continuousAt
      have hbase : 0<1-exp (-(p 0*(x-t))) :=
        sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hp.1 (sub_pos.mpr hx))))
      have he : ContinuousAt (fun w : ℝ ↦ exp (-(p 0*(w-t)))) x :=
        Real.continuous_exp.continuousAt.comp ((continuousAt_const (y:=p 0)).mul hd).neg
      have hlog := ((continuousAt_const (y:=(1:ℝ))).sub he).log hbase.ne'
      apply Real.continuous_exp.continuousAt.comp
      exact ((continuousAt_const (y:=log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))).sub
        ((continuousAt_const (y:=p 0*p 1)).mul hd)).add
        ((continuousAt_const (y:=p 2-1)).mul hlog)
    apply hcont.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hx] with w hw
    exact density_eq_kernel (p:=p) hw
  · have hz : density t p x=0 := by simp [density,hx]
    rw [ContinuousAt,hz]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun w : ℝ ↦ C*max 0 (w-t)) (𝓝 x) (𝓝 0) from by
        have h : Continuous (fun w : ℝ ↦ C*max 0 (w-t)) := by fun_prop
        simpa [ContinuousAt,max_eq_left (sub_nonpos.mpr (le_of_not_gt hx))] using h.continuousAt (x:=x))
      (Eventually.of_forall fun _ ↦ density_nonneg _ _ _)
    refine Eventually.of_forall fun w ↦ ?_
    by_cases h : t<w
    · rw [max_eq_right (sub_pos.mpr h).le]
      exact (hb w t p (mem_singleton p) h).1
    · simp [density,h,mul_nonneg hC.le (le_max_left _ _)]

theorem density_integrable {p : V} (hp : p∈positiveDomain) (t : ℝ) :
    Integrable (density t p) ∧ ∫ x,density t p x=1 := by
  have h := physicalLaw_probability hp t
  have hm := (density_measurable hp t).aestronglyMeasurable (μ:=volume)
  have hn := ae_of_all (volume : Measure ℝ) (density_nonneg t p)
  have hi : (∫⁻ x, ENNReal.ofReal (density t p x))=1 := by
    have hu := h.measure_univ
    rwa [physicalLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at hu
  refine ⟨(lintegral_ofReal_ne_top_iff_integrable hm hn).mp (by rw [hi]; simp),?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae hn hm,hi]
  simp

theorem truth_log_integrable {p : V} (hp : p∈positiveDomain) (t : ℝ) :
    Integrable (fun x ↦ log (density t p x)) (physicalLaw t p) := by
  have hm : Measurable (fun x ↦ log (density t p x)) := measurable_log.comp (density_measurable hp t)
  rw [physicalLaw_map,integrable_map_measure hm.aestronglyMeasurable
    (show Measurable (fun y : ℝ ↦ t+exp y) by fun_prop).aemeasurable]
  have hi := integrable_logDensity_positive hp hp
  have hy := integrable_obs hp
  apply (hi.sub hy).congr
  exact ae_of_all _ fun y ↦ by
    change logDensity y p-y=log (density t p (t+exp y))
    rw [density,ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),add_sub_cancel_left,log_exp,log_exp]

theorem param_identifiable {v w : W} (hv : v∈jointDomain) (hw : w∈jointDomain)
    (h : (fun x ↦ density (v 0) (tail v) x) =ᵐ[volume] (fun x ↦ density (w 0) (tail w) x)) :
    v=w := by
  have he := Measure.eq_of_ae_eq h (continuous_density hv.1 hv.2 _) (continuous_density hw.1 hw.2 _)
  have ht : v 0=w 0 := by
    by_contra hn
    rcases lt_or_gt_of_ne hn with hlt | hgt
    · have h0 := density_pos (tail v) hlt
      have h1 := congrFun he (w 0)
      have hz : density (w 0) (tail w) (w 0)=0 := by simp [density]
      rw [hz] at h1
      linarith
    · have h0 := density_pos (tail w) hgt
      have h1 := congrFun he (v 0)
      have hz : density (v 0) (tail v) (v 0)=0 := by simp [density]
      rw [hz] at h1
      linarith
  have hp : tail v=tail w := by
    apply GenBetaPowerLocal.identifiable (reg_domain hv.1 hv.2) (reg_domain hw.1 hw.2)
    funext y
    have h1 := congrFun he (v 0+exp y)
    rw [← ht] at h1
    simp only [density,ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),add_sub_cancel_left,log_exp] at h1
    have h1 := exp_injective h1
    linarith
  ext i
  refine Fin.cases ht (fun j ↦ ?_) i
  exact congrArg (fun p : V ↦ p j) hp

theorem density_envelope {K : Set W} (hK : IsCompact K) (hne : K.Nonempty)
    (hKD : K⊆jointDomain) :
    ∃ G : ℝ→ℝ, Measurable G ∧ (∀ x,0≤G x) ∧ Integrable G ∧
      ∀ x w, w∈K → density (w 0) (tail w) x≤G x := by
  let S := tail '' K
  have hS : IsCompact S := hK.image tail_continuous
  have hSD : S⊆{p | p∈positiveDomain ∧ 2<p 2} := by rintro _ ⟨w,hw,rfl⟩; exact hKD hw
  obtain ⟨C,hC,hb⟩ := density_uniform hS (hne.image _) hSD
  obtain ⟨M,hM⟩ := hK.bddAbove_image (PiLp.continuous_apply 2 _ 0).continuousOn.abs
  let A := max M 1
  let B := 2*A+2
  have hA : 1≤A := le_max_right _ _
  have hB : 0<B := by dsimp [B]; linarith
  let G : ℝ→ℝ := (Icc (-A) B).indicator (fun _ ↦ C) +
    (Ioi B).indicator (fun x ↦ 4*C*x⁻¹^2)
  have h1 : Integrable ((Icc (-A) B).indicator (fun _ : ℝ ↦ C)) := by
    rw [integrable_indicator_iff measurableSet_Icc]
    exact integrableOn_const measure_Icc_lt_top.ne
  have h2 : Integrable ((Ioi B).indicator (fun x : ℝ ↦ 4*C*x⁻¹^2)) := by
    rw [integrable_indicator_iff measurableSet_Ioi]
    apply ((integrableOn_Ioi_rpow_of_lt (by norm_num : (-2:ℝ)< -1) hB).const_mul (4*C)).congr
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioi] with x hx
    rw [Real.rpow_neg (hB.trans hx).le] <;> simp [inv_pow]
  have hGn (x : ℝ) : 0≤G x := by
    unfold G
    exact add_nonneg (indicator_nonneg (fun _ _ ↦ hC.le) _)
      (indicator_nonneg (fun _ _ ↦ by positivity) _)
  refine ⟨G,(measurable_const.indicator measurableSet_Icc).add
    ((show Measurable (fun x : ℝ ↦ 4*C*x⁻¹^2) by fun_prop).indicator measurableSet_Ioi),
    hGn,h1.add h2,?_⟩
  intro x w hw
  by_cases hx : w 0<x
  · have hμ := abs_le.mp ((hM (mem_image_of_mem _ hw)).trans (le_max_left M 1))
    have h := hb x (w 0) (tail w) ⟨w,hw,rfl⟩ hx
    by_cases hxb : x≤B
    · have he : G x=C := by
        unfold G
        simp [Set.indicator_of_mem (show x∈Icc (-A) B from ⟨hμ.1.trans hx.le,hxb⟩),
          Set.indicator_of_notMem (show x∉Ioi B from not_lt.mpr hxb)]
      rw [he]
      by_cases hd : x-w 0≤1
      · exact h.1.trans (by nlinarith [mul_le_mul_of_nonneg_left hd hC.le])
      · have hh : (x-w 0)⁻¹≤1 := inv_le_one_of_one_le₀ (le_of_not_ge hd)
        exact h.2.trans (by nlinarith [pow_le_pow_left₀ (inv_nonneg.mpr (sub_pos.mpr hx).le) hh 2,
          mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (inv_nonneg.mpr (sub_pos.mpr hx).le) hh 2) hC.le])
    · have hxb' := lt_of_not_ge hxb
      have he : G x=4*C*x⁻¹^2 := by
        unfold G
        simp [Set.indicator_of_notMem (show x∉Icc (-A) B from fun h ↦ hxb h.2),
          Set.indicator_of_mem (show x∈Ioi B from hxb')]
      rw [he]
      have hhalf : x/2≤x-w 0 := by dsimp [B] at hxb'; linarith
      have hx0 := hB.trans hxb'
      have hinv := inv_anti₀ (half_pos hx0) hhalf
      refine h.2.trans ?_
      have hh := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (inv_nonneg.mpr (sub_pos.mpr hx).le) hinv 2) hC.le
      rw [show (x/2)⁻¹=2*x⁻¹ by field_simp] at hh
      nlinarith only [hh]
  · simpa [density,hx] using hGn x

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [SecondCountableTopology E]

noncomputable def sliceLaw (chart : E→W) (p : E) : Measure ℝ :=
  physicalLaw (chart p 0) (tail (chart p))

noncomputable def sliceLog (chart : E→W) (x : ℝ) (q : E) : EReal :=
  LocalRootExtended.densityLog (density (chart q 0) (tail (chart q)) x)

theorem compact_consistent_slice (chart : E → W) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈jointDomain) {p : E} (hp : p∈K)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog chart) K m slack) :
    Consistent P m.estimate p := by
  have hpd := hKD p hp
  have hm' (q : E) (hq : q∈K) : Measurable (fun x ↦ density (chart q 0) (tail (chart q)) x) :=
    density_measurable (hKD q hq).1 _
  let : IsProbabilityMeasure (sliceLaw chart p) := physicalLaw_probability hpd.1 _
  have hGKD : chart '' K⊆jointDomain := by rintro _ ⟨q,hq,rfl⟩; exact hKD q hq
  obtain ⟨G,hGm,hGn,hGi,hG⟩ := density_envelope (hK.image hc)
    (Nonempty.image chart ⟨p,hp⟩) hGKD
  have hpos : ∀ᵐ x ∂(sliceLaw chart p), 0<density (chart p 0) (tail (chart p)) x := by
    apply (ae_withDensity_iff (hm' p hp).ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have ht : ∀ᵐ x ∂(sliceLaw chart p), sliceLog chart x p =
      (Real.log (density (chart p 0) (tail (chart p)) x):EReal) := by
    filter_upwards [hpos] with x hx
    simp [sliceLog,LocalRootExtended.densityLog,hx]
  apply LocalRootExtended.consistent_of_exclusion s hp ht ?_ m slack hs0 hs hm
  intro ε hε
  have hA : IsCompact (K∩{q | ε≤dist q p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : p∉K∩{q | ε≤dist q p} := by simp [hε]
  let S := tail '' (chart '' K)
  have hS : IsCompact S := (hK.image hc).image tail_continuous
  have hSD : S⊆{p | p∈positiveDomain ∧ 2<p 2} := by rintro _ ⟨q,⟨r,hr,rfl⟩,rfl⟩; exact hKD r hr
  letI : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (density (chart p 0) (tail (chart p)) x))) := physicalLaw_probability hpd.1 _
  exact LocalRootExtended.compact_excludes_of_density
    (f:=fun x q ↦ density (chart q 0) (tail (chart q)) x) s hA inter_subset_left hp hnot hm'
    (fun q hq x ↦ density_nonneg _ _ _)
    (fun q hq ↦ density_integrable (hKD q hq).1 _)
    (fun x ↦ (continuousOn_density_param hS ⟨tail (chart p),⟨chart p,⟨p,hp,rfl⟩,rfl⟩⟩ hSD x).comp
      hc.continuousOn (fun q hq ↦ ⟨chart q,⟨q,hq,rfl⟩,rfl⟩))
    (truth_log_integrable hpd.1 _) hGm hGn hGi
    (fun x q hq ↦ hG x (chart q) ⟨q,hq,rfl⟩)
    (fun q hq hne hEq ↦ hne (hinj (param_identifiable hpd (hKD q hq) hEq).symm))

/-- A consistent compact near maximizer is in the neighbourhood interior
with probability tending to one. This does not yet assert root-n
localization, or stationarity for approximate fits. -/
theorem compact_interior_slice (chart : E → W) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈jointDomain) {p : E} (hp : p∈interior K)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog chart) K m slack) :
    Consistent P m.estimate p ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  have hcons := compact_consistent_slice chart hc hinj hK hKD (interior_subset hp)
    s m slack hs0 hs hm
  refine ⟨hcons,?_⟩
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds hp)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    ((tendstoInMeasure_iff_dist.mp hcons) r hr) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ by
    change r ≤ dist (m.estimate n w) p
    apply le_of_not_gt
    intro h
    exact hw (hsub h)


/-- Any exact extended-log maximum over a compact neighbourhood with a
positive-likelihood comparator is strictly feasible. Its real-log
restriction is a local maximum in the open feasible region. -/
theorem real_localMax_of_compact {K : Set E} (hK : IsCompact K) {q p : E} (hq : q∈interior K)
    (hp : p∈K) (chart : E → W) (hc : Continuous chart)
    (hKD : ∀ z∈K, chart z∈jointDomain) {n : ℕ} (x : ℕ → ℝ)
    (hpos : ∀ i∈Finset.range n, 0<density (chart p 0) (tail (chart p)) (x i))
    (hm : IsMaxOn (fun z ↦ ∑ i∈Finset.range n,sliceLog chart (x i) z) K q) :
    (∀ i∈Finset.range n, 0<density (chart q 0) (tail (chart q)) (x i)) ∧
      IsLocalMax (fun z ↦ ∑ i∈Finset.range n, Real.log (density (chart z 0) (tail (chart z)) (x i))) q := by
  have hsum : (∑ i∈Finset.range n,sliceLog chart (x i) p) =
      ((∑ i∈Finset.range n, Real.log (density (chart p 0) (tail (chart p)) (x i))):ℝ) := by
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    simp [sliceLog,LocalRootExtended.densityLog,hpos i hi]
  have hqpos (i : ℕ) (hi : i∈Finset.range n) : 0<density (chart q 0) (tail (chart q)) (x i) := by
    by_contra h
    have hz : sliceLog chart (x i) q=⊥ := by
      simp [sliceLog,LocalRootExtended.densityLog,h]
    have hbot : (∑ j∈Finset.range n,sliceLog chart (x j) q)=⊥ := by
      rw [← Finset.sum_erase_add _ _ hi,hz,EReal.add_bot]
    have hb : (∑ i∈Finset.range n,sliceLog chart (x i) p) ≤
        (∑ i∈Finset.range n,sliceLog chart (x i) q) := hm hp
    rw [hsum,hbot] at hb
    exact EReal.coe_ne_bot _ (le_bot_iff.mp hb)
  refine ⟨hqpos,?_⟩
  have hKn : K∈𝓝 q := mem_interior_iff_mem_nhds.mp hq
  have hG (i : ℕ) (hi : i∈Finset.range n) : ∀ᶠ z in 𝓝 q, 0<density (chart z 0) (tail (chart z)) (x i) := by
    have hcont : ContinuousOn (fun z ↦ density (chart z 0) (tail (chart z)) (x i)) K := by
      let S := tail '' (chart '' K)
      have hS : IsCompact S := (hK.image hc).image tail_continuous
      exact (continuousOn_density_param hS ⟨tail (chart p),⟨chart p,⟨p,hp,rfl⟩,rfl⟩⟩
        (by rintro _ ⟨q,⟨r,hr,rfl⟩,rfl⟩; exact hKD r hr) (x i)).comp
          hc.continuousOn (fun q hq ↦ ⟨chart q,⟨q,hq,rfl⟩,rfl⟩)
    exact ((hcont q (interior_subset hq)).continuousAt hKn).eventually (Ioi_mem_nhds (hqpos i hi))
  have hall : ∀ᶠ z in 𝓝 q, ∀ i∈Finset.range n, 0<density (chart z 0) (tail (chart z)) (x i) :=
    (Finset.eventually_all _).mpr hG
  filter_upwards [hKn,hall] with z hz hzpos
  have hs (v : E) (hv : ∀ i∈Finset.range n,0<density (chart v 0) (tail (chart v)) (x i)) :
      (∑ i∈Finset.range n,sliceLog chart (x i) v) =
        ((∑ i∈Finset.range n,Real.log (density (chart v 0) (tail (chart v)) (x i))):ℝ) := by
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    simp [sliceLog,LocalRootExtended.densityLog,hv i hi]
  have hb : (∑ i∈Finset.range n,sliceLog chart (x i) z) ≤
      (∑ i∈Finset.range n,sliceLog chart (x i) q) := hm hz
  rw [hs z hzpos,hs q hqpos] at hb
  exact EReal.coe_le_coe_iff.mp hb

/-- Exact compact fits in the regular fatigue family are strictly feasible
local maxima with probability tending to one. This applies to arbitrary
continuous injective held-coordinate charts, and does not assert a
Gaussian limit. -/
theorem exact_localMax_event (chart : E → W) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈jointDomain) {p : E} (hp : p∈interior K)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (sliceLog chart) K m) :
    Tendsto (fun n ↦ P {w | ¬ ((∀ i∈Finset.range n, 0<density (chart (m.estimate n w) 0) (tail (chart (m.estimate n w))) (s.obs i w)) ∧
      IsLocalMax (fun z ↦ ∑ i∈Finset.range n,Real.log (density (chart z 0) (tail (chart z)) (s.obs i w))) (m.estimate n w))})
      atTop (𝓝 0) := by
  have hs : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have hn : ¬ ε ≤ 0 := not_le.mpr hε
    simpa [hn] using (tendsto_const_nhds : Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0))
  have hI := (compact_interior_slice chart hc hinj hK hKD hp s m (fun _ _ ↦ 0)
    (fun _ _ ↦ le_rfl) hs hm.near_zero).2
  let T : Set Ω := {w | ∀ i : ℕ, 0<density (chart p 0) (tail (chart p)) (s.obs i w)}
  have ht : ∀ᵐ x ∂(sliceLaw chart p), 0<density (chart p 0) (tail (chart p)) x := by
    change ∀ᵐ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (density (chart p 0) (tail (chart p)) x))), _
    apply (ae_withDensity_iff (continuous_density (hKD p (interior_subset hp)).1 (hKD p (interior_subset hp)).2 _).measurable.ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have hT : P Tᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := ht
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈K ∧
    IsMaxOn (fun q ↦ ∑ i∈Finset.range n,sliceLog chart (s.obs i w) q) K (m.estimate n w)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hI.add hF) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ ?_
  calc
    _ ≤ P (({w | m.estimate n w∉interior K} ∪ (F n)ᶜ) ∪ Tᶜ) := by
      apply measure_mono
      intro w hw
      by_contra h
      have hi : m.estimate n w∈interior K := by
        by_contra h'; exact h (Or.inl (Or.inl h'))
      have hf : w∈F n := by
        by_contra h'; exact h (Or.inl (Or.inr h'))
      have ht' : w∈T := by
        by_contra h'; exact h (Or.inr h')
      exact hw (real_localMax_of_compact hK hi (interior_subset hp) chart hc hKD
        (fun i ↦ s.obs i w) (fun i _ ↦ ht' i) hf.2)
    _ ≤ P {w | m.estimate n w∉interior K}+P (F n)ᶜ+P Tᶜ :=
      (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ = _ := by rw [hT,add_zero]

end Asymptotics.GenBetaMoving
end
