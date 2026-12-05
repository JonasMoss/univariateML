module

public import Asymptotics.Families.NSBetaConditionalScore
public import Asymptotics.Families.SupportScalarInverse
import all Asymptotics.Families.Beta
import all UnivariateML.Family.Endpoint
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Deriv

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaConditionalFit
open NSBetaConditionalScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def partition (a : ℝ) (b : ℝ) := Beta.logPartition (a,b)
noncomputable def moment (a : ℝ) := deriv (partition a)

theorem partition_analytic {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    AnalyticAt ℝ (partition a) b := by
  have H := Beta.analyticAt_partition_line (p:=(a,0)) (h:=(0,1)) (t:=b)
    (by change 0<a+ b*0 ∧ 0<(0:ℝ)+b*1; simpa using And.intro ha hb)
  convert H using 1
  funext t
  simp [partition]

theorem moment_eq {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    moment a b=mean a b := by
  have H := (Beta.directional_partition_moments (p:=(a,b)) ⟨ha,hb⟩ (0,1)).2.1
  have he : (fun t : ℝ ↦ Beta.logPartition ((a,b)+t•(0,1)))=fun t ↦ partition a (b+t) := by
    funext t
    simp [partition]
  rw [he,deriv_comp_const_add] at H
  have hf : Beta.directionStatistic (0,1)=statistic := by funext x; simp [Beta.directionStatistic,statistic]
  rw [hf] at H
  simpa [moment,mean] using H

theorem moment_strictDeriv {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    HasStrictDerivAt (moment a) (info a b) b := by
  have H := (Beta.directional_partition_moments (p:=(a,b)) ⟨ha,hb⟩ (0,1)).2.2
  have he : (fun t : ℝ ↦ Beta.logPartition ((a,b)+t•(0,1)))=fun t ↦ partition a (b+t) := by
    funext t
    simp [partition]
  rw [he,iteratedDeriv_succ,iteratedDeriv_one] at H
  have hd : deriv (fun t : ℝ ↦ partition a (b+t))=fun t ↦ deriv (partition a) (b+t) := by
    funext t
    rw [deriv_comp_const_add]
  rw [hd,deriv_comp_const_add] at H
  have hf : Beta.directionStatistic (0,1)=statistic := by funext x; simp [Beta.directionStatistic,statistic]
  rw [hf,add_zero] at H
  have hA : AnalyticAt ℝ (moment a) b := (partition_analytic ha hb).deriv
  exact hA.hasStrictDerivAt.congr_deriv H

/-- The conditional shape log likelihood is concave. Its root is
a global maximizer with the endpoint held at the sample extreme. -/
theorem moment_max {a z t : ℝ} (ha : 0<a) (hz : 0<z)
    (hroot : moment a z=t) :
    IsMaxOn (fun q : ℝ ↦ t*q-partition a q) (Ioi 0) z := by
  have hc : ConvexOn ℝ (Ioi (0:ℝ)) (partition a) := by
    let A : ℝ→ᵃ[ℝ] ℝ × ℝ :=
      { toFun := fun q ↦ (a,q)
        linear := (0 : ℝ→ₗ[ℝ] ℝ).prod LinearMap.id
        map_vadd' := by intro x y; ext <;> simp [add_comm] }
    have H := UnivariateML.Beta.logBeta_strictConvex.convexOn.comp_affineMap A
    have hD : A⁻¹' UnivariateML.Beta.domain=Ioi 0 := by
      ext x
      change (0<a ∧ 0<x) ↔ 0<x
      simp [ha]
    rw [hD] at H
    exact H
  have hd : HasDerivAt (partition a) t z := by
    rw [← hroot]
    exact (partition_analytic ha hz).differentiableAt.hasDerivAt
  intro q hq
  change t*q-partition a q≤t*z-partition a z
  rcases lt_trichotomy z q with h | rfl | h
  · have H := hc.le_slope_of_hasDerivAt hz hq h hd
    rw [slope_def_field] at H
    have HH := (le_div_iff₀ (sub_pos.mpr h)).mp H
    linarith
  · rfl
  · have H := hc.slope_le_of_hasDerivAt hq hz h hd
    rw [slope_def_field] at H
    have HH := (div_le_iff₀ (sub_pos.mpr h)).mp H
    linarith

/-- Actual conditional shape estimator (one edge shape held) obtained
by a measurable local inverse of the partition derivative. Concavity
makes the selected root a conditional MLE with probability tending to one.
The scale depends only on the remaining empirical sufficient statistic. -/
theorem exists_conditional_fit {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    ∃ m : ℕ→Ω→ℝ, (∀ n,AEMeasurable (m n) P) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈Ioi 0 ∧
        IsMaxOn (fun q ↦ conditionalMean s n w*q-partition a q) (Ioi 0) (m n w))})
        atTop (𝓝 0) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(m n w-b))
        atTop id (fun _ ↦ P) (gaussianReal 0 (info a b)⁻¹.toNNReal) := by
  obtain ⟨g,hgm,hg,hgb,hroot⟩ := SupportScalarInverse.exists_inverse (moment_strictDeriv ha hb) (info_pos ha hb).ne'
  rw [moment_eq ha hb] at hg hgb hroot
  let m n w := g (conditionalMean s n w)
  have H := conditional_mean_limit ha hb ha2 s
  refine ⟨m,fun n ↦ hgm.comp_aemeasurable (conditionalMean_measurable s n),?_,?_⟩
  · have hpos : ∀ᶠ y in 𝓝 (mean a b), 0<g y := by
      exact hg.continuousAt.eventually (Ioi_mem_nhds (by rw [hgb]; exact hb))
    have hS : {y | 0<g y ∧ moment a (g y)=y}∈𝓝 (mean a b) := hpos.and hroot
    have hprob := SupportScalarInverse.neighborhood_probability (boundedInProbability_of_limit H) hS
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hprob (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro w hw
    change ¬(m n w∈Ioi 0 ∧ IsMaxOn (fun q ↦ conditionalMean s n w*q-partition a q) (Ioi 0) (m n w)) at hw
    intro hh
    change 0<g (conditionalMean s n w) ∧ moment a (g (conditionalMean s n w))=conditionalMean s n w at hh
    exact hw ⟨hh.1,moment_max ha hh.1 hh.2⟩
  · have hsc : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
      tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    have hd := SupportEdge.scalar_delta hsc (conditionalMean_measurable s) hg hgm H
    rw [hgb] at hd
    let Q := gaussianReal 0 (info a b).toNNReal
    let T := fun z : ℝ ↦ (info a b)⁻¹*z
    have hmap : Q.map T=gaussianReal 0 (info a b)⁻¹.toNNReal := by
      unfold Q T
      rw [gaussianReal_map_const_mul,mul_zero]
      congr 1
      apply NNReal.eq
      simp only [NNReal.coe_mul,Real.coe_toNNReal _ (info_pos ha hb).le,
        Real.coe_toNNReal _ (inv_nonneg.mpr (info_pos ha hb).le),NNReal.coe_mk]
      field_simp [(info_pos ha hb).ne']
    have hT : Measurable T := by unfold T; fun_prop
    refine ⟨hd.forall_aemeasurable,aemeasurable_id,?_⟩
    let : IsProbabilityMeasure (Q.map T) := (Measure.isProbabilityMeasure_map_iff hT.aemeasurable).mpr inferInstance
    have he : (⟨Q.map T,inferInstance⟩ : ProbabilityMeasure ℝ)=
        ⟨(gaussianReal 0 (info a b)⁻¹.toNNReal).map id,inferInstance⟩ := by
      apply Subtype.ext
      change Q.map T=(gaussianReal 0 (info a b)⁻¹.toNNReal).map id
      rw [hmap,Measure.map_id]
    exact he ▸ hd.tendsto


theorem beta_sample_good {a b : ℝ} (s : IIDSample P (betaMeasure a b)) {n : ℕ} (hn : 0<n) :
    ∀ᵐ w ∂P, ∃ j : Fin n, s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,0<s.obs i w ∧ s.obs i w<1) ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) := by
  let ν := betaMeasure a b
  have hpos : ∀ᵐ w ∂P,∀ i : ℕ,s.obs i w∈Ioo (0:ℝ) 1 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioo)).mpr (Beta.beta_ae_interior a b)
  have hpair (i j : Fin n) : ∀ᵐ w ∂P,i≠j → s.obs i w≠s.obs j w := by
    by_cases hij : i=j
    · exact ae_of_all _ fun _ h ↦ False.elim (h hij)
    have hneq : (i:ℕ)≠(j:ℕ) := fun h ↦ hij (Fin.ext h)
    let D := {z : ℝ × ℝ | z.1=z.2}
    have hD : MeasurableSet D := (isClosed_eq continuous_fst continuous_snd).measurableSet
    have hnull : (ν.prod ν) D=0 := by
      apply Measure.measure_prod_null_of_ae_null hD
      apply ae_of_all
      intro x
      have he : Prod.mk x ⁻¹' D={x} := by ext y; simp [D,eq_comm]
      change ν (Prod.mk x ⁻¹' D)=0
      rw [he]
      exact withDensity_absolutelyContinuous _ _ (measure_singleton x)
    have hi := (s.independent.indepFun hneq).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq,(s.law j).map_eq] at hi
    have h : ∀ᵐ w ∂P,s.obs i w≠s.obs j w := by
      change P {w | ¬s.obs i w≠s.obs j w}=0
      simp only [not_not]
      rw [← hnull,← hi,Measure.map_apply_of_aemeasurable
        ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD]
      rfl
    exact h.mono fun _ hw _ ↦ hw
  filter_upwards [hpos,ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (hpair i)] with w hp hd
  have hm := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)
  rw [← Threshold.sampleMin_eq_fin s hn] at hm
  obtain ⟨j,hj⟩ := hm.2
  refine ⟨j,hj,fun i ↦ hp i,fun i hi ↦ lt_of_le_of_ne (hm.1 i) ?_⟩
  rw [← hj]
  exact Ne.symm (hd i j hi)

theorem remaining_contrast {n : ℕ} (hn : 2≤n) (d : Fin n→ℝ) (j : Fin n) {m : ℝ}
    (hj : d j=m) (hm : m<1) (hd : ∀ i,d i<1) (a q z : ℝ) :
    (∑ i ∈ Finset.univ.erase j,
      (NSBeta.logDensity m 1 (d i) (WithLp.toLp 2 ![a,q]) -
       NSBeta.logDensity m 1 (d i) (WithLp.toLp 2 ![a,z]))) =
    ((n:ℝ)-1)*((q-z)*(((∑ i,statistic (d i))-(n:ℝ)*log (1-m))/((n:ℝ)-1))-
      (partition a q-partition a z)) := by
  have H := NSBetaMixedContrast.conditional_opposite_shape d j a z q m hm hd
  have he (i : Fin n) : Beta.pairLogDensity (d i) (a,q) - Beta.pairLogDensity (d i) (a,z) =
      (q-z)*statistic (d i)-(partition a q-partition a z) := by
    unfold Beta.pairLogDensity statistic partition
    ring
  simp_rw [he,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,hj] at H
  unfold statistic at H ⊢
  have hnR : (2:ℝ)≤n := by exact_mod_cast hn
  have hn1 : (n:ℝ)-1≠0 := by linarith
  field_simp [hn1]
  rw [Finset.sum_sub_distrib]
  unfold partition at H ⊢
  nlinarith [show (q-z)*((∑ i,log (1-d i))-(n:ℝ)*log (1-m)) =
    (q-z)*(∑ i,log (1-d i))-(n:ℝ)*(q-z)*log (1-m) by ring]

/-- Actual remaining-sample conditional likelihood maximizer and its
Gaussian inverse-information limit. The contact observation is excluded.
The opposite endpoint is held fixed at one; reflection gives the
upper-moving case. -/
theorem physical_conditional_fit {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    ∃ m : ℕ→Ω→ℝ, (∀ n,AEMeasurable (m n) P) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈Ioi 0 ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w ∧ s.obs i w<1) ∧
          IsMaxOn (fun q : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (WithLp.toLp 2 ![a,q]))
            (Ioi 0) (m n w))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(m n w-b))
        atTop id (fun _ ↦ P) (gaussianReal 0 (info a b)⁻¹.toNNReal) := by
  obtain ⟨m,hm,hmax,hlim⟩ := exists_conditional_fit ha hb ha2 s
  refine ⟨m,hm,?_,hlim⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [beta_sample_good s (show 0<n by omega)] with w hw
  obtain ⟨j,hj,hpos,hstrict⟩ := hw
  intro hbad hgood
  apply hbad
  have hgood' : m n w∈Ioi 0 ∧
      IsMaxOn (fun q ↦ conditionalMean s n w*q-partition a q) (Ioi 0) (m n w) := by
    exact hgood
  refine ⟨hgood'.1,j,hj,fun i hi ↦ ⟨hstrict i hi,(hpos i).2⟩,?_⟩
  intro q hq
  have hmax' := hgood'.2 hq
  change conditionalMean s n w*q-partition a q≤conditionalMean s n w*m n w-partition a (m n w) at hmax'
  have h := remaining_contrast hn (fun i : Fin n ↦ s.obs i w) j hj
    (hj ▸ (hpos j).2) (fun i ↦ (hpos i).2) a q (m n w)
  have he : (∑ i : Fin n,statistic (s.obs i w)) = ∑ i ∈ Finset.range n,statistic (s.obs i w) :=
    Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ statistic (s.obs i w)) n
  rw [he] at h
  change _ = ((n:ℝ)-1)*((q-m n w)*conditionalMean s n w-(partition a q-partition a (m n w))) at h
  have hh : (q-m n w)*conditionalMean s n w-(partition a q-partition a (m n w))≤0 := by linarith
  have hn' : (2:ℝ)≤n := by exact_mod_cast hn
  have hnR : 0≤(n:ℝ)-1 := by linarith
  have hle := mul_nonpos_of_nonneg_of_nonpos hnR hh
  rw [← h,Finset.sum_sub_distrib] at hle
  change (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (WithLp.toLp 2 ![a,q])) ≤
    ∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (WithLp.toLp 2 ![a,m n w])
  exact sub_nonpos.mp hle

end Asymptotics.NSBetaConditionalFit
