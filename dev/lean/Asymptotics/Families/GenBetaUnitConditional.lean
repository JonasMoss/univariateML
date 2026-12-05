module

public import Asymptotics.Families.GenBetaSingularRidge
public import Asymptotics.Families.GenBetaEdge
public import Asymptotics.Families.SupportExtremePlugIn
import all UnivariateML.Family.Endpoint2GeneralizedBeta
import all UnivariateML.Family.Endpoint
import all Asymptotics.Threshold.ParetoPower
import all Asymptotics.Threshold.Exponential

set_option linter.style.header false
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaUnitConditional

open Threshold UnivariateML.Endpoint UnivariateML.Endpoint2GeneralizedBeta

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At upper shape one, after removing one observation at the sample
maximum, the conditional likelihood is the exponential log-distance
likelihood with n-1 observations. -/
noncomputable def conditionalRate {b r : ℝ} (s : IIDSample P (powerLaw b r)) (n : ℕ) (w : Ω) :=
  ((n:ℝ)-1)/(n:ℝ)*(powerFit s n w).2

theorem rate_max {n : ℕ} (hn : 2≤n) (x : Fin n → ℝ) (j : Fin n)
    {M : ℝ} (hx : ∀ i, 0<x i) (hj : x j=M) (hle : ∀ i, x i≤M)
    (hne : ∃ i, x i<M) :
    let D := logDistanceSum x M
    let f := fun r : ℝ ↦ ∑ i ∈ Finset.univ.erase j, (log r-r*log (M/x i))
    ((n:ℝ)-1)/D∈Ioi 0 ∧ IsMaxOn f (Ioi 0) (((n:ℝ)-1)/D) := by
  dsimp only
  have hp := positive_distance_sum hx hle hne
  have hn' : 0<n-1 := by omega
  have hN : ((n-1:ℕ):ℝ)=(n:ℝ)-1 := by simp [Nat.cast_sub (show 1≤n by omega)]
  have hs : ∑ i ∈ Finset.univ.erase j, log (M/x i)=logDistanceSum x M := by
    have h := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (M/x i)) (Finset.mem_univ j)
    rw [hj,div_self (hj ▸ (hx j).ne'),log_one,add_zero] at h
    exact h
  have hf (r : ℝ) : (∑ i ∈ Finset.univ.erase j, (log r-r*log (M/x i)))=
      ((n:ℝ)-1)*log r-r*logDistanceSum x M := by
    rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_erase_of_mem (Finset.mem_univ j),
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,hN,hs]
  have hR : 0<((n:ℝ)-1)/logDistanceSum x M := div_pos (by rw [← hN]; positivity) hp
  refine ⟨hR,?_⟩
  intro r hr
  change (∑ i ∈ Finset.univ.erase j, (log r-r*log (M/x i))) ≤
    ∑ i ∈ Finset.univ.erase j, (log (((n:ℝ)-1)/logDistanceSum x M)-(((n:ℝ)-1)/logDistanceSum x M)*log (M/x i))
  rw [hf,hf]
  by_cases he : r=((n:ℝ)-1)/logDistanceSum x M
  · rw [he]
  · rw [← hN] at *
    exact (rate_strict_max (n:=n-1) hn' hp hr he).le


/-- Conditional estimator has the same endpoint and root-n product limit
as the closure likelihood fit. The deleted extremal observation has zero
log-distance, hence changes only the numerator of the fitted rate. -/
theorem conditional_limit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n:ℝ)*(b-(powerFit s n w).1),sqrt (n:ℝ)*(conditionalRate s n w-r)))
      atTop id (fun _ ↦ P) ((expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos hr hb)
  have H := power_joint_limit hb hr s
  have ht := boundedInProbability_of_limit H
  apply SupportMixedFit.transfer_joint_fit H
    (fun n ↦ (H.forall_aemeasurable n).fst)
  · intro n
    by_cases hn : n=0
    · subst n
      simp [conditionalRate]
    · have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))
      have hm := ((H.forall_aemeasurable n).snd.div_const (sqrt (n:ℝ))).const_add r
      have he : (fun w ↦ r+sqrt (n:ℝ)*((powerFit s n w).2-r)/sqrt (n:ℝ)) =
          fun w ↦ (powerFit s n w).2 := by
        funext w
        field_simp [hs.ne']
        ring
      change AEMeasurable (fun w ↦ r+sqrt (n:ℝ)*((powerFit s n w).2-r)/sqrt (n:ℝ)) P at hm
      rw [he] at hm
      exact ((hm.const_mul (((n:ℝ)-1)/(n:ℝ))).sub_const r).const_mul _
  · have he : (fun (n : ℕ) w ↦ ((n:ℝ)*(b-(powerFit s n w).1))-((n:ℝ)*(b-(powerFit s n w).1))) = (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) := by funext n w; simp
    change TendstoInMeasure P (fun (n : ℕ) w ↦ ((n:ℝ)*(b-(powerFit s n w).1))-((n:ℝ)*(b-(powerFit s n w).1))) atTop (fun _ ↦ 0)
    rw [he]
    exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ by simp)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    rw [tendsto_order]
    refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
    intro η hη
    obtain ⟨R,hR,hT⟩ := ht η hη
    have hsc : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
      tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    have hN : Tendsto (fun n : ℕ ↦ (R/(n:ℝ)+r/sqrt (n:ℝ))) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv] using
        ((tendsto_natCast_atTop_atTop.inv_tendsto_atTop.const_mul R).add
          (hsc.inv_tendsto_atTop.const_mul r))
    filter_upwards [hT,hN.eventually (Iio_mem_nhds hε),eventually_gt_atTop (0:ℕ)] with n hT hN hn
    apply (measure_mono ?_).trans_lt hT
    intro w hw
    change ε≤‖sqrt (n:ℝ)*(conditionalRate s n w-r)-
      sqrt (n:ℝ)*((powerFit s n w).2-r)-0‖ at hw
    change R<‖((n:ℝ)*(b-(powerFit s n w).1),sqrt (n:ℝ)*((powerFit s n w).2-r))‖
    by_contra! h
    have hB : |sqrt (n:ℝ)*((powerFit s n w).2-r)|≤R := by
      rw [Prod.norm_def, max_le_iff] at h
      simpa [Real.norm_eq_abs] using h.2
    have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hn'
    have he : sqrt (n:ℝ)*(conditionalRate s n w-r)-
      sqrt (n:ℝ)*((powerFit s n w).2-r)-0 =
        -(sqrt (n:ℝ)*((powerFit s n w).2-r)/(n:ℝ)+r/sqrt (n:ℝ)) := by
      unfold conditionalRate
      field_simp [hn'.ne',hs.ne']
      ring_nf
      rw [sq_sqrt hn'.le]
      ring
    rw [Real.norm_eq_abs,he,abs_neg] at hw
    have hh := (abs_add_le (sqrt (n:ℝ)*((powerFit s n w).2-r)/(n:ℝ)) (r/sqrt (n:ℝ)))
    rw [abs_div,abs_of_pos hn',abs_of_pos (div_pos hr hs)] at hh
    have hle := hh.trans (add_le_add (div_le_div_of_nonneg_right hB hn'.le) le_rfl)
    exact (not_lt_of_ge (hw.trans hle)) hN


/-- The statistic is the actual conditional maximum at the sample maximum,
not an assumed near-maximizer. The observations other than j are used. -/
theorem conditional_fit_max {b r : ℝ} (s : IIDSample P (powerLaw b r)) {n : ℕ}
    (hn : 2≤n) (w : Ω) (j : Fin n) (hx : ∀ i : Fin n,0<s.obs i w)
    (hj : s.obs j w=sampleMax s n w) (hne : ∃ i : Fin n,s.obs i w<sampleMax s n w) :
    (powerFit s n w).1=sampleMax s n w ∧
    conditionalRate s n w∈Ioi 0 ∧
    IsMaxOn (fun z : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
      (log z-z*log (sampleMax s n w/s.obs i w))) (Ioi 0) (conditionalRate s n w) := by
  have hn' : 0<n := by omega
  let x : Fin n → ℝ := fun i ↦ s.obs i w
  let M := sampleMax s n w
  have hle : ∀ i, x i≤M := by
    intro i
    rw [show M=sampleMax s n w from rfl,sampleMax_eq_fin s hn']
    exact (max_spec hn' x).1 i
  have hM : 0<M := (hx j).trans_le (hle j)
  have hfit : powerFit s n w=(M,(n:ℝ)/logDistanceSum x M) := by
    unfold powerFit
    rw [dite_eq_left hn']
    change (UnivariateML.Endpoint.ParetoPower.Family.extreme .power hn' x,
      (n:ℝ)/UnivariateML.Endpoint.ParetoPower.gap .power x
        (UnivariateML.Endpoint.ParetoPower.Family.extreme .power hn' x))=_
    have he : UnivariateML.Endpoint.ParetoPower.Family.extreme .power hn' x=M := by
      exact (sampleMax_eq_fin s hn' w).symm
    rw [he,UnivariateML.Endpoint.ParetoPower.power_gap hx hM]
    rfl
  have he : conditionalRate s n w=((n:ℝ)-1)/logDistanceSum x M := by
    unfold conditionalRate
    rw [hfit]
    have hnR : (n:ℝ)≠0 := by exact_mod_cast hn'.ne'
    field_simp [hnR]
  refine ⟨congrArg Prod.fst hfit,?_⟩
  rw [he]
  exact rate_max hn x j hx hj hle hne

/-- Reporting either coefficient when its partner is held at c > 0.
When both coefficients are free only their product can be identified. -/
theorem conditional_held_limit {b r c : ℝ} (hb : 0<b) (hr : 0<r) (hc : 0<c)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n:ℝ)*(b-(powerFit s n w).1),sqrt (n:ℝ)*(conditionalRate s n w/c-r/c)))
      atTop id (fun _ ↦ P) ((expMeasure (r/b)).prod (gaussianReal 0 ((r/c)^2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos hr hb)
  let Q := (expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal)
  let T : ℝ × ℝ → ℝ × ℝ := Prod.map id (fun z ↦ z/c)
  have hT : Continuous T := continuous_id.prodMap (continuous_id.div_const c)
  have H := (conditional_limit hb hr s).continuous_comp hT
  have hmap : Q.map T=(expMeasure (r/b)).prod (gaussianReal 0 ((r/c)^2).toNNReal) := by
    unfold Q T
    rw [← Measure.map_prod_map _ _ measurable_id (show Measurable (fun z : ℝ ↦ z/c) from by fun_prop),
      Measure.map_id,gaussianReal_map_div_const,zero_div]
    congr 2
    rw [div_pow]
    apply NNReal.eq
    simp only [NNReal.coe_div, Real.coe_toNNReal _ (sq_nonneg r), NNReal.coe_mk, Real.coe_toNNReal _ (div_nonneg (sq_nonneg r) (sq_nonneg c))]
  have he (n : ℕ) (w : Ω) : T ((n:ℝ)*(b-(powerFit s n w).1),
      sqrt (n:ℝ)*(conditionalRate s n w-r)) =
      ((n:ℝ)*(b-(powerFit s n w).1),sqrt (n:ℝ)*(conditionalRate s n w/c-r/c)) := by
    apply Prod.ext
    · rfl
    · dsimp [T]; ring
  refine ⟨fun n ↦ ?_,aemeasurable_id,?_⟩
  · exact (H.forall_aemeasurable n).congr (ae_of_all _ (he n))
  · let : IsProbabilityMeasure (Q.map (T ∘ id)) := (Measure.isProbabilityMeasure_map_iff (hT.measurable.comp measurable_id).aemeasurable).mpr inferInstance
    have hEq : (⟨Q.map (T ∘ id), inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
        ⟨((expMeasure (r/b)).prod (gaussianReal 0 ((r/c)^2).toNNReal)).map id,inferInstance⟩ := by
      apply Subtype.ext
      change Q.map (T ∘ id)=((expMeasure (r/b)).prod (gaussianReal 0 ((r/c)^2).toNNReal)).map id
      rw [Function.comp_id,hmap,Measure.map_id]
    have ht := hEq ▸ H.tendsto
    apply ht.congr
    intro n
    apply Subtype.ext
    apply Measure.map_congr
    exact ae_of_all _ (he n)


/-- The conditional log likelihood in the original coefficients agrees
with the quotient criterion up to a data-only constant. Thus the
conditional maximizing set is the product ridge if both are free. -/
theorem conditional_logLik_eq {n : ℕ} (x : Fin n → ℝ) (j : Fin n)
    {M a c : ℝ} (hx : ∀ i,0<x i) (hM : 0<M) (ha : 0<a) (hc : 0<c) :
    (∑ i ∈ Finset.univ.erase j, UnivariateML.Endpoint2GeneralizedBeta.logLik
      (fun _ : Fin 1 ↦ x i) M a 1 c) =
      (∑ i ∈ Finset.univ.erase j, (log (a*c)-(a*c)*log (M/x i)))-
        ∑ i ∈ Finset.univ.erase j, log (x i) := by
  have he (i : Fin n) :
      UnivariateML.Endpoint2GeneralizedBeta.logLik (fun _ : Fin 1 ↦ x i) M a 1 c =
      log (a*c)-(a*c)*log (M/x i)-log (x i) := by
    rw [ridge_formula (fun _ ↦ hx i) hM ha hc]
    simp [logDistanceSum]
  simp_rw [he,Finset.sum_sub_distrib]


/-- At unit upper shape the log-distance experiment is exactly exponential.
This identifies the actual law used in the quotient limit. -/
theorem unit_distanceLaw {p : GenBetaPowerLocal.V} (hp : p∈GenBetaPowerLocal.positiveDomain)
    (hunit : p 2=1) :
    GenBetaMoving.physicalLaw 0 p=expMeasure (p 0*p 1) := by
  unfold GenBetaMoving.physicalLaw expMeasure gammaMeasure
  apply withDensity_congr_ae
  have hz : ∀ᵐ x : ℝ ∂volume, x≠0 := by
    rw [ae_iff]
    simpa only [not_not, Set.setOf_eq_eq_singleton] using (measure_singleton (μ:=volume) (0:ℝ))
  filter_upwards [hz] with x hx
  by_cases hpos : 0<x
  · rw [GenBetaEdge.positive_gap_formula hpos hp,sub_zero,hunit,sub_self,rpow_zero,mul_one,
      logBeta_one hp.2.1,sub_neg_eq_add,← log_mul hp.1.ne' hp.2.1.ne',
      exp_log (mul_pos hp.1 hp.2.1),gammaPDF,gammaPDFReal,if_pos hpos.le,
      rpow_one,Gamma_one,div_one,sub_self,rpow_zero,mul_one]
    congr 1
    ring
  · have hn : x<0 := lt_of_le_of_ne (le_of_not_gt hpos) hx
    simp [GenBetaMoving.density,hpos,gammaPDF_of_neg hn]


theorem unit_map_eq (b r : ℝ) : (expMeasure r).map (fun d ↦ b*exp (-d))=powerLaw b r := by
  unfold powerLaw
  rfl

theorem physical_unit_map_eq {p : GenBetaPowerLocal.V}
    (hp : p∈GenBetaPowerLocal.positiveDomain) (hunit : p 2=1) (b : ℝ) :
    (GenBetaMoving.physicalLaw 0 p).map (fun d ↦ b*exp (-d))=powerLaw b (p 0*p 1) := by
  rw [unit_distanceLaw hp hunit,unit_map_eq]

noncomputable def unitSample {p : GenBetaPowerLocal.V}
    (hp : p∈GenBetaPowerLocal.positiveDomain) (hunit : p 2=1) (b : ℝ)
    (s : IIDSample P (GenBetaMoving.physicalLaw 0 p)) :
    IIDSample P (powerLaw b (p 0*p 1)) where
  obs i w := b*exp (-s.obs i w)
  independent := s.independent.comp (fun _ d ↦ b*exp (-d)) (fun _ ↦ by fun_prop)
  law i := by
    have h : HasLaw (fun d : ℝ ↦ b*exp (-d)) (powerLaw b (p 0*p 1)) (GenBetaMoving.physicalLaw 0 p) :=
      ⟨(by fun_prop : Measurable (fun d : ℝ ↦ b*exp (-d))).aemeasurable,physical_unit_map_eq hp hunit b⟩
    exact h.comp (s.law i)

theorem unitSample_obs {p : GenBetaPowerLocal.V}
    (hp : p∈GenBetaPowerLocal.positiveDomain) (hunit : p 2=1) (b : ℝ)
    (s : IIDSample P (GenBetaMoving.physicalLaw 0 p)) (i : ℕ) (w : Ω) :
    (unitSample hp hunit b s).obs i w=b*exp (-s.obs i w) := by
  rfl

theorem powerLaw_noAtoms {b r : ℝ} (hb : 0<b) (hr : 0<r) :
    NullSingletonClass (powerLaw b r) := by
  let : NullSingletonClass (expMeasure r) := exp_nullSingleton
  unfold powerLaw
  constructor
  intro x
  rw [Measure.map_apply (by fun_prop) (measurableSet_singleton x)]
  have hinj : Function.Injective (fun y : ℝ ↦ b*exp (-y)) := by
    intro y z h
    exact neg_inj.mp (exp_injective (mul_left_cancel₀ hb.ne' h))
  by_cases hx : ∃ y, b*exp (-y)=x
  · obtain ⟨y,hy⟩ := hx
    rw [← hy]
    rw [show (fun y : ℝ ↦ b*exp (-y)) ⁻¹' {b*exp (-y)}={y} by
      ext z; simp only [mem_preimage,mem_singleton_iff]; exact hinj.eq_iff,measure_singleton]
  · rw [show (fun y : ℝ ↦ b*exp (-y)) ⁻¹' {x}=∅ by
      ext y; simp only [mem_preimage,mem_singleton_iff,mem_empty_iff_false,iff_false]
      exact fun h ↦ hx ⟨y,h⟩,measure_empty]

/-- With probability one, all observations other than the selected maximum
are strictly within the fitted support, and the conditional rate is a
maximizer of the genuine remaining likelihood. -/
theorem conditional_fit_ae {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (powerLaw b r)) {n : ℕ} (hn : 2≤n) :
    ∀ᵐ w ∂P, ∃ j : Fin n, s.obs j w=sampleMax s n w ∧
      (∀ i : Fin n, i≠j → s.obs i w<sampleMax s n w) ∧
      conditionalRate s n w∈Ioi 0 ∧
      IsMaxOn (fun z : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
        (log z-z*log (sampleMax s n w/s.obs i w))) (Ioi 0) (conditionalRate s n w) := by
  let ν := powerLaw b r
  let : NullSingletonClass ν := powerLaw_noAtoms hb hr
  have hpos := sample_positive (g:=fun y ↦ b*exp (-y)) (by fun_prop)
    (fun _ ↦ mul_pos hb (exp_pos _)) s
  have hpair (i j : Fin n) : ∀ᵐ w ∂P, i≠j → s.obs i w≠s.obs j w := by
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
      rw [he,measure_singleton]
    have hi := (s.independent.indepFun hneq).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq,(s.law j).map_eq] at hi
    have h : ∀ᵐ w ∂P, s.obs i w≠s.obs j w := by
      change P {w | ¬s.obs i w≠s.obs j w}=0
      simp only [not_not]
      rw [← hnull,← hi,Measure.map_apply_of_aemeasurable
        ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD]
      rfl
    exact h.mono fun _ hw _ ↦ hw
  filter_upwards [hpos,ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (hpair i)] with w hw hd
  have hn' : 0<n := by omega
  have hM := max_spec hn' (fun i : Fin n ↦ s.obs i w)
  rw [← sampleMax_eq_fin s hn'] at hM
  obtain ⟨j,hj⟩ := hM.2
  have hstrict (i : Fin n) (hi : i≠j) : s.obs i w<sampleMax s n w :=
    lt_of_le_of_ne (hM.1 i) (by rw [← hj]; exact hd i j hi)
  have hne : ∃ i : Fin n,s.obs i w<sampleMax s n w := by
    by_cases h : j=⟨0,hn'⟩
    · exact ⟨⟨1,by omega⟩,hstrict _ (by rw [h]; intro he; have := congrArg Fin.val he; simp at this)⟩
    · exact ⟨⟨0,hn'⟩,hstrict _ (Ne.symm h)⟩
  exact ⟨j,hj,hstrict,(conditional_fit_max s hn w j (fun i ↦ hw i) hj hne).2⟩

end Asymptotics.GenBetaUnitConditional
