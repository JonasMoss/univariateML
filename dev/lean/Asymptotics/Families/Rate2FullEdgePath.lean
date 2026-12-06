module
public import Asymptotics.Families.Rate2JointHardWindow
public import Asymptotics.Families.Rate2WindowTransfer
public import Asymptotics.Families.Rate2UniformTailProbability
public import Asymptotics.Families.Twopiece4GedPathLaw
import all Asymptotics.Families.Rate2JointHardWindow
import all Asymptotics.Families.Rate2SoftminStability
import all UnivariateML.Family.Endpoint
import Mathlib.Topology.ContinuousMap.Algebra

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Rate2FullEdgePath
open Rate2JointGrid Rate2JointHardWindow Rate2SoftminStability Threshold
open TauCeti.Probability

abbrev Index (a R : ℝ) := Icc a R

noncomputable def kernel {a R : ℝ} (ha : 0<a) (y : ℝ) : C(Index a R,ℝ) :=
  ⟨fun p ↦ exp (-max y 0/(p:ℝ)),continuous_exp.comp (continuous_const.div
    continuous_subtype_val (fun p ↦ (ha.trans_le p.property.1).ne'))⟩

theorem kernel_lipschitz {a R : ℝ} (ha : 0<a) (u v : ℝ) (p : Index a R) :
    |kernel ha u p-kernel ha v p|≤(1/a)*|u-v| := by
  have hP : 0<(p:ℝ) := ha.trans_le p.property.1
  have h (x y : ℝ) (hx : 0≤x) (hxy : x≤y) :
      |exp (-x/(p:ℝ))-exp (-y/(p:ℝ))|≤(y-x)/(p:ℝ) := by
    have hle : exp (-y/(p:ℝ))≤exp (-x/(p:ℝ)) :=
      exp_le_exp.mpr (div_le_div_of_nonneg_right (neg_le_neg hxy) hP.le)
    have hE : exp (-y/(p:ℝ))=exp (-x/(p:ℝ))*exp (-(y-x)/(p:ℝ)) := by
      rw [←exp_add]; congr 1; ring
    rw [abs_of_nonneg (sub_nonneg.mpr hle),hE,←mul_one_sub]
    have h1 : 1-exp (-(y-x)/(p:ℝ))≤(y-x)/(p:ℝ) := by
      have H := add_one_le_exp (-(y-x)/(p:ℝ))
      have H' : -((y-x)/(p:ℝ))+1≤exp (-(y-x)/(p:ℝ)) := by
        rw [←neg_div]; exact H
      linarith only [H']
    have h2 : exp (-x/(p:ℝ))≤1 := exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hx) hP.le)
    have h3 : 0≤1-exp (-(y-x)/(p:ℝ)) := sub_nonneg.mpr
      (exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sub_nonneg.mpr hxy)) hP.le))
    exact (mul_le_of_le_one_left h3 h2).trans h1
  have h0 : |max u 0-max v 0|≤|u-v| := abs_max_sub_max_le_abs _ _ _
  have h1 : |exp (-max u 0/(p:ℝ))-exp (-max v 0/(p:ℝ))|≤|max u 0-max v 0|/(p:ℝ) := by
    rcases le_total (max u 0) (max v 0) with hh|hh
    · rw [abs_of_nonpos (sub_nonpos.mpr hh),neg_sub]
      exact h _ _ (le_max_right _ _) hh
    · rw [abs_sub_comm (exp _) (exp _),abs_of_nonneg (sub_nonneg.mpr hh)]
      exact h _ _ (le_max_right _ _) hh
  change |exp (-max u 0/(p:ℝ))-exp (-max v 0/(p:ℝ))|≤_
  apply h1.trans
  calc
    _ ≤ |u-v|/(p:ℝ) := div_le_div_of_nonneg_right h0 hP.le
    _ ≤ |u-v|/a := div_le_div_of_nonneg_left (abs_nonneg _) ha p.property.1
    _ = _ := by ring

theorem kernel_measurable {a R : ℝ} (ha : 0<a) : Measurable (kernel (R:=R) ha) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro p
  change Measurable (fun y : ℝ ↦ exp (-max y 0/(p:ℝ)))
  fun_prop

theorem kernel_norm {a R : ℝ} (ha : 0<a) (hR : 0<R) {y : ℝ} (hy : 0≤y) :
    ‖kernel (R:=R) ha y‖≤exp (-y/R) := by
  rw [ContinuousMap.norm_le _ (exp_pos _).le]
  intro p
  change |exp (-max y 0/(p:ℝ))|≤_
  rw [abs_of_pos (exp_pos _),max_eq_left hy]
  apply exp_le_exp.mpr
  rw [neg_div,neg_div]
  exact neg_le_neg (div_le_div_of_nonneg_left hy (ha.trans_le p.property.1) p.property.2)

noncomputable def arrivalMark (z : ℕ→ℝ) (i : ℕ) : ℝ :=
  arrival stdPoissonInterarrival (i+1) z

theorem arrivalMark_eq (z : ℕ→ℝ) (hz : ∀ i,0<z i) (i : ℕ) :
    arrivalMark z (i+1)=z 0+Twopiece4GedRaceConvergence.gap z i := by
  unfold arrivalMark Twopiece4GedRaceConvergence.gap
  rw [arrival_def]
  rw [NNReal.coe_sum,Finset.sum_range_succ']
  simp only [stdPoissonInterarrival_def,hz,ite_true,Real.coe_toNNReal _ (hz _).le]
  ring

theorem arrival_summable {R : ℝ} (hR : 0<R) :
    ∀ᵐ z ∂stdExpSpace,Summable (fun i ↦ exp (-arrivalMark z i/R)) := by
  filter_upwards [Twopiece4GedPathLaw.raw_positive,Twopiece4GedPathLaw.tail_good] with z hz hg
  rw [←summable_nat_add_iff 1]
  convert (Twopiece4GedPathLaw.gap_summable z hz hg hR).mul_left (exp (-z 0/R)) using 1
  ext i
  rw [arrivalMark_eq z hz,←exp_add]
  congr 1
  ring

theorem arrivalMark_pos (z : ℕ→ℝ) (i : ℕ) : 0<arrivalMark z i := by
  unfold arrivalMark
  rw [arrival_def,NNReal.coe_pos]
  exact (stdPoissonInterarrival_pos 0 z).trans_le
    (Finset.single_le_sum (f:=fun j ↦ stdPoissonInterarrival j z) (fun _ _ ↦ by positivity)
      (show 0∈Finset.range (i+1) by simp))

noncomputable def laplaceRace {a R : ℝ} (ha : 0<a) (z : ℕ→ℝ) : C(Index a R,ℝ) :=
  ∑' i,kernel ha (arrivalMark z i)

theorem laplaceRace_ae_limit {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    ∀ᵐ z ∂stdExpSpace,Tendsto (fun k : ℕ ↦ windowRace (k:ℝ≥0) (kernel (R:=R) ha) z)
      atTop (𝓝 (laplaceRace ha z)) := by
  have hnon := TauCeti.Probability.ae_tendsto_arrival_atTop_of_expMeasure (r:=1)
    iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival
  filter_upwards [hnon,arrival_summable hR] with z hz hs
  have hsum : Summable (fun i ↦ kernel (R:=R) ha (arrivalMark z i)) :=
    Summable.of_norm_bounded hs (fun i ↦ kernel_norm ha hR (arrivalMark_pos z i).le)
  have hN : Tendsto (fun k : ℕ ↦ stdPoissonProcess (k:ℝ≥0) z) atTop atTop := by
    simp_rw [stdPoissonProcess_def]
    exact (tendsto_renewalCountNat_atTop hz).comp tendsto_natCast_atTop_atTop
  have H := hsum.hasSum.tendsto_sum_nat.comp hN
  apply H.congr
  intro n
  unfold windowRace arrivalMark
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ kernel (R:=R) ha (arrival stdPoissonInterarrival (i+1) z : ℝ))]
  rfl

theorem laplaceRace_measurable {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    AEMeasurable (laplaceRace (R:=R) ha) stdExpSpace :=
  aemeasurable_of_tendsto_metrizable_ae atTop
    (fun k : ℕ ↦ (windowRace_measurable (k:ℝ≥0) (kernel ha) (kernel_measurable ha)).aemeasurable)
    (laplaceRace_ae_limit ha hR)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def laplaceSample {a R : ℝ} (ha : 0<a) (s : IIDSample P (uniformLaw 0 1))
    (n : ℕ) (ω : Ω) (b : Bool) : C(Index a R,ℝ) :=
  ∑ i : Fin n,kernel ha (edgeDepth n b (s.obs i.val ω))

theorem laplaceSample_measurable {a R : ℝ} (ha : 0<a) (s : IIDSample P (uniformLaw 0 1))
    (n : ℕ) (b : Bool) : AEMeasurable (fun ω ↦ laplaceSample (R:=R) ha s n ω b) P := by
  unfold laplaceSample
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact (kernel_measurable ha).comp_aemeasurable
    ((show Measurable (edgeDepth n b) by cases b <;> unfold edgeDepth <;> fun_prop).comp_aemeasurable
      (s.law i.val).aemeasurable)

noncomputable def depthMin (s : IIDSample P (uniformLaw 0 1)) (n : ℕ) (ω : Ω) (b : Bool) :=
  (n:ℝ)*(if b then 1-sampleMax s n ω else sampleMin s n ω)

theorem depthMin_measurable (s : IIDSample P (uniformLaw 0 1)) (n : ℕ) (b : Bool) :
    AEMeasurable (fun ω ↦ depthMin s n ω b) P := by
  cases b
  · exact (aemeasurable_sampleMin s n).const_mul _
  · exact (aemeasurable_const.sub ((aemeasurable_sampleMin (reflectedSample s) n).neg)).const_mul _

theorem sampleMinCap_eq (s : IIDSample P (uniformLaw 0 1)) {n : ℕ}
    (hn : 0<n) (ω : Ω) (b : Bool) (M : ℝ≥0) :
    sampleMinCap M s n ω b=min (M:ℝ) (depthMin s n ω b) := by
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  let d := depthMin s n ω b
  have hmin : ∀ i : Fin n,d≤edgeDepth n b (x i) := by
    intro i
    have hL := (UnivariateML.Endpoint.min_spec hn x).1 i
    have hR := (UnivariateML.Endpoint.max_spec hn x).1 i
    rw [←sampleMin_eq_fin s hn ω] at hL
    rw [←sampleMax_eq_fin s hn ω] at hR
    cases b
    · exact mul_le_mul_of_nonneg_left hL (Nat.cast_nonneg _)
    · exact mul_le_mul_of_nonneg_left (sub_le_sub_left hR 1) (Nat.cast_nonneg _)
  obtain ⟨l,hl⟩ := (UnivariateML.Endpoint.min_spec hn x).2
  obtain ⟨r,hr⟩ := (UnivariateML.Endpoint.max_spec hn x).2
  have hw : ∃ i : Fin n,edgeDepth n b (x i)=d := by
    cases b
    · refine ⟨l,?_⟩
      change (n:ℝ)*x l=(n:ℝ)*sampleMin s n ω
      rw [sampleMin_eq_fin s hn ω,hl]
    · refine ⟨r,?_⟩
      change (n:ℝ)*(1-x r)=(n:ℝ)*(1-sampleMax s n ω)
      rw [sampleMax_eq_fin s hn ω,hr]
  have H : cappedMin (M:ℝ) (fun i : Fin n ↦ edgeDepth n b (x i))=min (M:ℝ) d := by
    apply le_antisymm
    · obtain ⟨i,hi⟩ := hw
      exact le_min (cappedMin_le_cap _ _) (by
        rw [←hi]
        exact cappedMin_le_mark _ _ i)
    · unfold cappedMin firstMark
      apply Finset.le_inf'
      rintro i _
      cases i
      · exact min_le_left _ _
      · exact (min_le_right _ _).trans (hmin _)
  exact H

theorem raceMinCap_eq (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ arrival stdPoissonInterarrival n z) atTop atTop)
    (M : ℝ≥0) :
    raceMinCap M z=min (M:ℝ) (arrivalMark z 0) := by
  let N := stdPoissonProcess M z
  let y (i : Fin N) := arrivalMark z i.val
  have hmin : ∀ i : Fin N,arrivalMark z 0≤y i := by
    intro i
    have h : (1:ℕ) ≤ i.val+1 := by omega
    have H := (monotone_arrival (T:=stdPoissonInterarrival) z) h
    exact_mod_cast H
  by_cases hN : 0<N
  · have hf : y ⟨0,hN⟩=arrivalMark z 0 := rfl
    change cappedMin (M:ℝ) y=min (M:ℝ) (arrivalMark z 0)
    apply le_antisymm
    · exact le_min (cappedMin_le_cap _ _) (by rw [←hf]; exact cappedMin_le_mark _ _ _)
    · unfold cappedMin firstMark
      apply Finset.le_inf'
      rintro i _
      cases i
      · exact min_le_left _ _
      · exact (min_le_right _ _).trans (hmin _)
  · have hz0 : N=0 := by omega
    have hM : (M:ℝ)<arrivalMark z 0 := by
      have hh := (renewalCountNat_eq_iff hz).1 (show renewalCountNat stdPoissonInterarrival M z=0 by
        rw [←stdPoissonProcess_def]; exact hz0)
      exact_mod_cast hh.2
    rw [min_eq_left hM.le]
    change cappedMin (M:ℝ) y=M
    apply le_antisymm (cappedMin_le_cap _ _) _
    unfold cappedMin firstMark
    apply Finset.le_inf'
    rintro i _
    cases i with
    | none => exact le_rfl
    | some j => exact False.elim (by have H := j.isLt; omega)

theorem raceMinCap_ae_limit : ∀ᵐ z ∂stdExpSpace,
    Tendsto (fun k : ℕ ↦ raceMinCap (k:ℝ≥0) z) atTop (𝓝 (arrivalMark z 0)) := by
  filter_upwards [TauCeti.Probability.ae_tendsto_arrival_atTop_of_expMeasure (r:=1)
    iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival] with z hz
  apply tendsto_const_nhds.congr'
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (arrivalMark z 0))] with k hk
  rw [raceMinCap_eq z hz,min_eq_right (by exact_mod_cast hk)]

noncomputable def reflectedUniformSample (s : IIDSample P (uniformLaw 0 1)) :
    IIDSample P (uniformLaw 0 1) where
  obs i := fun ω ↦ 1-s.obs i ω
  independent := s.independent.comp (fun _ ↦ fun x : ℝ ↦ 1-x) (fun _ ↦ by fun_prop)
  law i := by
    have h := (show HasLaw (fun x : ℝ ↦ 1-x) ((uniformLaw 0 1).map (fun x : ℝ ↦ 1-x))
      (uniformLaw 0 1) from ⟨by fun_prop,rfl⟩).comp (s.law i)
    have he := Twopiece4SgedMarkedUniform.reflected_uniform (a:=0) (b:=1) (by norm_num)
    simp only [zero_add] at he
    rw [he] at h
    exact h

theorem sample_tail_norm {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (M : ℝ≥0) (s : IIDSample P (uniformLaw 0 1)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (b : Bool) (hs : ∀ i,s.obs i ω∈Ioo (0:ℝ) 1) :
    ‖laplaceSample (R:=R) ha s n ω b-windowSample M (kernel ha) s n ω b‖≤
      ∑ i∈Finset.range n,Rate2UniformTailProbability.tail n (M:ℝ) R
        (if b then 1-s.obs i ω else s.obs i ω) := by
  unfold laplaceSample windowSample
  rw [←Finset.sum_sub_distrib]
  apply (norm_sum_le _ _).trans
  rw [←Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ Rate2UniformTailProbability.tail n (M:ℝ) R
        (if b then 1-s.obs i ω else s.obs i ω))]
  apply Finset.sum_le_sum
  intro i _
  let x := if b then 1-s.obs i ω else s.obs i ω
  let y := edgeDepth n b (s.obs i ω)
  have he : y=(n:ℝ)*x := rfl
  have hx : 0<x := by
    cases b
    · exact (hs i).1
    · exact sub_pos.mpr (hs i).2
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hy : 0<y := by rw [he]; positivity
  change ‖kernel ha y-(Ioc (0:ℝ) (M:ℝ)).indicator (kernel ha) y‖≤
    Rate2UniformTailProbability.tail n (M:ℝ) R x
  by_cases hc : y≤M
  · rw [indicator_of_mem (show y∈Ioc (0:ℝ) (M:ℝ) from ⟨hy,hc⟩),sub_self,norm_zero]
    exact Rate2UniformTailProbability.tail_nonneg _ _ _ _
  · rw [indicator_of_notMem (show y∉Ioc (0:ℝ) (M:ℝ) from fun h ↦ hc h.2),sub_zero]
    have hx' : x∈Ioi ((M:ℝ)/(n:ℝ)) := by
      apply (div_lt_iff₀ hn').2
      rw [mul_comm]
      exact he ▸ lt_of_not_ge hc
    rw [Rate2UniformTailProbability.tail,indicator_of_mem hx']
    have H := kernel_norm ha hR hy.le
    rw [he] at H
    exact H.trans_eq (by congr 1; ring)

theorem sample_tail_path_prob {a R : ℝ} (ha : 0<a) (hR : 0<R) {ε : ℝ} (hε : 0<ε)
    (M : ℝ≥0) (s : IIDSample P (uniformLaw 0 1)) {n : ℕ} (hn : 0<n)
    (b : Bool) :
    P.real {ω | ε<dist (laplaceSample (R:=R) ha s n ω b) (windowSample M (kernel ha) s n ω b)}
      ≤R*exp (-(M:ℝ)/R)/ε := by
  have hs : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff measurableSet_Ioo.mem).mpr
      (Twopiece4SgedMarkedUniform.uniform_on_support (by norm_num : (0:ℝ)<1))
  have hsub : {ω | ε<dist (laplaceSample (R:=R) ha s n ω b) (windowSample M (kernel ha) s n ω b)}
      ≤ᵐ[P] {ω | ε≤∑ i∈Finset.range n,Rate2UniformTailProbability.tail n (M:ℝ) R
        (if b then 1-s.obs i ω else s.obs i ω)} := by
    filter_upwards [hs] with ω hw hω
    have hh := sample_tail_norm ha hR M s hn ω b hw
    exact (lt_of_lt_of_le (by simpa [dist_eq_norm] using hω) hh).le
  apply (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans
  cases b
  · exact Rate2UniformTailProbability.sample_tail_probability s hn hR hε M
  · exact Rate2UniformTailProbability.sample_tail_probability (reflectedUniformSample s) hn hR hε M

/-- Full joint weak convergence of the two positive-temperature
Laplace paths and the actual (unclipped) hard extrema.
Both edges and the hard trace come from the same empirical sample. -/
theorem full_edge_limit {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (fun n ω ↦
      ((laplaceSample (R:=R) ha s n ω false,depthMin s n ω false),
       (laplaceSample (R:=R) ha s n ω true,depthMin s n ω true)))
      atTop (fun z : RacePair ↦
        ((laplaceRace (R:=R) ha z.1,arrivalMark z.1 0),(laplaceRace (R:=R) ha z.2,arrivalMark z.2 0)))
      (fun _ ↦ P) racePairLaw := by
  let X (n : ℕ) (ω : Ω) :=
    ((laplaceSample (R:=R) ha s n ω false,depthMin s n ω false),
      (laplaceSample (R:=R) ha s n ω true,depthMin s n ω true))
  let Y (z : RacePair) :=
    ((laplaceRace (R:=R) ha z.1,arrivalMark z.1 0),(laplaceRace (R:=R) ha z.2,arrivalMark z.2 0))
  let Xw (k n : ℕ) (ω : Ω) :=
    ((windowSample ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) s n ω false,sampleMinCap ((k+1:ℕ):ℝ≥0) s n ω false),
      (windowSample ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) s n ω true,sampleMinCap ((k+1:ℕ):ℝ≥0) s n ω true))
  let Yw (k : ℕ) (z : RacePair) :=
    ((windowRace ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) z.1,raceMinCap ((k+1:ℕ):ℝ≥0) z.1),
      (windowRace ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) z.2,raceMinCap ((k+1:ℕ):ℝ≥0) z.2))
  have hXm : ∀ n,AEMeasurable (X n) P := fun n ↦
    ((laplaceSample_measurable (R:=R) ha s n false).prodMk (depthMin_measurable s n false)).prodMk
      ((laplaceSample_measurable (R:=R) ha s n true).prodMk (depthMin_measurable s n true))
  have hm1 : MeasurePreserving (Prod.fst : RacePair→(ℕ→ℝ)) racePairLaw stdExpSpace :=
    ⟨measurable_fst,by simp [racePairLaw]⟩
  have hm2 : MeasurePreserving (Prod.snd : RacePair→(ℕ→ℝ)) racePairLaw stdExpSpace :=
    ⟨measurable_snd,by simp [racePairLaw]⟩
  have hfirst : Measurable (fun z : ℕ→ℝ ↦ arrivalMark z 0) :=
    measurable_subtype_coe.comp (measurable_arrival measurable_stdPoissonInterarrival _)
  have hYm : AEMeasurable Y racePairLaw := by
    exact ((((laplaceRace_measurable (R:=R) ha hR).aestronglyMeasurable.comp_measurePreserving hm1).aemeasurable).prodMk
      (hfirst.comp measurable_fst).aemeasurable).prodMk
      ((((laplaceRace_measurable (R:=R) ha hR).aestronglyMeasurable.comp_measurePreserving hm2).aemeasurable).prodMk
        (hfirst.comp measurable_snd).aemeasurable)
  have hw (k : ℕ) : TendstoInDistribution (Xw k) atTop (Yw k) (fun _ ↦ P) racePairLaw :=
    window_pair_hard_limit _ (by positivity) (kernel (R:=R) ha) (kernel_measurable ha) (by positivity : 0≤1/a)
      (kernel_lipschitz ha) s
  have hYlim : ∀ᵐ z ∂racePairLaw,Tendsto (fun k ↦ Yw k z) atTop (𝓝 (Y z)) := by
    have h := (laplaceRace_ae_limit (R:=R) ha hR).and raceMinCap_ae_limit
    filter_upwards [hm1.quasiMeasurePreserving.ae h,hm2.quasiMeasurePreserving.ae h] with z hL hR'
    exact (((hL.1.comp (tendsto_add_atTop_nat 1)).prodMk_nhds
      (hL.2.comp (tendsto_add_atTop_nat 1))).prodMk_nhds
      ((hR'.1.comp (tendsto_add_atTop_nat 1)).prodMk_nhds
        (hR'.2.comp (tendsto_add_atTop_nat 1))))
  have hYprob := tendstoInMeasure_of_tendsto_ae (fun k ↦ (hw k).aemeasurable_limit.aestronglyMeasurable) hYlim
  apply Rate2WindowTransfer.window_transfer X Y hXm hYm Xw Yw hw
  intro δ hδ η hη
  let e : ℝ≥0∞ := (min η 1)/3
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have htop : e≠⊤ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  have hreal : 0<e.toReal := ENNReal.toReal_pos he.ne' htop
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have hD : TendstoInDistribution (fun n ω ↦ (depthMin s n ω false,depthMin s n ω true))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (expMeasure 1)) := by
    simpa [depthMin] using uniform_joint_limit (by norm_num : (0:ℝ)<1) s
  obtain ⟨B,hB,hBtail⟩ := boundedInProbability_of_limit hD e he
  have htail : Tendsto (fun k : ℕ ↦ R*exp (-((k+1:ℕ):ℝ)/R)/δ) atTop (𝓝 0) := by
    have h := (tendsto_natCast_atTop_atTop (R:=ℝ)).comp (tendsto_add_atTop_nat 1)
    have h' := (tendsto_const_mul_atBot_of_neg (neg_lt_zero.mpr (one_div_pos.mpr hR))).2 h
    have H := ((tendsto_exp_atBot.comp h').const_mul R).div_const δ
    simp only [mul_zero,zero_div] at H
    apply H.congr
    intro k
    change R*exp (-(1/R)*((k+1:ℕ):ℝ))/δ=R*exp (-((k+1:ℕ):ℝ)/R)/δ
    rw [show -(1/R)*((k+1:ℕ):ℝ)= -((k+1:ℕ):ℝ)/R by ring]
  have hYprob' := (tendstoInMeasure_iff_dist.mp hYprob δ hδ).eventually (Iio_mem_nhds hη)
  obtain ⟨k,⟨hkY,hkB⟩,hktail⟩ := (hYprob'.and
    ((tendsto_natCast_atTop_atTop (R:=ℝ)).comp (tendsto_add_atTop_nat 1) |>.eventually
      (eventually_ge_atTop B)) |>.and (htail.eventually (Iio_mem_nhds hreal))).exists
      -- normalized conjunction destructuring below
  refine ⟨k,?_,?_⟩
  · filter_upwards [hBtail,eventually_gt_atTop (0:ℕ)] with n hnB hn
    let D := {ω | B<‖(depthMin s n ω false,depthMin s n ω true)‖}
    let A (b : Bool) := {ω | δ<dist (laplaceSample (R:=R) ha s n ω b)
      (windowSample ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) s n ω b)}
    have hA (b : Bool) : P (A b)≤e := by
      have H := sample_tail_path_prob ha hR hδ ((k+1:ℕ):ℝ≥0) s hn b
      apply (ENNReal.toReal_le_toReal (measure_ne_top _ _) htop).1
      exact H.trans (by simpa using hktail.le)
    have hsub : {ω | δ<dist (X n ω) (Xw k n ω)}⊆D∪(A false∪A true) := by
      intro ω hw'
      by_contra! hb
      have hB' : ‖(depthMin s n ω false,depthMin s n ω true)‖≤B :=
        le_of_not_gt (fun h ↦ hb (Or.inl h))
      have hu (b : Bool) : depthMin s n ω b≤((k+1:ℕ):ℝ) := by
        cases b
        · exact (le_abs_self _).trans ((norm_fst_le _).trans (hB'.trans hkB))
        · exact (le_abs_self _).trans ((norm_snd_le _).trans (hB'.trans hkB))
      have hc (b : Bool) : sampleMinCap ((k+1:ℕ):ℝ≥0) s n ω b=depthMin s n ω b := by
        rw [sampleMinCap_eq s hn ω b,min_eq_right (by exact_mod_cast hu b)]
      have hL : dist (laplaceSample (R:=R) ha s n ω false) (windowSample ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) s n ω false)≤δ :=
        le_of_not_gt (fun h ↦ hb (Or.inr (Or.inl h)))
      have hR' : dist (laplaceSample (R:=R) ha s n ω true) (windowSample ((k+1:ℕ):ℝ≥0) (kernel (R:=R) ha) s n ω true)≤δ :=
        le_of_not_gt (fun h ↦ hb (Or.inr (Or.inr h)))
      change δ<dist (X n ω) (Xw k n ω) at hw'
      simp only [X,Xw,Prod.dist_eq,hc,dist_self] at hw'
      exact (not_le_of_gt hw') (max_le (max_le hL hδ.le) (max_le hR' hδ.le))
    have hsum : P (D∪(A false∪A true))≤e+(e+e) :=
      (measure_union_le _ _).trans (add_le_add hnB.le ((measure_union_le _ _).trans (add_le_add (hA false) (hA true))))
    have heq : e+(e+e)=min η 1 := by
      rw [←add_assoc,←two_mul,←add_one_mul,show (2:ℝ≥0∞)+1=3 by norm_num,
        ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
    exact (measure_mono hsub).trans (hsum.trans (heq ▸ min_le_left _ _))
  · exact (measure_mono (fun ω h ↦ (lt_of_lt_of_le h (dist_comm _ _).le).le)).trans hkY.le

#print axioms full_edge_limit
#print axioms laplaceRace_ae_limit
end Asymptotics.Rate2FullEdgePath
