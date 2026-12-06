module
public import Asymptotics.Families.Twopiece2HeldUniformPeel
public import Asymptotics.Basic.Limit
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2HeldUniformDepth
open Threshold Twopiece2HeldUniformPeel

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}

theorem radial_measurable : Measurable (radial μ ρ) := by unfold radial; fun_prop

noncomputable def radialSample (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :=
  mapSample s (radial μ ρ) radial_measurable

noncomputable def maxRadius (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) (w : Ω) :=
  sampleMax (radialSample s) n w

noncomputable def depth (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) (w : Ω) :=
  -log (maxRadius s n w)

theorem depth_measurable (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) :
    AEMeasurable (depth s n) P := by
  unfold depth maxRadius sampleMax
  exact ((aemeasurable_sampleMin (reflectedSample (radialSample s)) n).neg.log).neg

theorem observations_ae (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    ∀ᵐ w ∂P, ∀ i : ℕ, 0<radial μ ρ (s.obs i w) ∧ radial μ ρ (s.obs i w)<1 := by
  have h : ∀ᵐ x ∂uniformLaw (μ-ρ) (μ+ρ), x≠μ := by
    rw [ae_iff]
    rw [show {x : ℝ | ¬x≠μ}={μ} by ext x; simp]
    rw [uniformLaw,smul_apply,Measure.restrict_apply (measurableSet_singleton μ)]
    have hz : volume ({μ} ∩ Ioo (μ-ρ) (μ+ρ))=0 := measure_mono_null inter_subset_left (by simp)
    simp [hz]
  have hpos : ∀ᵐ x ∂uniformLaw (μ-ρ) (μ+ρ), 0<radial μ ρ x ∧ radial μ ρ x<1 := by
    filter_upwards [uniform_support (μ:=μ) hρ,h] with x hx hx'
    constructor
    · exact div_pos (abs_pos.mpr (sub_ne_zero.mpr hx')) hρ
    · exact (div_lt_one hρ).2 (abs_lt.mpr ⟨by linarith [hx.1],by linarith [hx.2]⟩)
  apply ae_all_iff.mpr
  intro i
  have hm : Measurable (fun x ↦ 0<radial μ ρ x ∧ radial μ ρ x<1) :=
    (measurable_const.lt radial_measurable).and (radial_measurable.lt measurable_const)
  exact ((s.law i).ae_iff hm).mpr hpos

theorem max_witness (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n) (w : Ω) :
    (∀ i : Fin n,radial μ ρ (s.obs i w)≤maxRadius s n w) ∧
      ∃ i : Fin n,radial μ ρ (s.obs i w)=maxRadius s n w := by
  have h (i : Fin n) : radial μ ρ (s.obs i w)≤maxRadius s n w := by
    by_contra! h
    have hh := (sampleMax_lt_iff (radialSample s) hn w (radial μ ρ (s.obs i w))).mp h i i.isLt
    exact lt_irrefl _ hh
  refine ⟨h,?_⟩
  by_contra! he
  have hh := (sampleMax_lt_iff (radialSample s) hn w (maxRadius s n w)).mpr
    (fun i hi ↦ lt_of_le_of_ne (h ⟨i,hi⟩) (he ⟨i,hi⟩))
  exact lt_irrefl _ hh

theorem depth_properties (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n) :
    ∀ᵐ w ∂P, 0<depth s n w ∧
      (∀ i : Fin n,radial μ ρ (s.obs i w)≤exp (-depth s n w)) ∧
      ∃ i : Fin n,radial μ ρ (s.obs i w)=exp (-depth s n w) := by
  filter_upwards [observations_ae hρ s] with w hw
  obtain ⟨ha,i,hi⟩ := max_witness s hn w
  have hpos : 0<maxRadius s n w := hi ▸ (hw i).1
  have hlt : maxRadius s n w<1 := hi ▸ (hw i).2
  have he : exp (-depth s n w)=maxRadius s n w := by simp [depth,exp_log hpos]
  rw [he]
  exact ⟨neg_pos.mpr (log_neg hpos hlt),ha,i,hi⟩

/-- The scaled maximum radial log-depth has exactly exponential upper
tails at every positive sample size. -/
theorem depth_tail (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    {n : ℕ} (hn : 0<n) (t : ℝ) :
    P.real {w | t<(n:ℝ)*depth s n w} = if 0≤t then exp (-t) else 1 := by
  have hwidth : μ-ρ<μ+ρ := by linarith
  let _ := uniformLaw_probability hwidth
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  by_cases ht : 0≤t
  · rw [ite_eq_left ht]
    let a := exp (-t/(n:ℝ))
    have ha : 0<a := exp_pos _
    have ha1 : a≤1 := exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ht) hn'.le)
    have heq : {w | t<(n:ℝ)*depth s n w}=ᵐ[P]
        {w | ∀ i<n, s.obs i w∈Ioo (μ-ρ*a) (μ+ρ*a)} := by
      filter_upwards [observations_ae hρ s] with w hw
      obtain ⟨hmax,i,hi⟩ := max_witness s hn w
      have hpos : 0<maxRadius s n w := hi ▸ (hw i).1
      have hge : t<(n:ℝ)*depth s n w ↔ maxRadius s n w<a := by
        rw [← div_lt_iff₀' hn']
        change t/(n:ℝ)< -log (maxRadius s n w) ↔ _
        rw [lt_neg]
        unfold a
        rw [← exp_lt_exp,exp_log hpos,neg_div]
      change (t<(n:ℝ)*depth s n w)↔_
      rw [hge,maxRadius,sampleMax_lt_iff (radialSample s) hn w a]
      apply forall_congr'
      intro j
      apply forall_congr'
      intro hj
      change radial μ ρ (s.obs j w)<a ↔ _
      unfold radial
      rw [div_lt_iff₀ hρ,abs_lt]
      constructor <;> intro h
      · exact ⟨by linarith [h.1],by linarith [h.2]⟩
      · exact ⟨by linarith [h.1],by linarith [h.2]⟩
    rw [measureReal_def,measure_congr heq,← measureReal_def,all_mem_prob s n measurableSet_Ioo,
      uniform_mass hwidth (by nlinarith [mul_le_mul_of_nonneg_left ha1 hρ.le])
        (by nlinarith [mul_le_mul_of_nonneg_left ha1 hρ.le]) (by nlinarith [mul_pos hρ ha])]
    have hh : (μ+ρ*a-(μ-ρ*a))/(μ+ρ-(μ-ρ))=a := by field_simp [show μ+ρ-(μ-ρ)≠0 by linarith]; ring
    rw [hh]
    unfold a
    rw [← exp_nat_mul]
    congr 1
    field_simp [hn'.ne']
  · rw [ite_eq_right ht]
    have heq : {w | t<(n:ℝ)*depth s n w}=ᵐ[P] univ := by
      filter_upwards [depth_properties hρ s hn] with w hw
      simp only [mem_setOf_eq,mem_univ,iff_true]
      exact (lt_of_not_ge ht).trans (mul_pos hn' hw.1)
    rw [measureReal_def,measure_congr heq,measure_univ,ENNReal.toReal_one]

theorem depth_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    let _ := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*depth s n w) atTop id (fun _ ↦ P) (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  apply distribution_of_tails (fun n ↦ (depth_measurable s n).const_mul _)
  intro t
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [exp_tail (show (0:ℝ)<1 by norm_num),one_mul]
  exact (depth_tail hρ s hn t).symm


/-- Tight joint localization of the minimum log-depth and the
reference power sum at shape n. All three failure probabilities
can be made arbitrarily small, uniformly in n>0. -/
theorem tight_bounds (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (η : ℝ≥0∞) (hη : 0<η) (hηtop : η≠∞) :
    ∃ r0>0, ∃ R≥r0, ∃ M>0, ∀ n : ℕ, 0<n →
      P {w | (n:ℝ)*depth s n w<r0}<η ∧
      P {w | R<(n:ℝ)*depth s n w}<η ∧
      P {w | M<powerSum s n (n:ℝ) w}<η := by
  have hηr : 0<η.toReal := ENNReal.toReal_pos hη.ne' hηtop
  have hh : Tendsto (fun r : ℝ ↦ 1-exp (-r)) (𝓝[>] 0) (𝓝 0) := by
    have h : Continuous (fun r : ℝ ↦ 1-exp (-r)) := by fun_prop
    simpa using h.continuousAt.tendsto.mono_left (nhdsWithin_le_nhds : 𝓝[>] (0:ℝ)≤𝓝 0)
  obtain ⟨r0,hr0,hr0'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hh.eventually (Iio_mem_nhds hηr))
  obtain ⟨R,hR'⟩ := eventually_atTop.mp
    (tendsto_exp_neg_atTop_nhds_zero.eventually (Iio_mem_nhds hηr))
  let U := max R r0
  obtain ⟨M,hM⟩ := exists_gt (1+sqrt (1/η.toReal))
  have hM1 : 1<M := by linarith [sqrt_nonneg (1/η.toReal)]
  have hMsq : 1/(M-1)^2<η.toReal := by
    apply (div_lt_iff₀ (sq_pos_of_ne_zero (by linarith : M-1≠0))).2
    have hs := pow_lt_pow_left₀ (show sqrt (1/η.toReal)<M-1 by linarith)
      (sqrt_nonneg _) (by norm_num : (2:ℕ)≠0)
    rw [sq_sqrt (by positivity)] at hs
    have h := (div_lt_iff₀ hηr).mp hs
    simpa [mul_comm] using h
  refine ⟨r0,hr0,U,le_max_right _ _,M,by linarith,fun n hn ↦ ⟨?_,?_,?_⟩⟩
  · let A : Set Ω := {w | r0<(n:ℝ)*depth s n w}
    have hA : NullMeasurableSet A P :=
      ((depth_measurable s n).const_mul (n:ℝ)).nullMeasurable measurableSet_Ioi
    have htail : P.real A=exp (-r0) := by
      simpa [A,hr0.le] using depth_tail hρ s hn r0
    have hcomp : P Aᶜ=ENNReal.ofReal (1-exp (-r0)) := by
      rw [← ENNReal.ofReal_toReal (measure_ne_top P Aᶜ)]
      change ENNReal.ofReal (P.real Aᶜ)=_
      rw [probReal_compl_eq_one_sub₀ hA,htail]
    refine (measure_mono (t:=Aᶜ) (fun w hw ↦ by
      change (n:ℝ)*depth s n w<r0 at hw
      change ¬r0<(n:ℝ)*depth s n w
      linarith)).trans_lt ?_
    rw [hcomp,← ENNReal.ofReal_toReal hηtop]
    exact (ENNReal.ofReal_lt_ofReal_iff hηr).2 (hr0' ⟨hr0,le_rfl⟩)
  · have hu : 0≤U := hr0.le.trans (le_max_right _ _)
    have he : P {w | U<(n:ℝ)*depth s n w}=ENNReal.ofReal (exp (-U)) := by
      rw [← ENNReal.ofReal_toReal (measure_ne_top P _)]
      change ENNReal.ofReal (P.real {w | U<(n:ℝ)*depth s n w})=_
      rw [depth_tail hρ s hn U,ite_eq_left hu]
    rw [he,← ENNReal.ofReal_toReal hηtop]
    exact (ENNReal.ofReal_lt_ofReal_iff hηr).2 (hR' U (le_max_left _ _))
  · obtain ⟨hL,hm,hV⟩ := powerSum_moments hρ s n (Nat.cast_nonneg n)
    have he : (n:ℝ)/((n:ℝ)+1)≤1 := (div_le_one (by positivity)).2 (by linarith)
    have h := meas_ge_le_variance_div_sq hL (show 0<M-1 by linarith)
    rw [hm] at h
    refine (measure_mono (t:={w | M-1≤|powerSum s n (n:ℝ) w-(n:ℝ)/((n:ℝ)+1)|}) ?_).trans_lt
      (h.trans_lt ?_)
    · intro w hw
      change M<powerSum s n (n:ℝ) w at hw
      exact (show M-1≤powerSum s n (n:ℝ) w-(n:ℝ)/((n:ℝ)+1) by linarith).trans (le_abs_self _)
    · rw [← ENNReal.ofReal_toReal hηtop]
      apply (ENNReal.ofReal_lt_ofReal_iff hηr).2
      exact (div_le_div_of_nonneg_right (hV.trans he) (sq_nonneg _)).trans_lt hMsq

end Asymptotics.Twopiece2HeldUniformDepth
