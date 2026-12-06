module

public import Asymptotics.Families.LeftPowerCompact
public import Asymptotics.Families.ExpWeibullStripConfine
public import Asymptotics.Families.ExpWeibullSmallShape
public import Asymptotics.Families.GenGammaFreePowerConfine

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPowerCollar
open LeftPowerCompact WeibullClan
variable {Θ Ω : Type*} [MetricSpace Θ] [SecondCountableTopology Θ] [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def logComparison (a : ℝ) (L : ℝ→Θ→ℝ) (p₀ : Θ) (d : ℝ) (p : Θ) : ℝ := by
  classical
  exact if p=p₀ then log a-a*d else L (-d) p

theorem compact_margin {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set Θ} (hK : IsCompact K) {p₀ : Θ} (hp₀ : p₀∉K)
    (L : ℝ→Θ→ℝ)
    (hL : ∀ p∈K,Continuous (fun y ↦ L y p))
    (hLi : ∀ p∈K,Integrable (fun y ↦ exp (L y p)))
    (hLn : ∀ p∈K,(∫ y,exp (L y p))=1)
    (hc : ∀ y,ContinuousOn (L y) K)
    (B : ℝ) (hB : ∀ y p,p∈K → L y p≤B) :
    ∃ δ>0, Excludes P (meanGap s (logComparison a L p₀) p₀) K δ := by
  let := isProbabilityMeasure_expMeasure ha
  have hpne (p : Θ) (hp : p∈K) : p≠p₀ := fun h ↦ hp₀ (h ▸ hp)
  have he (p : Θ) (hp : p∈K) (d : ℝ) :
      criterion a L p₀ d p=ratio a (fun y ↦ L y p) d-1 := by
    simp [criterion,hpne p hp]
  let C := exp ((B-log a)/2)
  have hbound (p : Θ) (hp : p∈K) (d : ℝ) :
      criterion a L p₀ d p≤C*exp (a*d/2) := by
    rw [he p hp]
    have hr : ratio a (fun y ↦ L y p) d≤C*exp (a*d/2) := by
      unfold ratio C
      rw [← exp_add]
      exact exp_le_exp.mpr (by linarith [hB (-d) p hp])
    linarith
  have H : ∃ ε>0,Excludes P (meanGap s (criterion a L p₀) p₀) K ε := by
    apply compact_excludes_of_continuous s hK subset_rfl hp₀
    · simp [criterion]
    · simp [criterion]
    · intro p hp
      simpa only [he p hp] using (ratio_measurable (hL p hp) a).sub_const 1
    · intro p hp
      exact ((ratio_integrable ha (hL p hp) (hLi p hp) (hLn p hp)).sub (integrable_const 1)).congr
        (ae_of_all _ fun d ↦ (he p hp d).symm)
    · intro d
      apply ContinuousOn.congr ?_ (fun p hp ↦ he p hp d)
      unfold ratio
      exact (Real.continuous_exp.comp_continuousOn (((hc (-d)).sub continuousOn_const).add
        continuousOn_const |>.div_const 2)).sub continuousOn_const
    · intro p hp
      exact ⟨univ,fun d ↦ C*exp (a*d/2),isOpen_univ,mem_univ _,
        (GenGammaHeldLayerSeparation.half_exp_integrable ha).const_mul C,
        ae_of_all _ fun d q hq ↦ hbound q hq.1 d⟩
    · intro p hp _
      have h₁ : (fun d ↦ criterion a L p₀ d p) = (fun d ↦ ratio a (fun y ↦ L y p) d-1) := funext (he p hp)
      have h₂ : (fun d ↦ criterion a L p₀ d p₀) = fun _ ↦ 0 := by funext d; simp [criterion]
      rw [h₁,h₂,integral_sub (ratio_integrable ha (hL p hp) (hLi p hp) (hLn p hp)) (integrable_const 1)]
      simp only [integral_const,probReal_univ,one_smul,smul_zero]
      linarith [ratio_gap ha (hL p hp) (hLi p hp) (hLn p hp)]
  obtain ⟨ε,hε,G,hG,hb⟩ := H
  refine ⟨2*ε,by positivity,G,hG,?_⟩
  intro n ω hw p hp
  have h := hb n ω hw p hp
  have hall (i : ℕ) : L (-s.obs i ω) p-(log a-a*s.obs i ω)≤
      2*(ratio a (fun y ↦ L y p) (s.obs i ω)-1) := by
    unfold ratio
    linarith [add_one_le_exp ((L (-s.obs i ω) p-log a+a*s.obs i ω)/2)]
  have hs := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ hall i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hs
  unfold meanGap empiricalMean at h ⊢
  simp [criterion,logComparison,hpne p hp,smul_eq_mul] at h ⊢
  have H' := mul_le_mul_of_nonneg_left hs (inv_nonneg.mpr (Nat.cast_nonneg n))
  simp [Finset.sum_sub_distrib] at H'
  linarith

#print axioms compact_margin

theorem truth_integrable {a : ℝ} (ha : 0<a) :
    Integrable (fun d : ℝ ↦ log a-a*d) (expMeasure a) := by
  letI := isProbabilityMeasure_expMeasure ha
  exact (integrable_const _).sub (((Threshold.exponential_moments ha).1.integrable (by norm_num)).const_mul a |>.congr
    (ae_of_all _ fun d ↦ by simp [mul_comm]))

theorem truth_mean {a : ℝ} (ha : 0<a) :
    (∫ d,log a-a*d ∂expMeasure a)=log a-1 := by
  letI := isProbabilityMeasure_expMeasure ha
  rw [integral_sub (integrable_const _) (by
    exact ((Threshold.exponential_moments ha).1.integrable (by norm_num)).const_mul a |>.congr
      (ae_of_all _ fun d ↦ by simp [mul_comm]))]
  rw [integral_const,probReal_univ,one_smul,integral_const_mul,(Threshold.exponential_moments ha).2.1,
    mul_inv_cancel₀ ha.ne']

theorem atomless {a : ℝ} (d : ℝ) : (expMeasure a) {d}=0 :=
  withDensity_absolutelyContinuous volume _ (measure_singleton d)

theorem pair_spike {a : ℝ} (ha : 0<a) :
    Integrable (fun x : ℝ×ℝ ↦ GenGamma.spike (x.2-x.1)) ((expMeasure a).prod (expMeasure a)) := by
  letI := isProbabilityMeasure_expMeasure ha
  apply NIGDistinctEscape.pair_spike_integrable (measurable_exponentialPDFReal a)
    (exponentialPDFReal_nonneg ha) (K:=a) (ν:=expMeasure a) ?_ rfl
  intro d
  apply (ENNReal.ofReal_le_ofReal_iff ha.le).mp
  change exponentialPDF a d≤ENNReal.ofReal a
  rw [exponentialPDF_eq]
  split_ifs with hd
  · exact ENNReal.ofReal_le_ofReal (mul_le_of_le_one_right ha.le (exp_le_one_iff.mpr (neg_nonpos.mpr (mul_nonneg ha.le hd))))
  · simp

theorem block_escape {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set Θ} {p₀ : Θ} (hp₀ : p₀∉D) (L : ℝ→Θ→ℝ) (score : Θ→ℝ)
    (hscore : ∀ p∈D,0<score p)
    (hL : ∀ p∈D,Continuous (fun y ↦ L y p))
    (hLi : ∀ p∈D,Integrable (fun y ↦ exp (L y p)))
    (hLn : ∀ p∈D,(∫ y,exp (L y p))=1)
    (hconc : ∀ p∈D,ConcaveOn ℝ univ (fun y ↦ L y p))
    (hc : ∀ y,ContinuousOn (L y) D)
    (hret : ∀ d : Fin 2→ℝ,Function.Injective d → ∀ M : ℝ,
      ∃ R>0,∀ p∈D,M≤∑ i,L (-d i) p → score p≤R) :
    ∃ R>0,∃ δ>0,Excludes P (meanGap s (logComparison a L p₀) p₀) {p∈D | R<score p} δ := by
  letI := isProbabilityMeasure_expMeasure ha
  let ν := expMeasure a
  let μ := Measure.pi (fun _ : Fin 2 ↦ ν)
  let T := log a-1
  let M := 2*(T-1)
  let f (x : ℝ×ℝ) := GenGamma.spike (x.2-x.1)
  let upper (d : Fin 2→ℝ) := 2*pairAverage f d
  let ℓ (d : Fin 2→ℝ) (p : Θ) := ∑ i,L (-d i) p
  have hf : Measurable f := GenGamma.spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hui : Integrable upper μ := (pairAverage_integrable hf (pair_spike ha)).const_mul 2
  have hbound : ∀ᵐ d ∂μ,∀ p∈D, ℓ d p≤upper d := by
    filter_upwards [block_ae_injective (n:=2) (fun d ↦ atomless (a:=a) d)] with d hd
    intro p hp
    have hcn : ConcaveOn ℝ univ (fun d ↦ L (-d) p) := by
      refine ⟨convex_univ,?_⟩
      intro x _ y _ a b ha hb hab
      have H := (hconc p hp).2 (mem_univ (-x)) (mem_univ (-y)) ha hb hab
      simp only [smul_eq_mul] at H ⊢
      convert H using 1 <;> ring_nf
    have hI : Integrable (fun d ↦ exp (L (-d) p)) := by
      simpa using (integrable_comp_mul_left_iff (fun y ↦ exp (L y p)) (show (-1:ℝ)≠0 by norm_num)).mpr (hLi p hp)
    have hN : (∫ d,exp (L (-d) p))=1 := by
      simpa [hLn p hp] using Measure.integral_comp_mul_left (fun y ↦ exp (L y p)) (-1)
    have H := concave_log_block_bound hcn ((hL p hp).comp continuous_neg) hI hN (by decide : 2≤2) d hd
    unfold ℓ upper pairAverage f at *
    norm_num at *
    linarith
  have hlim : ∀ᵐ d ∂μ,∀ ε>0,∃ W∈𝓝 (0:ℝ),
      ∀ p∈D∩(fun p ↦ (score p)⁻¹) ⁻¹' W,ℓ d p≤M+ε := by
    filter_upwards [block_ae_injective (n:=2) (fun d ↦ atomless (a:=a) d)] with d hd
    intro ε hε
    obtain ⟨R,hR,H⟩ := hret d hd M
    refine ⟨Iio R⁻¹,Iio_mem_nhds (inv_pos.mpr hR),?_⟩
    intro p hp
    by_contra! hbad
    have Hp := H p hp.1 (by change M≤ℓ d p; linarith)
    exact (not_lt_of_ge Hp) ((inv_lt_inv₀ (hscore p hp.1) hR).mp hp.2)
  have hme (p : Θ) (hp : p∈D) : Measurable (fun d ↦ ℓ d p) :=
    Finset.measurable_fun_sum _ fun i _ ↦ (hL p hp).measurable.comp (measurable_pi_apply i).neg
  have hce (d : Fin 2→ℝ) : ContinuousOn (ℓ d) D := continuousOn_finsetSum _ fun i _ ↦ hc (-d i)
  have hgap : (∫ _ : Fin 2→ℝ,M ∂μ)<2*T := by rw [integral_const]; simp [M,Measure.real]
  obtain ⟨W,g,hW,hW0,hgm,hgi,hgb,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=μ) (domain:=D) (embed:=fun p ↦ (score p)⁻¹)
      hme hce measurable_const (integrable_const M) hui hbound hlim hgap
  obtain ⟨r,hr,hrW⟩ := Metric.isOpen_iff.mp hW 0 hW0
  let R := max 1 r⁻¹
  refine ⟨R,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  apply excludes_of_block_envelope s (by decide : 0<2)
    (show Measurable (fun d ↦ logComparison a L p₀ d p₀) by simp [logComparison]; fun_prop)
    (show Integrable (fun d ↦ logComparison a L p₀ d p₀) ν by simpa [logComparison] using truth_integrable ha)
    hgm hgi ?_ ?_
  · filter_upwards [hgb] with d hd
    intro p hp
    have hne : p≠p₀ := fun h ↦ hp₀ (h ▸ hp.1)
    unfold finLogLikelihood
    simp only [logComparison,if_neg hne]
    apply hd p
    refine ⟨hp.1,hrW ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr (hscore p hp.1))]
    have H := (le_max_right 1 r⁻¹).trans_lt hp.2
    simpa using (inv_lt_inv₀ (hscore p hp.1) (inv_pos.mpr hr)).mpr H
  · simpa [logComparison,truth_mean ha,T] using hg

#print axioms block_escape

end Asymptotics.LeftPowerCollar
