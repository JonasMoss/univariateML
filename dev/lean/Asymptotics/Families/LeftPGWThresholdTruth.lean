module
public import Asymptotics.Families.PowerLayerExperiment
public import Asymptotics.Families.PGWGompertzFaceConfine
public import Asymptotics.Families.LeftInvBurrCollar

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdTruth
open PowerLayerExperiment
noncomputable def truthLog (a d : ℝ) := log a+a*d+1-exp (a*d)

theorem truthLog_continuous (a : ℝ) : Continuous (truthLog a) := by unfold truthLog; fun_prop
theorem exp_truthLog {a : ℝ} (ha : 0<a) (d : ℝ) : exp (truthLog a d)=conditionalDensity a d := by
  unfold truthLog conditionalDensity
  rw [show log a+a*d+1-exp (a*d)=log a+(a*d+1-exp (a*d)) by ring,exp_add,exp_log ha]

theorem conditional_meas (a : ℝ) : Measurable (fun d ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator (conditionalDensity a) d)) :=
  ((show Continuous (conditionalDensity a) from by unfold conditionalDensity; fun_prop).measurable.indicator measurableSet_Ici).ennreal_ofReal

theorem integral_density {a : ℝ} (ha : 0<a) (f : ℝ→ℝ) :
    (∫ d,f d ∂conditionalLaw a)=∫ d in Ici (0:ℝ),exp (truthLog a d)*f d := by
  unfold conditionalLaw
  rw [integral_withDensity_eq_integral_toReal_smul (conditional_meas a) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
    ← integral_indicator measurableSet_Ici]
  congr 1
  funext d
  by_cases hd : d∈Ici (0:ℝ)
  · rw [indicator_of_mem hd,ENNReal.toReal_ofReal (conditionalDensity_bound ha d).1.le,smul_eq_mul,
      indicator_of_mem hd,exp_truthLog ha]
  · simp [indicator_of_notMem hd]

theorem integrable_density {a : ℝ} (ha : 0<a) (f : ℝ→ℝ) :
    Integrable f (conditionalLaw a) ↔ IntegrableOn (fun d ↦ exp (truthLog a d)*f d) (Ici 0) := by
  unfold conditionalLaw
  rw [integrable_withDensity_iff_integrable_smul' (conditional_meas a) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
    ← integrable_indicator_iff measurableSet_Ici]
  have he : (fun x ↦ (ENNReal.ofReal ((Ici (0:ℝ)).indicator (conditionalDensity a) x)).toReal • f x)=
      (Ici (0:ℝ)).indicator (fun d ↦ exp (truthLog a d)*f d) := by
    funext d
    by_cases hd : d∈Ici (0:ℝ)
    · rw [indicator_of_mem hd,ENNReal.toReal_ofReal (conditionalDensity_bound ha d).1.le,smul_eq_mul,
        indicator_of_mem hd,exp_truthLog ha]
    · simp [indicator_of_notMem hd]

  rw [he]

theorem support_ae (a : ℝ) : ∀ᵐ d ∂conditionalLaw a,0≤d := by
  rw [ae_iff]
  change (volume.withDensity (fun d ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator (conditionalDensity a) d))) {d | ¬0≤d}=0
  have hm : MeasurableSet {d : ℝ | ¬0≤d} := (measurableSet_le measurable_const measurable_id).compl
  rw [withDensity_apply _ hm]
  apply (lintegral_eq_zero_iff (conditional_meas a)).2
  filter_upwards [ae_restrict_mem hm] with d hd
  simp [indicator_of_notMem (show d∉Ici (0:ℝ) from hd)]

theorem half_root_integrable {a : ℝ} (ha : 0<a) :
    Integrable (fun d ↦ exp (-truthLog a d/2)) (conditionalLaw a) := by
  rw [integrable_density ha]
  have h := (integrableOn_exp_mul_Ioi (a:= -a/2) (by linarith) 0).const_mul (exp ((log a+3)/2))
  rw [integrableOn_Ici_iff_integrableOn_Ioi]
  apply h.mono' (by exact ((continuous_exp.comp (truthLog_continuous a)).mul
    (continuous_exp.comp ((truthLog_continuous a).neg.div_const 2))).aestronglyMeasurable)
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with d hd
  rw [Real.norm_of_nonneg (by positivity),← exp_add,← exp_add]
  apply exp_le_exp.mpr
  have hE := pow_div_factorial_le_exp (a*d) (mul_nonneg ha.le hd.le) 2
  norm_num at hE
  unfold truthLog
  nlinarith only [hE,show 0≤(a*d-2)^2 by positivity]

theorem truth_integrable {a : ℝ} (ha : 0<a) : Integrable (truthLog a) (conditionalLaw a) := by
  let _ := conditionalLaw_probability ha
  apply (integrable_const (|log a|+2)).add ((half_root_integrable ha).const_mul 2) |>.mono'
    ((truthLog_continuous a).aestronglyMeasurable)
  apply ae_of_all
  intro d
  rw [Real.norm_eq_abs,abs_le]
  have hp := add_one_le_exp (-truthLog a d/2)
  have hQ : truthLog a d≤log a := by unfold truthLog; linarith [add_one_le_exp (a*d)]
  change -(|log a|+2+2*exp (-truthLog a d/2))≤truthLog a d ∧ truthLog a d≤|log a|+2+2*exp (-truthLog a d/2)
  constructor <;> linarith [abs_nonneg (log a),le_abs_self (log a),exp_pos (-truthLog a d/2)]



noncomputable def ratio (a : ℝ) (L : ℝ→ℝ) (d : ℝ) := exp ((L d-truthLog a d)/2)

theorem ratio_measurable {L : ℝ→ℝ} (hL : Continuous L) (a : ℝ) : Measurable (ratio a L) :=
  ((hL.sub (truthLog_continuous a)).div_const 2).measurable.exp

theorem ratio_square {a : ℝ} (ha : 0<a) {L : ℝ→ℝ} (hL : Continuous L)
    (hLi : Integrable (fun y ↦ exp (L y))) (hLn : (∫ y,exp (L y))=1) :
    Integrable (fun d ↦ (ratio a L d)^2) (conditionalLaw a) ∧
    (∫ d,(ratio a L d)^2 ∂conditionalLaw a)<1 := by
  have he (d : ℝ) : exp (truthLog a d)*(ratio a L d)^2=exp (L d) := by
    unfold ratio
    rw [← exp_nat_mul,← exp_add]
    congr 1
    norm_num
    ring
  refine ⟨(integrable_density ha _).2 (by simp_rw [he]; exact hLi.integrableOn),?_⟩
  rw [integral_density ha]
  simp_rw [he]
  have hpos : 0<∫ d in Iio (0:ℝ),exp (L d) := by
    rw [← integral_indicator measurableSet_Iio]
    apply (integral_pos_iff_support_of_nonneg (fun d ↦ indicator_nonneg
      (fun _ _ ↦ (exp_pos _).le) _) (hLi.indicator measurableSet_Iio)).2
    have hs : (Iio (0:ℝ))⊆Function.support ((Iio (0:ℝ)).indicator (fun d ↦ exp (L d))) := by
      intro d hd
      rw [Function.mem_support,indicator_of_mem hd]
      exact (exp_pos _).ne'
    exact (by simp : 0<(volume:Measure ℝ) (Iio 0)).trans_le (measure_mono hs)
  have hsum := integral_add_compl (s:=Ici (0:ℝ)) measurableSet_Ici hLi
  rw [compl_Ici,hLn] at hsum
  linarith

theorem ratio_integrable {a : ℝ} (ha : 0<a) {L : ℝ→ℝ} (hL : Continuous L)
    (hLi : Integrable (fun y ↦ exp (L y))) (hLn : (∫ y,exp (L y))=1) :
    Integrable (fun d ↦ ratio a L d) (conditionalLaw a) := by
  let := conditionalLaw_probability ha
  exact ((memLp_two_iff_integrable_sq (ratio_measurable hL a).aestronglyMeasurable).2
    (ratio_square ha hL hLi hLn).1).integrable (by norm_num)

theorem ratio_gap {a : ℝ} (ha : 0<a) {L : ℝ→ℝ} (hL : Continuous L)
    (hLi : Integrable (fun y ↦ exp (L y))) (hLn : (∫ y,exp (L y))=1) :
    (∫ d,ratio a L d ∂conditionalLaw a)<1 := by
  let := conditionalLaw_probability ha
  have h := ratio_square ha hL hLi hLn
  apply LocalRootExtended.ratio_integral_lt_one (ratio_integrable ha hL hLi hLn) h.1 h.2.le
  intro he
  have hEq : (∫ d,(ratio a L d)^2 ∂conditionalLaw a)=1 := by
    rw [integral_congr_ae (show (fun d ↦ (ratio a L d)^2) =ᵐ[conditionalLaw a] fun _ ↦ 1 by
      filter_upwards [he] with d hd
      simp [hd])]
    simp
  linarith [h.2]
variable {Θ Ω : Type*} [MetricSpace Θ] [SecondCountableTopology Θ] [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def criterion (a : ℝ) (L : ℝ→Θ→ℝ) (p₀ : Θ) (d : ℝ) (p : Θ) : ℝ := by
  classical
  exact if p=p₀ then 0 else ratio a (fun y ↦ L y p) d-1

theorem compact_log_exclusion {a : ℝ} (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    {K : Set Θ} (hK : IsCompact K) {p₀ : Θ} (hp₀ : p₀∉K)
    (L : ℝ→Θ→ℝ)
    (hL : ∀ p∈K,Continuous (fun y ↦ L y p))
    (hLi : ∀ p∈K,Integrable (fun y ↦ exp (L y p)))
    (hLn : ∀ p∈K,(∫ y,exp (L y p))=1)
    (hc : ∀ y,ContinuousOn (L y) K)
    (B : ℝ) (hB : ∀ y p,p∈K → L y p≤B) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,L (s.obs i ω) p)<∑ i : Fin n,truthLog a (s.obs i ω) := by
  let := conditionalLaw_probability ha
  have hpne (p : Θ) (hp : p∈K) : p≠p₀ := fun h ↦ hp₀ (h ▸ hp)
  have he (p : Θ) (hp : p∈K) (d : ℝ) :
      criterion a L p₀ d p=ratio a (fun y ↦ L y p) d-1 := by
    simp [criterion,hpne p hp]
  let C := exp ((B-0)/2)
  have hbound (p : Θ) (hp : p∈K) (d : ℝ) :
      criterion a L p₀ d p≤C*exp (-truthLog a d/2) := by
    rw [he p hp]
    have hr : ratio a (fun y ↦ L y p) d≤C*exp (-truthLog a d/2) := by
      unfold ratio C
      rw [← exp_add]
      exact exp_le_exp.mpr (by linarith [hB d p hp])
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
      exact (Real.continuous_exp.comp_continuousOn ((hc d).sub continuousOn_const |>.div_const 2)).sub continuousOn_const
    · intro p hp
      exact ⟨univ,fun d ↦ C*exp (-truthLog a d/2),isOpen_univ,mem_univ _,
        (half_root_integrable ha).const_mul C,
        ae_of_all _ fun d q hq ↦ hbound q hq.1 d⟩
    · intro p hp _
      have h₁ : (fun d ↦ criterion a L p₀ d p) = (fun d ↦ ratio a (fun y ↦ L y p) d-1) := funext (he p hp)
      have h₂ : (fun d ↦ criterion a L p₀ d p₀) = fun _ ↦ 0 := by funext d; simp [criterion]
      rw [h₁,h₂,integral_sub (ratio_integrable ha (hL p hp) (hLi p hp) (hLn p hp)) (integrable_const 1)]
      simp only [integral_const,probReal_univ,one_smul,smul_zero]
      linarith [ratio_gap ha (hL p hp) (hLi p hp) (hLn p hp)]
  obtain ⟨ε,hε,G,hG,hb⟩ := H
  refine ⟨G,hG,?_⟩
  intro n ω hn hw p hp
  have h := hb n ω hw p hp
  have hsum : (∑ i : Fin n, (ratio a (fun y ↦ L y p) (s.obs i ω)-1))<0 := by
    unfold meanGap empiricalMean at h
    simp [criterion,hpne p hp,smul_eq_mul] at h
    rw [← Fin.sum_univ_eq_sum_range] at h
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    by_contra! hbad
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hbad
    linarith [mul_nonneg (inv_nonneg.mpr hnR.le) hbad]
  have hall (i : Fin n) : L (s.obs i ω) p-truthLog a (s.obs i ω)≤
      2*(ratio a (fun y ↦ L y p) (s.obs i ω)-1) := by
    unfold ratio
    linarith [add_one_le_exp ((L (s.obs i ω) p-truthLog a (s.obs i ω))/2)]
  have hle := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hall i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hle
  linarith


#print axioms compact_log_exclusion
end Asymptotics.LeftPGWThresholdTruth
