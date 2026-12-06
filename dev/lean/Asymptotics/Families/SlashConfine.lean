module

public import Asymptotics.Families.SlashRegular
public import Asymptotics.Families.StudentNuisance
public import Asymptotics.Families.BetaPrimeCommon
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-! # Full-domain slash confinement -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.SlashRegular

open StudentCommon (normalizer finiteLogDensity finiteLogDensity_eq)

noncomputable def project (p : V) : StudentCommon.V :=
  WithLp.toLp 2 ![p 0,log (p 1),1]

theorem project_pos (p : V) : project p ∈ StudentSmallDf.posDomain := by
  change (0:ℝ)<1
  norm_num

theorem project_continuousOn : ContinuousOn project domain := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact (PiLp.continuous_apply 2 _ 0).continuousOn
  · exact (PiLp.continuous_apply 2 _ 1).continuousOn.log (fun p hp ↦ (show 0<p 1 from hp).ne')
  · exact continuousOn_const

theorem student_density_formula (x : ℝ) {p : V} (hp : p ∈ domain) :
    StudentCommon.density (project p) x = (p 1)⁻¹*(exp (normalizer 1)/(1+(z x p)^2)) := by
  rw [StudentCommon.density,← finiteLogDensity_eq _ (project_pos p)]
  unfold finiteLogDensity
  change exp (normalizer 1-log (p 1)-(1⁻¹+1)/2*log (1+1*((x-p 0)*exp (-log (p 1)))^2)) = _
  rw [exp_neg,exp_log hp]
  norm_num
  simp only [z,div_eq_mul_inv]
  rw [exp_sub,exp_sub,exp_log hp,exp_log (by positivity)]
  ring

theorem density_comparable : ∃ A B : ℝ, 0 < A ∧ 0 < B ∧
    ∀ x p, p ∈ domain →
      A*StudentCommon.density (project p) x ≤ density x p ∧
      density x p ≤ B*StudentCommon.density (project p) x := by
  obtain ⟨a,ha,hlo⟩ := base_lower
  let C := exp (normalizer 1)
  have hC : 0 < C := exp_pos _
  refine ⟨a/C,2*c/C,div_pos ha hC,by positivity [c_pos,hC],fun x p hp ↦ ?_⟩
  rw [student_density_formula x hp]
  unfold density
  constructor
  · change a/C*((p 1)⁻¹*(exp (normalizer 1)/(1+(z x p)^2))) ≤ _
    have he : a/C*((p 1)⁻¹*(C/(1+(z x p)^2))) = (p 1)⁻¹*(a/(1+(z x p)^2)) := by
      field_simp [hC.ne'] <;> ring
    change a/C*((p 1)⁻¹*(C/(1+(z x p)^2))) ≤ _
    rw [he]
    exact mul_le_mul_of_nonneg_left (hlo _) (inv_pos.mpr hp).le
  · change _ ≤ 2*c/C*((p 1)⁻¹*(exp (normalizer 1)/(1+(z x p)^2)))
    have he : 2*c/C*((p 1)⁻¹*(C/(1+(z x p)^2))) = (p 1)⁻¹*(2*c/(1+(z x p)^2)) := by
      field_simp [hC.ne'] <;> ring
    change _ ≤ 2*c/C*((p 1)⁻¹*(C/(1+(z x p)^2)))
    rw [he]
    exact mul_le_mul_of_nonneg_left (base_upper _) (inv_pos.mpr hp).le

theorem law_null_iff {p : V} (hp : p ∈ domain) (S : Set ℝ) :
    law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_measurable p).ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p) ≠ 0} = univ := by
    ext x
    simp [(density_pos x hp).le,(density_pos x hp).ne',density_pos x hp]
  rw [he,univ_inter]

theorem integral_law {p : V} (hp : p ∈ domain) (f : ℝ → ℝ) :
    (∫ x,f x ∂law p) = ∫ x,density x p*f x := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ hp).le,smul_eq_mul]

theorem integrable_law_iff {p : V} (hp : p ∈ domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ hp).le,smul_eq_mul]

theorem logDensity_truth_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  letI := probability hp
  obtain ⟨A,B,hA,hB,hD⟩ := density_comparable
  let t := project p
  have ht := project_pos p
  have hi := StudentSmallDf.logarithm_integrable_truth ht
  have hls : Integrable (fun x ↦ Face.StudentT.logDensity x t) (law p) := by
    rw [StudentCommon.integrable_law_iff] at hi
    rw [integrable_law_iff hp]
    apply (hi.norm.const_mul B).mono'
      ((density_measurable p).mul (StudentCommon.measurable_logDensity t)).aestronglyMeasurable
    filter_upwards [] with x
    change ‖density x p*Face.StudentT.logDensity x t‖ ≤ B*‖StudentCommon.density t x*Face.StudentT.logDensity x t‖
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos (density_pos x hp)]
    simpa [Real.norm_eq_abs,abs_of_nonneg (show 0 ≤ StudentCommon.density t x from (exp_pos _).le),
      mul_assoc] using mul_le_mul_of_nonneg_right (hD x p hp).2 (abs_nonneg (Face.StudentT.logDensity x t))
  have hdiff (x : ℝ) : |logDensity x p-Face.StudentT.logDensity x t| ≤ |log A|+|log B| := by
    have hlo := log_le_log (mul_pos hA (exp_pos _)) (hD x p hp).1
    have hup := log_le_log (density_pos x hp) (hD x p hp).2
    change log (A*exp (Face.StudentT.logDensity x t)) ≤ log (density x p) at hlo
    rw [log_mul hA.ne' (exp_pos _).ne',log_exp,← logDensity_eq x hp] at hlo
    change log (density x p) ≤ log (B*exp (Face.StudentT.logDensity x t)) at hup
    rw [log_mul hB.ne' (exp_pos _).ne',log_exp,← logDensity_eq x hp] at hup
    exact abs_le.mpr ⟨by linarith [neg_abs_le (log A),abs_nonneg (log B)],
      by linarith [le_abs_self (log B),abs_nonneg (log A)]⟩
  have hd : Integrable (fun x ↦ logDensity x p-Face.StudentT.logDensity x t) (law p) :=
    (integrable_const _).mono' ((logDensity_continuous p).measurable.sub
      (StudentCommon.measurable_logDensity t)).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by simpa [Real.norm_eq_abs] using hdiff x)
  convert hd.add hls using 1
  funext x
  simp

theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain) :
    ∃ a > (1/2:ℝ), ∃ C > (0:ℝ), ∀ x p, p ∈ K → density x p ≤ C*(1+x^2)^(-a) := by
  obtain ⟨A,B,hA,hB,hD⟩ := density_comparable
  have hK' := hK.image_of_continuousOn (project_continuousOn.mono hKD)
  obtain ⟨a,ha,C,hC,hE⟩ := StudentSmallDf.compact_density_envelope hK'
    (show project '' K ⊆ StudentSmallDf.posDomain from by rintro _ ⟨p,hp,rfl⟩; exact project_pos p)
  refine ⟨a,ha,B*C,mul_pos hB hC,fun x p hp ↦ ?_⟩
  exact ((hD x p (hKD hp)).2.trans (mul_le_mul_of_nonneg_left
    (hE x (project p) ⟨p,hp,rfl⟩) hB.le)).trans_eq (by ring)

theorem interval_bound {p : V} (hp : p ∈ domain) {C : ℝ}
    (hC : ∀ x, density x p ≤ C) (m d : ℝ) (hd : 0 < d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal ≤ C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp).restrict (s := S)
  have hn : 0 ≤ᵐ[volume.restrict S] fun x ↦ density x p := ae_of_all _ fun x ↦ (density_pos x hp).le
  change (law p S).toReal ≤ _
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp

theorem logDensity_nuisance_upper : ∃ B : ℝ, ∀ x p, p ∈ domain →
    logDensity x p ≤ B-(project p) 1-StudentSmallDf.tailPenalty x (project p) := by
  obtain ⟨A,C,hA,hC,hD⟩ := density_comparable
  obtain ⟨B,hB⟩ := StudentSmallDf.logDensity_upper (T := 1) le_rfl
  refine ⟨B+log C,fun x p hp ↦ ?_⟩
  have h := log_le_log (density_pos x hp) (hD x p hp).2
  change log (density x p) ≤ log (C*exp (Face.StudentT.logDensity x (project p))) at h
  rw [log_mul hC.ne' (exp_pos _).ne',log_exp,← logDensity_eq x hp] at h
  have hs := hB x (project p) (show project p ∈ StudentSmallDf.closedDomain 1 from by
    change 0 ≤ (1:ℝ) ∧ 1 ≤ (1:ℝ); norm_num)
  norm_num at hs
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_excludes {p : V} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧ Excludes P (meanGap sample logDensity p)
      (domain \ {q | |q 0| ≤ M ∧ |log (q 1)| ≤ H}) 1 := by
  letI := probability hp
  obtain ⟨B,hB⟩ := logDensity_nuisance_upper
  let C := (p 1)⁻¹*(c/2)
  have hC : 0 < C := mul_pos (inv_pos.mpr hp) (by positivity [c_pos])
  have hpeak (x : ℝ) : density x p ≤ C :=
    mul_le_mul_of_nonneg_left (base_peak _) (inv_pos.mpr hp).le
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν := law p) (u := 7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (interval_bound hp hpeak) (u := 7/8) (by norm_num)
  have h := StudentNuisance.nuisance_exclusion sample logDensity p domain project
    (logDensity_continuous p).measurable (logDensity_truth_integrable hp)
    (a₀ := 1) one_pos (fun x q hq ↦ by simpa using hB x q hq)
    (b := 3/4) (e := 1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)
  exact h

open BetaPrimeCommon (rootRatio)

theorem ratio_square_eq (x : ℝ) {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    (rootRatio logDensity p q x)^2 = density x q/density x p := by
  unfold rootRatio
  rw [← exp_nat_mul]; norm_num only [Nat.cast_ofNat]; rw [show (2:ℝ)*((logDensity x q-logDensity x p)/2)=
    logDensity x q-logDensity x p by ring,exp_sub,logDensity_eq x hp,logDensity_eq x hq,
    exp_log (density_pos x hp),exp_log (density_pos x hq)]

theorem ratio_square_integrable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ (rootRatio logDensity p q x)^2) (law p) := by
  rw [integrable_law_iff hp]
  apply (density_integrable hq).congr
  filter_upwards [] with x
  rw [ratio_square_eq x hp hq]
  field_simp [(density_pos x hp).ne']

theorem ratio_square_mean {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    (∫ x,(rootRatio logDensity p q x)^2 ∂law p) = 1 := by
  rw [integral_law hp]
  simp_rw [ratio_square_eq _ hp hq]
  have he (x : ℝ) : density x p*(density x q/density x p)=density x q := by
    field_simp [(density_pos x hp).ne']
  simp_rw [he]
  exact density_integral hq

theorem ratio_measurable (p q : V) : Measurable (rootRatio logDensity p q) := by
  unfold rootRatio
  exact (((logDensity_continuous q).sub (logDensity_continuous p)).div_const 2).rexp.measurable

theorem ratio_integrable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (rootRatio logDensity p q) (law p) := by
  letI := probability hp
  apply ((integrable_const 1).add (ratio_square_integrable hp hq)).mono'
    (ratio_measurable p q).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio logDensity p q x‖ ≤ 1+(rootRatio logDensity p q x)^2
  rw [Real.norm_of_nonneg (show 0 ≤ rootRatio logDensity p q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio logDensity p q x-1)]

theorem ratio_population_strict {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x,rootRatio logDensity p q x ∂law p) < 1 := by
  letI := probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (ratio_integrable hp hq)
    (ratio_square_integrable hp hq) (ratio_square_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc := (logDensity_continuous q).ae_eq_iff_eq (μ := volume) (logDensity_continuous p)
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply identifiable hq hp
  intro x
  have h := congrFun hEq x
  rw [logDensity_eq x hp,logDensity_eq x hq] at h
  exact log_injOn_pos (density_pos x hq) (density_pos x hp) h

theorem compact_excludes {p : V} (hp : p ∈ domain) (sample : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hA : IsCompact A) (hAK : A ⊆ K)
    (hKD : K ⊆ domain) (hpA : p ∉ A) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p) A δ := by
  letI := probability hp
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hKD
  let g (x : ℝ) := C*(1+x^2)^(-a)
  have hgi : Integrable g := by
    simpa [g,StudentSmallDf.weight,Real.rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := a) (b := 0) (by linarith)).const_mul C
  have hratio : Integrable (fun x ↦ g x/density x p) (law p) := by
    rw [integrable_law_iff hp]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(density_pos x hp).ne']
  have htruth (x : ℝ) : rootRatio logDensity p p x=1 := by simp [rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (ratio_measurable p p) (ratio_integrable hp hp)
    (fun q _ ↦ ratio_measurable p q) (fun q hq ↦ ratio_integrable hp (hKD hq))
    (fun x ↦ (((logDensity_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/density x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (density_pos x hp).le
      rw [← ratio_square_eq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio logDensity p u x-1)])
    (fun q hq hn ↦ by
      have h := ratio_population_strict hp (hKD hq) hn
      simpa only [htruth,integral_const,probReal_univ,one_smul] using h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (logDensity (sample.obs i w) q-logDensity (sample.obs i w) p)
      ≤ ∑ i ∈ Finset.range n, 2*(rootRatio logDensity p q (sample.obs i w)-rootRatio logDensity p p (sample.obs i w)) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((logDensity (sample.obs i w) q-logDensity (sample.obs i w) p)/2)
      unfold rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ (n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]

theorem excludes_outside_ball {p : V} (hp : p ∈ domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p) (domain \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hE⟩ := nuisance_excludes hp sample
  let K : Set V := {q | |q 0| ≤ M ∧ exp (-H) ≤ q 1 ∧ q 1 ≤ exp H}
  have hKD : K ⊆ domain := fun q hq ↦ (exp_pos _).trans_le hq.2.1
  have Kclosed : IsClosed K := (isClosed_le (PiLp.continuous_apply 2 _ 0).abs continuous_const).inter
    ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const))
  have hK : IsCompact K := by
    refine (isCompact_closedBall (0:V) (sqrt (M^2+(exp H)^2))).of_isClosed_subset Kclosed ?_
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    apply (Real.le_sqrt (norm_nonneg _) (by positivity)).mpr
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hq.1 2
    have h1 := pow_le_pow_left₀ (show 0 ≤ q 1 from (hKD hq).le) hq.2.2 2
    simp only [sq_abs] at h0
    linarith
  let A := K ∩ {q | r ≤ dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro h
    have hh : r ≤ dist p p := h.2
    simpa [not_le.mpr hr] using hh
  obtain ⟨δ,hδ,hsep⟩ := compact_excludes hp sample hK hA inter_subset_left hKD hpA
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases hk : q ∈ K
  · exact Or.inr ⟨hk,show r ≤ dist q p from le_of_not_gt hq.2⟩
  · apply Or.inl
    refine ⟨hq.1,fun h ↦ hk ?_⟩
    have hs : 0 < q 1 := hq.1
    have h' := abs_le.mp h.2
    have hl := exp_le_exp.mpr h'.1
    have hh := exp_le_exp.mpr h'.2
    rw [exp_log hs] at hl hh
    exact ⟨h.1,hl,hh⟩

end Asymptotics.SlashRegular
