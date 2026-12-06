module

public import Asymptotics.Families.Disc2BurrGlobalBounds
public import Asymptotics.Families.BurrFace
public import Asymptotics.Families.GenGammaHeldLayerSeparation
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrGlobalSeparation

/-- Generic root-ratio separation for a continuous everywhere-positive
normalized candidate density against one-sided exponential truth. -/
noncomputable def rootRatio (a : ℝ) (L : ℝ→ℝ) (d : ℝ) :=
  exp ((L d-log a+a*d)/2)

theorem ratio_square {a : ℝ} (ha : 0<a) {L : ℝ→ℝ}
    (hL : Measurable L) (hI : (∫⁻ d, ENNReal.ofReal (exp (L d)))=1) :
    Integrable (fun d ↦ (rootRatio a L d)^2) (expMeasure a) ∧
    (∫ d,(rootRatio a L d)^2 ∂expMeasure a)<1 := by
  let f := fun d ↦ exp (L d)
  have hf : Integrable f := by
    refine ⟨hL.exp.aestronglyMeasurable,?_⟩
    rw [hasFiniteIntegral_iff_enorm]
    simp only [f,Real.eNorm_eq_ofReal_abs,abs_of_nonneg (exp_pos _).le]
    change (∫⁻ d, ENNReal.ofReal (exp (L d)))<∞
    rw [hI]; simp
  have hfI : ∫ d,f d=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun d ↦ (exp_pos (L d)).le) hL.exp.aestronglyMeasurable]
    change (∫⁻ d, ENNReal.ofReal (exp (L d))).toReal=1
    rw [hI]; simp
  have hm : Measurable (exponentialPDF a) := (measurable_exponentialPDFReal a).ennreal_ofReal
  have ht : ∀ᵐ d ∂(volume:Measure ℝ), exponentialPDF a d<∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have he : (fun d ↦ (exponentialPDF a d).toReal • (rootRatio a L d)^2) =
      (Ici (0:ℝ)).indicator f := by
    funext d
    by_cases hd : 0≤d
    · rw [exponentialPDF_of_nonneg hd,ENNReal.toReal_ofReal (by positivity),smul_eq_mul,
        indicator_of_mem (show d∈Ici (0:ℝ) from hd)]
      unfold rootRatio f
      rw [← exp_nat_mul]
      norm_num
      rw [show 2*((L d-log a+a*d)/2)=
        L d-log a+a*d by ring,
        mul_assoc, ← exp_add]
      rw [show -(a*d)+(L d-log a+a*d)=
        L d-log a by ring,exp_sub,exp_log ha]
      field_simp
    · rw [exponentialPDF_of_neg (lt_of_not_ge hd),
        indicator_of_notMem (show d∉Ici (0:ℝ) from hd)]
      simp
  have hpdf : expMeasure a=volume.withDensity (exponentialPDF a) := rfl
  have hi : Integrable (fun d ↦ (rootRatio a L d)^2) (expMeasure a) := by
    rw [hpdf,integrable_withDensity_iff_integrable_smul' hm ht,he]
    exact hf.indicator measurableSet_Ici
  refine ⟨hi,?_⟩
  rw [hpdf,integral_withDensity_eq_integral_toReal_smul hm ht,he,integral_indicator measurableSet_Ici]
  have hpos : 0<∫ d in Iio (0:ℝ),f d := by
    rw [← integral_indicator measurableSet_Iio]
    apply (integral_pos_iff_support_of_nonneg (fun d ↦ indicator_nonneg
      (fun _ _ ↦ (exp_pos (L _)).le) _) (hf.indicator measurableSet_Iio)).2
    have hs : (Iio (0:ℝ))⊆Function.support ((Iio (0:ℝ)).indicator f) := by
      intro d hd
      rw [Function.mem_support,indicator_of_mem hd]
      exact (exp_pos (L _)).ne'
    exact (by simp : 0<(volume:Measure ℝ) (Iio 0)).trans_le (measure_mono hs)
  have hsum := integral_add_compl (s:=Ici (0:ℝ)) measurableSet_Ici hf
  rw [compl_Ici,hfI] at hsum
  linarith

theorem ratio_gap {a : ℝ} (ha : 0<a) {L : ℝ→ℝ}
    (hL : Measurable L) (hI : (∫⁻ d, ENNReal.ofReal (exp (L d)))=1) :
    Integrable (rootRatio a L) (expMeasure a) ∧ (∫ d,rootRatio a L d ∂expMeasure a)<1 := by
  let := isProbabilityMeasure_expMeasure ha
  have h := ratio_square ha hL hI
  have hm : Measurable (rootRatio a L) := ((hL.sub_const _).add (measurable_id.const_mul a)).div_const 2 |>.exp
  have hi := ((memLp_two_iff_integrable_sq hm.aestronglyMeasurable).2 h.1).integrable (by norm_num)
  refine ⟨hi,?_⟩
  apply LocalRootExtended.ratio_integral_lt_one hi h.1 h.2.le
  intro he
  have hEq : (∫ d,(rootRatio a L d)^2 ∂expMeasure a)=1 := by
    rw [integral_congr_ae (show (fun d ↦ (rootRatio a L d)^2) =ᵐ[expMeasure a] fun _ ↦ 1 by
      filter_upwards [he] with d hd
      simp [hd])]
    simp
  linarith [h.2]

theorem burr_integral_one {p : Burr.Chart} (hp : p∈Burr.domain) :
    (∫⁻ d, ENNReal.ofReal (exp (Burr.logDensity d p)))=1 := by
  let := Burr.law_probability hp
  have h : Burr.law p univ=1 := measure_univ
  rw [Burr.law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  exact h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Compact separation for a continuous positive-density chart, with
uniform peak bound and normalized densities, including a seamless face. -/
theorem compact_log_exclusion {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set Burr.Chart} (hK : IsCompact K) (h0 : (0: Burr.Chart)∉K)
    (L : ℝ→Burr.Chart→ℝ)
    (hm : ∀ p∈K,Measurable (fun d ↦ L d p))
    (hc : ∀ d,ContinuousOn (L d) K)
    (hI : ∀ p∈K,(∫⁻ d, ENNReal.ofReal (exp (L d p)))=1)
    (C : ℝ) (hU : ∀ p∈K,∀ d,L d p≤C) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
        (∑ i : Fin n,L (s.obs i ω) p)<∑ i : Fin n,(log a-a*s.obs i ω) := by
  let := isProbabilityMeasure_expMeasure ha
  let F : ℝ→Burr.Chart→ℝ := fun d p ↦ if p=0 then 0 else rootRatio a (fun d ↦ L d p) d-1
  have he (p : Burr.Chart) (hp : p∈K) (d : ℝ) : F d p=rootRatio a (fun d ↦ L d p) d-1 := by
    simp [F,show p≠0 from fun e ↦ h0 (e ▸ hp)]
  have hG : ∃ ε>0, Excludes P (meanGap s F 0) K ε := by
    let B := exp ((C-log a)/2)
    apply compact_excludes_of_continuous s hK subset_rfl h0
    · simp [F]
    · simp [F]
    · intro p hp
      simpa only [he p hp,rootRatio,Pi.add_apply,id_eq] using ((((hm p hp).sub_const (log a)).add
        (measurable_id.const_mul a)).div_const 2 |>.exp).sub_const 1
    · intro p hp
      exact ((ratio_gap ha (hm p hp) (hI p hp)).1.sub (integrable_const 1)).congr
        (ae_of_all _ fun d ↦ (he p hp d).symm)
    · intro d
      apply ContinuousOn.congr ?_ (fun p hp ↦ he p hp d)
      unfold rootRatio
      exact (Real.continuous_exp.comp_continuousOn
        ((((hc d).sub continuousOn_const).add continuousOn_const).div_const 2)).sub continuousOn_const
    · intro p hp
      refine ⟨univ,fun d ↦ B*exp (a*d/2),isOpen_univ,mem_univ _,
        (GenGammaHeldLayerSeparation.half_exp_integrable ha).const_mul B,?_⟩
      apply ae_of_all
      intro d q hq
      rw [he q hq.1]
      have H : rootRatio a (fun d ↦ L d q) d≤B*exp (a*d/2) := by
        unfold rootRatio B
        rw [← exp_add]
        exact exp_le_exp.mpr (by linarith [hU q hq.1 d])
      linarith
    · intro p hp _
      have h₁ : (fun d ↦ F d p) = (fun d ↦ rootRatio a (fun d ↦ L d p) d-1) := funext (he p hp)
      have h₂ : (fun d ↦ F d 0) = fun _ ↦ 0 := by funext d; simp [F]
      obtain ⟨hi,hgap⟩ := ratio_gap ha (hm p hp) (hI p hp)
      rw [h₁,h₂,integral_sub hi (integrable_const 1)]
      simp only [integral_const,probReal_univ,one_smul,smul_zero]
      linarith
  obtain ⟨ε,hε,G,hG,hb⟩ := hG
  refine ⟨G,hG,?_⟩
  intro n ω hn hw p hp
  have h := hb n ω hw p hp
  have hsum : (∑ i : Fin n, (rootRatio a (fun d ↦ L d p) (s.obs i ω)-1))<0 := by
    unfold meanGap empiricalMean at h
    simp [F,show p≠0 from fun e ↦ h0 (e ▸ hp),smul_eq_mul] at h
    rw [← Fin.sum_univ_eq_sum_range] at h
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    by_contra! hbad
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hbad
    linarith [mul_nonneg (inv_nonneg.mpr hnR.le) hbad]
  have hall (i : Fin n) :
      L (s.obs i ω) p-(log a-a*s.obs i ω) ≤
        2*(rootRatio a (fun d ↦ L d p) (s.obs i ω)-1) := by
    unfold rootRatio
    linarith [add_one_le_exp ((L (s.obs i ω) p-log a+a*s.obs i ω)/2)]
  have hle := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hall i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hle
  linarith

#print axioms compact_log_exclusion
#print axioms ratio_gap
#print axioms burr_integral_one
end Asymptotics.Disc2BurrGlobalSeparation
end
