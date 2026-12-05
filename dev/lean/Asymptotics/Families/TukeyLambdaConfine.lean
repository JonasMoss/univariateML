module

public import Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentSmallDf

set_option linter.style.header false

/-! # Extended-likelihood nuisance and bounded-support exclusion -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory Classical
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

noncomputable def project (p : V) : StudentCommon.V :=
  WithLp.toLp 2 ![p 0,log (p 1),0]

noncomputable def upperLog (p : V) (x : ℝ) (q : V) : ℝ :=
  if q=p then logDensity x p else log 513-log (q 1)-log (1+((x-q 0)/q 1)^2)

theorem upperLog_truth (p : V) : (fun x ↦ upperLog p x p)=fun x ↦ logDensity x p := by
  funext x
  simp [upperLog]

theorem upperLog_dom {p : V} (hp : p∈domain) (x : ℝ) {q : V} (hq : q∈fitDomain) :
    logE x q≤(upperLog p x q:EReal) := by
  by_cases h : q=p
  · subst q; rw [upperLog,if_pos rfl,logE_eq hp]
  · rw [upperLog,if_neg h]
    exact logE_upper hq x

theorem upperLog_radial {p : V} (hp : p∈domain) (x : ℝ) {q : V} (hq : q∈fitDomain) :
    upperLog p x q≤log 513-(project q) 1-StudentSmallDf.tailPenalty x (project q) := by
  have hA : upperLog p x q≤log 513-log (q 1)-log (1+((x-q 0)/q 1)^2) := by
    by_cases h : q=p
    · subst q
      rw [upperLog,if_pos rfl]
      have hh := logE_upper hq x
      rw [logE_eq hp,EReal.coe_le_coe_iff] at hh
      exact hh
    · simp [upperLog,h]
  have hb : StudentSmallDf.tailPenalty x (project q)≤log (1+((x-q 0)/q 1)^2) := by
    change log (1+((x-q 0)*exp (-log (q 1)))^2/2)≤_
    rw [exp_neg,exp_log hq.1,← div_eq_mul_inv]
    exact log_le_log (by positivity) (by nlinarith [sq_nonneg ((x-q 0)/q 1)])
  change upperLog p x q≤log 513-log (q 1)-_
  linarith

theorem interval_bound {p : V} (hp : p∈domain) {C : ℝ}
    (hC : ∀ x,density x p≤C) (m d : ℝ) (hd : 0<d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable_integral hp).1.restrict (s := S)
  have hn : 0≤ᵐ[volume.restrict S] fun x ↦ density x p := ae_of_all _ fun x ↦ (truth_density_pos hp x).le
  change (law p S).toReal≤_
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧
      Excludes P (extendedMeanGap sample (fun x ↦ logDensity x p) logE)
        (fitDomain \ {q | |q 0|≤M ∧ |log (q 1)|≤H}) (1/2) := by
  letI := probability hp
  have hC : 0<513/p 1 := by positivity [hp.1]
  have hpeak (x : ℝ) : density x p≤513/p 1 := by
    apply (density_radial (truth_fit hp) x).trans
    apply div_le_div_of_nonneg_left (by norm_num) hp.1
    nlinarith [mul_nonneg hp.1.le (sq_nonneg ((x-p 0)/p 1))]
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (interval_bound hp hpeak) (u:=7/8) (by norm_num)
  obtain ⟨a,b,ha,hb,hE⟩ := StudentNuisance.nuisance_exclusion sample (upperLog p) p fitDomain project
    (by rw [upperLog_truth]; exact (truth_log_continuous hp).measurable)
    (by rw [upperLog_truth]; exact truth_log_integrable hp)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using upperLog_radial hp x hq)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)
  have hE' : Excludes P (fun n ω q ↦ empiricalMean sample (fun x ↦ logDensity x p) n ω -
        empiricalMean sample (fun x ↦ upperLog p x q) n ω)
      (fitDomain \ {q | |q 0|≤a ∧ |log (q 1)|≤b}) 1 := by
    have heq : meanGap sample (upperLog p) p = (fun n ω q ↦
      empiricalMean sample (fun x ↦ logDensity x p) n ω -
        empiricalMean sample (fun x ↦ upperLog p x q) n ω) := by
      funext n ω q
      unfold meanGap
      rw [upperLog_truth]
    rw [← heq]
    exact hE
  have h := hE'.extended_of_dom sample (L:=logE)
    (ae_of_all _ fun x q hq ↦ upperLog_dom hp x hq.1)
  exact ⟨a,b,ha,hb,by rw [min_eq_right (by norm_num : (1:ℝ)/2≤1)] at h; exact h⟩

theorem tail_mass_positive {p : V} (hp : p ∈ domain) (a : ℝ) :
    0 < (law p).real (Ioi a) := by
  letI := probability hp
  apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
  exact (isOpen_Ioi.measure_pos volume ⟨a+1,by simp⟩).ne' ((law_null_iff hp _).mp h)

theorem positive_shape_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {ε : ℝ} (he : 0<ε) (M H : ℝ) :
    Excludes P (extendedMeanGap sample (fun x ↦ logDensity x p) logE)
      {q ∈ fitDomain | |q 0|≤M ∧ |log (q 1)|≤H ∧ ε≤q 2} (1/2) := by
  letI := probability hp
  let a := M+exp H/ε
  let f (x : ℝ) := (Ioi a).indicator (fun _ ↦ (1:ℝ)) x
  have hm : Measurable f := measurable_const.indicator measurableSet_Ioi
  have hi : Integrable f (law p) := (integrable_const _).indicator measurableSet_Ioi
  have hf : 0<∫ x,f x ∂law p := by
    unfold f
    rw [integral_indicator measurableSet_Ioi,integral_const]
    simpa [Measure.real] using tail_mass_positive hp a
  let G (n : ℕ) : Set Ω := {ω | 0<empiricalMean sample f n ω}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    apply nullMeasurableSet_lt aemeasurable_const
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω∈G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hm hi] with ω hw
    exact hw.eventually_const_lt hf
  refine ⟨G,nullEvent_failure hG hev,?_⟩
  intro n ω hw q hq
  have hs : q 1≤exp H := by
    rw [← exp_log hq.1.1]
    exact exp_le_exp.mpr (abs_le.mp hq.2.2.1).2
  have hshape : 0<q 2 := he.trans_le hq.2.2.2
  have hwidth : q 1/q 2≤exp H/ε :=
    (div_le_div_of_nonneg_left hq.1.1.le he hq.2.2.2).trans (div_le_div_of_nonneg_right hs he.le)
  obtain ⟨i,hi,hit⟩ : ∃ i∈Finset.range n, a<sample.obs i ω := by
    by_contra! hn
    have hz : ∑ i∈Finset.range n,f (sample.obs i ω)=0 := by
      apply Finset.sum_eq_zero
      intro i hi
      exact indicator_of_notMem (not_lt.mpr (hn i hi)) _
    change 0<(n:ℝ)⁻¹ • (∑ i∈Finset.range n,f (sample.obs i ω)) at hw
    rw [hz,smul_zero] at hw
    exact (lt_irrefl _ hw)
  have hx : q 1/q 2 < |sample.obs i ω-q 0| := by
    have hh : q 0≤M := (abs_le.mp hq.2.1).2
    dsimp [a] at hit
    exact lt_of_le_of_lt hwidth ((by linarith : exp H/ε<sample.obs i ω-q 0).trans_le (le_abs_self _))
  have hz : logE (sample.obs i ω) q=⊥ := by
    simp [logE,positive_shape_off_support hq.1 hshape hx]
  have hsum : ∑ j∈Finset.range n,logE (sample.obs j ω) q=⊥ := by
    rw [← Finset.sum_erase_add _ _ hi,hz,EReal.add_bot]
  unfold extendedMeanGap
  rw [hsum,if_pos rfl]
  norm_num

end Asymptotics.TukeyLambdaRegular
