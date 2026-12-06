module
public import Asymptotics.Families.HalfStudentNormalConfine
public import Asymptotics.Families.HalfStudentSelectionTail

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentFiniteTruth
open HalfStudentNormalConfine (D density density_nonneg kernel_bound kernel_pos kernel_eq)
open TwoPieceStudentRegular (V kernel kernel_half)
-- The full line extension is used only as a positive density in ratios.
noncomputable def H (b t x : ℝ) := 2/b*kernel t (x/b)
noncomputable def Q (b t : ℝ) :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (H b t x))

noncomputable def truth (b t : ℝ) : V := WithLp.toLp 2 ![0,0,b,t]

theorem truth_mem {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) :
    truth b t∈D := by
  exact ⟨le_rfl,hb.le,by simpa [truth] using hb,ht⟩

theorem H_pos {b : ℝ} (hb : 0<b) (t x : ℝ) : 0<H b t x :=
  mul_pos (div_pos two_pos hb) (kernel_pos _ _)

theorem H_cont {b t : ℝ} (ht : t∈Icc (0:ℝ) 1) : Continuous (H b t) := by
  unfold H
  simp_rw [kernel_eq ht]
  apply continuous_const.mul
  apply continuous_iff_continuousAt.mpr
  intro x
  have h : ContinuousAt (fun y : ℝ ↦ (t,y/b)) x := by fun_prop
  have hmem (y : ℝ) : (t,y/b)∈SkewStudentNormalCDF.kernelDomain :=
    ⟨by linarith [ht.1],by nlinarith [mul_nonneg ht.1 (sq_nonneg (y/b))]⟩
  have hc := SkewStudentNormalCDF.kernel_continuousOn.comp (f:=fun y : ℝ ↦ (t,y/b))
    (show ContinuousOn (fun y : ℝ ↦ (t,y/b)) univ from (by fun_prop : Continuous (fun y : ℝ ↦ (t,y/b))).continuousOn)
    (fun y _ ↦ hmem y)
  exact (continuousOn_univ.mp hc).continuousAt

theorem H_integral {b t : ℝ} (hb : 0<b) (ht : 0≤t) :
    (∫ x in Ioi (0:ℝ),H b t x)=1 := by
  unfold H
  rw [integral_const_mul]
  simp_rw [div_eq_mul_inv]
  rw [integral_comp_mul_right_Ioi _ _ (inv_pos.mpr hb),zero_mul,inv_inv,smul_eq_mul,kernel_half ht]
  field_simp [hb.ne']

theorem probability {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    IsProbabilityMeasure (Q b t) := by
  constructor
  unfold Q
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (Integrable.of_integral_ne_zero ((H_integral hb ht.1).trans_ne one_ne_zero))
      (ae_of_all _ fun x ↦ (H_pos hb t x).le),H_integral hb ht.1,ENNReal.ofReal_one]

theorem support (b t : ℝ) : ∀ᵐ x ∂Q b t,0<x := by
  rw [ae_iff,Q]
  change ((volume.restrict (Ioi (0:ℝ))).withDensity _) (Ioi (0:ℝ))ᶜ=0
  rw [withDensity_apply _ (measurableSet_Ioi.compl)]
  rw [Measure.restrict_restrict measurableSet_Ioi.compl,compl_inter_self,Measure.restrict_empty]
  simp

theorem truth_density {b t : ℝ} (hb : 0<b) {x : ℝ} (hx : 0<x) :
    density x (truth b t)=H b t x := by
  simp [density,truth,HalfStudentNormalConfine.side,H,hx,not_lt_of_ge hx.le,hb.ne']

theorem integral_Q {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) (f : ℝ→ℝ) :
    (∫ x,f x ∂Q b t)=∫ x in Ioi (0:ℝ),H b t x*f x := by
  rw [Q,integral_withDensity_eq_integral_toReal_smul (H_cont (b:=b) ht).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (H_pos hb t _).le,smul_eq_mul]

theorem restrict_ac {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    volume.restrict (Ioi (0:ℝ)) ≪ Q b t :=
  withDensity_absolutelyContinuous' (H_cont (b:=b) ht).measurable.ennreal_ofReal.aemeasurable
    (ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (H_pos hb t x)).ne')


theorem H_bound {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    ∃ C>0,∀ x : ℝ,H b t x≤C*(1+x^2)^(-1:ℝ) := by
  obtain ⟨C,hC,hK⟩ := kernel_bound
  refine ⟨(2*C/b)*max 1 (2*b^2),by positivity,fun x ↦ ?_⟩
  have hm : 0<max 1 (2*b^2) := zero_lt_one.trans_le (le_max_left _ _)
  have h1 : 1+x^2≤max 1 (2*b^2)*(1+(x/b)^2/2) := by
    have h2 : x^2≤max 1 (2*b^2)*((x/b)^2/2) := by
      calc
        _ = (2*b^2)*((x/b)^2/2) := by field_simp [hb.ne']
        _ ≤ _ := mul_le_mul_of_nonneg_right (le_max_right _ _) (by positivity)
    nlinarith [le_max_left (1:ℝ) (2*b^2)]
  unfold H
  rw [rpow_neg_one]
  calc
    _ ≤ 2/b*(C/(1+(x/b)^2/2)) := mul_le_mul_of_nonneg_left (hK t ht _) (by positivity)
    _ = (2*C/b)/(1+(x/b)^2/2) := by ring
    _ ≤ _ := by
      rw [← div_eq_mul_inv,div_le_div_iff₀ (by positivity) (by positivity)]
      nlinarith [mul_le_mul_of_nonneg_left h1 (show 0≤2*C/b by positivity)]

theorem H_peak {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    ∃ C>0,∀ x,H b t x≤C := by
  obtain ⟨C,hC,hK⟩ := H_bound hb ht
  exact ⟨C,hC,fun x ↦ (hK x).trans (mul_le_of_le_one_right hC.le
    (rpow_le_one_of_one_le_of_nonpos (by linarith [sq_nonneg x]) (by norm_num)))⟩

/-- Entropy of the finite or normal half-Student trace. The proof uses a
3/4-power integrable envelope, not a finite fourth moment. -/
theorem log_integrable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    Integrable (fun x ↦ log (H b t x)) (Q b t) := by
  obtain ⟨C,hC,hD⟩ := H_bound hb ht
  let d := H b t
  have hpeak (x : ℝ) : d x≤C :=
    (hD x).trans (mul_le_of_le_one_right hC.le
      (rpow_le_one_of_one_le_of_nonpos (by linarith [sq_nonneg x]) (by norm_num)))
  have hi : Integrable (fun x : ℝ ↦ C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ))) := by
    simpa [StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable
      (a:=3/4) (b:=0) (by norm_num)).const_mul (C^(3/4:ℝ))
  have he (x : ℝ) : (d x)^(3/4:ℝ) ≤ C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ)) := by
    have hh := rpow_le_rpow (H_pos hb t x).le (hD x) (by norm_num : (0:ℝ)≤3/4)
    rw [mul_rpow hC.le (by positivity),← rpow_mul (by positivity : 0≤1+x^2)] at hh
    norm_num at hh
    exact hh
  have hbound (x : ℝ) : d x*|log (d x)|≤
      (|log C|+1)*d x+4*(C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ))) := by
    have hpos : 0<d x := H_pos hb t x
    by_cases h : 1≤d x
    · rw [abs_of_nonneg (log_nonneg h)]
      have hl := log_le_log hpos (hpeak x)
      have h1 := mul_le_mul_of_nonneg_left (hl.trans (le_abs_self _)) hpos.le
      linarith [h1,show 0≤C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ)) by positivity]
    · have h' : d x<1 := lt_of_not_ge h
      rw [abs_of_nonpos (log_nonpos hpos.le h'.le),← log_inv]
      have hh := mul_le_mul_of_nonneg_left (log_le_rpow_div (inv_nonneg.mpr hpos.le)
        (show (0:ℝ)<1/4 by norm_num)) hpos.le
      have hpow : d x*((d x)⁻¹^(1/4:ℝ)/(1/4))=4*(d x)^(3/4:ℝ) := by
        rw [inv_rpow hpos.le,← rpow_neg hpos.le]
        calc
          _ = 4*(d x^ (1:ℝ)*d x^ (-(1/4):ℝ)) := by rw [rpow_one]; ring
          _ = _ := by rw [← rpow_add hpos]; norm_num
      rw [hpow] at hh
      exact hh.trans (by linarith [he x,show 0≤(|log C|+1)*d x by positivity])
  unfold Q
  rw [integrable_withDensity_iff_integrable_smul' (H_cont (b:=b) ht).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hd : IntegrableOn d (Ioi 0) := Integrable.of_integral_ne_zero ((H_integral hb ht.1).trans_ne one_ne_zero)
  apply ((hd.const_mul (|log C|+1)).add (hi.integrableOn.const_mul 4)).mono'
    (((H_cont (b:=b) ht).measurable.ennreal_ofReal.ennreal_toReal).mul
      (Real.measurable_log.comp (H_cont (b:=b) ht).measurable)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(ENNReal.ofReal (H b t x)).toReal*log (H b t x)‖≤_
  rw [ENNReal.toReal_ofReal (H_pos hb t x).le]
  rw [norm_mul,Real.norm_of_nonneg (H_pos hb t x).le,Real.norm_eq_abs]
  exact hbound x

theorem interval_bound {b t C : ℝ} (hb : 0<b) (hC : 0<C)
    (hK : ∀ x,H b t x≤C) (m d : ℝ) (hd : 0<d) :
    (Q b t (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  have hh : Q b t S≤ENNReal.ofReal C*volume S := by
    unfold Q
    rw [withDensity_apply _ hm]
    calc
      _ ≤ ∫⁻ _ in S, ENNReal.ofReal C ∂(volume : Measure ℝ).restrict (Ioi 0) :=
        lintegral_mono (fun x ↦ ENNReal.ofReal_le_ofReal (hK x))
      _ ≤ ∫⁻ _ in S,ENNReal.ofReal C ∂(volume : Measure ℝ) :=
        lintegral_mono' (Measure.restrict_mono_measure (s:=S) (Measure.restrict_le_self (μ:=(volume : Measure ℝ)) (s:=Ioi 0))) le_rfl
      _ = _ := by simp [hm]
  have hv : volume S=ENNReal.ofReal (4*d) := by
    simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring]
  rw [hv,← ENNReal.ofReal_mul hC.le] at hh
  exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top hh).trans_eq (ENNReal.toReal_ofReal (by positivity))


section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open HalfStudentNormalConfine (project ell ell_measurable ell_upper)

theorem nuisance_exclusion {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2))
    (s : IIDSample P (Q b t)) :
    ∃ C>0,∃ M J : ℝ,0≤M ∧ 0≤J ∧ Excludes P (meanGap s (ell C) (truth b t))
      (D \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤J}) 1 := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  let _ := probability hb ht'
  obtain ⟨C,hC,hK⟩ := kernel_bound
  have hi : Integrable (fun x ↦ ell C x (truth b t)) (Q b t) := by
    apply (log_integrable hb ht').congr
    filter_upwards [support b t] with x hx
    rw [ell,truth_density hb hx,if_neg (H_pos hb t x).ne']
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=Q b t) (u:=7/8) (by norm_num)
  obtain ⟨B,hB,hKB⟩ := H_peak hb ht'
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hB (interval_bound hb hB hKB) (u:=7/8) (by norm_num)
  refine ⟨C,hC,?_⟩
  exact StudentNuisance.nuisance_exclusion s (ell C) (truth b t) D project
    (ell_measurable C _) hi (a₀:=1) one_pos
    (fun x q hq ↦ by simpa using ell_upper hC hK hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num) hM hd
    (by norm_num at hbulk ⊢; exact hbulk) (fun m ↦ by norm_num at haway ⊢; exact haway m)

end Sample
open HalfStudentNormalConfine (side side_right_log_deriv density_right_eq)
open TwoPieceStudentRegular (sideLog)
theorem identifiable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) {q : V} (hq : q∈D)
    (he : (fun x ↦ density x q)=ᵐ[Q b t] H b t) : q=truth b t := by
  let A := max 0 (q 0)
  have hA : ∀ x∈Ioi A,0<x ∧ q 0<x := fun x hx ↦
    ⟨(le_max_left _ _).trans_lt hx,(le_max_right _ _).trans_lt hx⟩
  have hae : (fun x ↦ density x q)=ᵐ[volume.restrict (Ioi A)] H b t := by
    apply Measure.AbsolutelyContinuous.ae_eq _ he
    exact (Measure.restrict_mono (fun x hx ↦ (hA x hx).1) le_rfl).absolutelyContinuous.trans (restrict_ac hb ⟨ht.1,ht.2.trans (by norm_num)⟩)
  have hr : 0<q 2 := by
    by_contra! hn
    have hz : q 2=0 := le_antisymm hn hq.2.1
    have hfalse : ∀ᵐ x ∂volume.restrict (Ioi A),False := by
      filter_upwards [hae,ae_restrict_mem measurableSet_Ioi] with x hx hxA
      have hx' := (hA x hxA).2
      rw [density,ite_eq_right (not_lt_of_ge hx'.le),ite_eq_left hx',side,ite_eq_left hz] at hx
      exact (H_pos hb t x).ne' hx.symm
    have hh : (volume : Measure ℝ) (Ioi A)=0 := by
      have hh := ae_iff.mp hfalse
      simpa only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ] using hh
    exact (by simp : (volume : Measure ℝ) (Ioi A)≠0) hh
  have hc : ContinuousOn (fun x ↦ density x q) (Ioi A) := by
    apply ContinuousOn.congr (f:=fun x ↦ exp (sideLog 2 x q)) _ (fun x hx ↦ density_right_eq hq (hA x hx).2 hr)
    exact (continuous_iff_continuousAt.mpr fun x ↦ (side_right_log_deriv hq hr x).continuousAt).rexp.continuousOn
  have hH : ContinuousOn (H b t) (Ioi A) := (H_cont (b:=b) ⟨ht.1,ht.2.trans (by norm_num)⟩).continuousOn
  have hall := Measure.eqOn_open_of_ae_eq hae isOpen_Ioi hc hH
  have htruth := truth_mem hb ht
  have eqLog (x : ℝ) (hx : A<x) : sideLog 2 x q=sideLog 2 x (truth b t) := by
    have hh : density x q=H b t x := hall hx
    rw [← truth_density hb (hA x hx).1,density_right_eq hq (hA x hx).2 hr,
      density_right_eq htruth (show truth b t 0<x from (hA x hx).1) (show 0<truth b t 2 from hb)] at hh
    exact exp_injective hh
  have hpoly (x : ℝ) (hx : A<x) :
      (1+q 3)*(x-q 0)*(b^2+t*x^2)=(1+t)*x*((q 2)^2+q 3*(x-q 0)^2) := by
    have hd := side_right_log_deriv hq hr x
    have hd' := side_right_log_deriv htruth (show 0<truth b t 2 from hb) x
    have hevent : (fun y : ℝ ↦ sideLog 2 y q)=ᶠ[𝓝 x] fun y ↦ sideLog 2 y (truth b t) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      exact eqLog y hy
    have hh := hd.unique (hd'.congr_of_eventuallyEq hevent)
    change -(1+q 3)*(x-q 0)/((q 2)^2+q 3*(x-q 0)^2)=
      -(1+t)*(x-0)/(b^2+t*(x-0)^2) at hh
    simp only [sub_zero] at hh
    have hden : 0<(q 2)^2+q 3*(x-q 0)^2 := by positivity [hq.2.2.2.1]
    have hden' : 0<b^2+t*x^2 := by positivity [ht.1]
    have heq := (div_eq_div_iff hden.ne' hden'.ne').mp hh
    linear_combination -heq
  have h1 := hpoly (A+1) (by linarith)
  have h2 := hpoly (A+2) (by linarith)
  have h3 := hpoly (A+3) (by linarith)
  have h4 := hpoly (A+4) (by linarith)
  have htq : q 3=t := by linear_combination (h1-3*h2+3*h3-h4)/6
  rw [htq] at h1 h2 h3 h4
  have hd0 : q 0=0 := by
    by_cases ht0 : t=0
    · rw [ht0] at h1 h2
      have hsq : (q 2)^2=b^2 := by linear_combination h1-h2
      rw [hsq] at h1
      have hh : q 0*b^2=0 := by linear_combination -h1
      exact (mul_eq_zero.mp hh).resolve_right (pow_ne_zero _ hb.ne')
    · have hh : (1+t)*t*q 0=0 := by linear_combination (h1-2*h2+h3)/2
      exact (mul_eq_zero.mp hh).resolve_left (mul_ne_zero (by linarith [ht.1]) ht0)
  rw [hd0] at h1 h2
  have hsq : (1+t)*(A+1)*((q 2)^2-b^2)=0 := by linear_combination -h1
  have hA1 : 0<A+1 := by dsimp [A]; linarith [le_max_left 0 (q 0)]
  have hsq' := (mul_eq_zero.mp hsq).resolve_left (mul_ne_zero (by linarith [ht.1]) hA1.ne')
  have hright : q 2=b := by nlinarith
  have hleft : q 1=0 := by
    have h : density (A+1) q=H b t (A+1) := hall (show A+1∈Ioi A from by simp)
    have hx : 0<A+1 := by dsimp [A]; linarith [le_max_left 0 (q 0)]
    change density (A+1) q=H b t (A+1) at h
    rw [← truth_density hb hx] at h
    unfold density side truth at h
    simp [hd0,htq,hright,hx,not_lt_of_ge hx.le,hb.ne'] at h
    have hp : 0<kernel t ((A+1)/b) := kernel_pos _ _
    have ht' := hq.2.2.1
    rw [hright] at ht'
    field_simp [hb.ne',ht'.ne'] at h
    have hh := h.resolve_right hp.ne'
    linarith
  ext i
  fin_cases i <;> assumption


open HalfStudentNormalConfine (density_measurable density_integrable integral_density)
noncomputable def rootRatio (b t x : ℝ) (q : V) := sqrt (density x q/H b t x)
theorem ratio_measurable {b t : ℝ} (ht : t∈Icc (0:ℝ) 1) (q : V) : Measurable (fun x ↦ rootRatio b t x q) :=
  ((density_measurable q).div (H_cont (b:=b) ht).measurable).sqrt

theorem ratio_sq_integrable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ (rootRatio b t x q)^2) (Q b t) := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  unfold Q
  rw [integrable_withDensity_iff_integrable_smul' (H_cont (b:=b) ht').measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (density_integrable hq).integrableOn.congr
  exact ae_of_all _ fun x ↦ by
    change density x q=(ENNReal.ofReal (H b t x)).toReal • (rootRatio b t x q)^2
    rw [ENNReal.toReal_ofReal (H_pos hb t x).le,smul_eq_mul,rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb t x).le)]
    change density x q=H b t x*(density x q/H b t x)
    field_simp [(H_pos hb t x).ne']

theorem ratio_sq_mean {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) {q : V} (hq : q∈D) :
    (∫ x,(rootRatio b t x q)^2 ∂Q b t)≤1 := by
  rw [integral_Q hb ⟨ht.1,ht.2.trans (by norm_num)⟩]
  have he (x : ℝ) : H b t x*(rootRatio b t x q)^2=density x q := by
    rw [rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb t x).le)]
    change H b t x*(density x q/H b t x)=density x q
    field_simp [(H_pos hb t x).ne']
  simp_rw [he]
  rw [← integral_density hq]
  exact setIntegral_le_integral (density_integrable hq) (ae_of_all _ (density_nonneg hq))

theorem ratio_integrable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ rootRatio b t x q) (Q b t) := by
  let _ : IsProbabilityMeasure (Q b t) := probability hb ⟨ht.1,ht.2.trans (by norm_num)⟩
  apply ((integrable_const (1:ℝ)).add (ratio_sq_integrable hb ht hq)).mono' (ratio_measurable (b:=b) ⟨ht.1,ht.2.trans (by norm_num)⟩ q).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤rootRatio b t x q from sqrt_nonneg _)]
  change rootRatio b t x q≤1+(rootRatio b t x q)^2
  nlinarith [sq_nonneg (rootRatio b t x q-1)]

theorem ratio_strict {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) {q : V} (hq : q∈D) (hne : q≠truth b t) :
    (∫ x,rootRatio b t x q ∂Q b t)<1 := by
  let _ : IsProbabilityMeasure (Q b t) := probability hb ⟨ht.1,ht.2.trans (by norm_num)⟩
  let r := fun x ↦ rootRatio b t x q
  have hi := ratio_integrable hb ht hq
  have hi2 := ratio_sq_integrable hb ht hq
  have hs : Integrable (fun x ↦ (r x-1)^2) (Q b t) := by
    apply ((hi2.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))).congr
    exact ae_of_all _ fun x ↦ by change r x^2-2*r x+1=(r x-1)^2; ring
  have he : (∫ x,(r x-1)^2 ∂Q b t)=(∫ x,r x^2 ∂Q b t)-2*(∫ x,r x ∂Q b t)+1 := by
    have hh (x : ℝ) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [hh]
    have h := integral_add (hi2.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x,r x^2-2*r x+1 ∂Q b t)=(∫ x,r x^2-2*r x ∂Q b t)+∫ x, (1:ℝ) ∂Q b t at h
    rw [h]
    have h' := integral_sub hi2 (hi.const_mul 2)
    change (∫ x,r x^2-2*r x ∂Q b t)=(∫ x,r x^2 ∂Q b t)-∫ x,2*r x ∂Q b t at h'
    rw [h',integral_const_mul,integral_const]
    simp
  by_contra! h
  have hp : 0≤∫ x,(r x-1)^2 ∂Q b t := integral_nonneg fun x ↦ sq_nonneg _
  have hh : (∫ x,(r x-1)^2 ∂Q b t)=0 := by
    have h2 := ratio_sq_mean hb ht hq
    change 1≤∫ x,r x ∂Q b t at h
    change (∫ x,r x^2 ∂Q b t)≤1 at h2
    linarith
  have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg (r x-1)) hs).mp hh
  apply hne (identifiable hb ht hq ?_)
  filter_upwards [hae] with x hx
  have h0 : r x=1 := by have := sq_eq_zero_iff.mp hx; linarith
  have hsq : r x^2=density x q/H b t x := sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb t x).le)
  rw [h0,one_pow] at hsq
  exact (div_eq_iff (H_pos hb t x).ne').mp hsq.symm |>.trans (one_mul _)



theorem bounded_density_upper {C M U L : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z,kernel t z≤C/(1+z^2/2))
    (hL : 0<L) (hU : 0<U) {q : V} (hq : q∈D)
    (hlo : L≤q 1+q 2) (hhi : q 1+q 2≤U) (hM : |q 0|≤M) (x : ℝ) :
    density x q≤(2*C/L*(1+2*M^2+4*U^2))*(1+x^2)^(-1:ℝ) := by
  let w := q 1+q 2
  have hw : 0<w := hq.2.2.1
  have hM0 : 0≤M := (abs_nonneg _).trans hM
  have hs : (q 0)^2≤M^2 := by
    rw [← sq_abs (q 0)]
    exact pow_le_pow_left₀ (abs_nonneg _) hM _
  have hsq : x^2≤2*(x-q 0)^2+2*M^2 := by nlinarith [sq_nonneg (x-2*q 0)]
  have hh : 1+x^2≤(1+2*M^2+4*U^2)*(1+((x-q 0)/w)^2/2) := by
    have h1 : 2*(x-q 0)^2=4*w^2*(((x-q 0)/w)^2/2) := by field_simp [hw.ne']; ring
    have h2 : w^2≤U^2 := pow_le_pow_left₀ hw.le hhi _
    have h3 := mul_le_mul_of_nonneg_right h2 (show 0≤4*(((x-q 0)/w)^2/2) by positivity)
    rw [h1] at hsq
    nlinarith only [hsq,h3,sq_nonneg U,sq_nonneg M,sq_nonneg ((x-q 0)/w),
      mul_nonneg (sq_nonneg M) (sq_nonneg ((x-q 0)/w))]
  rw [rpow_neg_one,← div_eq_mul_inv]
  calc
    _ ≤ (2*C/w)/(1+((x-q 0)/w)^2/2) := HalfStudentNormalConfine.density_upper hC hK hq x
    _ ≤ (2*C/L)/(1+((x-q 0)/w)^2/2) :=
      div_le_div_of_nonneg_right (div_le_div_of_nonneg_left (by positivity) hL hlo) (by positivity)
    _ ≤ _ := by
      rw [div_le_div_iff₀ (by positivity) (by positivity)]
      nlinarith [mul_le_mul_of_nonneg_left hh (show 0≤2*C/L by positivity)]

theorem envelope_integrable {b t K : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    Integrable (fun x ↦ 1+K*(1+x^2)^(-1:ℝ)/H b t x) (Q b t) := by
  let _ := probability hb ht
  apply (integrable_const (1:ℝ)).add
  unfold Q
  rw [integrable_withDensity_iff_integrable_smul' (H_cont (b:=b) ht).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hi : Integrable (fun x : ℝ ↦ K*(1+x^2)^(-1:ℝ)) := by
    simpa [StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable
      (a:=1) (b:=0) (by norm_num)).const_mul K
  apply hi.integrableOn.congr
  filter_upwards [] with x
  change K*(1+x^2)^(-1:ℝ)=(ENNReal.ofReal (H b t x)).toReal*(K*(1+x^2)^(-1:ℝ)/H b t x)
  rw [ENNReal.toReal_ofReal (H_pos hb t x).le]
  field_simp [(H_pos hb t x).ne']

open HalfStudentNormalConfine (inflate inflate_mem inflate_limit inflate_cont inflate_zero dens_cont root_cont_interior)

-- A direct continuity argument for interior ratios, for arbitrary truth.
theorem root_cont {b t : ℝ} (x : ℝ) :
    ContinuousOn (rootRatio b t x) TwoPieceStudentRegular.chartDomain := by
  have h : ContinuousOn (fun q ↦ density x q) TwoPieceStudentRegular.chartDomain := by
    apply (TwoPieceStudentRegular.chartLog_continuousOn x).rexp.congr
    intro q hq
    exact HalfStudentNormalConfine.density_interior hq x
  exact (h.div_const _).sqrt



theorem local_envelope {b t M J : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2))
    {q : V} (hq : q∈D) (hT : exp (-J)≤q 1+q 2) (hw : q 1+q 2≤exp J) (hM : |q 0|≤M)
    (hne : q≠truth b t) :
    ∃ U : Set V,IsOpen U ∧ q∈U ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (Q b t) ∧
      (∀ᵐ x ∂Q b t,∀ p∈D∩U, exp (-J)≤p 1+p 2 → p 1+p 2≤exp J →
        |p 0|≤M → rootRatio b t x p≤g x) ∧
      (∫ x,g x ∂Q b t)<1 := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  let E : Set V := TwoPieceStudentRegular.chartDomain∩{p | exp (-J)≤p 1+p 2 ∧ p 1+p 2≤exp J+1 ∧ |p 0|≤M}
  obtain ⟨C,hC,hK⟩ := kernel_bound
  let K := 2*C/exp (-J)*(1+2*M^2+4*(exp J+1)^2)
  let upper (x : ℝ) := 1+K*(1+x^2)^(-1:ℝ)/H b t x
  have hu : Integrable upper (Q b t) := envelope_integrable hb ht'
  have hbound : ∀ᵐ x ∂Q b t,∀ p∈E,rootRatio b t x p≤upper x := by
    exact ae_of_all _ fun x p hp ↦ by
      have hd := bounded_density_upper hC hK (exp_pos (-J)) (by positivity)
        (HalfStudentNormalConfine.interior_subset hp.1) hp.2.1 hp.2.2.1 hp.2.2.2 x
      have he := div_le_div_of_nonneg_right hd (H_pos hb t x).le
      have hs : (rootRatio b t x p)^2=density x p/H b t x :=
        sq_sqrt (div_nonneg (density_nonneg (HalfStudentNormalConfine.interior_subset hp.1) x) (H_pos hb t x).le)
      change rootRatio b t x p≤1+K*(1+x^2)^(-1:ℝ)/H b t x
      rw [← hs] at he
      exact (by nlinarith [sq_nonneg (rootRatio b t x p-1)] : rootRatio b t x p≤1+(rootRatio b t x p)^2).trans (add_le_add_right he 1)
  have hnull : ∀ᵐ x ∂Q b t, x≠q 0 := by
    rw [ae_iff]
    have he : {x : ℝ | ¬x≠q 0}={q 0} := by ext x; simp
    rw [he,Q,withDensity_apply _ (measurableSet_singleton _)]
    simp
  obtain ⟨U,g,hU,hqU,hgm,hgi,hgb,hgg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=Q b t) (z:=q) (domain:=E) (embed:=id)
      (L:=rootRatio b t) (floor:=fun x ↦ rootRatio b t x q) (upper:=upper)
      (fun p _ ↦ ratio_measurable ht' p) (fun x ↦ (root_cont x).mono inter_subset_left)
      (ratio_measurable ht' q) (ratio_integrable hb ht hq) hu hbound (by
        filter_upwards [hnull] with x hx e he
        have h := ((dens_cont hq hx).div_const (H b t x)).sqrt
        have hh := h.tendsto.eventually (Iio_mem_nhds (show rootRatio b t x q<rootRatio b t x q+e by linarith))
        obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
        exact ⟨W,hW,fun p hp ↦ (hsub ⟨hp.2,HalfStudentNormalConfine.interior_subset hp.1.1⟩).le⟩)
      (ratio_strict hb ht hq hne)
  refine ⟨U,hU,hqU,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx p hp hpt hpw hpM
  have hpD := hp.1
  have hlim := ((inflate_limit hpD x).div_const (H b t x)).sqrt
  apply le_of_tendsto hlim
  have hin : Tendsto (inflate p) (𝓝[>] (0:ℝ)) (𝓝 p) := by
    have h : ContinuousWithinAt (inflate p) (Ioi (0:ℝ)) 0 := (inflate_cont p).continuousAt.continuousWithinAt
    simpa [inflate_zero] using h.tendsto
  filter_upwards [self_mem_nhdsWithin,hin.eventually (hU.mem_nhds hp.2),
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2))] with e he heU he'
  apply hx (inflate p e)
  refine ⟨⟨inflate_mem hpD he,?_⟩,heU⟩
  change exp (-J)≤p 1+e+(p 2+e) ∧ p 1+e+(p 2+e)≤exp J+1 ∧ |p 0|≤M
  exact ⟨by linarith [show 0<e from he],by linarith [show e<1/2 from he'],hpM⟩

open HalfStudentNormalConfine (compact_box box_mem project ell)
theorem root_truth_ae {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) :
    (fun x ↦ rootRatio b t x (truth b t))=ᵐ[Q b t] fun _ ↦ 1 := by
  filter_upwards [support b t] with x hx
  rw [rootRatio,truth_density hb hx,div_self (H_pos hb t x).ne',sqrt_one]

section Consistency
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem root_truth_mean {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) :
    (∫ x,rootRatio b t x (truth b t) ∂Q b t)=1 := by
  let _ : IsProbabilityMeasure (Q b t) := probability hb ⟨ht.1,ht.2.trans (by norm_num)⟩
  rw [integral_congr_ae (root_truth_ae hb ht)]
  simp

theorem excludes_box {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) (s : IIDSample P (Q b t)) (M J : ℝ) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s (rootRatio b t) (truth b t))
      ({q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-J)≤q 1+q 2 ∧ q 1+q 2≤exp J ∧ q 3∈Icc (0:ℝ) (1/2)}∩
        {q | ε≤dist q (truth b t)}) δ := by
  let K := {q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-J)≤q 1+q 2 ∧ q 1+q 2≤exp J ∧ q 3∈Icc (0:ℝ) (1/2)}
  have hKD : K⊆D := fun q hq ↦ ⟨hq.2.1,hq.2.2.1,(exp_pos _).trans_le hq.2.2.2.1,hq.2.2.2.2.2⟩
  let A := K∩{q | ε≤dist q (truth b t)}
  have hA : IsCompact A := (compact_box M J).inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes s hA (show A⊆K from inter_subset_left) (ratio_measurable (b:=b) ⟨ht.1,ht.2.trans (by norm_num)⟩ _) (ratio_integrable hb ht (truth_mem hb ht))
  intro q hq
  have hne : q≠truth b t := by
    intro he
    have hh := hq.2
    change ε≤dist q (truth b t) at hh
    rw [he,dist_self] at hh
    linarith
  obtain ⟨U,hU,hqU,g,hgm,hgi,hgb,hgg⟩ := local_envelope hb ht (hKD hq.1) hq.1.2.2.2.1 hq.1.2.2.2.2.1 hq.1.1 hne
  refine ⟨U,g,hU,hqU,hgm,hgi,?_,?_⟩
  · filter_upwards [hgb] with x hx p hp
    exact hx p ⟨hKD hp.1,hp.2⟩ hp.1.2.2.2.1 hp.1.2.2.2.2.1 hp.1.1
  · rwa [root_truth_mean hb ht]

theorem positive_sample {b t : ℝ} (s : IIDSample P (Q b t)) :
    ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  have h := support b t
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

noncomputable def fit {b t : ℝ} (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ 1≤∏ i ∈ Finset.range n, density (s.obs i ω) q/H b t (s.obs i ω)

theorem competition {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (C : ℝ) :
    meanGap s (rootRatio b t) (truth b t) n ω q≤0 ∧ meanGap s (ell C) (truth b t) n ω q≤0 := by
  let z (i : ℕ) := density (s.obs i ω) q/H b t (s.obs i ω)
  have hz (i : ℕ) : 0≤z i := div_nonneg (density_nonneg hf.1 _) (H_pos hb t _).le
  have hprod : 1≤∏ i ∈ Finset.range n,z i := hf.2
  have hne : ∀ i∈Finset.range n,z i≠0 := by
    intro i hi he
    rw [Finset.prod_eq_zero hi he] at hprod
    norm_num at hprod
  have hlog : 0≤∑ i ∈ Finset.range n,log (z i) := by
    rw [← log_prod hne]
    exact log_nonneg hprod
  have hsum : (n:ℝ)≤∑ i ∈ Finset.range n,rootRatio b t (s.obs i ω) q := by
    have hl := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
      log_le_sub_one_of_pos (sqrt_pos.mpr (lt_of_le_of_ne (hz i) (Ne.symm (hne i hi))))
    simp_rw [log_sqrt (hz _),Finset.sum_sub_distrib] at hl
    rw [← Finset.sum_div] at hl
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one] at hl
    change (∑ i∈Finset.range n,log (z i))/2≤(∑ i∈Finset.range n,rootRatio b t (s.obs i ω) q)-(n:ℝ) at hl
    linarith
  have htruth (i : ℕ) : rootRatio b t (s.obs i ω) (truth b t)=1 := by
    rw [rootRatio,truth_density hb (hobs i),
      div_self (H_pos hb t _).ne',sqrt_one]
  constructor
  · unfold meanGap empiricalMean
    simp_rw [htruth]
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hsum (by positivity))
  · have he (i : ℕ) (hi : i∈Finset.range n) :
        log (z i)=ell C (s.obs i ω) q-ell C (s.obs i ω) (truth b t) := by
      have hq : density (s.obs i ω) q≠0 := by
        intro h; apply hne i hi; simp [z,h]
      have ht : density (s.obs i ω) (truth b t)=H b t (s.obs i ω) := truth_density hb (hobs i)
      unfold ell z
      rw [ite_eq_right hq,ht,ite_eq_right (H_pos hb t _).ne',log_div hq (H_pos hb t _).ne']
    rw [Finset.sum_congr rfl he,Finset.sum_sub_distrib] at hlog
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (sub_nonneg.mp hlog) (by positivity))

/-- Global confinement and consistency at the half-normal corner,
including finite-df half-faces, opposite half-faces, and the
df-two ordinary-width closure. The only competition assumption
is comparison of actual likelihood products against truth. -/
theorem likelihood_consistent {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) (s : IIDSample P (Q b t))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b t) := by
  obtain ⟨C,hC,M,J,hM,hJ,G,hG,hE⟩ := nuisance_exclusion hb ht s
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,F,hF,hA⟩ := excludes_box hb ht s M J hε
  have hz : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (positive_sample s)
  have hlim := ((hG.add hF).add hf)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hlim) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  calc
    _ ≤ P ((((G n)ᶜ∪(F n)ᶜ)∪{ω | ¬fit s n ω (m.estimate n ω)})∪{ω | ¬∀ i,0<s.obs i ω}) := by
      apply measure_mono
      intro ω hω
      by_contra hbad
      simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not] at hbad
      obtain ⟨⟨⟨hg,hf'⟩,hfit⟩,hobs⟩ := hbad
      have hcomp := competition hb ht s n ω hobs hfit C
      have hrect : |(project (m.estimate n ω)) 0|≤M ∧ |(project (m.estimate n ω)) 1|≤J := by
        by_contra hn
        have hgap := hE n ω hg _ ⟨hfit.1,hn⟩
        linarith
      have hk := box_mem hfit.1 hrect.1 hrect.2
      have hgap := hA n ω hf' _ ⟨hk,hω⟩
      linarith
    _ ≤ _ := by
      rw [← add_zero (P ((G n)ᶜ)+P ((F n)ᶜ)+P {ω | ¬fit s n ω (m.estimate n ω)}),← hz]
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)


end Consistency
#print axioms likelihood_consistent
#print axioms local_envelope
#print axioms bounded_density_upper
#print axioms envelope_integrable
#print axioms ratio_strict
#print axioms identifiable
#print axioms nuisance_exclusion
#print axioms log_integrable
#print axioms interval_bound
#print axioms probability
#print axioms integral_Q
end Asymptotics.HalfStudentFiniteTruth
end
