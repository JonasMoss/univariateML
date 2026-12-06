module
public import Asymptotics.Families.HalfSgedAffine
public import Asymptotics.Families.SgedSubunitConfine

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfSgedFixedExtent
open HalfSgedAffine
open SgedKernel (Parameter width loss)

theorem width_pos {q : Parameter} (hq : q∈domain) : 0<width q := hq.2.2.2

theorem loss_nonneg {q : Parameter} (hq : q∈domain) (x : ℝ) : 0≤loss x q := by
  unfold loss
  exact add_nonneg (rpow_nonneg (div_nonneg (le_max_right _ _) hq.2.1) _)
    (rpow_nonneg (div_nonneg (le_max_right _ _) hq.2.2.1) _)

theorem log_formula {q : Parameter} (hq : q∈domain) {x : ℝ} (hx : 0<density q x) :
    log (density q x)= -log (width q)-log (Gamma (1+1/q.1))-loss x q := by
  have hn : ¬((x<q.2.1 ∧ q.2.2.1=0) ∨ (q.2.1<x ∧ q.2.2.2=0)) := by
    intro h
    simp [density,h] at hx
  unfold density
  rw [if_neg hn]
  change log (exp (-loss x q)/(width q*Gamma (1+1/q.1))) = _
  rw [log_div (exp_pos _).ne' (mul_pos (width_pos hq) (Gamma_pos_of_pos (by positivity [hq.1]))).ne',
    log_exp,log_mul (width_pos hq).ne' (Gamma_pos_of_pos (by positivity [hq.1])).ne']
  ring

/-- The total-width envelope remains valid at either zero-width face,
provided the actual density is positive at that observation. -/
theorem total_loss_bound {q : Parameter} (hq : q∈domain) {x : ℝ} (hx : 0<density q x) :
    (|x-q.2.1|/width q)^q.1≤loss x q := by
  have hW := width_pos hq
  by_cases h : x=q.2.1
  · rw [h,sub_self,abs_zero,zero_div,zero_rpow hq.1.ne']
    exact loss_nonneg hq _
  rcases lt_or_gt_of_ne h with hl|hr
  · have ha : 0<q.2.2.1 := by
      by_contra! hh
      have hz := le_antisymm hh hq.2.1
      simp [density,hl,hz] at hx
    unfold loss
    rw [max_eq_left (sub_nonneg.mpr hl.le),max_eq_right (sub_nonpos.mpr hl.le),
      zero_div,zero_rpow hq.1.ne',add_zero,abs_of_nonpos (sub_nonpos.mpr hl.le),neg_sub]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr hl.le) hW.le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr hl.le) ha (by unfold width; linarith [hq.2.2.1])) hq.1.le
  · have ha : 0<q.2.2.2 := by
      by_contra! hh
      have hz := le_antisymm hh hq.2.2.1
      simp [density,hr,hz] at hx
    unfold loss
    rw [max_eq_right (sub_nonpos.mpr hr.le),max_eq_left (sub_nonneg.mpr hr.le),
      zero_div,zero_rpow hq.1.ne',zero_add,abs_of_nonneg (sub_nonneg.mpr hr.le)]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr hr.le) hW.le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr hr.le) ha (by unfold width; linarith [hq.2.1])) hq.1.le

noncomputable def meanLog {n : ℕ} (x : Fin n→ℝ) (q : Parameter) :=
  (n:ℝ)⁻¹*∑ i,log (density q (x i))
noncomputable def bandCount {n : ℕ} (x : Fin n→ℝ) (A : Set ℝ) :=
  (n:ℝ)⁻¹*∑ i,A.indicator (fun _ ↦ (1:ℝ)) (x i)

theorem loss_band {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {q : Parameter} (hq : q∈domain)
    (hpos : ∀ i,0<density q (x i)) {A : Set ℝ} {D : ℝ} (hD : 0≤D)
    (hx : ∀ i,x i∈A→D≤|x i-q.2.1|) :
    meanLog x q≤ -log (width q)-log (Gamma (1+1/q.1))-
      (D/width q)^q.1*bandCount x A := by
  have hW := width_pos hq
  have hpoint (i : Fin n) :
      log (density q (x i))≤ -log (width q)-log (Gamma (1+1/q.1))-
        (D/width q)^q.1*A.indicator (fun _ ↦ (1:ℝ)) (x i) := by
    rw [log_formula hq (hpos i)]
    by_cases hi : x i∈A
    · rw [indicator_of_mem hi,mul_one]
      apply sub_le_sub_left
      exact (rpow_le_rpow (div_nonneg hD hW.le) (div_le_div_of_nonneg_right (hx i hi) hW.le) hq.1.le).trans
        (total_loss_bound hq (hpos i))
    · rw [indicator_of_notMem hi,mul_zero,sub_zero]
      linarith [loss_nonneg hq (x i)]
  have hsum := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hpoint i)
  have hh := mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr (Nat.cast_nonneg (α:=ℝ) n))
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hh
  unfold meanLog bandCount
  convert hh using 1
  field_simp [Nat.cast_ne_zero.mpr hn.ne'] <;> ring

/-- Fixed-shape compact extent for actual positive-density likelihood
competitors. The two bands can both lie in the surviving half; no
full-support truth assumption is used. -/
theorem finite_extent {v Q : ℝ} (hv : 0<v) (hQ : 0<Q) (E : ℝ) :
    ∃ l>0,∃ U>0,∃ M>0,∀ {n : ℕ},0<n→∀ x : Fin n→ℝ,
      (∀ i,0≤x i)→Q≤bandCount x (Iic 1)→Q≤bandCount x (Ici 3)→
      ∀ q : Parameter,q∈domain→q.1=v→(∀ i,0<density q (x i))→E≤meanLog x q→
      l≤width q ∧ width q≤U ∧ |q.2.1|≤M := by
  let K := -log (Gamma (1+1/v))
  obtain ⟨l,hl,hsmall⟩ := SgedSubunit.small_width_real_bound hv hQ K E
  let U := exp (K-E+1)
  have hU : 0<U := exp_pos _
  obtain ⟨R,hR,hRbig⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop hv).eventually_gt_atTop ((K-log l-E+1)/Q))).exists
  let M := 1+U*R
  have hM : 0<M := by unfold M; positivity
  refine ⟨l,hl,U,hU,M,hM,fun {n} hn x hx hleft hright q hq hnu hpos hlog ↦ ?_⟩
  have hW := width_pos hq
  have bound : meanLog x q≤ -log (width q)+K-Q*(1/width q)^v := by
    by_cases hd : 2≤q.2.1
    · have h := loss_band hn x hq hpos (A:=Iic 1) (D:=1) (by norm_num) (by
        intro i hi
        change x i≤1 at hi
        rw [abs_of_nonpos (by linarith)]
        linarith)
      rw [hnu] at h
      have hh := mul_le_mul_of_nonneg_left hleft (rpow_nonneg (by positivity : 0≤1/width q) v)
      dsimp [K]
      linarith [mul_comm Q ((1/width q)^v)]
    · have h := loss_band hn x hq hpos (A:=Ici 3) (D:=1) (by norm_num) (by
        intro i hi
        change 3≤x i at hi
        rw [abs_of_nonneg (by linarith)]
        linarith)
      rw [hnu] at h
      have hh := mul_le_mul_of_nonneg_left hright (rpow_nonneg (by positivity : 0≤1/width q) v)
      dsimp [K]
      linarith [mul_comm Q ((1/width q)^v)]
  have hlo : l≤width q := by
    by_contra! hh
    linarith [hsmall _ hW hh.le]
  have hhi : width q≤U := by
    by_contra! hh
    have h := log_lt_log hU hh
    rw [show log U=K-E+1 by unfold U; rw [log_exp]] at h
    linarith [mul_nonneg hQ.le (rpow_nonneg (by positivity : 0≤1/width q) v)]
  have hj : |q.2.1|≤M := by
    by_contra! hh
    have hdist (i : Fin n) (hi : x i∈Iic 1) : U*R≤|x i-q.2.1| := by
      have h := abs_sub_le (q.2.1) (x i) 0
      simp only [sub_zero,abs_sub_comm (q.2.1),abs_of_nonneg (hx i)] at h
      have h' : x i≤1 := hi
      unfold M at hh
      linarith
    have h := loss_band hn x hq hpos (A:=Iic 1) (D:=U*R) (mul_nonneg hU.le hR.le) hdist
    rw [hnu] at h
    have hu : R≤U*R/width q := by
      apply (le_div_iff₀ hW).mpr
      nlinarith [mul_le_mul_of_nonneg_right hhi hR.le]
    have hp := rpow_le_rpow hR.le hu hv.le
    have hh' := mul_le_mul hp hleft hQ.le (rpow_nonneg (by positivity : 0≤U*R/width q) v)
    have hlogl := log_le_log hl hlo
    have hbig := (div_lt_iff₀ hQ).mp hRbig
    dsimp [K] at *
    linarith [mul_comm Q (R^v),mul_comm ((U*R/width q)^v) (bandCount x (Iic 1))]
  exact ⟨hlo,hhi,hj⟩

open SgedHalfFaceExperiment (halfLaw halfDensity halfDensity_measurable half_probability half_support peak peak_pos)
open scoped ENNReal

noncomputable def truth (v b : ℝ) : Parameter := (v,0,0,b)

theorem truth_mem {v b : ℝ} (hv : 0<v) (hb : 0<b) : truth v b∈domain :=
  ⟨hv,le_rfl,hb.le,by simpa [truth] using hb⟩

theorem density_nonneg {q : Parameter} (hq : q∈domain) (x : ℝ) : 0≤density q x := by
  unfold density
  split
  · exact le_rfl
  · exact div_nonneg (exp_pos _).le (mul_nonneg (width_pos hq).le (Gamma_pos_of_pos (by positivity [hq.1])).le)

theorem truth_density {v b : ℝ} (hv : 0<v) (hb : 0<b) {x : ℝ} (hx : 0<x) :
    density (truth v b) x=halfDensity v b x := by
  unfold density truth loss halfDensity peak
  simp only [not_lt_of_ge hx.le, false_and, zero_ne_one, true_and, hb.ne', or_false, if_false,
    zero_sub,max_eq_right (neg_nonpos.mpr hx.le),zero_div,zero_rpow hv.ne',zero_add,sub_zero,max_eq_left hx.le]
  ring_nf
  simp

theorem truth_log_integrable {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    Integrable (fun x ↦ log (density (truth v b) x)) (halfLaw v b) := by
  let _ := half_probability hv hb
  have h := (integrable_const (log (peak v b))).sub (HalfFaceGedBulk.power_integrable hv hb (by linarith : -1<v))
  apply h.congr
  filter_upwards [half_support (v:=v) (b:=b)] with x hx
  change log (peak v b)-(x/b)^v=log (density (truth v b) x)
  rw [truth_density hv hb hx,halfDensity,log_mul (peak_pos hv hb).ne' (exp_pos _).ne',log_exp]
  ring

theorem positive_interval {v b a c : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0≤a) (hac : a<c) :
    0<(halfLaw v b).real (Ioo a c) := by
  let _ := half_probability hv hb
  have hac' : (volume.restrict (Ioi (0:ℝ))) ≪ halfLaw v b :=
    withDensity_absolutelyContinuous' (halfDensity_measurable v b).ennreal_ofReal.aemeasurable
      (ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr
        (mul_pos (peak_pos hv hb) (exp_pos (-(x/b)^v)))).ne')
  apply ENNReal.toReal_pos
  · intro hz
    have h := hac' hz
    rw [Measure.restrict_apply measurableSet_Ioo] at h
    have he : Ioo a c∩Ioi (0:ℝ)=Ioo a c := inter_eq_left.mpr (fun x hx ↦ ha.trans_lt hx.1)
    rw [he,Real.volume_Ioo] at h
    exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hac)).ne' h
  · exact measure_ne_top _ _

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform actual sample confinement for the three fixed-shape masks
(and the all-moments-held mask). Width and join escapes are eliminated
without assuming the two-piece truth has positive mass on both sides. -/
theorem competitive_confines {v b : ℝ} (hv : 0<v) (hb : 0<b) (hm hs : Bool)
    (s : IIDSample P (halfLaw v b)) :
    ∃ l>0,∃ U>0,∃ M>0,
      Tendsto (fun n : ℕ ↦ P {ω | ∃ q : Parameter,
        globalFit hm true hs (truth v b) s n ω q ∧
        ¬(l≤width q ∧ width q≤U ∧ |q.2.1|≤M)}) atTop (𝓝 0) := by
  let _ := half_probability hv hb
  let f := (Iic (1:ℝ)).indicator (fun _ ↦ (1:ℝ))
  let g := (Ici (3:ℝ)).indicator (fun _ ↦ (1:ℝ))
  let z := fun x ↦ log (density (truth v b) x)
  have hf : Measurable f := measurable_const.indicator measurableSet_Iic
  have hg : Measurable g := measurable_const.indicator measurableSet_Ici
  have hfi : Integrable f (halfLaw v b) := (integrable_const _).indicator measurableSet_Iic
  have hgi : Integrable g (halfLaw v b) := (integrable_const _).indicator measurableSet_Ici
  have hzi : Integrable z (halfLaw v b) := truth_log_integrable hv hb
  have hF : 0<(∫ x,f x ∂halfLaw v b) := by
    rw [show f=(Iic (1:ℝ)).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Iic,integral_const,smul_eq_mul,mul_one,measureReal_def,Measure.restrict_apply_univ]
    change 0<(halfLaw v b).real (Iic 1)
    exact (positive_interval hv hb (by norm_num : 0≤(0:ℝ)) (by norm_num : (0:ℝ)<1)).trans_le
      (measureReal_mono (fun x hx ↦ hx.2.le))
  have hG : 0<(∫ x,g x ∂halfLaw v b) := by
    rw [show g=(Ici (3:ℝ)).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Ici,integral_const,smul_eq_mul,mul_one,measureReal_def,Measure.restrict_apply_univ]
    change 0<(halfLaw v b).real (Ici 3)
    exact (positive_interval hv hb (by norm_num : 0≤(3:ℝ)) (by norm_num : (3:ℝ)<4)).trans_le
      (measureReal_mono (fun x hx ↦ hx.1.le))
  let Q := min (∫ x,f x ∂halfLaw v b) (∫ x,g x ∂halfLaw v b)/2
  have hQ : 0<Q := half_pos (lt_min hF hG)
  let E := (∫ x,z x ∂halfLaw v b)-1
  obtain ⟨l,hl,U,hU,M,hM,hconf⟩ := finite_extent hv hQ E
  refine ⟨l,hl,U,hU,M,hM,?_⟩
  let good (n : ℕ) : Set Ω := {ω | 0<n ∧ (∀ i,0<s.obs i ω) ∧
    Q≤empiricalMean s f n ω ∧ Q≤empiricalMean s g n ω ∧ E≤empiricalMean s z n ω}
  have hz : Measurable z := by
    unfold z density
    apply Real.measurable_log.comp
    apply Measurable.ite (by
      change MeasurableSet ({a : ℝ | a < (truth v b).2.1} ∩ {a | (truth v b).2.2.1 = 0} ∪
        ({a | (truth v b).2.1 < a} ∩ {a | (truth v b).2.2.2 = 0}))
      exact (measurableSet_Iio.inter (MeasurableSet.const _)).union
        (measurableSet_Ioi.inter (MeasurableSet.const _))) measurable_const
    unfold loss
    fun_prop
  have hposAE : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := half_support (v:=v) (b:=b)
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hgood : Tendsto (fun n ↦ P (good n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have mm {h : ℝ→ℝ} (hh : Measurable h) : AEMeasurable (empiricalMean s h n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hh.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      have hpos : NullMeasurableSet {ω | ∀ i,0<s.obs i ω} P := by
        rw [show {ω | ∀ i,0<s.obs i ω} = ⋂ i : ℕ, {ω | 0<s.obs i ω} by ext ω; simp]
        exact NullMeasurableSet.iInter (fun i ↦ nullMeasurableSet_lt aemeasurable_const (s.law i).aemeasurable)
      change NullMeasurableSet ({ω | 0<n}∩({ω | ∀ i,0<s.obs i ω}∩({ω | Q≤empiricalMean s f n ω}∩
        ({ω | Q≤empiricalMean s g n ω}∩{ω | E≤empiricalMean s z n ω})))) P
      exact (MeasurableSet.const _).nullMeasurableSet.inter (hpos.inter
        ((nullMeasurableSet_le aemeasurable_const (mm hf)).inter
        ((nullMeasurableSet_le aemeasurable_const (mm hg)).inter
          (nullMeasurableSet_le aemeasurable_const (mm hz)))))
    · filter_upwards [s.empiricalMean_tendsto_ae hf hfi,s.empiricalMean_tendsto_ae hg hgi,
        s.empiricalMean_tendsto_ae hz hzi,hposAE] with ω hω hω' hz' hx
      have hqf : Q<(∫ x,f x ∂halfLaw v b) := by unfold Q; linarith [min_le_left (∫ x,f x ∂halfLaw v b) (∫ x,g x ∂halfLaw v b)]
      have hqg : Q<(∫ x,g x ∂halfLaw v b) := by unfold Q; linarith [min_le_right (∫ x,f x ∂halfLaw v b) (∫ x,g x ∂halfLaw v b)]
      filter_upwards [eventually_gt_atTop (0:ℕ),hω.eventually (Ioi_mem_nhds hqf),hω'.eventually (Ioi_mem_nhds hqg),
        hz'.eventually (Ioi_mem_nhds (show E<(∫ x,z x ∂halfLaw v b) by unfold E; linarith))] with n hn hnF hnG hnZ
      exact ⟨hn,hx,hnF.le,hnG.le,hnZ.le⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hgood (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  rintro ω ⟨q,hfit,hbad⟩ hω
  obtain ⟨hn,hx,hf',hg',hz'⟩ := hω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have htruth := hfit.2.2 (truth v b) (truth_mem hv hb) (by simp [held])
  have htruthpos (i : ℕ) : 0<density (truth v b) (s.obs i ω) := by
    rw [truth_density hv hb (hx i)]
    exact mul_pos (peak_pos hv hb) (exp_pos _)
  have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<density q (s.obs i ω) := by
    apply lt_of_le_of_ne (density_nonneg hfit.1 _)
    intro he
    have hz := Finset.prod_eq_zero (f:=fun i ↦ density q (s.obs i ω)) hi he.symm
    have hh := Finset.prod_pos (s:=Finset.range n) (fun i _ ↦ htruthpos i)
    linarith
  have ho := log_le_log (Finset.prod_pos (s:=Finset.range n) (fun i _ ↦ htruthpos i)) htruth
  rw [log_prod (fun i _ ↦ (htruthpos i).ne'),log_prod (fun i hi ↦ (hpos i hi).ne')] at ho
  have hlog : E≤meanLog x q := by
    unfold meanLog x
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (density q (s.obs i ω)))]
    apply hz'.trans
    unfold empiricalMean z
    exact mul_le_mul_of_nonneg_left ho (inv_nonneg.mpr (Nat.cast_nonneg _))
  have hbc (A : Set ℝ) : bandCount x A=empiricalMean s (A.indicator (fun _ ↦ (1:ℝ))) n ω := by
    unfold bandCount x empiricalMean
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ A.indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
    rfl
  apply hbad
  exact hconf hn x (fun i ↦ (hx i).le) ((hbc _).symm ▸ hf') ((hbc _).symm ▸ hg') q hfit.1
    (hfit.2.1.2.1 rfl) (fun i ↦ hpos i.val (Finset.mem_range.mpr i.isLt)) hlog

end Sample
#print axioms competitive_confines

#print axioms finite_extent
#print axioms total_loss_bound
end Asymptotics.HalfSgedFixedExtent
end
