module
public import Asymptotics.Families.HalfStudentNormalConfine
public import Asymptotics.Singular.SkewNormalExpectation

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfNormalSelectionConfine
open HalfStudentNormalConfine (Q H H_pos restrict_ac interval_bound kernel_bound kernel_normal)
open UnivariateML.SkewLSGaussian (Φ φ cdf_pos cdf_lt_one cdf_continuous cdf_atTop cdf_atBot cdf_reflect)
open TwoPieceStudentRegular (kernel kernel_even)
open SgedHalfFaceExperiment (halfLaw)
abbrev V := EuclideanSpace ℝ (Fin 3)

/-- Compactified direct slant s in [-1,1]; the endpoints are the
right and left hard selection limits, respectively. -/
def D : Set V := {q | 0<q 1 ∧ q 2∈Icc (-1:ℝ) 1}
def I : Set V := {q | 0<q 1 ∧ q 2∈Ioo (-1:ℝ) 1}
noncomputable def truth (b : ℝ) : V := WithLp.toLp 2 ![0,b,1]
noncomputable def alpha (s : ℝ) := s/(1-|s|)
noncomputable def selection (s z : ℝ) :=
  if s=1 then (if 0≤z then 1 else 0)
  else if s= -1 then (if z≤0 then 1 else 0)
  else Φ (alpha s*z)
noncomputable def density (x : ℝ) (q : V) := 2/q 1*kernel 0 ((x-q 0)/q 1)*selection (q 2) ((x-q 0)/q 1)

theorem sel_bounds (s z : ℝ) : 0≤selection s z ∧ selection s z≤1 := by
  unfold selection
  split
  · split <;> norm_num
  split
  · split <;> norm_num
  · exact ⟨(cdf_pos _).le,(cdf_lt_one _).le⟩

theorem density_nonneg {q : V} (hq : q∈D) (x : ℝ) : 0≤density x q :=
  mul_nonneg (mul_nonneg (by positivity [hq.1]) (HalfStudentNormalConfine.kernel_pos _ _).le) (sel_bounds _ _).1

theorem interior_subset : I⊆D := fun q hq ↦ ⟨hq.1,hq.2.1.le,hq.2.2.le⟩

theorem truth_mem {b : ℝ} (hb : 0<b) : truth b∈D := by simp [truth,D,hb]

theorem density_truth {b : ℝ} (hb : 0<b) {x : ℝ} (hx : 0<x) :
    density x (truth b)=H b x := by
  have h := HalfStudentNormalConfine.truth_density hb hx
  change _=SgedHalfFaceExperiment.halfDensity 2 (sqrt 2*b) x
  rw [← h]
  simp [density,truth,selection,hx,div_nonneg hx.le hb.le,HalfStudentNormalConfine.density,
    HalfStudentNormalConfine.truth,HalfStudentNormalConfine.side,not_lt_of_ge hx.le,hb.ne']

theorem density_interior {q : V} (hq : q∈I) (x : ℝ) :
    density x q=Singular.SkewNormal.density x (WithLp.toLp 2 ![q 0,q 1,alpha (q 2)]) := by
  unfold density Singular.SkewNormal.density selection
  rw [ite_eq_right hq.2.2.ne,ite_eq_right hq.2.1.ne',HalfStudentNormalConfine.kernel_eq (by norm_num : (0:ℝ)∈Icc 0 1),
    SkewStudentNormalCDF.kernel_zero]
  rfl

theorem density_measurable (q : V) : Measurable (fun x ↦ density x q) := by
  have hk : Measurable (kernel 0) := by
    rw [funext HalfStudentNormalConfine.kernel_normal]
    fun_prop
  have hs : Measurable (selection (q 2)) := by
    unfold selection
    split
    · exact measurable_const.ite measurableSet_Ici measurable_const
    split
    · exact measurable_const.ite measurableSet_Iic measurable_const
    · exact cdf_continuous.measurable.comp (by fun_prop)
  exact ((hk.comp ((measurable_id.sub_const _).div_const _)).const_mul _).mul
    (hs.comp ((measurable_id.sub_const _).div_const _))

theorem density_upper {C : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z : ℝ,kernel t z≤C/(1+z^2/2))
    {q : V} (hq : q∈D) (x : ℝ) :
    density x q≤(2*C/q 1)/(1+((x-q 0)/q 1)^2/2) := by
  unfold density
  calc
    _ ≤ 2/q 1*kernel 0 ((x-q 0)/q 1) :=
      mul_le_of_le_one_right (by positivity [hq.1,HalfStudentNormalConfine.kernel_pos 0 ((x-q 0)/q 1)]) (sel_bounds _ _).2
    _ ≤ 2/q 1*(C/(1+((x-q 0)/q 1)^2/2)) :=
      mul_le_mul_of_nonneg_left (hK _ (by norm_num) _) (by positivity [hq.1])
    _ = _ := by ring

theorem density_integral {q : V} (hq : q∈D) : (∫ x,density x q)=1 := by
  rcases hq.2.2.eq_or_lt with h|h
  · let f (z : ℝ) := if 0≤z then kernel 0 z else 0
    have he : (fun x ↦ density x q)=(fun x ↦ (2/q 1)*f ((x-q 0)/q 1)) := by
      funext x
      simp [density,selection,h,f]
    rw [he,integral_const_mul,integral_sub_right_eq_self (fun x ↦ f (x/q 1)),
      Measure.integral_comp_div,abs_of_pos hq.1,smul_eq_mul]
    have hf : ∫ z,f z=1/2 := by
      change (∫ z,(Ici (0:ℝ)).indicator (kernel 0) z)=1/2
      rw [integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,TwoPieceStudentRegular.kernel_half (by norm_num)]
    rw [hf]
    field_simp [hq.1.ne']
  · rcases hq.2.1.eq_or_lt with h'|h'
    · let f (z : ℝ) := if z≤0 then kernel 0 z else 0
      have he : (fun x ↦ density x q)=(fun x ↦ (2/q 1)*f ((x-q 0)/q 1)) := by
        funext x
        simp only [density,selection,← h',show (-1:ℝ)≠1 by norm_num,ite_false,ite_true,f]
        split <;> ring
      rw [he,integral_const_mul,integral_sub_right_eq_self (fun x ↦ f (x/q 1)),
        Measure.integral_comp_div,abs_of_pos hq.1,smul_eq_mul]
      have hf : ∫ z,f z=1/2 := by
        change (∫ z,(Iic (0:ℝ)).indicator (kernel 0) z)=1/2
        rw [integral_indicator measurableSet_Iic]
        have hh := integral_comp_neg_Iic 0 (kernel 0)
        simp_rw [kernel_even,neg_zero] at hh
        rw [hh,TwoPieceStudentRegular.kernel_half (by norm_num)]
      rw [hf]
      field_simp [hq.1.ne']
    · simp_rw [density_interior ⟨hq.1,h',h⟩]
      exact Singular.SkewNormal.density_integral hq.1

theorem density_integrable {q : V} (hq : q∈D) : Integrable (fun x ↦ density x q) :=
  Integrable.of_integral_ne_zero ((density_integral hq).trans_ne one_ne_zero)

theorem density_cont_interior (x : ℝ) : ContinuousOn (density x) I := by
  have hc (i : Fin 3) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hk : Continuous (kernel 0) := by rw [funext HalfStudentNormalConfine.kernel_normal]; fun_prop
  have hz : ContinuousOn (fun q : V ↦ (x-q 0)/q 1) I := (continuousOn_const.sub (hc 0).continuousOn).div (hc 1).continuousOn (fun q hq ↦ hq.1.ne')
  have ha : ContinuousOn (fun q : V ↦ alpha (q 2)) I := by
    unfold alpha
    exact (hc 2).continuousOn.div (continuousOn_const.sub (hc 2).abs.continuousOn) (fun q hq ↦
      sub_ne_zero.mpr (Ne.symm (abs_lt.mpr hq.2).ne))
  have hbase : ContinuousOn (fun q : V ↦ 2/q 1*kernel 0 ((x-q 0)/q 1)) I :=
    ((continuousOn_const (s:=I) (c:=(2:ℝ))).div (hc 1).continuousOn (fun q hq ↦ hq.1.ne')).mul (hk.comp_continuousOn hz)
  apply (hbase.mul (cdf_continuous.comp_continuousOn (ha.mul hz))).congr
  intro q hq
  simp [density,selection,hq.2.1.ne',hq.2.2.ne]

theorem sel_pos_interior {s z : ℝ} (hs : s∈Ioo (-1:ℝ) 1) : 0<selection s z := by
  rw [selection,ite_eq_right hs.2.ne,ite_eq_right hs.1.ne']
  exact cdf_pos _

theorem alpha_at_endpoint {q : V} (hq : q∈D) (hs : q 2=1 ∨ q 2= -1) :
    Tendsto (fun p : V ↦ (1-|p 2|)⁻¹) (𝓝[I] q) atTop := by
  have hc : ContinuousAt (fun p : V ↦ 1-|p 2|) q :=
    continuous_const.sub ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).abs) |>.continuousAt
  have hzero : 1-|q 2|=0 := by rcases hs with h|h <;> simp [h]
  have h := hc.continuousWithinAt (s:=I).tendsto
  rw [hzero] at h
  have h' : Tendsto (fun p : V ↦ 1-|p 2|) (𝓝[I] q) (𝓝[>] (0:ℝ)) := by
    rw [tendsto_nhdsWithin_iff]
    exact ⟨h,by filter_upwards [self_mem_nhdsWithin] with p hp; exact sub_pos.mpr (abs_lt.mpr hp.2)⟩
  exact tendsto_inv_nhdsGT_zero.comp h'

theorem dens_limit {q : V} (hq : q∈D) {x : ℝ} (hx : x≠q 0) :
    Tendsto (density x) (𝓝[I] q) (𝓝 (density x q)) := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hz : ContinuousAt (fun p : V ↦ (x-p 0)/p 1) q :=
    (continuousAt_const.sub (hc 0).continuousAt).div (hc 1).continuousAt hq.1.ne'
  have hk : Continuous (kernel 0) := by rw [funext HalfStudentNormalConfine.kernel_normal]; fun_prop
  have hbase : ContinuousAt (fun p : V ↦ 2/p 1*kernel 0 ((x-p 0)/p 1)) q :=
    (continuousAt_const.div (hc 1).continuousAt hq.1.ne').mul (hk.continuousAt.comp hz)
  rcases hq.2.2.eq_or_lt with h|h
  · have ha := alpha_at_endpoint hq (Or.inl h)
    have hprod : Tendsto (fun p : V ↦ p 2*((x-p 0)/p 1)) (𝓝[I] q) (𝓝 ((x-q 0)/q 1)) := by
      simpa [h] using ((hc 2).continuousAt.continuousWithinAt (s:=I).tendsto.mul (hz.continuousWithinAt (s:=I).tendsto))
    have hs : Tendsto (fun p : V ↦ selection (p 2) ((x-p 0)/p 1)) (𝓝[I] q)
        (𝓝 (selection (q 2) ((x-q 0)/q 1))) := by
      rcases lt_or_gt_of_ne hx with hL|hR
      · have hzneg : (x-q 0)/q 1<0 := div_neg_of_neg_of_pos (sub_neg.mpr hL) hq.1
        have ht := ha.atTop_mul_neg hzneg hprod
        have hh := cdf_atBot.comp ht
        rw [h,selection,ite_eq_left rfl,ite_eq_right (not_le.mpr hzneg)]
        apply hh.congr'
        filter_upwards [self_mem_nhdsWithin] with p hp
        simp [selection,hp.2.2.ne,hp.2.1.ne',alpha,div_eq_mul_inv]
        ring
      · have hzpos : 0<(x-q 0)/q 1 := div_pos (sub_pos.mpr hR) hq.1
        have ht := ha.atTop_mul_pos hzpos hprod
        have hh := cdf_atTop.comp ht
        rw [h,selection,ite_eq_left rfl,ite_eq_left hzpos.le]
        apply hh.congr'
        filter_upwards [self_mem_nhdsWithin] with p hp
        simp [selection,hp.2.2.ne,hp.2.1.ne',alpha,div_eq_mul_inv]
        ring
    exact hbase.continuousWithinAt.tendsto.mul hs
  · rcases hq.2.1.eq_or_lt with h'|h'
    · have ha := alpha_at_endpoint hq (Or.inr h'.symm)
      have hprod : Tendsto (fun p : V ↦ p 2*((x-p 0)/p 1)) (𝓝[I] q) (𝓝 (-((x-q 0)/q 1))) := by
        simpa [← h'] using ((hc 2).continuousAt.continuousWithinAt (s:=I).tendsto.mul (hz.continuousWithinAt (s:=I).tendsto))
      have hs : Tendsto (fun p : V ↦ selection (p 2) ((x-p 0)/p 1)) (𝓝[I] q)
          (𝓝 (selection (q 2) ((x-q 0)/q 1))) := by
        rcases lt_or_gt_of_ne hx with hL|hR
        · have hzneg : (x-q 0)/q 1<0 := div_neg_of_neg_of_pos (sub_neg.mpr hL) hq.1
          have ht := ha.atTop_mul_pos (neg_pos.mpr hzneg) hprod
          have hh := cdf_atTop.comp ht
          rw [← h',selection,ite_eq_right (by norm_num : (-1:ℝ)≠1),ite_eq_left rfl,ite_eq_left hzneg.le]
          apply hh.congr'
          filter_upwards [self_mem_nhdsWithin] with p hp
          simp [selection,hp.2.2.ne,hp.2.1.ne',alpha,div_eq_mul_inv]
          ring
        · have hzpos : 0<(x-q 0)/q 1 := div_pos (sub_pos.mpr hR) hq.1
          have ht := ha.atTop_mul_neg (neg_neg_of_pos hzpos) hprod
          have hh := cdf_atBot.comp ht
          rw [← h',selection,ite_eq_right (by norm_num : (-1:ℝ)≠1),ite_eq_left rfl,ite_eq_right (not_le.mpr hzpos)]
          apply hh.congr'
          filter_upwards [self_mem_nhdsWithin] with p hp
          simp [selection,hp.2.2.ne,hp.2.1.ne',alpha,div_eq_mul_inv]
          ring
      exact hbase.continuousWithinAt.tendsto.mul hs
    · exact density_cont_interior x q ⟨hq.1,h',h⟩

set_option maxHeartbeats 800000 in
theorem identifiable {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D)
    (he : (fun x ↦ density x q)=ᵐ[Q b] H b) : q=truth b := by
  have hae := (restrict_ac hb).ae_eq he
  have hpos : ∫ x in Ioi (0:ℝ),density x q=1 := by
    rw [integral_congr_ae hae]
    exact SgedHalfFaceExperiment.half_integral (by norm_num) (show 0<sqrt 2*b by positivity)
  have hi := density_integrable hq
  have hzero : ∫ x in Iic (0:ℝ),density x q=0 := by
    have h := integral_add_compl (s:=Iic (0:ℝ)) measurableSet_Iic hi
    rw [compl_Iic,hpos,density_integral hq] at h
    linarith
  have hneg := (integral_eq_zero_iff_of_nonneg (density_nonneg hq) hi.integrableOn).mp hzero
  have hbad {l r : ℝ} (hlr : l<r) (hr : r≤0)
      (hp : ∀ x∈Ioo l r,0<density x q) : False := by
    have hh : ∀ᵐ x ∂(volume.restrict (Ioo l r)),density x q=0 :=
      (Measure.restrict_mono (s:=Ioo l r) (s':=Iic 0) (fun x hx ↦ hx.2.le.trans hr) le_rfl).absolutelyContinuous.ae_eq hneg
    have hfalse : ∀ᵐ x ∂(volume.restrict (Ioo l r)),False := by
      filter_upwards [hh,ae_restrict_mem measurableSet_Ioo] with x hx hx'
      exact (hp x hx').ne' hx
    have hz := ae_iff.mp hfalse
    have hz' : (volume : Measure ℝ) (Ioo l r)=0 := by
      simpa only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ] using hz
    rw [Real.volume_Ioo] at hz'
    exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hlr)).ne' hz'
  have hs : q 2=1 := by
    by_contra hn
    rcases hq.2.1.eq_or_lt with h|h
    · apply hbad (l:=min 0 (q 0)-1) (r:=min 0 (q 0)) (by linarith) (min_le_left _ _)
      intro x hx
      have hx' : x<q 0 := hx.2.trans_le (min_le_right _ _)
      unfold density selection
      rw [← h,ite_eq_right (by norm_num : (-1:ℝ)≠1),ite_eq_left rfl,ite_eq_left (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx'.le) hq.1.le)]
      positivity [hq.1,HalfStudentNormalConfine.kernel_pos 0 ((x-q 0)/q 1)]
    · apply hbad (l:= -1) (r:=0) (by norm_num) le_rfl
      intro x hx
      unfold density
      exact mul_pos (mul_pos (by positivity [hq.1]) (HalfStudentNormalConfine.kernel_pos _ _))
        (sel_pos_interior ⟨h,lt_of_le_of_ne hq.2.2 hn⟩)
  have hloc0 : 0≤q 0 := by
    by_contra! h
    apply hbad (l:=q 0) (r:=0) h le_rfl
    intro x hx
    unfold density selection
    rw [hs,ite_eq_left rfl,ite_eq_left (div_nonneg (sub_nonneg.mpr hx.1.le) hq.1.le)]
    positivity [hq.1,HalfStudentNormalConfine.kernel_pos 0 ((x-q 0)/q 1)]
  have hloc : q 0=0 := by
    by_contra hn
    have hpos' : 0<q 0 := lt_of_le_of_ne hloc0 (Ne.symm hn)
    have hbad : ∀ᵐ x ∂(volume.restrict (Ioo 0 (q 0))),False := by
      have h := (Measure.restrict_mono (s:=Ioo 0 (q 0)) (s':=Ioi 0) (fun x hx ↦ hx.1) le_rfl).absolutelyContinuous.ae_eq hae
      filter_upwards [h,ae_restrict_mem measurableSet_Ioo] with x hx hx'
      unfold density selection at hx
      rw [hs,ite_eq_left rfl,ite_eq_right (not_le.mpr (div_neg_of_neg_of_pos (sub_neg.mpr hx'.2) hq.1)),mul_zero] at hx
      exact (H_pos hb x).ne' hx.symm
    have hz := ae_iff.mp hbad
    have hz' : (volume : Measure ℝ) (Ioo 0 (q 0))=0 := by
      simpa only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ] using hz
    rw [Real.volume_Ioo,sub_zero] at hz'
    exact (ENNReal.ofReal_pos.mpr hpos').ne' hz'
  have hfun : EqOn (fun x ↦ 2/q 1*kernel 0 (x/q 1)) (fun x ↦ 2/b*kernel 0 (x/b)) (Ioi 0) := by
    have he' : (fun x ↦ 2/q 1*kernel 0 (x/q 1))=ᵐ[volume.restrict (Ioi 0)] (fun x ↦ 2/b*kernel 0 (x/b)) := by
      filter_upwards [hae,ae_restrict_mem measurableSet_Ioi] with x hx hx'
      have hq' : density x q=2/q 1*kernel 0 (x/q 1) := by
        simp [density,selection,hloc,hs,div_nonneg hx'.le hq.1.le]
      have hb' : H b x=2/b*kernel 0 (x/b) := by
        rw [← density_truth hb hx']
        simp [density,truth,selection,div_nonneg hx'.le hb.le]
      rw [hq',hb'] at hx
      exact hx
    have hk : Continuous (kernel 0) := by rw [funext HalfStudentNormalConfine.kernel_normal]; fun_prop
    apply Measure.eqOn_open_of_ae_eq he' isOpen_Ioi
    · exact ((hk.comp (continuous_id.div_const _)).const_mul _).continuousOn
    · exact ((hk.comp (continuous_id.div_const _)).const_mul _).continuousOn
  have hr : q 1=b := by
    have hk : Continuous (kernel 0) := by rw [funext HalfStudentNormalConfine.kernel_normal]; fun_prop
    have h1 : Tendsto (fun x : ℝ ↦ 2/q 1*kernel 0 (x/q 1)) (𝓝[>] 0) (𝓝 (2/q 1*kernel 0 0)) := by
      have ht : ContinuousWithinAt (fun x : ℝ ↦ 2/q 1*kernel 0 (x/q 1)) (Ioi 0) 0 := ((hk.comp (continuous_id.div_const (q 1))).const_mul (2/q 1)).continuousAt.continuousWithinAt
      simpa using ht.tendsto
    have h2 : Tendsto (fun x : ℝ ↦ 2/b*kernel 0 (x/b)) (𝓝[>] 0) (𝓝 (2/b*kernel 0 0)) := by
      have ht : ContinuousWithinAt (fun x : ℝ ↦ 2/b*kernel 0 (x/b)) (Ioi 0) 0 := ((hk.comp (continuous_id.div_const b)).const_mul (2/b)).continuousAt.continuousWithinAt
      simpa using ht.tendsto
    have hh := tendsto_nhds_unique h1 (h2.congr' (by
      filter_upwards [self_mem_nhdsWithin] with x hx; exact (hfun hx).symm))
    have hk0 := HalfStudentNormalConfine.kernel_pos 0 0
    field_simp [hq.1.ne',hb.ne',hk0.ne'] at hh
    linarith
  ext i
  fin_cases i <;> assumption

noncomputable def rootRatio (b x : ℝ) (q : V) := sqrt (density x q/H b x)

theorem ratio_measurable (b : ℝ) (q : V) : Measurable (fun x ↦ rootRatio b x q) :=
  ((density_measurable q).div (SgedHalfFaceExperiment.halfDensity_measurable _ _)).sqrt

theorem ratio_sq_integrable {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ (rootRatio b x q)^2) (Q b) := by
  unfold Q SgedHalfFaceExperiment.halfLaw
  rw [integrable_withDensity_iff_integrable_smul' (SgedHalfFaceExperiment.halfDensity_measurable _ _).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (density_integrable hq).integrableOn.congr
  exact ae_of_all _ fun x ↦ by
    change density x q=(ENNReal.ofReal (H b x)).toReal • (rootRatio b x q)^2
    rw [ENNReal.toReal_ofReal (H_pos hb x).le,smul_eq_mul,rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb x).le)]
    field_simp [(H_pos hb x).ne']

theorem ratio_sq_mean {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) :
    (∫ x,(rootRatio b x q)^2 ∂Q b)≤1 := by
  unfold Q
  rw [SgedHalfFaceExperiment.integral_half (by norm_num) (show 0<sqrt 2*b by positivity)]
  have he (x : ℝ) : SgedHalfFaceExperiment.halfDensity 2 (sqrt 2*b) x*(rootRatio b x q)^2=density x q := by
    rw [rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb x).le)]
    change H b x*(density x q/H b x)=density x q
    field_simp [(H_pos hb x).ne']
  simp_rw [he]
  rw [← density_integral hq]
  exact setIntegral_le_integral (density_integrable hq) (ae_of_all _ (density_nonneg hq))

theorem ratio_integrable {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ rootRatio b x q) (Q b) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  apply ((integrable_const (1:ℝ)).add (ratio_sq_integrable hb hq)).mono' (ratio_measurable b q).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤rootRatio b x q from sqrt_nonneg _)]
  change rootRatio b x q≤1+(rootRatio b x q)^2
  nlinarith [sq_nonneg (rootRatio b x q-1)]

theorem ratio_strict {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) (hne : q≠truth b) :
    (∫ x,rootRatio b x q ∂Q b)<1 := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  let r := fun x ↦ rootRatio b x q
  have hi := ratio_integrable hb hq
  have hi2 := ratio_sq_integrable hb hq
  have hs : Integrable (fun x ↦ (r x-1)^2) (Q b) := by
    apply ((hi2.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))).congr
    exact ae_of_all _ fun x ↦ by change r x^2-2*r x+1=(r x-1)^2; ring
  have he : (∫ x,(r x-1)^2 ∂Q b)=(∫ x,r x^2 ∂Q b)-2*(∫ x,r x ∂Q b)+1 := by
    have hh (x : ℝ) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [hh]
    have h := integral_add (hi2.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x,r x^2-2*r x+1 ∂Q b)=(∫ x,r x^2-2*r x ∂Q b)+∫ x, (1:ℝ) ∂Q b at h
    rw [h]
    have h' := integral_sub hi2 (hi.const_mul 2)
    change (∫ x,r x^2-2*r x ∂Q b)=(∫ x,r x^2 ∂Q b)-∫ x,2*r x ∂Q b at h'
    rw [h',integral_const_mul,integral_const]
    simp
  by_contra! h
  have hp : 0≤∫ x,(r x-1)^2 ∂Q b := integral_nonneg fun x ↦ sq_nonneg _
  have hh : (∫ x,(r x-1)^2 ∂Q b)=0 := by
    have h2 := ratio_sq_mean hb hq
    change 1≤∫ x,r x ∂Q b at h
    change (∫ x,r x^2 ∂Q b)≤1 at h2
    linarith
  have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg (r x-1)) hs).mp hh
  apply hne (identifiable hb hq ?_)
  filter_upwards [hae] with x hx
  have h0 : r x=1 := by have := sq_eq_zero_iff.mp hx; linarith
  have hsq : r x^2=density x q/H b x := sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb x).le)
  rw [h0,one_pow] at hsq
  exact ((div_eq_iff (H_pos hb x).ne').mp hsq.symm).trans (one_mul _)

noncomputable def approach (q : V) (e : ℝ) : V :=
  WithLp.toLp 2 ![q 0-q 2*e,q 1,q 2*(1-e^2)]

theorem approach_cont (q : V) : Continuous (approach q) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [Matrix.cons_val_zero,Matrix.cons_val_succ] <;> fun_prop

theorem approach_zero (q : V) : approach q 0=q := by
  ext i; fin_cases i <;> simp [approach]

theorem approach_mem {q : V} (hq : q∈D) {e : ℝ} (he : e∈Ioo (0:ℝ) 1) : approach q e∈I := by
  refine ⟨hq.1,?_⟩
  have hE : 0≤1-e^2 := by
    have h := pow_le_pow_left₀ he.1.le he.2.le 2
    exact sub_nonneg.mpr (h.trans_eq (by norm_num))
  have hh : |q 2*(1-e^2)|<1 := by
    rw [abs_mul,abs_of_nonneg hE]
    calc
      _ ≤ 1*(1-e^2) := mul_le_mul_of_nonneg_right (abs_le.mpr hq.2) hE
      _ < 1 := by nlinarith [sq_pos_of_pos he.1]
  exact abs_lt.mp hh

theorem approach_tendsto {q : V} (hq : q∈D) :
    Tendsto (approach q) (𝓝[>] (0:ℝ)) (𝓝[I] q) := by
  have h : ContinuousWithinAt (approach q) (Ioi (0:ℝ)) 0 := (approach_cont q).continuousAt.continuousWithinAt
  rw [tendsto_nhdsWithin_iff]
  refine ⟨by simpa [approach_zero] using h.tendsto,?_⟩
  filter_upwards [self_mem_nhdsWithin,nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with e he he'
  exact approach_mem hq ⟨he,he'⟩

theorem density_approach {q : V} (hq : q∈D) (x : ℝ) :
    Tendsto (fun e ↦ density x (approach q e)) (𝓝[>] (0:ℝ)) (𝓝 (density x q)) := by
  by_cases hx : x≠q 0
  · exact (dens_limit hq hx).comp (approach_tendsto hq)
  have hx' := not_ne_iff.mp hx
  subst x
  by_cases hs : q 2=1 ∨ q 2= -1
  · have hp : q 2^2=1 := by rcases hs with h|h <;> rw [h] <;> norm_num
    have hsel : selection (q 2) 0=1 := by rcases hs with h|h <;> simp [h,selection]
    have hbase : Tendsto (fun e : ℝ ↦ 2/q 1*kernel 0 (q 2*e/q 1)) (𝓝[>] 0) (𝓝 (2/q 1*kernel 0 0)) := by
      have hk : Continuous (kernel 0) := by rw [funext HalfStudentNormalConfine.kernel_normal]; fun_prop
      have h : ContinuousAt (fun e : ℝ ↦ 2/q 1*kernel 0 (q 2*e/q 1)) 0 :=
        ((hk.comp ((continuous_const.mul continuous_id).div_const (q 1))).const_mul (2/q 1)).continuousAt
      simpa using h.continuousWithinAt (s:=Ioi (0:ℝ)).tendsto
    have harg : Tendsto (fun e : ℝ ↦ (1-e^2)/(e*q 1)) (𝓝[>] 0) atTop := by
      have hh : Tendsto (fun e : ℝ ↦ (1-e^2)/q 1) (𝓝[>] 0) (𝓝 (1/q 1)) := by
        have h : ContinuousAt (fun e : ℝ ↦ (1-e^2)/q 1) 0 := by fun_prop
        simpa using h.continuousWithinAt (s:=Ioi (0:ℝ)).tendsto
      have h := tendsto_inv_nhdsGT_zero.atTop_mul_pos (one_div_pos.mpr hq.1) hh
      apply h.congr
      intro e
      ring
    have hh := hbase.mul (cdf_atTop.comp harg)
    have ht : density (q 0) q=2/q 1*kernel 0 0 := by simp [density,hsel]
    rw [ht]
    apply (show Tendsto (fun e : ℝ ↦ (2/q 1*kernel 0 (q 2*e/q 1))*Φ ((1-e^2)/(e*q 1))) (𝓝[>] 0) (𝓝 (2/q 1*kernel 0 0)) by simpa using hh).congr'
    filter_upwards [self_mem_nhdsWithin,nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with e he he'
    have hmem := approach_mem hq ⟨he,he'⟩
    have hE : 0≤1-e^2 := by
      have h := pow_le_pow_left₀ (show 0<e from he).le (show e<1 from he').le 2
      exact sub_nonneg.mpr (h.trans_eq (by norm_num))
    have habs : |q 2*(1-e^2)|=1-e^2 := by
      have hq2 : |q 2|=1 := by rcases hs with h|h <;> simp [h]
      rw [abs_mul,hq2,abs_of_nonneg hE,one_mul]
    have harg' : alpha (q 2*(1-e^2))*(q 2*e/q 1)=(1-e^2)/(e*q 1) := by
      unfold alpha
      rw [habs,show 1-(1-e^2)=e^2 by ring]
      field_simp [show e≠0 from (show 0<e from he).ne',hq.1.ne']
      nlinarith
    unfold density selection
    rw [ite_eq_right hmem.2.2.ne,ite_eq_right hmem.2.1.ne']
    simp only [approach,Matrix.cons_val_zero,Matrix.cons_val_succ,Matrix.head_cons]
    change 2/q 1*kernel 0 (q 2*e/q 1)*Φ ((1-e^2)/(e*q 1))=2/q 1*kernel 0 ((q 0-(q 0-q 2*e))/q 1)*Φ (alpha (q 2*(1-e^2))*((q 0-(q 0-q 2*e))/q 1))
    rw [show q 0-(q 0-q 2*e)=q 2*e by ring,harg']
  · have hp : q∈I := ⟨hq.1,lt_of_le_of_ne hq.2.1 (fun h ↦ hs (Or.inr h.symm)),lt_of_le_of_ne hq.2.2 (fun h ↦ hs (Or.inl h))⟩
    exact (density_cont_interior (q 0) q hp).tendsto.comp (approach_tendsto hq)

noncomputable def project (q : V) : V := WithLp.toLp 2 ![q 0,log (q 1),0]

noncomputable def ell (C x : ℝ) (q : V) :=
  if density x q=0 then log (2*C)- (project q) 1-StudentSmallDf.tailPenalty x (project q)
  else log (density x q)

theorem ell_upper {C : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z : ℝ,kernel t z≤C/(1+z^2/2))
    {q : V} (hq : q∈D) (x : ℝ) :
    ell C x q≤log (2*C)-(project q) 1-StudentSmallDf.tailPenalty x (project q) := by
  unfold ell
  split
  · rfl
  rename_i hn
  have h := log_le_log (lt_of_le_of_ne (density_nonneg hq x) (Ne.symm hn)) (density_upper hC hK hq x)
  have hT := hq.1
  change _≤log (2*C)-log (q 1)-log (1+((x-q 0)*exp (-log (q 1)))^2/2)
  rw [exp_neg,exp_log hT,← div_eq_mul_inv,← log_div (by positivity : 2*C≠0) hT.ne',
    ← log_div (by positivity : 2*C/(q 1)≠0) (by positivity : 1+((x-q 0)/(q 1))^2/2≠0)]
  exact h

theorem ell_measurable (C : ℝ) (q : V) : Measurable (fun x ↦ ell C x q) := by
  unfold ell
  apply Measurable.ite
  · exact measurableSet_eq_fun (density_measurable q) measurable_const
  · unfold StudentSmallDf.tailPenalty; fun_prop
  · exact (density_measurable q).log


theorem compact_box (M J : ℝ) :
    IsCompact {q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1} := by
  let K := {q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1}
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hclosed : IsClosed K := (isClosed_le (hc 0).abs continuous_const).inter
    ((isClosed_le continuous_const (hc 1)).inter ((isClosed_le (hc 1) continuous_const).inter (isClosed_Icc.preimage (hc 2))))
  apply Metric.isCompact_of_isClosed_isBounded hclosed
  apply Bornology.IsBounded.subset (Metric.isBounded_closedBall (x:=(0:V)) (r:=|M|+exp J+1))
  intro q hq
  change |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 at hq
  rw [Metric.mem_closedBall,dist_zero_right]
  have hh : ‖q‖≤‖q 0‖+‖q 1‖+‖q 2‖ := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    nlinarith only [mul_nonneg (norm_nonneg (q 0)) (norm_nonneg (q 1)),
      mul_nonneg (norm_nonneg (q 0)) (norm_nonneg (q 2)),mul_nonneg (norm_nonneg (q 1)) (norm_nonneg (q 2))]
  apply hh.trans
  simp only [Real.norm_eq_abs,abs_of_nonneg ((exp_pos _).le.trans hq.2.1)]
  linarith [hq.1,hq.2.2.1,abs_le.mpr hq.2.2.2,le_abs_self M]

theorem box_mem {q : V} (hq : q∈D) {M J : ℝ}
    (hm : |(project q) 0|≤M) (hJ : |(project q) 1|≤J) :
    q∈{q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1} := by
  change |q 0|≤M at hm
  change |log (q 1)|≤J at hJ
  obtain ⟨hl,hh⟩ := abs_le.mp hJ
  exact ⟨hm,by simpa [exp_log hq.1] using exp_le_exp.mpr hl,by simpa [exp_log hq.1] using exp_le_exp.mpr hh,hq.2⟩

theorem root_cont_interior (b x : ℝ) : ContinuousOn (rootRatio b x) I :=
  ((density_cont_interior x).div_const _).sqrt

theorem root_truth_ae {b : ℝ} (hb : 0<b) :
    (fun x ↦ rootRatio b x (truth b))=ᵐ[Q b] fun _ ↦ 1 := by
  filter_upwards [SgedHalfFaceExperiment.half_support (v:=2) (b:=sqrt 2*b)] with x hx
  rw [rootRatio,density_truth hb hx,div_self (H_pos hb x).ne',sqrt_one]

theorem local_envelope {b J : ℝ} (hb : 0<b) {q : V} (hq : q∈D)
    (hT : exp (-J)≤q 1) (hne : q≠truth b) :
    ∃ U : Set V,IsOpen U ∧ q∈U ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (Q b) ∧
      (∀ᵐ x ∂Q b,∀ p∈D∩U, exp (-J)≤p 1 → rootRatio b x p≤g x) ∧
      (∫ x,g x ∂Q b)<1 := by
  let E : Set V := I∩{p | exp (-J)≤p 1}
  obtain ⟨C,hC,hK⟩ := kernel_bound
  let upper (x : ℝ) := sqrt ((2*C/exp (-J))/H b x)
  have hu : Integrable upper (Q b) :=
    HalfHeldGlobalConfine.root_upper_integrable (by norm_num) (by positivity) (by positivity)
  have hbound : ∀ᵐ x ∂Q b,∀ p∈E,rootRatio b x p≤upper x := by
    exact ae_of_all _ fun x p hp ↦ by
      have hd := density_upper hC hK (interior_subset hp.1) x
      have ht : 0<p 1 := hp.1.1
      apply sqrt_le_sqrt
      apply div_le_div_of_nonneg_right _ (H_pos hb x).le
      calc
        _ ≤ 2*C/(p 1) := hd.trans (div_le_self (by positivity) (by linarith [sq_nonneg ((x-p 0)/(p 1))]))
        _ ≤ _ := div_le_div_of_nonneg_left (by positivity) (exp_pos _) hp.2
  have hnull : ∀ᵐ x ∂Q b, x≠q 0 := by
    rw [ae_iff]
    have he : {x : ℝ | ¬x≠q 0}={q 0} := by ext x; simp
    rw [he,Q,SgedHalfFaceExperiment.halfLaw,withDensity_apply _ (measurableSet_singleton _)]
    simp
  obtain ⟨U,g,hU,hqU,hgm,hgi,hgb,hgg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=Q b) (z:=q) (domain:=E) (embed:=id)
      (L:=rootRatio b) (floor:=fun x ↦ rootRatio b x q) (upper:=upper)
      (fun p _ ↦ ratio_measurable b p) (fun x ↦ (root_cont_interior b x).mono inter_subset_left)
      (ratio_measurable b q) (ratio_integrable hb hq) hu hbound (by
        filter_upwards [hnull] with x hx e he
        have h := ((dens_limit hq hx).div_const (H b x)).sqrt
        have hh := h.eventually (Iio_mem_nhds (show rootRatio b x q<rootRatio b x q+e by linarith))
        obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
        exact ⟨W,hW,fun p hp ↦ (hsub ⟨hp.2,hp.1.1⟩).le⟩)
      (ratio_strict hb hq hne)
  refine ⟨U,hU,hqU,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx p hp hpt
  have hlim := ((density_approach hp.1 x).div_const (H b x)).sqrt
  apply le_of_tendsto hlim
  have hin := approach_tendsto hp.1
  have hin' := (tendsto_nhdsWithin_iff.mp hin).1
  filter_upwards [self_mem_nhdsWithin,nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),
    hin'.eventually (hU.mem_nhds hp.2)] with e he he' heU
  apply hx (approach p e)
  exact ⟨⟨approach_mem hp.1 ⟨he,he'⟩,hpt⟩,heU⟩

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem nuisance_exclusion {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    ∃ C>0,∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap s (ell C) (truth b))
      (D \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤H}) 1 := by
  have hb' : 0<sqrt 2*b := by positivity
  let _ : IsProbabilityMeasure (halfLaw 2 (sqrt 2*b)) := SgedHalfFaceExperiment.half_probability (by norm_num) hb'
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (halfLaw 2 (sqrt 2*b)))
  obtain ⟨C,hC,hK⟩ := kernel_bound
  have hi : Integrable (fun x ↦ ell C x (truth b)) (Q b) := by
    apply ((integrable_const (log (H b 0))).sub
      (((HalfFaceGedBulk.power_integrable (v:=2) (b:=sqrt 2*b) (k:=2) (by norm_num) hb' (by norm_num)).const_mul (1:ℝ)))).congr
    filter_upwards [SgedHalfFaceExperiment.half_support (v:=2) (b:=sqrt 2*b)] with x hx
    have hn : density x (truth b)≠0 := by
      rw [density_truth hb hx]
      exact (HalfHeldGlobalConfine.half_pos (by norm_num) hb' x).ne'
    rw [ell,ite_eq_right hn,density_truth hb hx,show H b x=HalfStudentNormalConfine.density x (HalfStudentNormalConfine.truth b) from (HalfStudentNormalConfine.truth_density hb hx).symm,HalfStudentNormalConfine.truth_log hb hx]
    simp only [Real.rpow_two,one_mul,Pi.sub_apply]
    have he : (x/(sqrt 2*b))^2=(x/b)^2/2 := by field_simp; nlinarith [sq_sqrt (by norm_num : 0≤(2:ℝ))]
    rw [he]
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=Q b) (u:=7/8) (by norm_num)
  have hp : 0<SgedHalfFaceExperiment.peak 2 (sqrt 2*b) := by unfold SgedHalfFaceExperiment.peak; positivity [Gamma_pos_of_pos (by norm_num : (0:ℝ)<1+1/2)]
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hp (interval_bound hb) (u:=7/8) (by norm_num)
  refine ⟨C,hC,?_⟩
  exact StudentNuisance.nuisance_exclusion s (ell C) (truth b) D project
    (ell_measurable C _) hi (a₀:=1) one_pos
    (fun x q hq ↦ by simpa using ell_upper hC hK hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num) hM hd
    (by norm_num at hbulk ⊢; exact hbulk) (fun m ↦ by norm_num at haway ⊢; exact haway m)

theorem root_truth_mean {b : ℝ} (hb : 0<b) :
    (∫ x,rootRatio b x (truth b) ∂Q b)=1 := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  rw [integral_congr_ae (root_truth_ae hb)]
  simp

theorem excludes_box {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (M J : ℝ) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s (rootRatio b) (truth b))
      ({q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1}∩
        {q | ε≤dist q (truth b)}) δ := by
  let K := {q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1}
  have hKD : K⊆D := fun q hq ↦ ⟨(exp_pos _).trans_le hq.2.1,hq.2.2.2⟩
  let A := K∩{q | ε≤dist q (truth b)}
  have hA : IsCompact A := (compact_box M J).inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes s hA (show A⊆K from inter_subset_left) (ratio_measurable b _) (ratio_integrable hb (truth_mem hb))
  intro q hq
  have hne : q≠truth b := by
    intro he
    have hh := hq.2
    change ε≤dist q (truth b) at hh
    rw [he,dist_self] at hh
    linarith
  obtain ⟨U,hU,hqU,g,hgm,hgi,hgb,hgg⟩ := local_envelope hb (hKD hq.1) hq.1.2.1 hne
  refine ⟨U,g,hU,hqU,hgm,hgi,?_,?_⟩
  · filter_upwards [hgb] with x hx p hp
    exact hx p ⟨hKD hp.1,hp.2⟩ hp.1.2.1
  · rwa [root_truth_mean hb]

theorem positive_sample {b : ℝ} (s : IIDSample P (Q b)) :
    ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  have h := SgedHalfFaceExperiment.half_support (v:=2) (b:=sqrt 2*b)
  change ∀ᵐ x ∂Q b,0<x at h
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

noncomputable def fit {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ 1≤∏ i ∈ Finset.range n, density (s.obs i ω) q/H b (s.obs i ω)

theorem competition {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (C : ℝ) :
    meanGap s (rootRatio b) (truth b) n ω q≤0 ∧ meanGap s (ell C) (truth b) n ω q≤0 := by
  let z (i : ℕ) := density (s.obs i ω) q/H b (s.obs i ω)
  have hz (i : ℕ) : 0≤z i := div_nonneg (density_nonneg hf.1 _) (H_pos hb _).le
  have hprod : 1≤∏ i ∈ Finset.range n,z i := hf.2
  have hne : ∀ i∈Finset.range n,z i≠0 := by
    intro i hi he
    rw [Finset.prod_eq_zero hi he] at hprod
    norm_num at hprod
  have hlog : 0≤∑ i ∈ Finset.range n,log (z i) := by
    rw [← log_prod hne]
    exact log_nonneg hprod
  have hsum : (n:ℝ)≤∑ i ∈ Finset.range n,rootRatio b (s.obs i ω) q := by
    have hl := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
      log_le_sub_one_of_pos (sqrt_pos.mpr (lt_of_le_of_ne (hz i) (Ne.symm (hne i hi))))
    simp_rw [log_sqrt (hz _),Finset.sum_sub_distrib] at hl
    rw [← Finset.sum_div] at hl
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one] at hl
    change (∑ i∈Finset.range n,log (z i))/2≤(∑ i∈Finset.range n,rootRatio b (s.obs i ω) q)-(n:ℝ) at hl
    linarith
  have htruth (i : ℕ) : rootRatio b (s.obs i ω) (truth b)=1 := by
    rw [rootRatio,density_truth hb (hobs i),
      div_self (H_pos hb _).ne',sqrt_one]
  constructor
  · unfold meanGap empiricalMean
    simp_rw [htruth]
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hsum (by positivity))
  · have he (i : ℕ) (hi : i∈Finset.range n) :
        log (z i)=ell C (s.obs i ω) q-ell C (s.obs i ω) (truth b) := by
      have hq : density (s.obs i ω) q≠0 := by
        intro h; apply hne i hi; simp [z,h]
      have ht : density (s.obs i ω) (truth b)=H b (s.obs i ω) := density_truth hb (hobs i)
      unfold ell z
      rw [ite_eq_right hq,ht,ite_eq_right (H_pos hb _).ne',log_div hq (H_pos hb _).ne']
    rw [Finset.sum_congr rfl he,Finset.sum_sub_distrib] at hlog
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (sub_nonneg.mp hlog) (by positivity))

/-- Global confinement and consistency at the half-normal corner,
including finite-df half-faces, opposite half-faces, and the
df-two ordinary-width closure. The only competition assumption
is comparison of actual likelihood products against truth. -/
theorem likelihood_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b) := by
  obtain ⟨C,hC,M,J,hM,hJ,G,hG,hE⟩ := nuisance_exclusion hb s
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,F,hF,hA⟩ := excludes_box hb s M J hε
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
      have hcomp := competition hb s n ω hobs hfit C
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

end Sample

#print axioms likelihood_consistent
#print axioms ratio_strict
#print axioms density_integral
end Asymptotics.HalfNormalSelectionConfine
end
