module
public import Asymptotics.Families.SgedHalfPowerMoments
public import Asymptotics.Families.SgedSubunitPath
import all Asymptotics.Families.SgedSubunitPath
import all Asymptotics.Families.L2PathShell
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity law)

noncomputable def sideScore (p : Parameter) (left : Bool) (x : ℝ) :=
  (if left then -(p.1/p.2.2.1) else p.1/p.2.2.2)*halfPower p left (p.1-1) x

theorem sideScore_memLp {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (left : Bool) :
    MemLp (sideScore p left) 2 (law p) :=
  (halfPower_memLp hp left (by linarith)).const_mul _

theorem sideScore_mean {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,sideScore p left x ∂law p) =
      (if left then -1 else 1)*p.1/(width p*Gamma (1/p.1)) := by
  unfold sideScore
  rw [integral_const_mul,halfPower_moment hp left (by linarith [hp.1])]
  rw [show (p.1-1+1)/p.1=1 by field_simp [hp.1.ne'];ring,Gamma_one]
  cases left <;> simp <;> field_simp [(width_pos hp).ne',hp.2.1.ne',hp.2.2.ne',
    (Gamma_pos_of_pos (one_div_pos.mpr hp.1)).ne']

theorem sideScore_eq (p : Parameter) (left : Bool) (x : ℝ) :
    sideScore p left x=if (if left then x<p.2.1 else p.2.1<x) then joinScore p x else 0 := by
  cases left
  · by_cases hx : p.2.1<x
    · simp [sideScore,halfPower,joinScore,indicator_of_mem (show x∈Ioi p.2.1 from hx),ite_eq_right (not_lt_of_ge hx.le),ite_eq_left hx]
    · simp [sideScore,halfPower,indicator_of_notMem (show x∉Ioi p.2.1 from hx),ite_eq_right hx]
  · by_cases hx : x<p.2.1
    · simp [sideScore,halfPower,joinScore,indicator_of_mem (show x∈Iio p.2.1 from hx),ite_eq_left hx]
    · simp [sideScore,halfPower,indicator_of_notMem (show x∉Iio p.2.1 from hx),ite_eq_right hx]

theorem sideScore_joint_measurable (p : Parameter) (left : Bool) :
    Measurable (fun z : ℝ × ℝ ↦ sideScore (shift p z.1) left z.2) := by
  simp_rw [sideScore_eq]
  cases left
  · exact Measurable.ite (measurableSet_lt measurable_fst measurable_snd) (join_score_joint_measurable p) measurable_const
  · exact Measurable.ite (measurableSet_lt measurable_snd measurable_fst) (join_score_joint_measurable p) measurable_const

theorem sideScore_L2 {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) (left : Bool) :
    Tendsto (fun t : ℝ ↦ ∫ x,(sideScore (shift p t) left x-sideScore p left x)^2 ∂law p)
      (𝓝 p.2.1) (𝓝 0) := by
  let := probability hp
  have hLp (t : ℝ) : MemLp (sideScore (shift p t) left) 2 (law p) := by
    apply ((score_shift_bounds hp hv hv1 t).1.norm).mono' ((sideScore_joint_measurable p left).comp
      (measurable_const.prodMk measurable_id)).aestronglyMeasurable
    filter_upwards [] with x
    change ‖sideScore (shift p t) left x‖≤‖joinScore (shift p t) x‖
    rw [sideScore_eq]
    split <;> split <;> simp
  let X (t x : ℝ) := sideScore (shift p t) left x
  have hcont (x : ℝ) (hx : x≠p.2.1) : ContinuousAt (fun t ↦ X t x) p.2.1 := by
    have hc := shifted_score_continuousAt hp hx
    rcases lt_or_gt_of_ne hx with h|h
    · cases left
      · apply (continuousAt_const (x := p.2.1) (y := (0:ℝ))).congr_of_eventuallyEq
        filter_upwards [Ioi_mem_nhds h] with t ht
        have he : x<t := ht
        simp [X,sideScore_eq,shift,not_lt_of_ge he.le]
      · apply hc.congr_of_eventuallyEq
        filter_upwards [Ioi_mem_nhds h] with t ht
        have he : x<t := ht
        simp [X,sideScore_eq,shift,he]
    · cases left
      · apply hc.congr_of_eventuallyEq
        filter_upwards [Iio_mem_nhds h] with t ht
        have he : t<x := ht
        simp [X,sideScore_eq,shift,he]
      · apply (continuousAt_const (x := p.2.1) (y := (0:ℝ))).congr_of_eventuallyEq
        filter_upwards [Iio_mem_nhds h] with t ht
        have he : t<x := ht
        simp [X,sideScore_eq,shift,not_lt_of_ge he.le]
  have hNorm (t : ℝ) :
      (∫ x,X t x^2 ∂law (shift p t))=(∫ x,sideScore p left x^2 ∂law p) := by
    have he (q : Parameter) (hq : q∈domain) (x : ℝ) : sideScore q left x^2 =
        (if left then -(q.1/q.2.2.1) else q.1/q.2.2.2)^2*halfPower q left (2*(q.1-1)) x := by
      rw [sideScore,mul_pow]
      rw [pow_two (halfPower q left (q.1-1) x),halfPower_mul q hq,
        show q.1-1+(q.1-1)=2*(q.1-1) by ring]
    change (∫ x,sideScore (shift p t) left x^2 ∂law (shift p t))=(∫ x,sideScore p left x^2 ∂law p)
    have he' (q : Parameter) (hq : q∈domain) (hqv : 1/2<q.1) :
        (∫ x,sideScore q left x^2 ∂law q)=
        (if left then -(q.1/q.2.2.1) else q.1/q.2.2.2)^2*
        ((if left then q.2.2.1 else q.2.2.2)/width q*Gamma ((2*(q.1-1)+1)/q.1)/Gamma (1/q.1)) := by
      simp_rw [he q hq]
      rw [integral_const_mul,halfPower_moment hq left (by linarith)]
    rw [he' (shift p t) (shift_mem hp t) hv,he' p hp hv]
    rfl
  let I := ∫ x,sideScore p left x^2 ∂law p
  have hBounds (t : ℝ) : I/exp (shiftBound p t)≤∫ x,X t x^2 ∂law p ∧
      (∫ x,X t x^2 ∂law p)≤exp (shiftBound p t)*I := by
    let q := shift p t
    let C := exp (shiftBound p t)
    have hC : 0<C := exp_pos _
    have h1 : law p≤ENNReal.ofReal C • law q := law_shift_le hp hv1 t
    have h2 : law q≤ENNReal.ofReal C • law p := by
      have h := law_shift_le (shift_mem hp t) hv1 p.2.1
      simpa [q,C,shift,shiftBound,abs_sub_comm p.2.1 t] using h
    have hF2 : Integrable (fun x ↦ X t x^2) (law q) := (sideScore_memLp (shift_mem hp t) hv left).integrable_sq
    have hF2' : Integrable (fun x ↦ X t x^2) (ENNReal.ofReal C • law q) :=
      (integrable_smul_measure (by simp [hC]) ENNReal.ofReal_ne_top).mpr hF2
    have hFp : Integrable (fun x ↦ X t x^2) (law p) := (hLp t).integrable_sq
    have hFp' : Integrable (fun x ↦ X t x^2) (ENNReal.ofReal C • law p) :=
      (integrable_smul_measure (by simp [hC]) ENNReal.ofReal_ne_top).mpr hFp
    have hu := integral_mono_measure h1 (ae_of_all _ fun x ↦ sq_nonneg (X t x)) hF2'
    have hl := integral_mono_measure h2 (ae_of_all _ fun x ↦ sq_nonneg (X t x)) hFp'
    rw [integral_smul_measure,ENNReal.toReal_ofReal hC.le,smul_eq_mul,hNorm t] at hu
    rw [integral_smul_measure,ENNReal.toReal_ofReal hC.le,smul_eq_mul,hNorm t] at hl
    exact ⟨(div_le_iff₀ hC).mpr (by simpa only [mul_comm] using hl),hu⟩
  have hC : Tendsto (fun t : ℝ ↦ exp (shiftBound p t)) (𝓝 p.2.1) (𝓝 1) := by
    simpa only [exp_zero,Function.comp_def] using continuous_exp.continuousAt.tendsto.comp (shiftBound_continuousAt hp)
  have hNormlim : Tendsto (fun t ↦ ∫ x,X t x^2 ∂law p) (𝓝 p.2.1) (𝓝 I) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (by simpa only [div_eq_mul_inv,inv_one,mul_one] using (hC.inv₀ one_ne_zero).const_mul I)
      (by simpa only [one_mul] using hC.mul_const I)
      (Eventually.of_forall fun t ↦ (hBounds t).1) (Eventually.of_forall fun t ↦ (hBounds t).2)
  apply Chaining.l2_continuity_of_square_integrals _ _ (sideScore_memLp hp hv left)
    (Eventually.of_forall hLp)
  · have hae : ∀ᵐ x ∂law p, x≠p.2.1 := by
      rw [ae_iff]
      simpa [SgedKernel.law_null_iff] using (measure_singleton p.2.1 : volume {p.2.1}=0)
    filter_upwards [hae] with x hx
    simpa [X,shift_self] using (hcont x hx).tendsto
  · exact hNormlim

theorem halfLoss_max {p : Parameter} (hp : p∈domain) (left : Bool) (x : ℝ) :
    halfLoss p left x=(if left then max (p.2.1-x) 0/p.2.2.1 else max (x-p.2.1) 0/p.2.2.2)^p.1 := by
  cases left
  · by_cases h : p.2.1<x
    · simp [halfLoss,halfPower,indicator_of_mem (show x∈Ioi p.2.1 from h),max_eq_left (sub_nonneg.mpr h.le)]
    · simp [halfLoss,halfPower,indicator_of_notMem (show x∉Ioi p.2.1 from h),
        max_eq_right (sub_nonpos.mpr (le_of_not_gt h)),zero_rpow hp.1.ne']
  · by_cases h : x<p.2.1
    · simp [halfLoss,halfPower,indicator_of_mem (show x∈Iio p.2.1 from h),max_eq_left (sub_nonneg.mpr h.le)]
    · simp [halfLoss,halfPower,indicator_of_notMem (show x∉Iio p.2.1 from h),
        max_eq_right (sub_nonpos.mpr (le_of_not_gt h)),zero_rpow hp.1.ne']

theorem sum_halfLoss {p : Parameter} (hp : p∈domain) (x : ℝ) :
    halfLoss p true x+halfLoss p false x=loss x p := by
  rw [halfLoss_max hp,halfLoss_max hp]
  rfl

noncomputable def halfCriterion (p : Parameter) (left : Bool) (x t : ℝ) :=
  -halfLoss (shift p t) left x

theorem halfCriterion_continuous {p : Parameter} (hp : p∈domain) (left : Bool) (x : ℝ) :
    Continuous (halfCriterion p left x) := by
  unfold halfCriterion
  simp_rw [halfLoss_max (shift_mem hp _)]
  cases left
  · exact ((continuous_rpow_const hp.1.le).comp
      ((continuous_const.sub continuous_id).max continuous_const |>.div_const p.2.2.2)).neg
  · exact ((continuous_rpow_const hp.1.le).comp
      ((continuous_id.sub continuous_const).max continuous_const |>.div_const p.2.2.1)).neg

theorem halfCriterion_derivative {p : Parameter} (hp : p∈domain) (left : Bool) (x t : ℝ) (hx : x≠t) :
    HasDerivAt (halfCriterion p left x) (sideScore (shift p t) left x) t := by
  have hd := join_score_derivative hp x t hx
  rcases lt_or_gt_of_ne hx with h|h
  · cases left
    · have hs : sideScore (shift p t) false x=0 := by
        rw [sideScore_eq]; simp [shift,not_lt_of_ge h.le]
      rw [hs]
      apply (hasDerivAt_const t (0:ℝ)).congr_of_eventuallyEq
      filter_upwards [Ioi_mem_nhds h] with u hu
      unfold halfCriterion
      rw [halfLoss_max (shift_mem hp u)]
      have hu' : x<u := hu
      simp [shift,max_eq_right (sub_nonpos.mpr hu'.le),zero_rpow hp.1.ne']
    · have hs : sideScore (shift p t) true x=joinScore (shift p t) x := by rw [sideScore_eq];simp [shift,h]
      rw [hs]
      apply (hd.add_const (log (width p)+log (Gamma (1+1/p.1)))).congr_of_eventuallyEq
      filter_upwards [Ioi_mem_nhds h] with u hu
      have hu' : x<u := hu
      unfold halfCriterion
      rw [halfLoss_max (shift_mem hp u)]
      unfold logDensity
      rw [loss_left (shift_mem hp u) hu'.le]
      simp [shift,width,max_eq_left (sub_nonneg.mpr hu'.le)]
      ring
  · cases left
    · have hs : sideScore (shift p t) false x=joinScore (shift p t) x := by rw [sideScore_eq];simp [shift,h]
      rw [hs]
      apply (hd.add_const (log (width p)+log (Gamma (1+1/p.1)))).congr_of_eventuallyEq
      filter_upwards [Iio_mem_nhds h] with u hu
      have hu' : u<x := hu
      unfold halfCriterion
      rw [halfLoss_max (shift_mem hp u)]
      unfold logDensity
      rw [loss_right (shift_mem hp u) hu'.le]
      simp [shift,width,max_eq_left (sub_nonneg.mpr hu'.le)]
      ring
    · have hs : sideScore (shift p t) true x=0 := by rw [sideScore_eq];simp [shift,not_lt_of_ge h.le]
      rw [hs]
      apply (hasDerivAt_const t (0:ℝ)).congr_of_eventuallyEq
      filter_upwards [Iio_mem_nhds h] with u hu
      unfold halfCriterion
      rw [halfLoss_max (shift_mem hp u)]
      have hu' : u<x := hu
      simp [shift,max_eq_right (sub_nonpos.mpr hu'.le),zero_rpow hp.1.ne']

theorem sideScore_intervalIntegrable {p : Parameter} (hp : p∈domain) (left : Bool) (x s t : ℝ) :
    IntervalIntegrable (fun u ↦ sideScore (shift p u) left x) volume s t := by
  have h := join_score_intervalIntegrable hp x s t
  rw [intervalIntegrable_iff] at h ⊢
  have hm : Measurable (fun u ↦ sideScore (shift p u) left x) :=
    (sideScore_joint_measurable p left).comp (measurable_id.prodMk measurable_const)
  apply h.norm.mono' hm.aestronglyMeasurable
  filter_upwards [] with u
  rw [sideScore_eq]
  split <;> split <;> simp

theorem half_increment_integral {p : Parameter} (hp : p∈domain) (left : Bool) (x s t : ℝ) :
    (∫ u in s..t, sideScore (shift p u) left x)=
      halfCriterion p left x t-halfCriterion p left x s := by
  let g (u : ℝ) := sideScore (shift p u) left x
  let F := halfCriterion p left x
  have hcont : Continuous F := halfCriterion_continuous hp left x
  have hd (u : ℝ) (hu : u≠x) : HasDerivAt F (g u) u := halfCriterion_derivative hp left x u hu.symm
  have hleft (a b : ℝ) (hab : a≤b) (hbx : b≤x) : (∫ u in a..b,g u)=F b-F a :=
    intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hab hcont.continuousOn
      (fun u hu ↦ hd u (hu.2.trans_le hbx).ne) (sideScore_intervalIntegrable hp left x a b)
  have hright (a b : ℝ) (hab : a≤b) (hxa : x≤a) : (∫ u in a..b,g u)=F b-F a :=
    intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hab hcont.continuousOn
      (fun u hu ↦ hd u (hxa.trans_lt hu.1).ne') (sideScore_intervalIntegrable hp left x a b)
  have hle (a b : ℝ) (hab : a≤b) : (∫ u in a..b,g u)=F b-F a := by
    by_cases hbx : b≤x
    · exact hleft a b hab hbx
    by_cases hxa : x≤a
    · exact hright a b hab hxa
    have hax : a≤x := le_of_lt (lt_of_not_ge hxa)
    have hxb : x≤b := le_of_lt (lt_of_not_ge hbx)
    rw [← intervalIntegral.integral_add_adjacent_intervals
      (sideScore_intervalIntegrable hp left x a x) (sideScore_intervalIntegrable hp left x x b),
      hleft a x hax le_rfl,hright x b hxb le_rfl]
    ring
  change (∫ u in s..t,g u)=F t-F s
  rcases le_total s t with h|h
  · exact hle s t h
  · rw [intervalIntegral.integral_symm,hle t s h]
    ring

theorem half_path {p : Parameter} (hp : p∈domain) (left : Bool) (x s h : ℝ) (hh : h≠0) :
    (∫ u,sideScore (shift p (s+u*h)) left x-sideScore p left x ∂Chaining.unitPath)=
      (halfCriterion p left x (s+h)-halfCriterion p left x s)/h-sideScore p left x := by
  have hi : Integrable (fun u ↦ sideScore (shift p (s+u*h)) left x) Chaining.unitPath := by
    unfold Chaining.unitPath
    change IntegrableOn (fun u ↦ sideScore (shift p (s+u*h)) left x) (Icc (0:ℝ) 1) volume
    rw [← intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num : (0:ℝ)≤1) (by finiteness)]
    have h' := (sideScore_intervalIntegrable hp left x s (s+h)).comp_add_left s
    simp only [sub_self,add_sub_cancel_left] at h'
    have h'' := h'.comp_mul_left (c := h) (by finiteness) (by finiteness)
    simpa [mul_comm,div_self hh] using h''
  rw [integral_sub hi (integrable_const _),integral_const]
  simp only [probReal_univ,one_smul]
  unfold Chaining.unitPath
  rw [integral_Icc_eq_integral_Ioc,← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  have he := intervalIntegral.integral_comp_add_mul (f := fun u ↦ sideScore (shift p u) left x)
    (a := 0) (b := 1) hh s
  simp only [mul_zero,mul_one,add_zero,smul_eq_mul] at he
  simp_rw [mul_comm _ h]
  rw [he,half_increment_integral hp left x s (s+h)]
  ring

end Asymptotics.SgedSubunit
end
