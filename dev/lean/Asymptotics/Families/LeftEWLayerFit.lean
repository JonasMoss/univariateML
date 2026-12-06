module
public import Asymptotics.Families.LeftEWLayerGlobal

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerFit
open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.EW
open LeftEWLayerGlobal LeftEWLayerLaw LeftEWLayerWindow LeftEWLayerFitted LeftEWLayerMax
open LeftEWLayerWindowFit LeftEWPowerClosedRate LeftEWPowerTight LeftEWPowerSelect
open Twopiece4GedPathLaw WeibullClan LeftEWLayerJoint LeftGammaJointRace
open scoped LeftEWLayerWindow

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

local notation "U" R => ClosedWindow (1/2:ℝ) (radius R) (8*radius R)

theorem finite_coords {n : ℕ} (hn : 0<n) (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (w : Ω) {L : ℝ} (hL : 0<L)
    (hf : fitEvent s m n w) (hr : ratio m a n w≤2)
    (hw : ∀ q : ExpWeibull.Param, competitive (data s n w) q → (n:ℝ)*q.1⁻¹≤L)
    (R : ℝ) (hR : a*L≤radius R) :
    ∃ p : U R,coords p=fitCoords s m n w := by
  let q := m.estimate n w
  let y := data s n w
  rcases hf.1 with hq|hq
  · have hc := finite_competitive hn y hq (finite_global hq hf.2)
    have hB := hw q hc
    have hrate : ratio m a n w=q.1*q.2.2/a := by simp [ratio,rate,q,hq.1.ne']
    let ell := (n:ℝ)*a/q.1
    let z := q.1*(contact y-q.2.1)
    have hell : 0<ell := div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hq.1
    obtain ⟨hz,hex,hthin⟩ := contact_offset hn y hc
    have hC : (n:ℝ)*q.2.2=ratio m a n w*ell := by
      rw [hrate]
      unfold ell
      have hb : q.1≠0 := hq.1.ne'
      field_simp [ha.ne',hb]
    have hC' : (n:ℝ)*q.2.2≤2*ell := hC.trans_le (mul_le_mul_of_nonneg_right hr hell.le)
    have hlower : (1/2:ℝ)≤ell := by linarith [hthin,hC']
    have hupper : ell≤radius R := by
      have H := mul_le_mul_of_nonneg_left hB ha.le
      unfold ell
      calc
        _ = a*((n:ℝ)*q.1⁻¹) := by ring
        _ ≤ a*L := H
        _ ≤ _ := hR
    have hzB : z≤8*radius R := by
      have H := pow_div_factorial_le_exp z hz.le 2
      norm_num at H
      have hh : z/4≤(n:ℝ)*q.2.2 := by
        apply (le_of_mul_le_mul_right (a:=z) _ hz)
        nlinarith only [H,hex]
      linarith only [hh,hC',hupper]
    refine ⟨Sum.inr (⟨ell,hlower,hupper⟩,⟨z,hz.le,hzB⟩),?_⟩
    simp [coords,fitCoords,q,y,hq.1.ne',ell,z]
  · exact ⟨Sum.inl (),by simp [coords,fitCoords,hq.1]⟩

noncomputable def fitJoint (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) (w : Ω) :=
  ((fitCoords s m n w,markFirst (LeftGammaRace.marks s n w)),unitBulk s n w)

theorem fitJoint_meas (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) : AEMeasurable (fitJoint s m n) P :=
  ((fitCoords_meas s m n).prodMk ((markFirst_meas n).comp_aemeasurable
    (LeftGammaRace.marks_measurable s n))).prodMk
    ((markBulk_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n))

noncomputable def winFit (R : ℝ) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) (w : Ω) :=
  ((coords (windowPick (by norm_num : 0<(1/2:ℝ)) (radius_half R) (mul_nonneg (by norm_num : (0:ℝ)≤8) (radius_pos R).le) s m n w),
    markFirst (LeftGammaRace.marks s n w)),unitBulk s n w)

noncomputable def winJoint (R : ℝ) (z : (ℕ→ℝ)×ℝ) :=
  ((win R z.1,z.1 0),z.2)

theorem winJoint_meas (R : ℝ) : Measurable (winJoint R) :=
  (((win_meas R).comp measurable_fst).prodMk ((measurable_pi_apply 0).comp measurable_fst)).prodMk measurable_snd

noncomputable def globalJoint (z : (ℕ→ℝ)×ℝ) :=
  ((globalStat z.1,z.1 0),z.2)

theorem globalJoint_meas : AEMeasurable globalJoint LeftLayerJoint.jointLaw := by
  have H : AEMeasurable (fun z : (ℕ→ℝ)×ℝ ↦ globalStat z.1) LeftLayerJoint.jointLaw := by
    change AEMeasurable (globalStat ∘ Prod.fst) LeftLayerJoint.jointLaw
    exact AEMeasurable.comp_measurable (μ:=LeftLayerJoint.jointLaw)
      (by simpa [LeftLayerJoint.jointLaw] using globalStat_meas) measurable_fst
  exact (H.prodMk (((measurable_pi_apply 0).comp measurable_fst).aemeasurable)).prodMk measurable_snd.aemeasurable

theorem winJoint_limit : TendstoInDistribution winJoint atTop globalJoint
    (fun _ ↦ LeftLayerJoint.jointLaw) LeftLayerJoint.jointLaw := by
  have H : ∀ᵐ z ∂LeftLayerJoint.jointLaw,∀ᶠ R : ℝ in atTop,win R z.1=globalStat z.1 :=
    ae_of_ae_map (f:=Prod.fst) (μ:=LeftLayerJoint.jointLaw)
      (p:=fun x ↦ ∀ᶠ R : ℝ in atTop,win R x=globalStat x) measurable_fst.aemeasurable
      (by simpa [LeftLayerJoint.jointLaw] using win_eventually)
  apply tendstoInDistribution_of_ae_tendsto (fun R ↦ (winJoint_meas R).aemeasurable) globalJoint_meas
  filter_upwards [H] with z hz
  apply (tendsto_const_nhds (x:=globalJoint z) (f:=atTop)).congr'
  filter_upwards [hz] with R h
  simp [winJoint,globalJoint,h]

theorem winFit_approx (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | fitJoint s m n w≠winFit R s m n w}≤ENNReal.ofReal ε := by
  intro ε hε
  let η := ENNReal.ofReal ε/3
  have hη : 0<η := ENNReal.div_pos (ENNReal.ofReal_pos.mpr hε).ne' (by norm_num)
  obtain ⟨L,hL,hW⟩ := uniform_width ha s η hη
  have hC := tendstoInMeasure_iff_norm.mp (ratio_consistent ha s m hm) 1 one_pos
  filter_upwards [eventually_ge_atTop (a*L)] with R hR
  filter_upwards [hW,hm.eventually (Iio_mem_nhds hη),hC.eventually (Iio_mem_nhds hη),
    eventually_gt_atTop (0:ℕ)] with n hnW hnF hnC hn
  let A := {w | ∃ q : ExpWeibull.Param,competitive (data s n w) q ∧ L<(n:ℝ)*q.1⁻¹}
  let B := {w | ¬fitEvent s m n w}
  let C := {w | 1≤‖ratio m a n w-1‖}
  have hsub : {w | fitJoint s m n w≠winFit R s m n w}⊆A∪B∪C := by
    intro w hw
    by_contra! H
    have hf : fitEvent s m n w := not_not.mp (fun h ↦ H (Or.inl (Or.inr h)))
    have hC' : ‖ratio m a n w-1‖<1 := lt_of_not_ge fun h ↦ H (Or.inr h)
    rw [Real.norm_eq_abs] at hC'
    have hr : ratio m a n w≤2 := by linarith [(abs_lt.mp hC').2]
    have hW' (q : ExpWeibull.Param) (hq : competitive (data s n w) q) : (n:ℝ)*q.1⁻¹≤L :=
      le_of_not_gt fun h ↦ H (Or.inl (Or.inl ⟨q,hq,h⟩))
    obtain ⟨p,hp⟩ := finite_coords hn ha s m w hL hf hr hW' R (hR.trans (radius_ge R))
    apply hw
    unfold fitJoint winFit windowPick
    rw [← hp,pick_coords]
  calc
    _ ≤ P (A∪B∪C) := measure_mono hsub
    _ ≤ P A+P B+P C := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ ≤ η+η+η := (ENNReal.add_lt_add (ENNReal.add_lt_add hnW hnF) hnC).le
    _ = ENNReal.ofReal ε := by
      rw [← ENNReal.add_div,← ENNReal.add_div, ← two_mul, ← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) (ENNReal.ofReal ε),ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

/-- Full global closed-fit width/contact-offset limit, with earliest
mark and independent Gaussian bulk. -/
theorem fitJoint_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fitJoint s m) atTop globalJoint (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  let E := ((ℝ×ℝ)×ℝ)×ℝ
  let Q (R : ℝ) : ProbabilityMeasure E :=
    ⟨LeftLayerJoint.jointLaw.map (winJoint R),(Measure.isProbabilityMeasure_map_iff (winJoint_meas R).aemeasurable).2 inferInstance⟩
  let L : ProbabilityMeasure E :=
    ⟨LeftLayerJoint.jointLaw.map globalJoint,(Measure.isProbabilityMeasure_map_iff globalJoint_meas).2 inferInstance⟩
  have hY (R : ℝ) (_hR : 0<R) :
      TendstoInDistribution (winFit R s m) atTop id (fun _ ↦ P) (Q R : Measure E) := by
    have h := window_joint ha s m hm (by norm_num : 0<(1/2:ℝ)) (radius_half R)
      (mul_nonneg (by norm_num) (radius_pos R).le : 0≤8*radius R)
    have h' : TendstoInDistribution (winFit R s m) atTop (winJoint R) (fun _ ↦ P) LeftLayerJoint.jointLaw := h
    refine ⟨h'.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,Q,ProbabilityMeasure.coe_mk] using h'.tendsto
  have H := RateupMarkedArgmax.window_transfer (fitJoint s m) (fitJoint_meas s m)
    (fun R ↦ winFit R s m) Q L hY winJoint_limit.tendsto (winFit_approx ha s m hm)
  refine ⟨H.forall_aemeasurable,globalJoint_meas,?_⟩
  simpa only [Measure.map_id,L,ProbabilityMeasure.coe_mk] using H.tendsto

#print axioms fitJoint_limit
end Asymptotics.LeftEWLayerFit
