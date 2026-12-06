module
public import Asymptotics.Families.LeftInvBurrBulk
public import Asymptotics.Families.LeftInvBurrPoisson
public import Asymptotics.Families.LeftLayerFit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrJoint
open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.Burr
open LeftInvBurrBulk LeftInvBurrLocal LeftInvBurrSelect
open Burr (Chart domain logDensity)
open LeftEWLayerLaw (Window)
open LeftEWLayerCondition (closePath)
open LeftEWLayerSample LeftEWLayerWindow LeftEWLayerJoint LeftGammaJointRace
open LeftEWLayerMax (pick pick_meas pick_coords pick_outside)
open LeftEWLayerFitted (ratePath ratePath_meas rate_path_joint)
open Twopiece4GedProfilePath Twopiece4GedPathLaw
open scoped LeftEWLayerWindow
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a d R S : ℝ}
local notation "T" => Window d R S
local notation "U" => ClosedWindow d R S
noncomputable def ratio (m : EstimatorSequence Ω Chart) (a : ℝ) (n : ℕ) (w : Ω) :=
  rate (m.estimate n w)/a

theorem ratio_meas (m : EstimatorSequence Ω Chart) (a : ℝ) (n : ℕ) :
    Measurable (ratio m a n) := (rate_meas.comp (m.measurable_estimate n)).div_const _

theorem ratio_consistent (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (ratio m a) atTop (fun _ ↦ 1) := by
  have h := boundedInProbability_of_limit (bulk_limit ha s m hm)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨B,_,hB⟩ := h η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hB,hs.eventually (eventually_gt_atTop (B/(ε*a)))] with n hn hsn
  refine (measure_mono (t:={w | B<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖}) ?_).trans_lt hn
  intro w hw
  change ε≤‖ratio m a n w-1‖ at hw
  rw [ratio,show rate (m.estimate n w)/a-1=(rate (m.estimate n w)-a)/a by field_simp [ha.ne'],
    Real.norm_eq_abs,abs_div,abs_of_pos ha] at hw
  have he := (le_div_iff₀ ha).mp hw
  change B<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖
  rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _),Real.norm_eq_abs]
  exact ((div_lt_iff₀ (mul_pos hε ha)).mp hsn).trans_le
    (by simpa [mul_comm,mul_assoc] using mul_le_mul_of_nonneg_left he (sqrt_nonneg (n:ℝ)))


noncomputable def data (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w

noncomputable def fitCoords (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart)
    (n : ℕ) (w : Ω) : ℝ×ℝ :=
  let q := m.estimate n w
  if q.2.1=0 then (0,0) else ((n:ℝ)*a/q.2.1,q.2.1*(q.2.2-Threshold.sampleMin s n w))

theorem fitCoords_meas (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart) (n : ℕ) :
    AEMeasurable (fitCoords s m n) P := by
  have hq : AEMeasurable (m.estimate n) P := (m.measurable_estimate n).aemeasurable
  have hc : AEMeasurable (Threshold.sampleMin s n) P := Threshold.aemeasurable_sampleMin s n
  let f (z : Chart×ℝ) : ℝ×ℝ :=
    if z.1.2.1=0 then (0,0) else ((n:ℝ)*a/z.1.2.1,z.1.2.1*(z.1.2.2-z.2))
  have hf : Measurable f := measurable_const.ite (measurableSet_eq_fun measurable_fst.snd.fst measurable_const)
    ((measurable_const.div measurable_fst.snd.fst).prodMk
      (measurable_fst.snd.fst.mul (measurable_fst.snd.snd.sub measurable_snd)))
  exact hf.comp_aemeasurable (hq.prodMk hc)

noncomputable def fittedPath (hd : 0<d) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (n : ℕ) (w : Ω) : C(T,ℝ) :=
  ratePath hd n (LeftGammaRace.marks s n w) (ratio m a n w)

theorem fittedPath_meas (hd : 0<d) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (n : ℕ) : AEMeasurable (fittedPath (R:=R) (S:=S) hd s m n) P :=
  (ratePath_meas hd n).comp_aemeasurable ((LeftGammaRace.marks_measurable s n).prodMk (ratio_meas m a n).aemeasurable)

theorem exact_gain {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (ha : 0<a)
    {q : Chart} (hq : q∈domain) :
    F y q-sharp y (q.1*q.2.1) (first hn y)=
      markGain hn (fun i ↦ (n:ℝ)*a*y i) (q.1*q.2.1/a)
      ((n:ℝ)*a/q.2.1,q.2.1*(q.2.2-first hn y)) := by
  have hnR : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have hb := hq.2.1
  have hs : first hn (fun i ↦ (n:ℝ)*a*y i)=(n:ℝ)*a*first hn y := by
    obtain ⟨j,hj⟩ := first_witness hn y
    rw [hj]
    exact first_eq hn _ (fun i ↦ by
      change (n:ℝ)*a*y j≤(n:ℝ)*a*y i
      have H := first_le hn y i
      rw [hj] at H
      exact mul_le_mul_of_nonneg_left H (mul_nonneg hnR.le ha.le))
  have he (i : Fin n) :
      q.2.1*(q.2.2-first hn y)+(first hn (fun i ↦ (n:ℝ)*a*y i)-(n:ℝ)*a*y i)/((n:ℝ)*a/q.2.1)
      = q.2.1*(q.2.2-y i) := by
    rw [hs]
    field_simp [ha.ne',hnR.ne',hb.ne']
    ring
  unfold markGain markSum
  simp only [Prod.fst,Prod.snd]
  simp_rw [he,LeftInvBurrPoisson.loss_exp,LayerKernel.err]
  change _ = _ - _ + _ * (∑ i, -Burr.L (exp (q.2.1*(q.2.2-y i))))
  simp_rw [show ∀ z, Burr.L (exp z)=UnivariateML.BurrHeld.softplus z from LeftInvBurrPoisson.loss_exp]
  have H := exact_increment hn y hq
  dsimp only at H
  simp_rw [div_inv_eq_mul,show ∀ i : Fin n, ((q.2.2-first hn y)-(y i-first hn y))*q.2.1=q.2.1*(q.2.2-y i) from fun i ↦ by ring] at H
  rw [H,Finset.sum_neg_distrib]
  field_simp [ha.ne',hnR.ne',hb.ne']
  ring

#print axioms exact_gain


theorem rate_positive {n : ℕ} {hn : 0<n} {y : Fin n→ℝ} {q : Chart}
    (hq : closedDomain hn y q) : 0<rate q := by
  rcases hq with h|h
  · simpa [rate,h.2.1.ne'] using mul_pos h.1 h.2.1
  · simpa [rate,h.1] using h.2.2

theorem compare_at_rate (ha : 0<a) {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {A : ℝ} (hA : 0<A) (p : T) (hd : 0<d) :
    let b := (n:ℝ)*a/(p.1:ℝ)
    let q : Chart := (A/b,b,first hn y+(p.2:ℝ)/b)
    q∈domain ∧ F y q-sharp y A (first hn y)=
      markGain hn (fun i ↦ (n:ℝ)*a*y i) (A/a) (p.1,p.2) := by
  dsimp only
  let b := (n:ℝ)*a/(p.1:ℝ)
  have hp : 0<(p.1:ℝ) := hd.trans_le p.1.prop.1
  have hb : 0<b := div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hp
  let q : Chart := (A/b,b,first hn y+(p.2:ℝ)/b)
  have hq : q∈domain := ⟨div_pos hA hb,hb,mem_univ _⟩
  refine ⟨hq,?_⟩
  have H := exact_gain hn y ha hq
  have hB : q.1*q.2.1=A := by dsimp [q]; field_simp [hb.ne']
  have hW : (n:ℝ)*a/q.2.1=(p.1:ℝ) := by dsimp [q,b]; field_simp [ha.ne',Nat.cast_ne_zero.mpr hn.ne',hp.ne']
  have hZ : q.2.1*(q.2.2-first hn y)=(p.2:ℝ) := by dsimp [q]; field_simp [hb.ne']; ring
  rwa [hB,hW,hZ] at H

theorem actual_value (ha : 0<a) {n : ℕ} (hn : 0<n)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart) (w : Ω)
    (hd : 0<d) (hf : fitEvent s m n w) {p : U} (hp : coords p=fitCoords s m n w) :
    closePath (fittedPath hd s m n w) p =
      value (data s n w) (m.estimate n w)-
      sharp (data s n w) (rate (m.estimate n w)) (first hn (data s n w)) := by
  let q := m.estimate n w
  let y := data s n w
  obtain ⟨hn',hq,hL⟩ := hf
  have hM : first hn y=Threshold.sampleMin s n w := first_sample ha s hn w
  rcases hq with hq|hq
  · rcases p with u|p
    · have h : (n:ℝ)*a/q.2.1=0 := by
        have H := congrArg Prod.fst hp
        simpa [fitCoords,q,hq.2.1.ne',coords] using H.symm
      exact False.elim ((div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hq.2.1).ne' h)
    · have hp' : ((p.1:ℝ),(p.2:ℝ))=((n:ℝ)*a/q.2.1,q.2.1*(q.2.2-first hn y)) := by
        rw [hM]
        simpa [fitCoords,q,hq.2.1.ne',coords] using hp
      have he := exact_gain hn y ha hq
      simp only [closePath,ContinuousMap.coe_mk,Sum.elim_inr,fittedPath,ratePath,dite_eq_left hn,
        ratio,rate,hq.2.1.ne',ite_eq_right,LeftInvBurrSelect.value]
      change markGain hn (LeftGammaRace.marks s n w) (q.1*q.2.1/a) (p.1,p.2)=_
      have hmark : LeftGammaRace.marks s n w=fun i ↦ (n:ℝ)*a*y i := rfl
      rw [hmark,hp']
      exact he.symm
  · have h0 : fitCoords s m n w=(0,0) := by simp [fitCoords,q,hq.1]
    cases p with
    | inl u =>
      simp [closePath,LeftInvBurrSelect.value,rate,q,hq.1,hq.2.1,y]
      change 0=sharp y q.1 (first hn y)-sharp y q.1 (first hn y)
      rw [sub_self]
    | inr p =>
      have H := congrArg Prod.fst (hp.trans h0)
      exact False.elim ((hd.trans_le p.1.prop.1).ne' H)

theorem fit_max (ha : 0<a) {n : ℕ} (hn : 0<n)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart) (w : Ω)
    (hd : 0<d) (hf : fitEvent s m n w) {p : U} (hp : coords p=fitCoords s m n w) :
    IsMaxOn (closePath (fittedPath hd s m n w)) univ p := by
  intro t _
  rw [actual_value ha hn s m w hd hf hp]
  let y := data s n w
  let q := m.estimate n w
  let A := rate q
  obtain ⟨hn',hq,hLub⟩ := hf
  have hA : 0<A := rate_positive hq
  cases t with
  | inl u =>
    change 0≤_
    exact sub_nonneg.mpr (sharp_dominated hn y hLub.1 hA (first_le hn y))
  | inr t =>
    have H := compare_at_rate ha hn y hA t hd
    dsimp only at H
    have hv := hLub.1 ⟨_,H.1,rfl⟩
    have he : closePath (fittedPath hd s m n w) (Sum.inr t)=
        markGain hn (fun i ↦ (n:ℝ)*a*y i) (A/a) (t.1,t.2) := by
      simp only [closePath,ContinuousMap.coe_mk,Sum.elim_inr,fittedPath,ratePath,dite_eq_left hn,ratio]
      rfl
    change closePath (fittedPath hd s m n w) (Sum.inr t)≤LeftInvBurrSelect.value y q-sharp y A (first hn y)
    rw [he,← H.2]
    exact sub_le_sub_right hv _

#print axioms fit_max


noncomputable def windowPick (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart) (n : ℕ) (w : Ω) : U :=
  pick hd hR hS (closePath (fittedPath hd s m n w),fitCoords s m n w)

theorem windowPick_meas (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart) (n : ℕ) :
    AEMeasurable (windowPick hd hR hS s m n) P :=
  (pick_meas hd hR hS).comp_aemeasurable
    ((closePath_continuous.measurable.comp_aemeasurable (fittedPath_meas hd s m n)).prodMk
      (fitCoords_meas s m n))

theorem windowPick_max (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    {n : ℕ} (hn : 0<n) (w : Ω) (hf : fitEvent s m n w) :
    IsMaxOn (closePath (fittedPath hd s m n w)) univ (windowPick hd hR hS s m n w) := by
  by_cases h : fitCoords s m n w∈range (coords (d:=d) (R:=R) (S:=S))
  · obtain ⟨p,hp⟩ := h
    unfold windowPick
    rw [← hp,pick_coords]
    exact fit_max ha hn s m w hd hf hp
  · unfold windowPick
    rw [pick_outside hd hR hS _ _ h]
    exact selector_max _

theorem window_joint (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hd : 0<d) (hR : d≤R) (hS : 0≤S) :
    TendstoInDistribution (fun n w ↦ ((coords (windowPick hd hR hS s m n w),
      markFirst (LeftGammaRace.marks s n w)),unitBulk s n w))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ ((LeftEWLayerWindowFit.windowStat hd (hd.trans_le hR) hS z.1,z.1 0),z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply LeftEWLayerWindowFit.window_joint_of hd (hd.trans_le hR) hS _ _ (windowPick_meas hd hR hS s m)
    (rate_path_joint ha s (ratio m a) (fun n ↦ (ratio_meas m a n).aemeasurable) (ratio_consistent ha s m hm) hd (hd.trans_le hR) hS)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact measure_mono (fun w hw hf ↦ hw (windowPick_max ha s m hd hR hS hn w hf))

#print axioms window_joint


open LeftLayerGlobal (radius radius_half radius_pos radius_ge)
local notation "V" R => ClosedWindow (1/2:ℝ) (radius R) (8*radius R)

theorem finite_coords {n : ℕ} (hn : 0<n) (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (w : Ω) {L B : ℝ} (hL : 0<L)
    (hf : fitEvent s m n w) (hr : ratio m a n w≤2)
    (hw : ∀ q : Chart,competitive hn (data s n w) q →
      (n:ℝ)*q.2.1⁻¹≤L ∧ q.2.1*(q.2.2-first hn (data s n w))≤B)
    (R : ℝ) (hR : a*L≤radius R) (hB : B≤8*radius R) :
    ∃ p : V R,coords p=fitCoords s m n w := by
  let q := m.estimate n w
  let y := data s n w
  obtain ⟨hn',hq,hLUB⟩ := hf
  rcases hq with hq|hq
  · have hc := finite_competitive hn y hq (finite_global hq hLUB)
    have hW := hw q hc
    have hrate : ratio m a n w=q.1*q.2.1/a := by simp [ratio,rate,q,hq.2.1.ne']
    let ell := (n:ℝ)*a/q.2.1
    let z := q.2.1*(q.2.2-first hn y)
    have hell : 0<ell := div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hq.2.1
    obtain ⟨hz,hthin⟩ := contact_offset hn y hc
    have hC : (n:ℝ)*q.1=ratio m a n w*ell := by
      rw [hrate]
      unfold ell
      field_simp [ha.ne',hq.2.1.ne']
      exact (mul_div_cancel_right₀ q.1 (show q.2.1≠0 from hq.2.1.ne')).symm
    have hC' : (n:ℝ)*q.1≤2*ell := hC.trans_le (mul_le_mul_of_nonneg_right hr hell.le)
    have hlower : (1/2:ℝ)≤ell := by linarith
    have hupper : ell≤radius R := by
      have H := mul_le_mul_of_nonneg_left hW.1 ha.le
      unfold ell
      calc
        _ = a*((n:ℝ)*q.2.1⁻¹) := by ring
        _ ≤ a*L := H
        _ ≤ _ := hR
    refine ⟨Sum.inr (⟨ell,hlower,hupper⟩,⟨z,hz.le,hW.2.trans hB⟩),?_⟩
    have hM : first hn y=Threshold.sampleMin s n w := first_sample ha s hn w
    simp [coords,fitCoords,q,hq.2.1.ne',ell,z,hM]
  · exact ⟨Sum.inl (),by simp [coords,fitCoords,hq.1]⟩

noncomputable def fitJoint (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (n : ℕ) (w : Ω) :=
  ((fitCoords s m n w,markFirst (LeftGammaRace.marks s n w)),unitBulk s n w)

theorem fitJoint_meas (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (n : ℕ) : AEMeasurable (fitJoint s m n) P :=
  ((fitCoords_meas s m n).prodMk ((markFirst_meas n).comp_aemeasurable
    (LeftGammaRace.marks_measurable s n))).prodMk
    ((markBulk_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n))

noncomputable def winFit (R : ℝ) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart) (n : ℕ) (w : Ω) :=
  ((coords (windowPick (by norm_num : 0<(1/2:ℝ)) (radius_half R) (mul_nonneg (by norm_num : (0:ℝ)≤8) (radius_pos R).le) s m n w),
    markFirst (LeftGammaRace.marks s n w)),unitBulk s n w)


theorem winFit_approx (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | fitJoint s m n w≠winFit R s m n w}≤ENNReal.ofReal ε := by
  intro ε hε
  let η := ENNReal.ofReal ε/3
  have hη : 0<η := ENNReal.div_pos (ENNReal.ofReal_pos.mpr hε).ne' (by norm_num)
  obtain ⟨L,hL,B,hB,hW⟩ := LeftInvBurrOffset.uniform_coords ha s η hη
  have hC := tendstoInMeasure_iff_norm.mp (ratio_consistent ha s m hm) 1 one_pos
  filter_upwards [eventually_ge_atTop (max (a*L) B)] with R hR
  filter_upwards [hW,hm.eventually (Iio_mem_nhds hη),hC.eventually (Iio_mem_nhds hη),
    eventually_gt_atTop (0:ℕ)] with n hnW hnF hnC hn
  let A := {w | ∃ q : Chart,∃ hn : 0<n,competitive hn (data s n w) q ∧
    ((n:ℝ)*q.2.1⁻¹>L ∨ q.2.1*(q.2.2-first hn (data s n w))>B)}
  let D := {w | ¬fitEvent s m n w}
  let C := {w | 1≤‖ratio m a n w-1‖}
  have hsub : {w | fitJoint s m n w≠winFit R s m n w}⊆A∪D∪C := by
    intro w hw
    by_contra! H
    have hf : fitEvent s m n w := not_not.mp (fun h ↦ H (Or.inl (Or.inr h)))
    have hC' : ‖ratio m a n w-1‖<1 := lt_of_not_ge fun h ↦ H (Or.inr h)
    rw [Real.norm_eq_abs] at hC'
    have hr : ratio m a n w≤2 := by linarith [(abs_lt.mp hC').2]
    have hW' (q : Chart) (hq : competitive hn (data s n w) q) :
        (n:ℝ)*q.2.1⁻¹≤L ∧ q.2.1*(q.2.2-first hn (data s n w))≤B :=
      ⟨le_of_not_gt fun h ↦ H (Or.inl (Or.inl ⟨q,hn,hq,Or.inl h⟩)),
        le_of_not_gt fun h ↦ H (Or.inl (Or.inl ⟨q,hn,hq,Or.inr h⟩))⟩
    have h1 : a*L≤radius R := (le_max_left _ _).trans (hR.trans (radius_ge R))
    have h2 : B≤8*radius R := by
      have H := (le_max_right (a*L) B).trans (hR.trans (radius_ge R))
      linarith [radius_pos R]
    obtain ⟨p,hp⟩ := finite_coords hn ha s m w hL hf hr hW' R h1 h2
    apply hw
    unfold fitJoint winFit windowPick
    rw [← hp,pick_coords]
  calc
    _ ≤ P (A∪D∪C) := measure_mono hsub
    _ ≤ P A+P D+P C := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ ≤ η+η+η := (ENNReal.add_lt_add (ENNReal.add_lt_add hnW hnF) hnC).le
    _ = ENNReal.ofReal ε := by
      rw [← ENNReal.add_div,← ENNReal.add_div, ← two_mul, ← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) (ENNReal.ofReal ε),ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

theorem fitJoint_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fitJoint s m) atTop LeftLayerFit.globalJoint
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply LeftLayerFit.global_joint_of LeftInvBurrPoisson.localized_ae _ (fitJoint_meas s m) (fun R ↦ winFit R s m) _ (winFit_approx ha s m hm)
  intro R hR
  exact window_joint ha s m hm (by norm_num) (radius_half R) (mul_nonneg (by norm_num) (radius_pos R).le)

#print axioms fitJoint_limit
end Asymptotics.LeftInvBurrJoint
