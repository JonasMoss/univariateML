module
public import Asymptotics.Families.LeftPGWThresholdArgmax
public import Asymptotics.Families.LeftLayerFit

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdJoint
open LeftPGWThresholdPath LeftPGWThresholdProcess LeftPGWThresholdArgmax
open LeftPGWThresholdFitRate LeftPGWThresholdLocal LeftPGWThresholdSelect LeftPGWThresholdBulk
open LeftPGWThresholdHazard LeftPGWThresholdRaceJoint PowerLayerExperiment
open LeftEWLayerLaw (Window)
open LeftEWLayerCondition (closePath)
open LeftEWLayerWindow LeftEWLayerJoint
open LeftEWLayerMax (pick pick_meas pick_coords pick_outside)
open Twopiece4GedProfilePath
open scoped LeftLayerKernel.Burr LeftEWLayerWindow

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a d R S : ℝ}
local notation "T" => Window d R S
local notation "U" => ClosedWindow d R S

noncomputable def hazMarks (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (n : ℕ) (w : Ω) :=
  LeftGammaRace.marks (hazardSample ha s) n w

theorem hazMarks_meas (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (n : ℕ) :
    AEMeasurable (hazMarks ha s n) P := LeftGammaRace.marks_measurable (hazardSample ha s) n

noncomputable def actualJoint (ha : 0<a) (hd : 0<d) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : (C(T,ℝ)×ℝ)×ℝ :=
  ((fittedPath ha hd s m n w,markFirst (hazMarks ha s n w)),markScore a (hazMarks ha s n w))

theorem actual_joint_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (actualJoint (R:=R) (S:=S) ha hd s m) atTop
      (fun z : (ℕ→ℝ)×ℝ ↦ (limitJointPath hd hR hS z.1,z.2)) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply limit_of_sub_tendstoInMeasure (sample_joint_limit ha s hd hR hS)
  · intro n
    exact ((fittedPath_meas ha hd s m n).prodMk ((markFirst_meas n).comp_aemeasurable (hazMarks_meas ha s n))).prodMk
      ((markScore_meas a n).comp_aemeasurable (hazMarks_meas ha s n))
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have H := tendstoInMeasure_iff_norm.mp (path_compare ha s m hm hd hR hS) ε hε
  apply H.congr
  intro n
  congr 1
  ext w
  simp only [actualJoint,sampleJointScore,markJointScore,hazMarks,mem_setOf_eq,Prod.mk_sub_mk,
    sub_self,sub_zero,Prod.norm_def,norm_zero,max_eq_left (norm_nonneg _)]

noncomputable def windowPick (ha : 0<a) (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : U :=
  pick hd hR hS (closePath (fittedPath ha hd s m n w),fitCoords s m n w)

theorem windowPick_meas (ha : 0<a) (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param) (n : ℕ) :
    AEMeasurable (windowPick ha hd hR hS s m n) P :=
  (pick_meas hd hR hS).comp_aemeasurable
    ((closePath_continuous.measurable.comp_aemeasurable (fittedPath_meas ha hd s m n)).prodMk
      (fitCoords_meas s m n))

theorem windowPick_max (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    {n : ℕ} (hn : 0<n) (w : Ω) (hf : fitEvent s m n w) :
    IsMaxOn (closePath (fittedPath ha hd s m n w)) univ (windowPick ha hd hR hS s m n w) := by
  by_cases h : fitCoords s m n w∈range (coords (d:=d) (R:=R) (S:=S))
  · obtain ⟨p,hp⟩ := h
    unfold windowPick
    rw [← hp,pick_coords]
    exact fit_max ha hn s m w hd hf hp
  · unfold windowPick
    rw [pick_outside hd hR hS _ _ h]
    exact selector_max _

theorem window_joint (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hd : 0<d) (hR : d≤R) (hS : 0≤S) :
    TendstoInDistribution (fun n w ↦ ((coords (windowPick ha hd hR hS s m n w),
      markFirst (hazMarks ha s n w)),markScore a (hazMarks ha s n w)))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ ((LeftEWLayerWindowFit.windowStat hd (hd.trans_le hR) hS z.1,z.1 0),z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply LeftEWLayerWindowFit.window_joint_of hd (hd.trans_le hR) hS _ _ (windowPick_meas ha hd hR hS s m)
    (actual_joint_limit ha s m hm hd (hd.trans_le hR) hS)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact measure_mono (fun w hw hf ↦ hw (windowPick_max ha s m hd hR hS hn w hf))

open LeftLayerGlobal (radius radius_half radius_pos radius_ge)
local notation "V" R => ClosedWindow (1/2:ℝ) (radius R) (8*radius R)

theorem finite_coords {n : ℕ} (hn : 0<n) (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (w : Ω) {L B : ℝ}
    (hf : fitEvent s m n w)
    (hw : ∀ q : PGW.Param,competitive hn (data s n w) q →
      (n:ℝ)*q.1⁻¹≤L ∧ q.1*(q.2.1-first hn (data s n w))≤B)
    (hD : drift hn (data s n w) (rate (m.estimate n w))≤2*(n:ℝ)*a)
    (R : ℝ) (hR : a*L≤radius R) (hB : B≤8*radius R) :
    ∃ p : V R,coords p=fitCoords s m n w := by
  let q := m.estimate n w
  let y := data s n w
  obtain ⟨hn',hq,hLUB⟩ := hf
  rcases hq with hq|hq
  · have hc : competitive hn y q := ⟨hq,fun A hA ↦ by
        have H := sharp_dominated hn y hLUB.1 hA
        have H' : sharp y A (first hn y)≤F (fun i : Fin n ↦ s.obs i w) q := by
          simpa [value,hq.1.ne'] using H
        change sharp y A (first hn y)≤F (fun i : Fin n ↦ s.obs i w) q
        exact H'⟩
    have hW := hw q hc
    have hb : 0<q.1 := hq.1
    let ell := (n:ℝ)*a/q.1
    let z := q.1*(q.2.1-first hn y)
    have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hell : 0<ell := div_pos (mul_pos hnR ha) hb
    have hqD := contact_width_lower hn y hc
    have hrate : rate q=q.1*q.2.2 := by simp [rate,hb.ne']
    change drift hn y (rate q)≤2*(n:ℝ)*a at hD
    rw [hrate] at hD
    have hlower : (1/2:ℝ)≤ell := by
      unfold ell
      apply (le_div_iff₀ hb).mpr
      linarith only [hqD,hD]
    have hupper : ell≤radius R := by
      calc
        ell = a*((n:ℝ)*q.1⁻¹) := by unfold ell; ring
        _ ≤ a*L := mul_le_mul_of_nonneg_left hW.1 ha.le
        _ ≤ _ := hR
    have hz : 0<z := mul_pos hb (contact_gain hn y hc).1
    refine ⟨Sum.inr (⟨ell,hlower,hupper⟩,⟨z,hz.le,hW.2.trans hB⟩),?_⟩
    have hM : first hn y=Threshold.sampleMin s n w := min_eq s hn w
    simp [coords,fitCoords,q,hb.ne',ell,z,hM]
  · exact ⟨Sum.inl (),by simp [coords,fitCoords,hq.1]⟩

noncomputable def fitJoint (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : LeftLayerFit.E :=
  ((fitCoords s m n w,markFirst (hazMarks ha s n w)),markScore a (hazMarks ha s n w))

theorem fitJoint_meas (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) : AEMeasurable (fitJoint ha s m n) P :=
  ((fitCoords_meas s m n).prodMk ((markFirst_meas n).comp_aemeasurable (hazMarks_meas ha s n))).prodMk
    ((markScore_meas a n).comp_aemeasurable (hazMarks_meas ha s n))

noncomputable def winFit (ha : 0<a) (R : ℝ) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : LeftLayerFit.E :=
  ((coords (windowPick ha (by norm_num : 0<(1/2:ℝ)) (radius_half R) (mul_nonneg (by norm_num : (0:ℝ)≤8) (radius_pos R).le) s m n w),
    markFirst (hazMarks ha s n w)),markScore a (hazMarks ha s n w))

theorem winFit_approx (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | fitJoint ha s m n w≠winFit ha R s m n w}≤ENNReal.ofReal ε := by
  intro ε hε
  let η := ENNReal.ofReal ε/2
  have hη : 0<η := ENNReal.div_pos (ENNReal.ofReal_pos.mpr hε).ne' (by norm_num)
  obtain ⟨L,hL,B,hB,hW⟩ := LeftPGWThresholdOffset.uniform_coords ha s η hη
  obtain ⟨δ,hδ,J,hJ,hdrift⟩ := LeftPGWThresholdDrift.drift_event ha s (e:=1) one_pos
  obtain ⟨G,hG,hnear⟩ := fit_rate_near ha s δ hδ
  let D (n : ℕ) := J n∩G n∩{w | fitEvent s m n w}
  have hD : Tendsto (fun n ↦ P (D n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hJ hG) hm
  filter_upwards [eventually_ge_atTop (max (a*L) B)] with R hR
  filter_upwards [hW,hD.eventually (Iio_mem_nhds hη),eventually_gt_atTop (0:ℕ)] with n hnW hnD hn
  let A := {w | ∃ q : PGW.Param,∃ hn : 0<n,competitive hn (data s n w) q ∧
    ((n:ℝ)*q.1⁻¹>L ∨ q.1*(q.2.1-first hn (data s n w))>B)}
  have hsub : {w | fitJoint ha s m n w≠winFit ha R s m n w}⊆A∪(D n)ᶜ := by
    intro w hw
    by_contra! H
    have hDw : w∈D n := by by_contra h; exact H (Or.inr h)
    have hf : fitEvent s m n w := hDw.2
    obtain ⟨hn',hq,hmax⟩ := hf
    have hk : 0<rate (m.estimate n w) := rate_positive hq
    have hK := (hnear n w hn hDw.1.2 _ hq hmax).2
    have hk' : rate (m.estimate n w)≤a+δ := by linarith [(abs_le.mp hK).2]
    have hDr := (hdrift n w hn hDw.1.1).2 _ hk hk'
    have hDr' : drift hn (data s n w) (rate (m.estimate n w))≤2*(n:ℝ)*a := by
      unfold drift data
      convert hDr using 1 <;> ring
    have hW' (q : PGW.Param) (hq : competitive hn (data s n w) q) :
        (n:ℝ)*q.1⁻¹≤L ∧ q.1*(q.2.1-first hn (data s n w))≤B :=
      ⟨le_of_not_gt fun h ↦ H (Or.inl ⟨q,hn,hq,Or.inl h⟩),
        le_of_not_gt fun h ↦ H (Or.inl ⟨q,hn,hq,Or.inr h⟩)⟩
    have h1 : a*L≤radius R := (le_max_left _ _).trans (hR.trans (radius_ge R))
    have h2 : B≤8*radius R := by
      have HH := (le_max_right (a*L) B).trans (hR.trans (radius_ge R))
      linarith [radius_pos R]
    obtain ⟨p,hp⟩ := finite_coords hn ha s m w hDw.2 hW' hDr' R h1 h2
    apply hw
    unfold fitJoint winFit windowPick
    rw [← hp,pick_coords]
  calc
    _ ≤ P (A∪(D n)ᶜ) := measure_mono hsub
    _ ≤ P A+P (D n)ᶜ := measure_union_le _ _
    _ ≤ η+η := (ENNReal.add_lt_add hnW hnD).le
    _ = ENNReal.ofReal ε := by
      unfold η
      rw [← ENNReal.add_div,← two_mul,mul_comm (2:ℝ≥0∞) _,
        ENNReal.mul_div_cancel_right (by norm_num : (2:ℝ≥0∞)≠0) (by norm_num : (2:ℝ≥0∞)≠∞)]

theorem fitJoint_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fitJoint ha s m) atTop LeftLayerFit.globalJoint
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply LeftLayerFit.global_joint_of LeftInvBurrPoisson.localized_ae _ (fitJoint_meas ha s m) (fun R ↦ winFit ha R s m) _ (winFit_approx ha s m hm)
  intro R hR
  exact window_joint ha s m hm (by norm_num) (radius_half R) (mul_nonneg (by norm_num) (radius_pos R).le)

#print axioms fitJoint_limit
#print axioms window_joint
end Asymptotics.LeftPGWThresholdJoint
