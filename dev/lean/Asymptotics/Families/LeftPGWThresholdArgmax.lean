module
public import Asymptotics.Families.LeftPGWThresholdProcess

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdArgmax
open LeftPGWThresholdPath LeftPGWThresholdProcess LeftPGWThresholdWindowError LeftPGWThresholdRaceJoint
open LeftPGWThresholdFitRate LeftPGWThresholdLocal LeftPGWThresholdSelect LeftPGWThresholdBulk
open LeftPGWThresholdHazard PowerLayerExperiment WeibullClan
open LeftEWLayerLaw (Window)
open LeftEWLayerCondition (closePath)
open LeftEWLayerWindow LeftEWLayerJoint
open LeftEWLayerMax (pick pick_meas pick_coords pick_outside)
open Twopiece4GedProfilePath
open scoped LeftLayerKernel.Burr LeftEWLayerWindow

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a d R S : ℝ}
local notation "T" => Window d R S
local notation "U" => ClosedWindow d R S

noncomputable def fitCoords (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (n : ℕ) (w : Ω) : ℝ×ℝ :=
  let q := m.estimate n w
  if q.1=0 then (0,0) else ((n:ℝ)*a/q.1,q.1*(q.2.1-Threshold.sampleMin s n w))

theorem fitCoords_meas (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (n : ℕ) : AEMeasurable (fitCoords s m n) P := by
  have hq : AEMeasurable (m.estimate n) P := (m.measurable_estimate n).aemeasurable
  have hc : AEMeasurable (Threshold.sampleMin s n) P := Threshold.aemeasurable_sampleMin s n
  let f (z : PGW.Param×ℝ) : ℝ×ℝ :=
    if z.1.1=0 then (0,0) else ((n:ℝ)*a/z.1.1,z.1.1*(z.1.2.1-z.2))
  have hf : Measurable f := measurable_const.ite (measurableSet_eq_fun measurable_fst.fst measurable_const)
    ((measurable_const.div measurable_fst.fst).prodMk
      (measurable_fst.fst.mul (measurable_fst.snd.fst.sub measurable_snd)))
  exact hf.comp_aemeasurable (hq.prodMk hc)

theorem rate_positive {n : ℕ} {hn : 0<n} {y : Fin n→ℝ} {q : PGW.Param}
    (hq : closedDomain hn y q) : 0<rate q := by
  rcases hq with h|h
  · simpa [rate,h.1.ne'] using mul_pos h.1 h.2
  · simpa [rate,h.1] using h.2.2

theorem actual_value (ha : 0<a) {n : ℕ} (hn : 0<n)
    (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param) (w : Ω)
    (hd : 0<d) (hf : fitEvent s m n w) {p : U} (hp : coords p=fitCoords s m n w) :
    closePath (fittedPath ha hd s m n w) p =
      value (data s n w) (m.estimate n w)-
      sharp (data s n w) (rate (m.estimate n w)) (first hn (data s n w)) := by
  let q := m.estimate n w
  let y := data s n w
  obtain ⟨hn',hq,hL⟩ := hf
  have hM : first hn y=Threshold.sampleMin s n w := min_eq s hn w
  rcases hq with hq|hq
  · have hb : 0<q.1 := hq.1
    rcases p with u|p
    · have h : (n:ℝ)*a/q.1=0 := by
        have H := congrArg Prod.fst hp
        simpa [fitCoords,q,hb.ne',coords] using H.symm
      exact False.elim ((div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hb).ne' h)
    · have hp' : ((p.1:ℝ),(p.2:ℝ))=((n:ℝ)*a/q.1,q.1*(q.2.1-first hn y)) := by
        rw [hM]
        simpa [fitCoords,q,hb.ne',coords] using hp
      have hA : 0<rate q := rate_positive (Or.inl hq : closedDomain hn y q)
      simp only [closePath,ContinuousMap.coe_mk,Sum.elim_inr,fittedPath,gainPath,dite_eq_left hn]
      change contGain hn a y (rate q) p.1 p.2=value y q-sharp y (rate q) (first hn y)
      rw [contGain_eq hn ha hA (hd.trans_le p.1.prop.1)]
      have hW : (p.1:ℝ)=(n:ℝ)*a/q.1 := congrArg Prod.fst hp'
      have hZ : (p.2:ℝ)=q.1*(q.2.1-first hn y) := congrArg Prod.snd hp'
      simp only [gain,hW,hZ,rate,value,hb.ne',ite_false]
      have hb' : (n:ℝ)*a/((n:ℝ)*a/q.1)=q.1 := by
        have hnR : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
        field_simp [ha.ne',hnR,hb.ne']
      rw [hb',mul_div_cancel_left₀ _ hb.ne',mul_div_cancel_left₀ _ hb.ne']
      congr 1
      congr 1
      rw [show first hn y+(q.2.1-first hn y)=q.2.1 by ring]
  · have h0 : fitCoords s m n w=(0,0) := by simp [fitCoords,q,hq.1]
    cases p with
    | inl u =>
      change 0=value y q-sharp y (rate q) (first hn y)
      have hq0 : q.1=0 := hq.1
      have hqM : q.2.1=first hn y := hq.2.1
      simp [value,rate,hq0,hqM]
    | inr p =>
      have H := congrArg Prod.fst (hp.trans h0)
      exact False.elim ((hd.trans_le p.1.prop.1).ne' H)

theorem fit_max (ha : 0<a) {n : ℕ} (hn : 0<n)
    (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param) (w : Ω)
    (hd : 0<d) (hf : fitEvent s m n w) {p : U} (hp : coords p=fitCoords s m n w) :
    IsMaxOn (closePath (fittedPath ha hd s m n w)) univ p := by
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
    exact sub_nonneg.mpr (sharp_dominated hn y hLub.1 hA)
  | inr t =>
    let b := (n:ℝ)*a/(t.1:ℝ)
    have hb : 0<b := div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) (hd.trans_le t.1.prop.1)
    let p' : PGW.Param := (b,first hn y+(t.2:ℝ)/b,A/b)
    have hp' : p'∈chartDomain := ⟨hb,div_pos hA hb⟩
    have hv := hLub.1 ⟨p',hp',rfl⟩
    simp only [closePath,ContinuousMap.coe_mk,Sum.elim_inr,fittedPath,gainPath,dite_eq_left hn]
    change contGain hn a y A t.1 t.2≤value y q-sharp y A (first hn y)
    rw [contGain_eq hn ha hA (hd.trans_le t.1.prop.1)]
    change F y p'-sharp y A (first hn y)≤value y q-sharp y A (first hn y)
    exact sub_le_sub_right hv _

#print axioms actual_value
#print axioms fit_max
end Asymptotics.LeftPGWThresholdArgmax
