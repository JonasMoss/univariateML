module
public import Asymptotics.Families.LeftPGWThresholdDriftError
import all UnivariateML.Family.PGWEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdPath
open LeftPGWThresholdWindowError LeftPGWThresholdLocal PowerLayerContactClearance
open LeftEWLayerLaw LeftEWLayerSample Twopiece4GedProfilePath WeibullClan
open PowerLayerExperiment LeftPGWThresholdBulk LeftPGWThresholdRaceJoint
open scoped LeftLayerKernel.Burr
local notation "sp" => GB2LayerCommon.softplus

noncomputable def contGain {n : ℕ} (hn : 0<n) (a : ℝ) (y : Fin n→ℝ) (k ell z : ℝ) :=
  let b := (n:ℝ)*a/ell
  ∑ i, (-sp (z-b*(y i-first hn y))+
    hazardLoss (k/b*sp (b*(y i-first hn y)-z))-hazardLoss (k*(y i-first hn y)))

theorem contGain_eq {n : ℕ} (hn : 0<n) {a k ell : ℝ} (ha : 0<a) (hk : 0<k) (hl : 0<ell)
    (y : Fin n→ℝ) (z : ℝ) : contGain hn a y k ell z=gain hn a y k ell z := by
  let b := (n:ℝ)*a/ell
  have hb : 0<b := by unfold b; positivity
  let q : PGW.Param := (b,first hn y+z/b,k/b)
  have hq : q∈chartDomain := ⟨hb,div_pos hk hb⟩
  unfold gain F sharp UnivariateML.PGWEnvelope.thresholdProduct contGain
  change _=(∑ i,PGW.logChartDensity (y i) q)-∑ i,(log k+UnivariateML.PGWEnvelope.loss (k*(y i-first hn y)))
  rw [← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [point_split _ hq]
  dsimp [q]
  rw [show b*(k/b)=k by field_simp [hb.ne'],
      show b*(first hn y+z/b-y i)=z-b*(y i-first hn y) by field_simp [hb.ne']; ring,
      show b*(y i-(first hn y+z/b))=b*(y i-first hn y)-z by field_simp [hb.ne']; ring]
  unfold hazardLoss UnivariateML.PGWEnvelope.loss
  ring

variable {a d R S : ℝ}
local notation "T" => Window d R S

theorem sp_cont : Continuous sp := by unfold GB2LayerCommon.softplus; exact (continuous_const.add continuous_exp).log (fun x ↦ (add_pos one_pos (exp_pos x)).ne')
theorem hazardLoss_cont : Continuous hazardLoss := by unfold hazardLoss; fun_prop

theorem uncurried_cont {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (hd : 0<d) :
    Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ contGain hn a p.1.1 p.1.2 p.2.1 p.2.2) := by
  unfold contGain
  have hE : Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ (p.2.1:ℝ)) :=
    continuous_subtype_val.comp continuous_snd.fst
  have hZ : Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ (p.2.2:ℝ)) :=
    continuous_subtype_val.comp continuous_snd.snd
  have hB : Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ (n:ℝ)*a/(p.2.1:ℝ)) :=
    continuous_const.div hE (fun p ↦ (hd.trans_le p.2.1.prop.1).ne')
  have hK : Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ p.1.2/((n:ℝ)*a/(p.2.1:ℝ))) :=
    continuous_fst.snd.div hB (fun p ↦ (div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) (hd.trans_le p.2.1.prop.1)).ne')
  have hM : Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ first hn p.1.1) :=
    (first_continuous hn).comp continuous_fst.fst
  apply continuous_finsetSum
  intro i _
  have hY : Continuous (fun p : ((Fin n→ℝ)×ℝ)×T ↦ p.1.1 i-first hn p.1.1) :=
    ((continuous_apply i).comp continuous_fst.fst).sub hM
  exact (((sp_cont.comp (hZ.sub (hB.mul hY))).neg).add
    (hazardLoss_cont.comp (hK.mul (sp_cont.comp ((hB.mul hY).sub hZ))))).sub
    (hazardLoss_cont.comp (continuous_fst.snd.mul hY))

theorem curried_cont {n : ℕ} (hn : 0<n) (ha : 0<a) (hd : 0<d)
    (y : Fin n→ℝ) (k : ℝ) :
    Continuous (fun p : T ↦ contGain hn a y k p.1 p.2) := by
  let f : T → ((Fin n→ℝ)×ℝ)×T := fun p ↦ ((y,k),p)
  have hf : Continuous f := continuous_const.prodMk continuous_id
  have h := (uncurried_cont (R:=R) (S:=S) hn ha hd).comp hf
  exact h

noncomputable def gainPath (ha : 0<a) (hd : 0<d) (n : ℕ) (y : Fin n→ℝ) (k : ℝ) : C(T,ℝ) :=
  if hn : 0<n then ⟨fun p ↦ contGain hn a y k p.1 p.2,curried_cont hn ha hd y k⟩ else 0

theorem path_meas (ha : 0<a) (hd : 0<d) (n : ℕ) :
    Measurable (fun p : (Fin n→ℝ)×ℝ ↦ gainPath (R:=R) (S:=S) ha hd n p.1 p.2) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro p
  by_cases hn : 0<n
  · simp only [gainPath,dite_eq_left hn,ContinuousMap.coe_mk]
    let f : ((Fin n→ℝ)×ℝ) → ((Fin n→ℝ)×ℝ)×T := fun x ↦ (x,p)
    have hf : Continuous f := continuous_id.prodMk continuous_const
    have H := (uncurried_cont (R:=R) (S:=S) hn ha hd).comp hf
    exact H.measurable
  · simp [gainPath,hn]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def data (s : IIDSample P (conditionalLaw a)) (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w

theorem data_meas (s : IIDSample P (conditionalLaw a)) (n : ℕ) : AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable

noncomputable def fittedPath (ha : 0<a) (hd : 0<d) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : C(T,ℝ) :=
  gainPath (R:=R) (S:=S) ha hd n (data s n w) (rate (m.estimate n w))

set_option linter.unusedSectionVars false in
set_option linter.unusedVariables false in
theorem fittedPath_meas (ha : 0<a) (hd : 0<d) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) : AEMeasurable (fittedPath (R:=R) (S:=S) ha hd s m n) P := by
  unfold fittedPath
  let f : Ω → (Fin n→ℝ)×ℝ := fun w ↦ (data s n w,rate (m.estimate n w))
  have hf : AEMeasurable f P := (data_meas s n).prodMk (rate_meas.comp (m.measurable_estimate n)).aemeasurable
  let g : (Fin n→ℝ)×ℝ → C(T,ℝ) := fun p ↦ gainPath ha hd n p.1 p.2
  have hg : Measurable g := path_meas (R:=R) (S:=S) ha hd n
  change AEMeasurable (g ∘ f) P
  exact hg.comp_aemeasurable hf

#print axioms contGain_eq
#print axioms fittedPath_meas
end Asymptotics.LeftPGWThresholdPath
