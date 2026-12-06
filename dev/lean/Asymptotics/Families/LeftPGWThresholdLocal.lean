module
public import Asymptotics.Families.LeftPGWThresholdDrift
import all UnivariateML.Family.PGWEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdLocal
open WeibullClan LeftPGWThresholdTruth LeftPGWThresholdLarge
open PowerLayerContactClearance
open UnivariateML.PGWEnvelope (thresholdProduct loss logistic softplus logistic_pos)
open Twopiece4GedProfilePath
local notation "sp" => GB2LayerCommon.softplus

noncomputable def F {n : ℕ} (y : Fin n→ℝ) (q : PGW.Param) := ∑ i,PGW.logChartDensity (y i) q
noncomputable def sharp {n : ℕ} (y : Fin n→ℝ) (A M : ℝ) := thresholdProduct y M A

theorem sharp_dominated {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {u : ℝ} (hu : u∈upperBounds (F y '' chartDomain)) {A : ℝ} (hA : 0<A) :
    sharp y A (first hn y)≤u := by
  obtain ⟨i,hi⟩ := first_witness hn y
  obtain ⟨b,c,v,hb,hc,_,_,_,hL⟩ :=
    UnivariateML.PGWEnvelope.threshold_contact_reachable (i:=i) (fun j ↦ hi ▸ first_le hn y j)
      hA (ρ:=1) ⟨one_pos,le_rfl⟩
  have H : Tendsto (fun t ↦ F y (b t,v t,c t)) atTop (𝓝 (sharp y A (first hn y))) := by
    apply (show Tendsto _ _ (𝓝 (sharp y A (first hn y))) from by simpa [sharp,hi] using hL).congr'
    filter_upwards [hb,hc] with t hb' hc'
    exact (pgw_log_sum (p:=(b t,v t,c t)) ⟨hb',hc'⟩ y).symm
  apply le_of_tendsto H
  filter_upwards [hb,hc] with t hb' hc'
  exact hu ⟨(b t,v t,c t),⟨hb',hc'⟩,rfl⟩

def competitive {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (q : PGW.Param) : Prop :=
  q∈chartDomain ∧ ∀ A>0,sharp y A (first hn y)≤F y q

theorem finite_competitive {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : PGW.Param}
    (hq : q∈chartDomain) (hm : IsMaxOn (F y) chartDomain q) : competitive hn y q :=
  ⟨hq,fun A hA ↦ sharp_dominated hn y (by rintro _ ⟨p,hp,rfl⟩; exact hm hp) hA⟩

theorem competitive_truth {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {a : ℝ} (ha : 0<a)
    (hy : ∀ i,0≤y i) {q : PGW.Param} (hq : competitive hn y q) :
    (∑ i,truthLog a (y i))≤F y q := by
  have hm : 0≤first hn y := by obtain ⟨j,hj⟩ := first_witness hn y; rw [hj]; exact hy j
  apply le_trans _ (hq.2 a ha)
  unfold sharp thresholdProduct
  apply Finset.sum_le_sum
  intro i _
  have H := hazardLoss_decreasing (mul_nonneg ha.le (sub_nonneg.mpr (first_le hn y i)))
    (mul_le_mul_of_nonneg_left (show y i-first hn y≤y i by linarith) ha.le)
  unfold truthLog loss hazardLoss at *
  linarith

theorem point_split (y : ℝ) {q : PGW.Param} (hq : q∈chartDomain) :
    PGW.logChartDensity y q=log (q.1*q.2.2)-sp (q.1*(q.2.1-y))+
      hazardLoss (q.2.2*sp (q.1*(y-q.2.1))) := by
  rw [point_eq y hq,log_mul (mul_pos hq.1 hq.2).ne' (logistic_pos _).ne']
  have he (z : ℝ) : log (logistic z)= -sp (-z) := by
    unfold logistic GB2LayerCommon.softplus
    rw [log_div (exp_pos z).ne' (by positivity),log_exp]
    have h := GB2LayerCommon.softplus_split z
    have h' := GB2LayerCommon.softplus_split (-z)
    have hE : max z 0-max (-z) 0=z := by rcases le_total 0 z with hz|hz <;> simp [max_eq_left,max_eq_right,hz,neg_nonpos.mpr,neg_nonneg.mpr]
    unfold GB2LayerCommon.softplus at h h'
    rw [abs_neg] at h'
    linarith
  rw [he,show -(q.1*(y-q.2.1))=q.1*(q.2.1-y) by ring]
  rfl

noncomputable def drift {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (A : ℝ) :=
  A*∑ i,(exp (A*(y i-first hn y))-1)

theorem contact_gain {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {q : PGW.Param} (hq : competitive hn y q) :
    0<q.2.1-first hn y ∧
      (∑ i,sp (q.1*(q.2.1-y i)))≤drift hn y (q.1*q.2.2)*(q.2.1-first hn y) := by
  let A := q.1*q.2.2
  let M := first hn y
  have hA : 0<A := mul_pos hq.1.1 hq.1.2
  have hwin := hq.2 A hA
  have hgap (i : Fin n) : hazardLoss (q.2.2*sp (q.1*(y i-q.2.1)))-hazardLoss (A*(y i-M))≤
      A*max (q.2.1-M) 0*(exp (A*(y i-M))-1) := by
    have H := hazard_contact_gap hq.1.1 hA (first_le hn y i) q.2.1
    have he : A/q.1=q.2.2 := by unfold A; field_simp [hq.1.1.ne']
    rwa [he] at H
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hgap i)
  simp only [Finset.sum_sub_distrib,← Finset.mul_sum] at H
  unfold F sharp thresholdProduct at hwin
  simp_rw [point_split _ hq.1] at hwin
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib] at hwin
  change (∑ i,log A)+∑ i,hazardLoss (A*(y i-M))≤
    ((∑ i,log A)-∑ i,sp (q.1*(q.2.1-y i)))+∑ i,hazardLoss (q.2.2*sp (q.1*(y i-q.2.1))) at hwin
  have hp : 0<∑ i,sp (q.1*(q.2.1-y i)) :=
    Finset.sum_pos (fun i _ ↦ (le_max_right _ _).trans_lt (softplus_contact _)) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hv : 0<q.2.1-M := by
    by_contra! hv
    rw [max_eq_right hv,mul_zero,zero_mul] at H
    linarith
  rw [max_eq_left hv.le] at H
  refine ⟨hv,?_⟩
  unfold drift
  change _ ≤ A*(∑ i,(exp (A*(y i-M))-1))* (q.2.1-M)
  rw [Finset.sum_sub_distrib]
  nlinarith only [hwin,H]

theorem contact_width_lower {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : PGW.Param}
    (hq : competitive hn y q) :
    q.1<drift hn y (q.1*q.2.2) := by
  obtain ⟨hv,hs⟩ := contact_gain hn y hq
  obtain ⟨j,hj⟩ := first_witness hn y
  have H : q.1*(q.2.1-first hn y)<∑ i,sp (q.1*(q.2.1-y i)) := by
    rw [hj]
    exact ((le_max_left _ _).trans_lt (softplus_contact _)).trans_le
      (Finset.single_le_sum (f:=fun i ↦ sp (q.1*(q.2.1-y i))) (fun i _ ↦ (le_max_right _ _).trans (softplus_contact _).le) (Finset.mem_univ j))
  apply lt_of_mul_lt_mul_right (H.trans_le hs) hv.le

#print axioms contact_width_lower
#print axioms sharp_dominated
end Asymptotics.LeftPGWThresholdLocal
