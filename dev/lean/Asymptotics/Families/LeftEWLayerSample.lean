module
public import Asymptotics.Families.LeftEWLayerProcess

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEWLayerSample
open Twopiece4GedRaceConvergence Twopiece4GedProfilePath Twopiece4ExponentialRace
open Twopiece4UniformSoftmin LeftLayerRace LeftEWLayerProcess

section Generic
open LeftLayerKernel LayerKernel
variable [LayerKernel]

noncomputable def markSum (K : ℝ→ℝ) {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (p : ℝ×ℝ) :=
  ∑ i,K (exp (p.2+(first hn x-x i)/p.1))

theorem markSum_race (K : ℝ→ℝ) {n : ℕ} (hn : 0<n) (x : ℕ→ℝ)
    (hx : ∀ i,0<x i) (p : ℝ×ℝ) (hp : 0<p.1) :
    markSum K hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val)) p =
      K (exp p.2)+transformedTail K n x p := by
  cases n with
  | zero => omega
  | succ n =>
    unfold markSum transformedTail
    rw [first_race hn x hx,Fin.sum_univ_succ]
    have h0 : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0=x 0 := by
      simp only [arrivals,Fin.cons_zero,Fin.val_zero,show (↑(n+1):ℝ)*(1/(↑(n+1):ℝ))=1 by field_simp,div_one]
    rw [h0,sub_self,zero_div,add_zero]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj',raceTerm,ite_eq_left (Nat.succ_lt_succ hj'),heat,ite_eq_right hp.ne']
    change K (exp (p.2+(x 0-arrivals (n+1) (1/(n+1:ℕ)) (fun j ↦ x j.val) ⟨j+1,Nat.succ_lt_succ hj'⟩)/p.1)) = _
    rw [actual_gap hn x j (Nat.succ_lt_succ hj'), ← exp_add]
    congr 2
    ring

noncomputable def markGain {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (r : ℝ) (p : ℝ×ℝ) :=
  r*p.1*p.2-markSum loss hn x p+(r*p.1/n)*markSum err hn x p

theorem markGain_race {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (hx : ∀ i,0<x i)
    (r : ℝ) (p : ℝ×ℝ) (hp : 0<p.1) :
    markGain hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val)) r p=raceGain n x r p := by
  unfold markGain raceGain
  rw [markSum_race loss hn x hx p hp,markSum_race err hn x hx p hp]
  ring

end Generic

open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.EW
open LeftEWPowerTight WeibullClan

theorem exact_gain {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {a : ℝ} (ha : 0<a)
    {q : ExpWeibull.Param} (hq : q∈chartDomain) :
    let A := q.1*q.2.2
    let M := contact y
    let p := ((n:ℝ)*a/q.1,q.1*(M-q.2.1))
    F y q-sharp y A M =
      markGain hn (fun i ↦ -(n:ℝ)*a*y i) (A/a) p := by
  dsimp only
  have hnR : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have hb := hq.1
  have hs : first hn (fun i ↦ -(n:ℝ)*a*y i) = -(n:ℝ)*a*contact y := by
    obtain ⟨j,hj⟩ := maxObs_attained hn y
    unfold contact
    rw [← hj]
    exact first_eq hn _ (fun i ↦ by
      change -(n:ℝ)*a*y j≤ -(n:ℝ)*a*y i
      have H := le_maxObs y i
      rw [← hj] at H
      nlinarith only [mul_le_mul_of_nonpos_left H (show -(n:ℝ)*a≤0 from mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hnR.le) ha.le)])
  have he (i : Fin n) :
      q.1*(contact y-q.2.1)+(first hn (fun i ↦ -(n:ℝ)*a*y i)-(-(n:ℝ)*a*y i))/((n:ℝ)*a/q.1)
      = q.1*(y i-q.2.1) := by
    rw [hs]
    field_simp [ha.ne',hnR.ne',hb.ne']
    ring
  unfold markGain markSum
  simp_rw [he]
  unfold F sharp
  simp_rw [loss_identity _ hq, LayerKernel.loss,ew_loss, max_eq_left (exp_pos _).le,LayerKernel.err,ew_err,ite_eq_left (exp_pos _)]
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  field_simp [ha.ne',hnR.ne',hb.ne']
  ring

#print axioms exact_gain
#print axioms markGain_race
end Asymptotics.LeftEWLayerSample
