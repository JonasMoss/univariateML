module
public import Asymptotics.Families.LeftInvBurrRate
public import Asymptotics.Families.Disc2BurrCollar
public import Asymptotics.Families.LeftEWLayerReported

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrLocal
open Burr (Chart domain logDensity)
open LeftInvBurrRate Twopiece4GedProfilePath
local notation "sp" => UnivariateML.BurrHeld.softplus
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def F {n : ℕ} (y : Fin n→ℝ) (q : Chart) := ∑ i,logDensity (y i) q
noncomputable def sharp {n : ℕ} (y : Fin n→ℝ) (A M : ℝ) := ∑ i,(log A-A*(y i-M))

theorem sharp_dominated {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {u : ℝ} (hu : u∈upperBounds (F y '' domain)) {A M : ℝ}
    (hA : 0<A) (hM : ∀ i,M≤y i) : sharp y A M≤u := by
  have hV (v : ℝ) (hv : v<M) : sharp y A v≤u := by
    have H (i : Fin n) : Tendsto (fun w : ℝ ↦ logDensity (y i) (BurrParetoEdge.chart A v w))
        (𝓝[>] 0) (𝓝 (log A-A*(y i-v))) := by
      have hd : 0<y i-v := sub_pos.mpr (hv.trans_le (hM i))
      have hE : Tendsto (fun w : ℝ ↦ exp ((v-y i)/w)) (𝓝[>] 0) (𝓝 0) := by
        apply tendsto_exp_atBot.comp
        have h := tendsto_inv_nhdsGT_zero.const_mul_atTop hd
        have H := tendsto_neg_atTop_atBot.comp h
        apply H.congr
        intro w
        simp only [Function.comp_apply,div_eq_mul_inv]
        ring
      have hs : Tendsto (fun w : ℝ ↦ sp ((v-y i)/w)) (𝓝[>] 0) (𝓝 0) := by
        apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
          (Eventually.of_forall fun _ ↦ BurrParetoEdge.softplus_nonneg _) (Eventually.of_forall fun _ ↦ BurrParetoEdge.softplus_le_exp _)
      have hc : Tendsto (fun w : ℝ ↦ 1+A*w) (𝓝[>] 0) (𝓝 1) := by
        have h : Continuous (fun w : ℝ ↦ 1+A*w) := by fun_prop
        simpa using (h.continuousAt.tendsto (x:=0)).mono_left nhdsWithin_le_nhds
      have h := (hc.mul hs).const_sub (log A-A*(y i-v))
      simp only [mul_zero,sub_zero] at h
      refine h.congr' ?_
      filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with w hw
      exact (BurrParetoEdge.logDensity_eq hA hw _).symm
    apply le_of_tendsto (tendsto_finsetSum Finset.univ fun i _ ↦ H i)
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with w hw
    exact hu ⟨BurrParetoEdge.chart A v w,BurrParetoEdge.chart_mem hA hw,rfl⟩
  have hc : Continuous (sharp y A) := by unfold sharp; fun_prop
  apply le_of_tendsto (hc.continuousAt.tendsto.mono_left (nhdsWithin_le_nhds (s:=Iio M)))
  filter_upwards [self_mem_nhdsWithin] with v hv
  exact hV v hv

def competitive {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (q : Chart) : Prop :=
  q∈domain ∧ ∀ A>0,sharp y A (first hn y)≤F y q

theorem finite_competitive {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : Chart}
    (hq : q∈domain) (hmax : IsMaxOn (F y) domain q) : competitive hn y q :=
  ⟨hq,fun A hA ↦ sharp_dominated hn y (by rintro _ ⟨p,hp,rfl⟩; exact hmax hp) hA (first_le hn y)⟩

theorem exact_increment {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : Chart} (hq : q∈domain) :
    let A := q.1*q.2.1
    let M := first hn y
    let w := q.2.1⁻¹
    F y q-sharp y A M=(n:ℝ)*A*(q.2.2-M)-
      (1+A*w)*∑ i,sp (((q.2.2-M)-(y i-M))/w) := by
  dsimp only
  unfold F sharp
  simp_rw [split hq,show ∀ z,GB2LayerCommon.softplus z=sp z from fun _ ↦ rfl]
  have he (i : Fin n) : q.2.1*(q.2.2-y i)=((q.2.2-first hn y)-(y i-first hn y))/q.2.1⁻¹ := by rw [div_inv_eq_mul]; ring
  rw [show q.1*q.2.1*q.2.1⁻¹=q.1 by rw [mul_assoc,mul_inv_cancel₀ hq.2.1.ne',mul_one]]
  simp_rw [he]
  simp only [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

theorem contact_offset {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : Chart}
    (hq : competitive hn y q) :
    let z := q.2.1*(q.2.2-first hn y)
    0<z ∧ 1<(n:ℝ)*q.1 := by
  dsimp only
  let A := q.1*q.2.1
  let M := first hn y
  let z := q.2.1*(q.2.2-M)
  have hA : 0<A := mul_pos hq.1.1 hq.1.2.1
  have hwin := hq.2 A hA
  have H := exact_increment hn y hq.1
  dsimp only at H
  have hE : 0≤(n:ℝ)*q.1*z-(1+q.1)*∑ i,sp (q.2.1*(q.2.2-y i)) := by
    have he (i : Fin n) : ((q.2.2-M)-(y i-M))/q.2.1⁻¹=q.2.1*(q.2.2-y i) := by rw [div_inv_eq_mul]; ring
    rw [show q.1*q.2.1*q.2.1⁻¹=q.1 by rw [mul_assoc,mul_inv_cancel₀ hq.1.2.1.ne',mul_one]] at H
    have he' (i : Fin n) : ((q.2.2-first hn y)-(y i-first hn y))/q.2.1⁻¹=q.2.1*(q.2.2-y i) := he i
    simp_rw [he'] at H
    apply sub_nonneg.mpr
    change sharp y A M≤F y q at hwin
    have heq : (n:ℝ)*A*(q.2.2-M)=(n:ℝ)*q.1*z := by unfold A z; ring
    rw [show (n:ℝ)*(q.1*q.2.1)*(q.2.2-first hn y)=(n:ℝ)*q.1*z from heq] at H
    linarith only [H,hwin]
  obtain ⟨j,hj⟩ := first_witness hn y
  have hs : sp z≤∑ i,sp (q.2.1*(q.2.2-y i)) := by
    unfold z M
    rw [hj]
    exact Finset.single_le_sum (f:=fun i ↦ sp (q.2.1*(q.2.2-y i))) (fun i _ ↦ BurrParetoEdge.softplus_nonneg _) (Finset.mem_univ j)
  have hp : max z 0<sp z := PowerLayerContactClearance.softplus_contact z
  have hN : 0<sp z := (le_max_right _ _).trans_lt hp
  have hk : 0<q.1 := hq.1.1
  have hsum : sp z≤(1+q.1)*∑ i,sp (q.2.1*(q.2.2-y i)) :=
    hs.trans (le_mul_of_one_le_left (Finset.sum_nonneg (fun i _ ↦ BurrParetoEdge.softplus_nonneg _)) (by linarith))
  have h : sp z≤(n:ℝ)*q.1*z := by linarith only [hE,hsum]
  have hz : 0<z := by
    by_contra! hbad
    have H := mul_nonpos_of_nonneg_of_nonpos (mul_nonneg (Nat.cast_nonneg n) hk.le) hbad
    linarith
  refine ⟨hz,?_⟩
  by_contra! hh
  have hB := mul_le_mul_of_nonneg_right hh hz.le
  have hZ := (le_max_left z 0).trans_lt hp
  nlinarith only [h,hB,hZ]

#print axioms contact_offset
end Asymptotics.LeftInvBurrLocal
