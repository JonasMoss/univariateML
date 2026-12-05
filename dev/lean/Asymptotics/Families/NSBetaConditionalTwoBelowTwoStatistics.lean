module

public import Asymptotics.Families.NSBetaConditionalStatisticsBelowTwo
public import Asymptotics.Families.NSBetaConditionalJointFit
import all UnivariateML.Family.Endpoint
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaConditionalTwoBelowTwoStatistics
open NSBetaConditionalStatistics
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def reflect {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) : IIDSample P (betaMeasure b a) :=
  NSBetaJoint.betaMeasure_reflect ha hb ▸ Threshold.mapSample s (fun x ↦ 1-x) (by fun_prop)

theorem reflect_obs {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (betaMeasure a b))
    (i : ℕ) (w : Ω) : (reflect ha hb s).obs i w=1-s.obs i w :=
  SupportEdge.transport_obs (NSBetaJoint.betaMeasure_reflect ha hb) _ i w

noncomputable def width {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  1-Threshold.sampleMin s n w-Threshold.sampleMin (reflect ha hb s) n w

noncomputable def leftSum {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  (∑ i : Fin n,log (s.obs i w-Threshold.sampleMin s n w))-((n:ℝ)-1)*log (width ha hb s n w)

noncomputable def rightSum {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  (∑ i : Fin n,log ((reflect ha hb s).obs i w-Threshold.sampleMin (reflect ha hb s) n w))-
    ((n:ℝ)-1)*log (width ha hb s n w)

theorem width_measurable {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (betaMeasure a b)) (n : ℕ) :
    AEMeasurable (width ha hb s n) P :=
  ((Threshold.aemeasurable_sampleMin s n).const_sub 1).sub
    (Threshold.aemeasurable_sampleMin (reflect ha hb s) n)

theorem leftSum_measurable {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (betaMeasure a b)) (n : ℕ) :
    AEMeasurable (leftSum ha hb s n) P :=
  (Finset.aemeasurable_fun_sum (Finset.univ : Finset (Fin n)) fun i _ ↦ ((s.law i).aemeasurable.sub
    (Threshold.aemeasurable_sampleMin s n)).log).sub ((width_measurable ha hb s n).log.const_mul _)

theorem rightSum_measurable {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (betaMeasure a b)) (n : ℕ) :
    AEMeasurable (rightSum ha hb s n) P :=
  (Finset.aemeasurable_fun_sum (Finset.univ : Finset (Fin n)) fun i _ ↦ (((reflect ha hb s).law i).aemeasurable.sub
    (Threshold.aemeasurable_sampleMin (reflect ha hb s) n)).log).sub ((width_measurable ha hb s n).log.const_mul _)

theorem widthLog_negligible {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2) (hb2 : b<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*log (width ha hb s n w)) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (betaMeasure a b) := isProbabilityMeasureBeta ha hb
  let : IsProbabilityMeasure (betaMeasure b a) := isProbabilityMeasureBeta hb ha
  let m (n : ℕ) (w : Ω) := Threshold.sampleMin s n w+Threshold.sampleMin (reflect ha hb s) n w
  have H := add_zero_limit
    (SupportExtremePlugIn.minimum_rootN_negligible (NSBetaEdge.edge ha hb).1 ha2 s)
    (SupportExtremePlugIn.minimum_rootN_negligible (NSBetaEdge.edge hb ha).1 hb2 (reflect ha hb s))
  have H' : TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*m n w) atTop (fun _ ↦ 0) := by
    apply H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) EventuallyEq.rfl
    unfold m
    ring
  rw [tendstoInMeasure_iff_norm] at H' ⊢
  intro ε hε
  have HH := H' (min (ε/2) 1) (lt_min (by positivity) one_pos)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds HH
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop 2)] with n hn
  apply measure_mono
  intro w hw
  change ε≤‖sqrt (n:ℝ)*log (width ha hb s n w)-0‖ at hw
  rw [show width ha hb s n w=1-m n w by unfold width m; ring] at hw
  change min (ε/2) 1≤‖sqrt (n:ℝ)*m n w-0‖
  by_contra! h
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at h hw
  have hm : |-(m n w)|≤1/2 := by
    rw [abs_neg]
    by_contra! hh
    have H := mul_lt_mul_of_pos_left hh (show 0<sqrt (n:ℝ) by linarith)
    linarith [min_le_right (ε/2) (1:ℝ)]
  have H := NSBetaMixedContrast.log_shift_bound (x:=1) one_pos hm
  rw [log_one,sub_zero,div_one,abs_neg] at H
  have hh := mul_le_mul_of_nonneg_left H (sqrt_nonneg (n:ℝ))
  rw [← sub_eq_add_neg] at hh
  nlinarith [min_le_left (ε/2) (1:ℝ)]

theorem width_term_negligible {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2) (hb2 : b<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*((n:ℝ)-1)*log (width ha hb s n w))
      atTop (fun _ ↦ 0) := by
  have H := widthLog_negligible ha hb ha2 hb2 s
  rw [tendstoInMeasure_iff_norm] at H ⊢
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (H ε hε)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hn' : (1:ℝ)≤n := by exact_mod_cast hn
  have hc : 0≤(sqrt (n:ℝ))⁻¹*((n:ℝ)-1) := by positivity
  have hc' : (sqrt (n:ℝ))⁻¹*((n:ℝ)-1)≤sqrt (n:ℝ) := by
    rw [inv_mul_eq_div]
    apply (div_le_iff₀ hs).mpr
    rw [← pow_two,sq_sqrt (Nat.cast_nonneg n)]
    linarith
  change ε≤‖(sqrt (n:ℝ))⁻¹*((n:ℝ)-1)*log (width ha hb s n w)-0‖ at hw
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg hc] at hw
  change ε≤‖sqrt (n:ℝ)*log (width ha hb s n w)-0‖
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg hs.le]
  exact hw.trans (mul_le_mul_of_nonneg_right hc' (abs_nonneg _))

/-- The shifted left log statistic is asymptotically unchanged if its
edge is subunit and the opposite extreme is negligible at root-n scale. -/
theorem left_error {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha1 : a<2) (hb2 : b<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*
      (leftSum ha hb s n w-∑ i : Fin n,log (s.obs i w))) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (betaMeasure a b) := isProbabilityMeasureBeta ha hb
  have he := NSBetaEdge.edge ha hb
  have hmin := SupportConditionalLog.deleted_min_log_negligible he.1 s
    ((Beta.beta_ae_interior a b).mono fun _ h ↦ h.2.le)
  have H := add_zero_limit (add_zero_limit (NSBetaConditionalStatisticsBelowTwo.leftShift_negligible ha hb ha1 s)
    (neg_zero_limit hmin)) (neg_zero_limit (width_term_negligible ha hb (by linarith) hb2 s))
  apply H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) EventuallyEq.rfl
  unfold leftSum
  ring

theorem right_error {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2) (hb1 : b<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*
      (rightSum ha hb s n w-∑ i : Fin n,log (1-s.obs i w))) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (betaMeasure b a) := isProbabilityMeasureBeta hb ha
  have he := NSBetaEdge.edge hb ha
  let t := reflect ha hb s
  have hmin := SupportConditionalLog.deleted_min_log_negligible he.1 t
    ((Beta.beta_ae_interior b a).mono fun _ h ↦ h.2.le)
  have H := add_zero_limit (add_zero_limit (NSBetaConditionalStatisticsBelowTwo.leftShift_negligible hb ha hb1 t)
    (neg_zero_limit hmin)) (neg_zero_limit (width_term_negligible ha hb ha2 (by linarith) s))
  apply H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) EventuallyEq.rfl
  unfold rightSum
  dsimp [t]
  simp_rw [reflect_obs ha hb s]
  ring



/-- The unique two extremes are distinct once the sample contains at
least two observations. Work in the original normalized data chart. -/
theorem sample_good {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) {n : ℕ} (hn : 1<n) :
    ∀ᵐ w ∂P,∃ j k : Fin n,j≠k ∧ s.obs j w=Threshold.sampleMin s n w ∧
      s.obs k w=1-Threshold.sampleMin (reflect ha hb s) n w ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
      (∀ i : Fin n,i≠k → s.obs i w<1-Threshold.sampleMin (reflect ha hb s) n w) := by
  have hn' : 0<n := by omega
  filter_upwards [NSBetaConditionalFit.beta_sample_good s hn',
    NSBetaConditionalFit.beta_sample_good (reflect ha hb s) hn'] with w hL hR
  obtain ⟨j,hj,hpos,hstrict⟩ := hL
  obtain ⟨k,hk,_,hkstrict⟩ := hR
  have hk' : s.obs k w=1-Threshold.sampleMin (reflect ha hb s) n w := by
    rw [reflect_obs ha hb s] at hk
    linarith
  have hR (i : Fin n) (hi : i≠k) : s.obs i w<1-Threshold.sampleMin (reflect ha hb s) n w := by
    have H := hkstrict i hi
    rw [reflect_obs ha hb s] at H
    linarith
  have hjk : j≠k := by
    intro he
    subst k
    let i : Fin n := if j=⟨0,hn'⟩ then ⟨1,hn⟩ else ⟨0,hn'⟩
    have hi : i≠j := by
      unfold i
      split
      · rename_i h
        rw [h]
        intro hh
        have H := congrArg Fin.val hh
        norm_num at H
      · exact Ne.symm ‹j≠⟨0,hn'⟩›
    linarith [hstrict i hi,hR i hi,hj,hk']
  exact ⟨j,k,hjk,hj,hk',hstrict,hR⟩

/-- Deleting both extremes changes the width coefficient from n-2
to n-1 in the index-free implementation, since the opposite extreme's
unnormalized log gap is exactly log(width). -/
theorem sum_eq {n : ℕ} (d : Fin n→ℝ) {j k : Fin n} (hjk : j≠k)
    {m u : ℝ} (hj : d j=m) (hk : d k=u) (hW : m<u)
    (hstrict : ∀ i : Fin n,i≠j → m<d i) :
    (∑ i ∈ (Finset.univ.erase j).erase k,log ((d i-m)/(u-m)))=
      (∑ i,log (d i-m))-((n:ℝ)-1)*log (u-m) := by
  let S := (Finset.univ.erase j).erase k
  have hkS : k∈(Finset.univ.erase j : Finset (Fin n)) := Finset.mem_erase.mpr ⟨hjk.symm,Finset.mem_univ _⟩
  have hcard : S.card=n-2 := by
    unfold S
    rw [Finset.card_erase_of_mem hkS,Finset.card_erase_of_mem (Finset.mem_univ j),
      Finset.card_univ,Fintype.card_fin]
    omega
  have hn : 2≤n := by
    by_contra! h
    have hn' : n≤1 := by omega
    exact hjk (Fin.ext (by omega))
  have he (i : Fin n) (hi : i∈S) : log ((d i-m)/(u-m))=log (d i-m)-log (u-m) :=
    log_div (sub_pos.mpr (hstrict i (Finset.mem_erase.mp (Finset.mem_erase.mp hi).2).1)).ne' (sub_pos.mpr hW).ne'
  rw [Finset.sum_congr rfl (show ∀ i∈S, _ from he),Finset.sum_sub_distrib,
    Finset.sum_const,nsmul_eq_mul,hcard,Nat.cast_sub hn]
  have hs := Finset.sum_erase_add (s:=Finset.univ.erase j) (f:=fun i : Fin n ↦ log (d i-m)) hkS
  have hs' := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (d i-m)) (Finset.mem_univ j)
  rw [hj,sub_self,log_zero,add_zero] at hs'
  rw [hk,hs'] at hs
  change (∑ i∈S,log (d i-m))+log (u-m)=_ at hs
  push_cast
  linarith

end Asymptotics.NSBetaConditionalTwoBelowTwoStatistics
