module

public import Asymptotics.Families.ParetoClanUnitJointProfile
public import Asymptotics.Families.SupportEmpiricalIntervals

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace
namespace Asymptotics.ParetoClanUnitJointEvent
open ParetoClanUnitJointContrast ParetoClanUnitJointBounds ParetoClanUnitJointProfile
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanConditionalUnitContrast ParetoClanEdgeScore
open ParetoClanConditionalUnitFit (oracle quadratic quadratic_gap uniform_quadratic)
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem top_smooth_loss {K : Set V} {c : ℝ} (hc : 0<c)
    (H : ∀ q∈K,∀ x∈Icc (1/2:ℝ) 2,∀ t∈Ioc (0:ℝ) 1,c*t≤smooth q (x+t)-smooth q x)
    {q : V} (hq : q∈GB2.domain) (hqK : q∈K)
    {n : ℕ} (x : Fin n→ℝ) (j : Fin n) {m : ℝ} (hm : 0<m) (hm1 : m≤1/2)
    (hj : x j=m) (hstrict : ∀ i,i≠j→m<x i) {t : ℝ} (ht : 0<t) (ht1 : t≤1) :
    c*t*(∑ i : Fin n,BurrSeamConfine.window 1 2 (x i))≤
      smooth q t+∑ i∈Finset.univ.erase j,(smooth q (x i-m+t)-smooth q (x i-m)) := by
  have h (i : Fin n) (hi : i∈Finset.univ.erase j) :
      c*t*BurrSeamConfine.window 1 2 (x i)≤smooth q (x i-m+t)-smooth q (x i-m) := by
    by_cases hh : x i∈Ioo (1:ℝ) 2
    · rw [BurrSeamConfine.window,indicator_of_mem hh,mul_one]
      have HH := H q hqK (x i-m) ⟨by linarith [hh.1],by linarith [hh.2]⟩ t ⟨ht,ht1⟩
      exact HH
    · rw [BurrSeamConfine.window,indicator_of_notMem hh,mul_zero]
      exact sub_nonneg.mpr (smooth_mono hq (sub_pos.mpr (hstrict i (Finset.mem_erase.mp hi).1)) (by linarith))
  have hS := Finset.sum_le_sum h
  rw [← Finset.mul_sum] at hS
  have h0 : BurrSeamConfine.window 1 2 (x j)=0 := by
    rw [hj,BurrSeamConfine.window,indicator_of_notMem (show m∉Ioo (1:ℝ) 2 from fun h ↦ by linarith [h.1])]
  have he := Finset.sum_erase_add (s:=Finset.univ)
    (f:=fun i : Fin n ↦ BurrSeamConfine.window 1 2 (x i)) (Finset.mem_univ j)
  rw [h0,add_zero] at he
  rw [he] at hS
  linarith [smooth_nonneg hq ht.le]

set_option maxHeartbeats 400000 in
/-- The full likelihood is locally maximized jointly, on the positive
oracle branch, except on events of vanishing probability. This version
leaves the positive branch and minimum/window margins explicit. -/
theorem joint_on_positive_branch_small {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M a b η : ℝ}
    (hM : 0<M) (ha0 : 0<a) (hb : 0<b) (hη : 0<η)
    {rmax lam : ℝ} (hrmax : 0<rmax) (hlam : 0<lam) (hlam1 : lam≤1) :
    ∃ r>0,r≤rmax ∧ Tendsto (fun n ↦ P {w |
      ‖oracle p e s n w‖≤M ∧
      a≤sqrt (n:ℝ)*edgeDelta (scaledNuisance p e n (oracle p e s n w)) ∧
      b≤(n:ℝ)*Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1/2 ∧
      η≤empiricalMean s (BurrSeamConfine.window 1 2) n w ∧
      ¬∃ v∈Metric.ball (oracle p e s n w) r,∃ t∈Ioo 0 (lam*Threshold.sampleMin s n w),
        IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)})
      atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  obtain ⟨R,hR,hball⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  let ρ := min (R/2) (min 1 ((p 1+p 2)/4))
  have hρ : 0<ρ := lt_min (half_pos hR) (lt_min zero_lt_one (by linarith [hp.2.1,hp.2.2.1]))
  let K := Metric.closedBall p ρ
  have hKD : K⊆GB2.domain := fun q hq ↦ hball (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt ((min_le_left _ _).trans_lt (by linarith))))
  obtain ⟨c,hc,hSmooth⟩ := smooth_shift_uniform_lower (isCompact_closedBall p ρ) hKD
    ⟨p,Metric.mem_closedBall_self hρ.le⟩
  let B := p 0+p 1+2
  let r := min rmax (min 1 (a/(2*B)))
  have hB : 0<B := by dsimp [B]; linarith [hp.1,hp.2.1]
  have hr : 0<r := lt_min hrmax (lt_min zero_lt_one (by positivity))
  have hr1 : r≤1 := (min_le_right _ _).trans (min_le_left _ _)
  have hrB : B*r≤a/2 := by
    have H : r≤a/(2*B) := (min_le_right _ _).trans (min_le_right _ _)
    apply (le_div_iff₀ (show 0<2*B by positivity)).mp at H
    nlinarith
  let N := M+1
  have hN : 0<N := by dsimp [N]; positivity
  obtain ⟨κ,hκ,hGap⟩ := quadratic_gap hp e s
  let S := (p 1+p 2)/2*c*b*η*lam
  have hS : 0<S := by dsimp [S]; positivity [hp.2.1,hp.2.2.1]
  let ε := min (κ*r^2/16) (S/16)
  have hε : 0<ε := lt_min (by positivity) (by positivity)
  have hε1 : 16*ε≤κ*r^2 := by dsimp [ε]; linarith [min_le_left (κ*r^2/16) (S/16)]
  have hε2 : 16*ε≤S := by dsimp [ε]; linarith [min_le_right (κ*r^2/16) (S/16)]
  have hNear := scaled_near hp e hρ N 1 zero_lt_one
  obtain ⟨R',hR',hRsub⟩ := Metric.mem_nhds_iff.mp ((edgeConst_continuousAt hp).tendsto
    (Metric.ball_mem_nhds (edgeConst p) hε))
  have hCnear := scaled_near hp e (r:=R'/2) (half_pos hR') N 1 zero_lt_one
  have hC (n : ℕ) (v : F) (H : scaledNuisance p e n v∈Metric.closedBall p (R'/2)) :
      |edgeConst (scaledNuisance p e n v)-edgeConst p|<ε := by
    exact hRsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp H).trans_lt (by linarith)) )
  obtain ⟨C,hC0,hΔ⟩ := scaled_delta_bound hp ha e N hN
  have hShift := SupportConditionalLog.deleted_change_negligible
    (ParetoClanFractionalScore.edge_law hp) (ParetoClanFractionalScore.edge_density hp)
    (show ParetoClanFractionalScore.exponent p<2 from ha.le.trans_lt one_lt_two) s (no_ties s)
    (ε/C) (div_pos hε hC0)
  have hU := upper_profile_negligible hp ha e s hN hε
  have hL := lower_trial_negligible hp ha e s hN hε
  have hQ := uniform_quadratic hp ha.le e s N ε hN hε
  have hT := hU.add (hL.add (hQ.add hShift))
  simp only [zero_add] at hT
  refine ⟨r,hr,min_le_left _ _,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hT
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hNear,hCnear,hΔ,eventually_gt_atTop (1:ℕ),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_gt_atTop (max 1 (lam⁻¹)))] with n hnK hnC hnΔ hn hnlam
  apply le_trans (measure_mono_ae ?_) ((measure_union_le _ _).trans
    (add_le_add (le_refl _) ((measure_union_le _ _).trans
      (add_le_add (le_refl _) (measure_union_le _ _)))))
  have hn0 : 0<n := by omega
  filter_upwards [sample_good hp s hn0] with w hw
  rintro ⟨ho,hα,hmn,hm1,hcount,hbad⟩
  by_contra! hgood
  -- The four failure sets in the union are all absent.
  obtain ⟨j,hj,hpos,hstrict⟩ := hw
  let m := Threshold.sampleMin s n w
  let T := lam*m
  let d (i : Fin n) := s.obs i w-m
  let o := oracle p e s n w
  let q := scaledNuisance p e n
  have hm : 0<m := by dsimp [m]; rw [← hj]; exact hpos j
  have hm1' : m≤1 := hm1.trans (by norm_num)
  have hT0 : 0<T := mul_pos hlam hm
  have hTm : T≤m := by dsimp [T]; nlinarith
  have hT1 : T≤1 := hTm.trans hm1' 
  have hj0 : d j=0 := sub_eq_zero.mpr hj
  have hd (i : Fin n) (hi : i≠j) : 0<d i := sub_pos.mpr (hstrict i hi)
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hqn (v : F) (hv : v∈Metric.closedBall o r) : ‖v‖≤N := by
    have H := Metric.mem_closedBall.mp hv
    rw [dist_eq_norm] at H
    calc
      _ = ‖(v-o)+o‖ := by rw [sub_add_cancel]
      _ ≤ ‖v-o‖+‖o‖ := norm_add_le _ _
      _ ≤ N := by dsimp [N]; linarith
  have hqK (v : F) (hv : v∈Metric.closedBall o r) : q v∈K := (hnK v (hqn v hv)).1
  have hqD (v : F) (hv : v∈Metric.closedBall o r) : q v∈GB2.domain := hKD (hqK v hv)
  have hoK : o∈Metric.closedBall o r := Metric.mem_closedBall_self hr.le
  have hcoord (v : F) (hv : v∈Metric.closedBall o r) (i : Fin 4) :
      |q v i-p i|≤ρ := by
    have H := (PiLp.norm_apply_le (q v-p) i).trans (Metric.mem_closedBall.mp (hqK v hv))
    simpa [Real.norm_eq_abs] using H
  have hqcoord (v : F) (hv : v∈Metric.closedBall o r) (i : Fin 4) :
      |q v i-q o i|≤r/sqrt (n:ℝ) := by
    have H := PiLp.norm_apply_le (q v-q o) i
    have he : q v-q o=(sqrt (n:ℝ))⁻¹•Held.includeCoordinates e (v-o) := by
      unfold q scaledNuisance
      rw [map_sub,smul_sub]
      module
    have hnrm : ‖q v-q o‖=(sqrt (n:ℝ))⁻¹*‖v-o‖ := by
      rw [he,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs),
        (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)]
    rw [hnrm] at H
    have H' := Metric.mem_closedBall.mp hv
    rw [dist_eq_norm] at H'
    exact (by simpa [Real.norm_eq_abs] using H : |q v i-q o i|≤(sqrt (n:ℝ))⁻¹*‖v-o‖).trans
      (by rw [div_eq_inv_mul]; exact mul_le_mul_of_nonneg_left H' (inv_nonneg.mpr hs.le))
  have hsuper (v : F) (hv : v∈Metric.closedBall o r) : 1<q v 0*q v 1 := by
    have hp0 : |q v 0|≤p 0+1 := by
      rw [abs_of_pos (hqD v hv).1]
      linarith [le_abs_self (q v 0-p 0),hcoord v hv 0,min_le_left (R/2:ℝ) (min 1 ((p 1+p 2)/4)),
        show ρ≤1 from (min_le_right _ _).trans (min_le_left _ _)]
    have hp1 : |q o 1|≤p 1+1 := by
      rw [abs_of_pos (hqD o hoK).2.1]
      linarith [le_abs_self (q o 1-p 1),hcoord o hoK 1,
        show ρ≤1 from (min_le_right _ _).trans (min_le_left _ _)]
    have H : |q v 0*q v 1-q o 0*q o 1|≤B*r/sqrt (n:ℝ) := by
      rw [show q v 0*q v 1-q o 0*q o 1=q v 0*(q v 1-q o 1)+q o 1*(q v 0-q o 0) by ring]
      calc
        _ ≤ |q v 0*(q v 1-q o 1)|+|q o 1*(q v 0-q o 0)| := abs_add_le _ _
        _ = |q v 0| * |q v 1-q o 1|+|q o 1| * |q v 0-q o 0| := by rw [abs_mul,abs_mul]
        _ ≤ (p 0+1)*(r/sqrt (n:ℝ))+(p 1+1)*(r/sqrt (n:ℝ)) :=
          add_le_add (mul_le_mul hp0 (hqcoord v hv 1) (abs_nonneg _) (by positivity [hp.1]))
            (mul_le_mul hp1 (hqcoord v hv 0) (abs_nonneg _) (by positivity [hp.2.1]))
        _ = B*r/sqrt (n:ℝ) := by dsimp [B]; ring
    have h := (le_div_iff₀ hs).mp H
    have h' := mul_le_mul_of_nonneg_right (neg_abs_le (q v 0*q v 1-q o 0*q o 1)) hs.le
    change a≤sqrt (n:ℝ)*(q o 0*q o 1-1) at hα
    by_contra! hh
    have H' := mul_nonpos_of_nonneg_of_nonpos hs.le (sub_nonpos.mpr hh)
    nlinarith only [h,h',hα,hrB,H',ha0]
  have hδ (v : F) (hv : v∈Metric.closedBall o r) : 0≤edgeDelta (q v) :=
    sub_nonneg.mpr (hsuper v hv).le
  have hQgood (v : F) (hv : v∈Metric.closedBall o r) :
      |conditionalContrast p e s n w v-quadratic p e s n w v|<ε := by
    by_contra! h
    exact hgood (Or.inr (Or.inr (Or.inl ⟨v,hqn v hv,h⟩)))
  have hUpper (v : F) (hv : v∈Metric.closedBall o r) (t : ℝ) (ht : t∈Ioc 0 m) :
      full (q v) d t-retained (q v) d j-edgeConst (q v)<ε := by
    by_contra! h
    exact hgood (Or.inl ⟨j,hj,hstrict,hm,hm1',v,hqn v hv,hδ v hv,t,ht,h⟩)
  have hLower : retained (q o) d j+edgeConst (q o)-full (q o) d (m/(n:ℝ)^2)<ε := by
    by_contra! h
    exact hgood (Or.inr (Or.inl ⟨j,hj,hstrict,hm,hm1',o,hqn o hoK,hδ o hoK,h⟩))
  have hRgap (v : F) (hv : v∈Metric.closedBall o r) :
      retained (q v) d j+edgeConst (q v)-
        (retained (q o) d j+edgeConst (q o))≤4*ε-κ*‖v-o‖^2 := by
    have H := hGap n w v
    have He := retained_difference s e w v rfl j hj hstrict
    have Ho := retained_difference s e w o rfl j hj hstrict
    have HC := hC n v (hnC v (hqn v hv)).1
    have HC' := hC n o (hnC o (hqn o hoK)).1
    linarith [(abs_lt.mp (hQgood v hv)).2,(abs_lt.mp (hQgood o hoK)).1,
      (abs_lt.mp HC).2,(abs_lt.mp HC').1]
  have hShiftGood : (ε/C)>|(sqrt (n:ℝ))⁻¹*(∑ i∈Finset.univ.erase j,
      (log (s.obs i w-m)-log (s.obs i w)))| := by
    by_contra! h
    exact hgood (Or.inr (Or.inr (Or.inr ⟨j,hj,h⟩)))
  have hSlog : 0≤∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i)) :=
    Finset.sum_nonneg fun i hi ↦ sub_nonneg.mpr (log_le_log (hd i (Finset.mem_erase.mp hi).1) (by linarith))
  have hSlog' : (∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i)))=
      -(∑ i∈Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w))) := by
    rw [← Finset.sum_neg_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    rw [show d i+m=s.obs i w by dsimp [d]; ring]
    change log (s.obs i w)-log (s.obs i w-m)=_; ring
  have hSshift (v : F) (hv : v∈Metric.closedBall o r) :
      edgeDelta (q v)*(∑ i∈Finset.univ.erase j,(log (d i+T)-log (d i)))≤ε := by
    have hlogcomp : (∑ i∈Finset.univ.erase j,(log (d i+T)-log (d i)))≤
        ∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i)) := by
      apply Finset.sum_le_sum
      intro i hi
      exact sub_le_sub_right (log_le_log (add_pos (hd i (Finset.mem_erase.mp hi).1) hT0)
        (add_le_add_right hTm _)) _
    have hmult := mul_le_mul_of_nonneg_left hlogcomp (hδ v hv)
    have H := (le_abs_self _).trans (hnΔ v (hqn v hv))
    have HH := mul_le_mul_of_nonneg_right H hSlog
    have he : (∑ i∈Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w)))= - (∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i))) := by linarith only [hSlog']
    rw [he,mul_neg,abs_neg,abs_of_nonneg (mul_nonneg (inv_nonneg.mpr hs.le) hSlog)] at hShiftGood
    have H' := (lt_div_iff₀ hC0).mp hShiftGood
    linarith [show C/sqrt (n:ℝ)*(∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i)))=
      (sqrt (n:ℝ))⁻¹*(∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i)))*C by ring]
  have hBottom (v : F) (hv : v∈Metric.closedBall o r) : S≤
      (q v 1+q v 2)*(smooth (q v) T+∑ i∈Finset.univ.erase j,
        (smooth (q v) (d i+T)-smooth (q v) (d i))) := by
    have hqsum : (p 1+p 2)/2≤q v 1+q v 2 := by
      have H : ρ≤(p 1+p 2)/4 := (min_le_right _ _).trans (min_le_right _ _)
      linarith [neg_abs_le (q v 1-p 1),neg_abs_le (q v 2-p 2),hcoord v hv 1,hcoord v hv 2]
    have H := top_smooth_loss hc hSmooth (hqD v hv) (hqK v hv)
      (fun i : Fin n ↦ s.obs i w) j hm hm1 hj hstrict hT0 hT1
    have he : (∑ i : Fin n,BurrSeamConfine.window 1 2 (s.obs i w))=
        (n:ℝ)*empiricalMean s (BurrSeamConfine.window 1 2) n w := by
      unfold empiricalMean
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ BurrSeamConfine.window 1 2 (s.obs i w)) n]
      simp only [smul_eq_mul]
      rw [← mul_assoc,mul_inv_cancel₀ (Nat.cast_ne_zero.mpr hn0.ne'),one_mul]
    rw [he] at H
    have HS : b*η≤(n:ℝ)*m*empiricalMean s (BurrSeamConfine.window 1 2) n w :=
      mul_le_mul hmn hcount hη.le (by positivity)
    have H' := mul_le_mul_of_nonneg_left HS hc.le
    have Hlam := mul_le_mul_of_nonneg_right H' hlam.le
    have H'' : c*b*η*lam≤smooth (q v) T+∑ i∈Finset.univ.erase j,
        (smooth (q v) (d i+T)-smooth (q v) (d i)) := by
      change c*T*((n:ℝ)*empiricalMean s (BurrSeamConfine.window 1 2) n w)≤_ at H
      linarith [show c*T*((n:ℝ)*empiricalMean s (BurrSeamConfine.window 1 2) n w)=
        c*((n:ℝ)*m*empiricalMean s (BurrSeamConfine.window 1 2) n w)*lam by dsimp [T]; ring]
    exact (show S=((p 1+p 2)/2)*(c*b*η*lam) by dsimp [S]; ring).le.trans
      (mul_le_mul hqsum H'' (by positivity) (add_nonneg (hqD v hv).2.1.le (hqD v hv).2.2.1.le))
  have ht : 0<m/(n:ℝ)^2 := by positivity
  have htT : m/(n:ℝ)^2<T := by
    apply (div_lt_iff₀ (by positivity : 0<(n:ℝ)^2)).mpr
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hnlam' : lam⁻¹<(n:ℝ) := (le_max_right _ _).trans_lt hnlam
    have H : 1<lam*(n:ℝ) := by
      have HH := (inv_lt_iff_one_lt_mul₀ hlam).mp hnlam'
      linarith
    have HH : 1<lam*(n:ℝ)^2 := by
      have H' := mul_lt_mul_of_pos_right H (show 0<(n:ℝ) by linarith)
      nlinarith only [H',hn']
    dsimp [T]
    nlinarith only [mul_pos hm (sub_pos.mpr HH)]
  apply hbad
  apply ParetoClanUnitJointSelection.joint_of_separated
    (show Continuous q by unfold q scaledNuisance; fun_prop) hr hqD hsuper d j hj0 hd ht htT
  · intro v hv hvr t ht'
    have H := hRgap v hv
    have H' := hUpper v hv t ⟨ht'.1,ht'.2.trans hTm⟩
    have hdist : r≤‖v-o‖ := by simpa [dist_eq_norm] using hvr
    have hsq := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hr.le hdist 2) hκ.le
    linarith
  · intro v hv
    have H := full_identity (hqD v hv) d j hj0 hd hT0
    have H' := hRgap v hv
    have H'' := hBottom v hv
    have H''' := hSshift v hv
    have hlog := mul_nonpos_of_nonneg_of_nonpos (hδ v hv) (log_nonpos hT0.le hT1)
    linarith [mul_nonneg hκ.le (sq_nonneg ‖v-o‖)]

theorem joint_on_positive_branch {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M a b η : ℝ}
    (hM : 0<M) (ha0 : 0<a) (hb : 0<b) (hη : 0<η) :
    ∃ r>0,Tendsto (fun n ↦ P {w |
      ‖oracle p e s n w‖≤M ∧
      a≤sqrt (n:ℝ)*edgeDelta (scaledNuisance p e n (oracle p e s n w)) ∧
      b≤(n:ℝ)*Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1/2 ∧
      η≤empiricalMean s (BurrSeamConfine.window 1 2) n w ∧
      ¬∃ v∈Metric.ball (oracle p e s n w) r,∃ t∈Ioo 0 (Threshold.sampleMin s n w),
        IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)})
      atTop (𝓝 0) := by
  obtain ⟨r,hr,_,H⟩ := joint_on_positive_branch_small hp ha e s hM ha0 hb hη
    (rmax:=1) (lam:=1) one_pos one_pos le_rfl
  exact ⟨r,hr,by simpa only [one_mul] using H⟩

end Asymptotics.ParetoClanUnitJointEvent
