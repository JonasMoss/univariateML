module

public import Asymptotics.Families.NSBetaRegularOppositeFit
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaRegularOppositePhysical
open NSBetaRegularOpposite GenBetaMoving
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "BV" => EuclideanSpace ℝ (Fin 2)

theorem betaSample_obs {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) (i : ℕ) (w : Ω) :
    (betaSample ha hb s).obs i w=1-exp (-exp (s.obs i w)) := by
  unfold betaSample
  rw [SupportEdge.transport_obs]
  rfl

theorem upper_density_eq (y : ℝ) (q : W) (hpow : q 1=1)
    (ha : 0<q 3) (hb : 0<q 2) (hgap : q 0≤exp y/2) :
    NSBeta.logDensity (-displacement q) 1 (1-exp (-exp y)) (betaShape q) =
      upper 0 y q+exp y := by
  let d := exp y-q 0
  have hd : 0<d := by dsimp [d]; linarith [exp_pos y]
  have hG : G0 0 y (q 0)=d := by
    unfold G0 gap ParetoClanThreshold.gap
    rw [zero_add,Frechet.smoothGap_eq (half_pos (exp_pos _)) (by linarith)]
  have hpos : 0<1-exp (-d) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hd))
  have hratio : (1-exp (-exp y)- -displacement q)/(1- -displacement q)=1-exp (-d) := by
    unfold displacement
    have hE := exp_pos (-q 0)
    have he : exp (-d)*exp (-q 0)=exp (-exp y) := by rw [← exp_add]; congr 1; dsimp [d]; ring
    field_simp [show 1- -(exp (-q 0)-1)=exp (-q 0) by ring,hE.ne']
    linarith
  have hw : 1- -displacement q=exp (-q 0) := by unfold displacement; ring
  unfold NSBeta.logDensity Beta.logDensity Beta.pairLogDensity upper obs
  rw [hG,hratio,hw,Real.log_exp]
  change (q 3-1)*log (1-exp (-d))+(q 2-1)*log (1-(1-exp (-d)))-
    Beta.logPartition (q 3,q 2)-(-q 0)=
    GenBetaPowerLocal.logDensity (log d) (tail q)-log d+exp y
  rw [Beta.logPartition_eq (show (q 3,q 2)∈UnivariateML.Beta.domain from ⟨ha,hb⟩),
    ← BetaPrime.logBeta_eq ha hb,NSBetaOneEdge.logBeta_swap ha hb]
  simp only [GenBetaPowerLocal.logDensity,tail,WithLp.ofLp_toLp,Fin.succ_zero_eq_one,
    show (1:Fin 3).succ=2 from rfl,show (2:Fin 3).succ=3 from rfl,hpow,log_one,
    zero_sub,one_mul,exp_log hd,Kumar.base]
  have he : 1-(1-exp (-d))=exp (-d) := by ring
  rw [he,log_exp]
  dsimp [d]
  ring

theorem held_power (a b : ℝ) (e : Fin k ↪ Fin 4) (he : (1:Fin 4)∉range e)
    (n : ℕ) (v : F) : candidate a b e n v 1=1 := by
  unfold candidate
  change 1+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e v 1=1
  rw [Held.includeCoordinates_held e v he,mul_zero,add_zero]

/-- The corrected majorant is the true deleted physical log-likelihood,
up to a data-only constant, on the feasible regular window. -/
theorem physical_contrast {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (e : Fin k ↪ Fin 4) (he : (1:Fin 4)∉range e)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) {n : ℕ} (hn : 0<n)
    (hr : NSBetaCriticalJoint.rate n≠0) (w : Ω) (j : Fin n) (v : F)
    (hj : (betaSample ha hb s).obs j w=1-
      (NSBetaConditionalOppositeCritical.data (betaTruth a b) ha hb (betaSample ha hb s) n w).2.2)
    (hstrict : ∀ i : Fin n,i≠j → (betaSample ha hb s).obs i w<(betaSample ha hb s).obs j w)
    (hpos : 0<candidate a b e n v 3 ∧ 0<candidate a b e n v 2)
    (hgap : ∀ i : Fin n,candidate a b e n v 0≤exp (s.obs i w)/2) :
    let t := betaSample ha hb s
    let q := candidate a b e n v
    let U := t.obs j w
    (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (-displacement q) U (t.obs i w) (betaShape q))-
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 U (t.obs i w) (betaTruth a b))=
        conditionalMajorant ha hb e s n w v := by
  let t := betaSample ha hb s
  let p := betaTruth a b
  let q := candidate a b e n v
  let u := displacement q
  let U := t.obs j w
  have hleft (i : Fin n) : 0<t.obs i w := by
    rw [betaSample_obs]
    exact sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _)))
  have hright (i : Fin n) : t.obs i w<1 := by rw [betaSample_obs]; linarith [exp_pos (-exp (s.obs i w))]
  have hleft' (i : Fin n) : 0<t.obs i w+u := by
    rw [betaSample_obs]
    unfold u displacement
    have H : exp (-exp (s.obs i w))<exp (-q 0) := exp_lt_exp.mpr (by linarith [hgap i,exp_pos (s.obs i w)])
    linarith
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let e' : Fin 2 ↪ Fin 2 := Function.Embedding.refl _
  let z : ℝ×BV := (u*NSBetaCriticalJoint.rate n,sqrt (n:ℝ)•(betaShape q-p))
  have hz1 : z.1/NSBetaCriticalJoint.rate n=u := mul_div_cancel_right₀ _ hr
  have hA : Held.includeCoordinates e' z.2=z.2 := by
    ext i
    exact Held.includeCoordinates_free e' z.2 i
  have hz2 : NSBetaCriticalJoint.nuisance p e' n z.2=betaShape q := by
    unfold NSBetaCriticalJoint.nuisance
    rw [hA]
    dsimp only [z]
    rw [smul_smul,inv_mul_cancel₀ hs0.ne',one_smul,add_sub_cancel]
  have H := NSBetaConditionalOppositeCritical.physical_contrast (p:=p) ha hb e' t w j z hj
    (by erw [← hj]; exact hleft j) (by erw [← hj,hz1]; exact hleft' j) hleft
    (by rw [hz1]; exact hleft') (fun i hi ↦ hj ▸ hstrict i hi)
  dsimp only at H
  erw [hz1,hz2,← hj] at H
  unfold NSBetaConditionalOppositeCritical.conditional NSBetaCriticalJoint.jointContrast at H
  dsimp only at H
  rw [hz1,hz2] at H
  change _=conditionalMajorant ha hb e s n w v
  rw [H]
  unfold conditionalMajorant
  dsimp only
  have hFull (r : W) (hpow : r 1=1) (hrp : 0<r 3 ∧ 0<r 2)
      (hg : ∀ i : Fin n,r 0≤exp (s.obs i w)/2) :
      NSBetaMixedContrast.contrast (fun i : Fin n ↦ t.obs i w) (r 3) (r 2) (displacement r) 0 =
      sampleLogLikelihood s (upper 0) n w r+∑ i : Fin n,exp (s.obs i w) := by
    have hw : 0<1+displacement r+0 := by unfold displacement; linarith [exp_pos (-r 0)]
    have hp (i : Fin n) : 0<t.obs i w+displacement r ∧ 0<1-t.obs i w+0 := by
      rw [betaSample_obs]
      unfold displacement
      have HH : exp (-exp (s.obs i w))<exp (-r 0) := exp_lt_exp.mpr (by linarith [hg i,exp_pos (s.obs i w)])
      constructor <;> linarith [exp_pos (-exp (s.obs i w))]
    rw [← NSBetaMixedContrast.physical_eq _ _ _ _ _ hw hp]
    simp only [add_zero]
    change (∑ i : Fin n,NSBeta.logDensity (-displacement r) 1 (t.obs i w) (betaShape r))=_
    have hh (i : Fin n) : NSBeta.logDensity (-displacement r) 1 (t.obs i w) (betaShape r)=
        upper 0 (s.obs i w) r+exp (s.obs i w) := by
      rw [show t.obs i w=1-exp (-exp (s.obs i w)) from betaSample_obs ha hb s i w]
      exact upper_density_eq _ _ hpow hrp.1 hrp.2 (hg i)
    rw [Finset.sum_congr rfl (fun i _ ↦ hh i)]
    rw [Finset.sum_add_distrib,Fin.sum_univ_eq_sum_range (fun i ↦ upper 0 (s.obs i w) r)]
    rfl
  have H1 := hFull q (held_power a b e he n v) hpos hgap
  have H0 := hFull (report 0 (truth a b)) rfl ⟨ha,hb⟩ (fun i ↦ by rw [report_zero]; positivity)
  have hz : displacement (report 0 (truth a b))=0 := by unfold displacement; rw [report_zero,neg_zero,exp_zero,sub_self]
  rw [hz] at H0
  change NSBetaMixedContrast.contrast (fun i : Fin n ↦ t.obs i w) a b 0 0 =
    sampleLogLikelihood s (upper 0) n w (report 0 (truth a b))+∑ i : Fin n,exp (s.obs i w) at H0
  change NSBetaMixedContrast.contrast (fun i : Fin n ↦ t.obs i w) (q 3) (q 2) u 0-
    NSBetaMixedContrast.contrast (fun i : Fin n ↦ t.obs i w) a b 0 0+
    NSBetaConditionalOppositeCritical.adjust p (betaShape q) n
      (NSBetaConditionalOppositeCritical.data p ha hb t n w) u=_
  erw [H1,H0]
  dsimp only [q,u,p,t]
  ring <;> rfl


theorem physical_fit {a b : ℝ} (ha : 2<a) (hb : 0<b) (hb1 : b≤1)
    (e : Fin k ↪ Fin 4) (hheld : (1:Fin 4)∉range e)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) :
    let ha0 : 0<a := by linarith
    let t := betaSample ha0 hb s
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (NSBetaRegularOppositeFit.information a b e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(0<candidate a b e n (m n w) 3 ∧
        0<candidate a b e n (m n w) 2 ∧
        ∃ j : Fin n,t.obs j w=1-
          (NSBetaConditionalOppositeCritical.data (betaTruth a b) ha0 hb t n w).2.2 ∧
          (∀ i : Fin n,i≠j → t.obs i w<t.obs j w) ∧
          (∀ i : Fin n,0<t.obs i w+displacement (candidate a b e n (m n w))) ∧
          IsLocalMax (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (-displacement (candidate a b e n v)) (t.obs j w)
              (t.obs i w) (betaShape (candidate a b e n v))) (m n w))}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<a := by linarith
  let t := betaSample ha0 hb s
  let r := NSBetaConditionalTwoStatistics.reflect ha0 hb t
  let p := truth a b
  have hp := truth_mem ha0 hb
  have hreg : 2<p 2 := ha
  let sp := physicalSample 0 p s
  obtain ⟨d,hd,hd0,hdN,hclear⟩ := clearance hp hreg 0 sp
  obtain ⟨m,hm,hlim,hmax⟩ := NSBetaRegularOppositeFit.exists_fit ha hb hb1 e s
  refine ⟨m,hm,hlim,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim (η/3) hη3
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  filter_upwards [hT,hclear.eventually (Iio_mem_nhds hη3),hmax.eventually (Iio_mem_nhds hη3),
    NSBetaRegularOppositeFit.clip_eq_uniform ha0 hb e M hM,
    hdN.eventually (eventually_gt_atTop (2*M)),eventually_gt_atTop (0:ℕ),
    Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (0:ℝ))] with n hT hC hL hclip hD hn hr
  let A := {w | R<‖m n w‖}
  let B := {w | ∃ i : Fin n,sp.obs i w≤0+d n}
  let C := {w | ¬IsLocalMax (conditionalMajorant ha0 hb e s n w) (m n w)}
  apply lt_of_le_of_lt (measure_mono_ae (t:=(A∪B)∪C) ?_) ?_
  · filter_upwards [NSBetaConditionalFit.beta_sample_good r hn] with w hw hbad
    by_contra HH
    have hMnorm : ‖m n w‖≤R := le_of_not_gt fun h ↦ HH (Or.inl (Or.inl h))
    have hL' : IsLocalMax (conditionalMajorant ha0 hb e s n w) (m n w) :=
      not_not.mp (fun h ↦ HH (Or.inr h))
    have hD' (i : Fin n) : d n<exp (s.obs i w) := by
      have h : ¬sp.obs i w≤0+d n := fun h ↦ HH (Or.inl (Or.inr ⟨i,h⟩))
      rw [show sp.obs i w=0+exp (s.obs i w) from physicalSample_obs 0 p s i w,zero_add,zero_add] at h
      exact lt_of_not_ge h
    obtain ⟨j,hj,hpos,hstrict⟩ := hw
    have hj' : t.obs j w=1-(NSBetaConditionalOppositeCritical.data (betaTruth a b) ha0 hb t n w).2.2 := by
      change r.obs j w=Threshold.sampleMin r n w at hj
      dsimp only [r] at hj
      rw [NSBetaConditionalTwoStatistics.reflect_obs] at hj
      change t.obs j w=1-Threshold.sampleMin r n w
      linarith
    have hstrict' (i : Fin n) (hi : i≠j) : t.obs i w<t.obs j w := by
      have H := hstrict i hi
      change Threshold.sampleMin r n w<r.obs i w at H
      dsimp only [r] at H
      rw [NSBetaConditionalTwoStatistics.reflect_obs] at H
      change t.obs j w=1-Threshold.sampleMin r n w at hj'
      linarith
    have hparams (v : F) (hv : ‖v‖≤M) :
        0<candidate a b e n v 3 ∧ 0<candidate a b e n v 2 := by
      have H := NSBetaRegularOppositeFit.clip_positive ha0 hb (candidate a b e n v)
      rw [hclip v hv] at H
      exact ⟨H.2.2,H.2.1⟩
    have hgap (v : F) (hv : ‖v‖≤M) (i : Fin n) :
        candidate a b e n v 0≤exp (s.obs i w)/2 := by
      have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
      have h := PiLp.norm_apply_le (Held.includeCoordinates e v) 0
      rw [Real.norm_eq_abs,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v] at h
      have hq : |candidate a b e n v 0|≤M/sqrt (n:ℝ) := by
        change |0+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e v 0|≤_
        rw [zero_add,abs_mul,abs_of_pos (inv_pos.mpr hs)]
        simpa only [div_eq_inv_mul] using mul_le_mul_of_nonneg_left (h.trans hv) (inv_nonneg.mpr hs.le)
      have H : M/sqrt (n:ℝ)<d n/2 := (div_lt_iff₀ hs).mpr (by linarith)
      exact (le_abs_self _).trans (hq.trans (H.le.trans (by linarith [hD' i])))
    have hmM : ‖m n w‖<M := by dsimp [M]; linarith
    have hpar := hparams (m n w) hmM.le
    have hleft' (i : Fin n) : 0<t.obs i w+displacement (candidate a b e n (m n w)) := by
      rw [betaSample_obs]
      unfold displacement
      have H := exp_lt_exp.mpr (show -exp (s.obs i w)< -(candidate a b e n (m n w) 0) by
        linarith [hgap (m n w) hmM.le i,exp_pos (s.obs i w)])
      linarith
    let L (v : F) := ∑ i ∈ Finset.univ.erase j,
      NSBeta.logDensity (-displacement (candidate a b e n v)) (t.obs j w) (t.obs i w)
        (betaShape (candidate a b e n v))
    have hEq (v : F) (hv : ‖v‖≤M) :
        L v-(∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 (t.obs j w) (t.obs i w) (betaTruth a b))=
        conditionalMajorant ha0 hb e s n w v :=
      physical_contrast ha0 hb e hheld s hn (ne_of_gt hr) w j v hj' hstrict' (hparams v hv) (hgap v hv)
    have hloc : IsLocalMax L (m n w) := by
      have hN : ∀ᶠ v : F in 𝓝 (m n w),‖v‖≤M :=
        continuous_norm.continuousAt.eventually (Iio_mem_nhds hmM) |>.mono fun _ h ↦ h.le
      filter_upwards [hL',hN] with v hv hV
      change conditionalMajorant ha0 hb e s n w v≤conditionalMajorant ha0 hb e s n w (m n w) at hv
      rw [← hEq v hV,← hEq _ hmM.le] at hv
      exact (sub_le_sub_iff_right _).mp hv
    exact hbad ⟨hpar.1,hpar.2,j,hj',hstrict',hleft',hloc⟩
  · have hU : P ((A∪B)∪C)≤P A+P B+P C := (measure_union_le (A∪B) C).trans
      (add_le_add (measure_union_le A B) le_rfl)
    have ht := ENNReal.add_lt_add (ENNReal.add_lt_add hT hC) hL
    have he : η/3+η/3+η/3=η := by
      rw [← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
    exact hU.trans_lt (he ▸ ht)

end Asymptotics.NSBetaRegularOppositePhysical
