module

public import Asymptotics.Families.NSBetaConditionalJoint
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.NSBetaConditionalJointFit

open NSBetaConditionalStatistics NSBetaConditionalJoint NSBetaMixedScores
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "nuisance" => NSBetaCriticalJoint.nuisance

noncomputable def oracle (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) := normalizedScore s (influence p e)

noncomputable def clipped (p : V) (e : Fin k ↪ Fin 2) (n : ℕ) (T : ℝ×ℝ) (v : F) :=
  criterion p n T (WithLp.toLp 2 ![max (p 0/2) (nuisance p e n v 0),
    max (p 1/2) (nuisance p e n v 1)])

theorem clipped_continuous {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : (ℝ×ℝ)×F ↦ clipped p e n x.1 x.2) := by
  let T := (ℝ×ℝ)×F
  let A (x : T) := max (p 0/2) (nuisance p e n x.2 0)
  let B (x : T) := max (p 1/2) (nuisance p e n x.2 1)
  have hq : Continuous (fun x : T ↦ nuisance p e n x.2) := by unfold NSBetaCriticalJoint.nuisance; fun_prop
  have hA : Continuous A := continuous_const.max ((PiLp.continuous_apply 2 _ 0).comp hq)
  have hB : Continuous B := continuous_const.max ((PiLp.continuous_apply 2 _ 1).comp hq)
  have hposA (x : T) : 0<A x := (half_pos ha).trans_le (le_max_left _ _)
  have hposB (x : T) : 0<B x := (half_pos hb).trans_le (le_max_left _ _)
  have hG : ContinuousOn (log ∘ Gamma) (Ioi (0:ℝ)) :=
    fun _ hx ↦ (Beta.analyticAt_logGamma hx).continuousAt.continuousWithinAt
  have hpart : Continuous (fun x : T ↦ Beta.logPartition (A x,B x)) := by
    have H := ((hG.comp_continuous hA hposA).add (hG.comp_continuous hB hposB)).sub
      (hG.comp_continuous (hA.add hB) (fun x ↦ add_pos (hposA x) (hposB x)))
    convert H using 1
    funext x
    exact Beta.logPartition_eq (show (A x,B x)∈UnivariateML.Beta.domain from ⟨hposA x,hposB x⟩)
  have H := (((hA.sub (continuous_const (y:=p 0))).mul (continuous_fst.comp continuous_fst)).add
    ((hB.sub (continuous_const (y:=p 1))).mul (continuous_snd.comp continuous_fst))).sub
    ((hpart.sub (continuous_const (y:=partition p))).const_mul ((n:ℝ)-1))
  convert H using 1
  funext x
  simp [clipped,criterion,partition,A,B]

theorem positive_uniform {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (M : ℝ) :
    ∀ᶠ n : ℕ in atTop,∀ v : F,‖v‖≤M → ∀ i : Fin 2,p i/2≤nuisance p e n v i := by
  have hmin : 0<min (p 0) (p 1)/2 := half_pos (lt_min ha hb)
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M/(min (p 0) (p 1)/2))),
    eventually_gt_atTop (0:ℕ)] with n hN hn
  intro v hv i
  have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have H := (NSBetaCriticalJoint.nuisance_norm (p:=p) e hn v i).trans
    (div_le_div_of_nonneg_right hv hs'.le)
  have HH : M/sqrt (n:ℝ)<min (p 0) (p 1)/2 := (div_lt_iff₀ hs').mpr (by
    have hh := (div_lt_iff₀ hmin).mp hN
    linarith)
  have hi : min (p 0) (p 1)≤p i := by fin_cases i <;> simp
  linarith [(abs_le.mp H).1]

theorem quadratic_gap {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ κ>0,∀ n w v,κ*‖v-oracle p e s n w‖^2≤
      regularQuadratic p e s n w (oracle p e s n w)-regularQuadratic p e s n w v := by
  obtain ⟨κ,hκ,H⟩ := NSBetaCriticalFit.quadratic_gap ha hb e s
  refine ⟨κ,hκ,fun n w v ↦ ?_⟩
  let z : ℝ×F := ((NSBetaCriticalFit.oracle p e s n w).1,v)
  have h := H n w z
  change κ*max ‖z.1-(NSBetaCriticalFit.oracle p e s n w).1‖
      ‖v-oracle p e s n w‖^2≤_ at h
  have hh : max ‖z.1-(NSBetaCriticalFit.oracle p e s n w).1‖
      ‖v-oracle p e s n w‖=‖v-oracle p e s n w‖ := by
    dsimp only [z]
    rw [sub_self,norm_zero,max_eq_right (norm_nonneg _)]
  rw [hh] at h
  convert h using 1
  unfold NSBetaCriticalJoint.quadratic regularQuadratic oracle
  simp only [z,NSBetaCriticalFit.oracle]
  ring

/-- Measurable actual conditional local maximum in every held/free
shape slice, with the same inverse information as at fixed endpoints. -/
theorem exists_joint_conditional_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w) 0 ∧
        0<nuisance p e n (m n w) 1)}) atTop (𝓝 0) := by
  have horacle := influence_clt ha hb s e
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha hb e n)
  let m n w := select n (data p s n w,oracle p e s n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    (((leftSum_measurable s n).prodMk (rightSum_measurable s n)).prodMk
      ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap ha hb e s
  let L := jointContrast p e s
  let C n w := clipped p e n (data p s n w)
  have heq (M : ℝ) (hM : 0<M) :
      ∀ᶠ n : ℕ in atTop,∀ w v,‖v‖≤M → C n w v=L n w v := by
    filter_upwards [positive_uniform ha hb e M] with n hn
    intro w v hv
    have he : WithLp.toLp 2 ![max (p 0/2) (nuisance p e n v 0),
        max (p 1/2) (nuisance p e n v 1)]=nuisance p e n v := by
      rw [max_eq_right (hn v hv 0),max_eq_right (hn v hv 1)]
      ext i
      fin_cases i <;> rfl
    unfold C L clipped jointContrast
    rw [he]
  have hEq (M : ℝ) (hM : 0<M) : Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ C n w v≠L n w v}) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [heq M hM] with n hn
    have H : {w | ∃ v,‖v‖≤M ∧ C n w v≠L n w v}=∅ := by
      ext w
      simp only [mem_empty_iff_false,iff_false]
      rintro ⟨v,hv,h⟩
      exact h (hn w v hv)
    rw [H,measure_empty]
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ δ≤|C n w v-regularQuadratic p e s n w v|}) atTop (𝓝 0) := by
    apply (uniform_quadratic ha hb ha1 e s M δ hM hδ).congr'
    filter_upwards [heq M hM] with n hn
    congr 1
    ext w
    constructor
    · rintro ⟨v,hv,h⟩
      exact ⟨v,hv,by rwa [hn w v hv]⟩
    · rintro ⟨v,hv,h⟩
      exact ⟨v,hv,by rwa [hn w v hv] at h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=regularQuadratic p e s)
    (o:=oracle p e s) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp hEq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data p s n w) (oracle p e s n w) 1 zero_lt_one)
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim η hη
  filter_upwards [hT,positive_uniform ha hb e R] with n hn hN
  apply (measure_mono ?_).trans_lt hn
  intro w hw
  by_contra! h
  change ¬R<‖m n w‖ at h
  have h' := le_of_not_gt h
  exact hw ⟨(half_pos ha).trans_le (hN (m n w) h' 0),(half_pos hb).trans_le (hN (m n w) h' 1)⟩


/-- On a convex slice a local maximum of a concave criterion is a
global maximum on that slice. -/
theorem local_max_global {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {D : Set E} {f : E→ℝ} (hc : ConcaveOn ℝ D f) {x : E}
    (hx : x∈D) (hm : IsLocalMax f x) : IsMaxOn f D x := by
  intro y hy
  by_contra! h
  let g (t : ℝ) := (1-t)•x+t•y
  have hg : Tendsto g (𝓝[>] 0) (𝓝 x) := by
    have hc' : Continuous g := by unfold g; fun_prop
    have H := hc'.continuousAt (x:=0)
    rw [ContinuousAt,show g 0=x by simp [g]] at H
    exact H.mono_left nhdsWithin_le_nhds
  have hlocal : ∀ᶠ t : ℝ in 𝓝[>] 0,f (g t)≤f x := hg.eventually hm
  have hlow : ∀ᶠ t : ℝ in 𝓝[>] 0,0<t := self_mem_nhdsWithin
  have hhigh : ∀ᶠ t : ℝ in 𝓝[>] 0,t<1 := mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by norm_num))
  have hsmall := hlow.and hhigh
  obtain ⟨t,ht,ht'⟩ := (hsmall.and hlocal).exists
  have H := hc.2 hx hy (show 0≤1-t by linarith [ht.2]) ht.1.le
    (show 1-t+t=1 by ring)
  change (1-t)*f x+t*f y≤f (g t) at H
  change ¬ f y≤f x at h
  nlinarith [mul_pos ht.1 (sub_pos.mpr (lt_of_not_ge h))]

def domain (p : V) (e : Fin k ↪ Fin 2) (n : ℕ) : Set F :=
  {v | 0<nuisance p e n v 0 ∧ 0<nuisance p e n v 1}

theorem physical_contrast {p : V} (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) {n : ℕ} (w : Ω) (j : Fin n)
    (hj : s.obs j w=Threshold.sampleMin s n w)
    (hd : ∀ i : Fin n,s.obs i w<1)
    (hstrict : ∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w)
    (v : F) :
    let m := Threshold.sampleMin s n w
    (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity m 1 (s.obs i w) (nuisance p e n v))-
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity m 1 (s.obs i w) p)=
      jointContrast p e s n w v := by
  let m := Threshold.sampleMin s n w
  let q := nuisance p e n v
  have hm : m<1 := by dsimp [m]; rw [← hj]; exact hd j
  have hL := NSBetaConditionalStatistics.leftSum_eq (fun i : Fin n ↦ s.obs i w) j hj hm hstrict
  have hR := NSBetaConditionalScore.conditionalSum_eq (fun i : Fin n ↦ s.obs i w) j hm hj hd
  have hL' : (∑ i ∈ Finset.univ.erase j,log ((s.obs i w-m)/(1-m)))=leftSum s n w := hL
  have hR' : (∑ i ∈ Finset.univ.erase j,log (1-(s.obs i w-m)/(1-m)))=rightSum s n w := by
    unfold rightSum NSBetaConditionalScore.conditionalSum NSBetaConditionalScore.statistic
    rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (1-s.obs i w))]
    exact hR
  change (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity m 1 (s.obs i w) q)-
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity m 1 (s.obs i w) p)=_
  unfold NSBeta.logDensity Beta.logDensity Beta.pairLogDensity jointContrast criterion data partition
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,
    Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  rw [hL',hR',Nat.cast_sub (show 1≤n from Nat.succ_le_of_lt (Nat.zero_lt_of_lt j.isLt))]
  dsimp [q]
  ring

theorem physical_concave {p : V} (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (j : Fin n) :
    ConcaveOn ℝ (domain p e n) (fun v ↦
      ∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w)
        (nuisance p e n v)) := by
  have haff (x y : F) (a b : ℝ) (hab : a+b=1) :
      nuisance p e n (a•x+b•y)=a•nuisance p e n x+b•nuisance p e n y := by
    unfold NSBetaCriticalJoint.nuisance
    rw [map_add,map_smul,map_smul,smul_add,smul_add,smul_add,smul_comm a,smul_comm b]
    have h : b = 1-a := by linarith
    subst b
    module
  have hD : Convex ℝ (domain p e n) := by
    intro x hx y hy a b ha hb hab
    change 0<nuisance p e n x 0 ∧ 0<nuisance p e n x 1 at hx
    change 0<nuisance p e n y 0 ∧ 0<nuisance p e n y 1 at hy
    change 0<nuisance p e n (a•x+b•y) 0 ∧ 0<nuisance p e n (a•x+b•y) 1
    rw [haff x y a b hab]
    change 0<a*nuisance p e n x 0+b*nuisance p e n y 0 ∧
      0<a*nuisance p e n x 1+b*nuisance p e n y 1
    have hab' : 0<a ∨ 0<b := by by_contra! h; linarith [h.1,h.2]
    rcases hab' with h | h
    · exact ⟨add_pos_of_pos_of_nonneg (mul_pos h hx.1) (mul_nonneg hb hy.1.le),
        add_pos_of_pos_of_nonneg (mul_pos h hx.2) (mul_nonneg hb hy.2.le)⟩
    · exact ⟨add_pos_of_nonneg_of_pos (mul_nonneg ha hx.1.le) (mul_pos h hy.1),
        add_pos_of_nonneg_of_pos (mul_nonneg ha hx.2.le) (mul_pos h hy.2)⟩
  refine ⟨hD,?_⟩
  intro x hx y hy a b ha hb hab
  dsimp only
  rw [haff x y a b hab,Finset.smul_sum,Finset.smul_sum,← Finset.sum_add_distrib]
  apply Finset.sum_le_sum
  intro i hi
  let m := Threshold.sampleMin s n w
  let d := (s.obs i w-m)/(1-m)
  have H := (Beta.logDensity_concave d).2 (x := (nuisance p e n x 0,nuisance p e n x 1)) (y := (nuisance p e n y 0,nuisance p e n y 1)) hx hy ha hb hab
  unfold NSBeta.logDensity Beta.logDensity
  change a*(Beta.pairLogDensity d (nuisance p e n x 0,nuisance p e n x 1)-log (1-m))+
    b*(Beta.pairLogDensity d (nuisance p e n y 0,nuisance p e n y 1)-log (1-m))≤
    Beta.pairLogDensity d (a*nuisance p e n x 0+b*nuisance p e n y 0,
      a*nuisance p e n x 1+b*nuisance p e n y 1)-log (1-m)
  change a*Beta.pairLogDensity d (nuisance p e n x 0,nuisance p e n x 1)+
    b*Beta.pairLogDensity d (nuisance p e n y 0,nuisance p e n y 1)≤
    Beta.pairLogDensity d (a*nuisance p e n x 0+b*nuisance p e n y 0,
      a*nuisance p e n x 1+b*nuisance p e n y 1) at H
  nlinarith [congrArg (fun t : ℝ ↦ t*log (1-m)) hab]

/-- The actual deleted-observation physical likelihood has a conditional
maximizer on the entire positive held/free shape slice with probability
tending to one. Its scaled shape error has the ordinary Gaussian limit. -/
theorem physical_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w ∧ s.obs i w<1) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (nuisance p e n v))
            (domain p e n) (m n w))}) atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax,hpos⟩ := exists_joint_conditional_fit ha hb ha1 e s
  refine ⟨m,hm,hlim,?_⟩
  have H := hmax.add hpos
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [NSBetaConditionalFit.beta_sample_good s hn] with w hw
  intro hbad
  by_contra hh
  have hM : IsLocalMax (jointContrast p e s n w) (m n w) := not_not.mp (fun h ↦ hh (Or.inl h))
  have hD : m n w∈domain p e n := not_not.mp (fun h ↦ hh (Or.inr h))
  obtain ⟨j,hj,hbounds,hstrict⟩ := hw
  let f (v : F) := ∑ i ∈ Finset.univ.erase j,
    NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (nuisance p e n v)
  have he (v : F) : f v-(∑ i ∈ Finset.univ.erase j,
    NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) p)=jointContrast p e s n w v :=
    physical_contrast e s w j hj (fun i ↦ (hbounds i).2) hstrict v
  have hL : IsLocalMax f (m n w) := by
    filter_upwards [hM] with v hv
    rw [← he,← he] at hv
    exact (sub_le_sub_iff_right _).mp hv
  exact hbad ⟨hD,j,hj,fun i hi ↦ ⟨hstrict i hi,(hbounds i).2⟩,
    local_max_global (physical_concave e s n w j) hD hL⟩

end Asymptotics.NSBetaConditionalJointFit
