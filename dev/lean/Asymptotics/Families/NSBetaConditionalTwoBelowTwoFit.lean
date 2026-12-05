module

public import Asymptotics.Families.NSBetaConditionalTwoBelowTwoContrast
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.NSBetaConditionalTwoBelowTwoFit

open NSBetaConditionalTwoBelowTwoStatistics NSBetaConditionalTwoBelowTwoContrast NSBetaMixedScores
open NSBetaConditionalJoint (partition regularQuadratic)
open NSBetaConditionalJointFit (positive_uniform quadratic_gap local_max_global domain)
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
    ((hpart.sub (continuous_const (y:=partition p))).const_mul ((n:ℝ)-2))
  convert H using 1
  funext x
  simp [clipped,criterion,partition,A,B]

/-- Measurable actual conditional local maximum in every held/free
shape slice, with the same inverse information as at fixed endpoints. -/
theorem exists_joint_conditional_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0<2) (hb1 : p 1<2)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p ha hb e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w) 0 ∧
        0<nuisance p e n (m n w) 1)}) atTop (𝓝 0) := by
  have horacle := influence_clt ha hb s e
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha hb e n)
  let m n w := select n (data p ha hb s n w,oracle p e s n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    (((leftSum_measurable ha hb s n).prodMk (rightSum_measurable ha hb s n)).prodMk
      ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap ha hb e s
  let L := jointContrast p ha hb e s
  let C n w := clipped p e n (data p ha hb s n w)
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
    apply (uniform_quadratic ha hb ha1 hb1 e s M δ hM hδ).congr'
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
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data p ha hb s n w) (oracle p e s n w) 1 zero_lt_one)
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


theorem physical_concave {p : V} (e : Fin k ↪ Fin 2)
    {n : ℕ} (d : Fin n→ℝ) (S : Finset (Fin n)) (m u : ℝ) :
    ConcaveOn ℝ (domain p e n) (fun v ↦
      ∑ i ∈ S,NSBeta.logDensity m u (d i)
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
  let z := (d i-m)/(u-m)
  have H := (Beta.logDensity_concave z).2 (x := (nuisance p e n x 0,nuisance p e n x 1)) (y := (nuisance p e n y 0,nuisance p e n y 1)) hx hy ha hb hab
  unfold NSBeta.logDensity Beta.logDensity
  change a*(Beta.pairLogDensity z (nuisance p e n x 0,nuisance p e n x 1)-log (u-m))+
    b*(Beta.pairLogDensity z (nuisance p e n y 0,nuisance p e n y 1)-log (u-m))≤
    Beta.pairLogDensity z (a*nuisance p e n x 0+b*nuisance p e n y 0,
      a*nuisance p e n x 1+b*nuisance p e n y 1)-log (u-m)
  change a*Beta.pairLogDensity z (nuisance p e n x 0,nuisance p e n x 1)+
    b*Beta.pairLogDensity z (nuisance p e n y 0,nuisance p e n y 1)≤
    Beta.pairLogDensity z (a*nuisance p e n x 0+b*nuisance p e n y 0,
      a*nuisance p e n x 1+b*nuisance p e n y 1) at H
  nlinarith [congrArg (fun t : ℝ ↦ t*log (u-m)) hab]




/-- Reflection's sample minimum is one minus the actual sample maximum. -/
theorem upper_eq_max {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) {n : ℕ} (hn : 0<n) (w : Ω) :
    1-Threshold.sampleMin (reflect ha hb s) n w=Threshold.sampleMax s n w := by
  apply eq_of_forall_gt_iff
  intro x
  rw [Threshold.sampleMax_lt_iff _ hn]
  rw [show 1-Threshold.sampleMin (reflect ha hb s) n w<x ↔
    1-x<Threshold.sampleMin (reflect ha hb s) n w by constructor <;> intro h <;> linarith,
    Threshold.lt_sampleMin_iff _ hn]
  simp_rw [reflect_obs ha hb s]
  constructor <;> intro h i hi <;> linarith [h i hi]

theorem physical_contrast {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) {n : ℕ} (hn : 1<n) (w : Ω)
    (j k : Fin n) (hjk : j≠k)
    (hj : s.obs j w=Threshold.sampleMin s n w)
    (hk : s.obs k w=1-Threshold.sampleMin (reflect ha hb s) n w)
    (hL : ∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w)
    (hR : ∀ i : Fin n,i≠k → s.obs i w<1-Threshold.sampleMin (reflect ha hb s) n w)
    (v : F) :
    let m := Threshold.sampleMin s n w
    let u := 1-Threshold.sampleMin (reflect ha hb s) n w
    let S := (Finset.univ.erase j).erase k
    (∑ i∈S,NSBeta.logDensity m u (s.obs i w) (nuisance p e n v))-
      (∑ i∈S,NSBeta.logDensity m u (s.obs i w) p)=jointContrast p ha hb e s n w v := by
  let m := Threshold.sampleMin s n w
  let u := 1-Threshold.sampleMin (reflect ha hb s) n w
  let S := (Finset.univ.erase j).erase k
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  have hW : m<u := by have H := hL k hjk.symm; rw [hk] at H; exact H
  have hWidth : width ha hb s n w=u-m := by unfold width u m; ring
  have hleft := sum_eq d hjk hj hk hW hL
  have hleft' : (∑ i∈S,log ((d i-m)/(u-m)))=leftSum ha hb s n w := by
    rw [hleft]
    unfold leftSum
    rw [hWidth]
  let t := reflect ha hb s
  let d' : Fin n→ℝ := fun i ↦ t.obs i w
  have he (i : Fin n) : d' i=1-d i := reflect_obs ha hb s i w
  have hj' : d' k=1-u := by rw [he]; change 1-s.obs k w=1-u; rw [hk]
  have hk' : d' j=1-m := by rw [he]; change 1-s.obs j w=1-m; rw [hj]
  have hstrict (i : Fin n) (hi : i≠k) : 1-u<d' i := by rw [he]; exact sub_lt_sub_left (hR i hi) 1
  have hright := sum_eq d' hjk.symm hj' hk' (by linarith : 1-u<1-m) hstrict
  have hright' : (∑ i∈S,log (1-(d i-m)/(u-m)))=rightSum ha hb s n w := by
    have hEq (i : Fin n) : 1-(d i-m)/(u-m)=(d' i-(1-u))/((1-m)-(1-u)) := by
      rw [he]
      field_simp [(sub_pos.mpr hW).ne']
      ring
    simp_rw [hEq]
    unfold S
    rw [show (Finset.univ.erase j).erase k=(Finset.univ.erase k).erase j by ext i; simp [and_comm],hright]
    unfold rightSum
    have hmin : 1-u=Threshold.sampleMin t n w := by unfold u t; ring
    have hW' : (1-m)-(1-u)=width ha hb s n w := by rw [hWidth]; ring
    rw [hW',hmin]
  have hcard : S.card=n-2 := by
    unfold S
    rw [Finset.card_erase_of_mem (Finset.mem_erase.mpr ⟨hjk.symm,Finset.mem_univ _⟩),
      Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin]
    omega
  change (∑ i∈S,NSBeta.logDensity m u (d i) (nuisance p e n v))-
      (∑ i∈S,NSBeta.logDensity m u (d i) p)=_
  unfold NSBeta.logDensity Beta.logDensity Beta.pairLogDensity jointContrast criterion data partition
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,
    hcard,nsmul_eq_mul,Nat.cast_sub (show 2≤n by omega)]
  rw [hleft',hright']
  ring

/-- Conditional shape MLE after plugging in both sample extremes and
deleting both of them. The positive held/free shape slice is maximized
globally; the two deleted-edge exponents are strictly subunit. -/
theorem physical_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0<2) (hb1 : p 1<2)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j k : Fin n,j≠k ∧ s.obs j w=Threshold.sampleMin s n w ∧
          s.obs k w=Threshold.sampleMax s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          (∀ i : Fin n,i≠k → s.obs i w<Threshold.sampleMax s n w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ (Finset.univ.erase j).erase k,
            NSBeta.logDensity (Threshold.sampleMin s n w) (Threshold.sampleMax s n w)
              (s.obs i w) (nuisance p e n v)) (domain p e n) (m n w))}) atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax,hpos⟩ := exists_joint_conditional_fit ha hb ha1 hb1 e s
  refine ⟨m,hm,hlim,?_⟩
  have H := hmax.add hpos
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  apply le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [sample_good ha hb s hn] with w hw
  intro hbad
  by_contra hh
  have hM : IsLocalMax (jointContrast p ha hb e s n w) (m n w) := not_not.mp (fun h ↦ hh (Or.inl h))
  have hD : m n w∈domain p e n := not_not.mp (fun h ↦ hh (Or.inr h))
  obtain ⟨j,k,hjk,hj,hk,hL,hR⟩ := hw
  let a := Threshold.sampleMin s n w
  let b := 1-Threshold.sampleMin (reflect ha hb s) n w
  let S := (Finset.univ.erase j).erase k
  let f (v : F) := ∑ i∈S,NSBeta.logDensity a b (s.obs i w) (nuisance p e n v)
  have he (v : F) : f v-(∑ i∈S,NSBeta.logDensity a b (s.obs i w) p)=jointContrast p ha hb e s n w v :=
    physical_contrast ha hb e s hn w j k hjk hj hk hL hR v
  have hlocal : IsLocalMax f (m n w) := by
    filter_upwards [hM] with v hv
    rw [← he,← he] at hv
    exact (sub_le_sub_iff_right _).mp hv
  have hg := local_max_global (physical_concave e (fun i ↦ s.obs i w) S a b) hD hlocal
  have hbmax : b=Threshold.sampleMax s n w := upper_eq_max ha hb s (by omega) w
  apply hbad
  refine ⟨hD,j,k,hjk,hj,?_,hL,?_,?_⟩
  · exact hk.trans hbmax
  · rw [← hbmax]; exact hR
  · rw [← hbmax]; exact hg

end Asymptotics.NSBetaConditionalTwoBelowTwoFit
