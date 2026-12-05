module

public import Asymptotics.Families.NSBetaTwoCriticalJoint
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.NSBetaTwoCriticalFit

open NSBetaTwoCriticalScores NSBetaTwoCriticalJoint NSBetaMixedScores NSBetaMixedContrast
open NSBetaCriticalJoint (nuisance nuisance_norm)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "Z" => ℝ×ℝ×F
local notation "r" => Endpoint.criticalRate

theorem quadratic_gap (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2) :
    ∃ κ>0,∀ n w z,κ*‖z-oracle s e n w‖^2≤quadratic s e n w (oracle s e n w)-quadratic s e n w z := by
  obtain ⟨κl,hκl,hL⟩ := NSBetaCriticalFit.quadratic_gap (p:=truth)
    (by norm_num [truth]) (by norm_num [truth]) e s
  let κ := min κl (coefficient/2)
  refine ⟨κ,lt_min hκl (half_pos coefficient_pos),?_⟩
  intro n w z
  let o := oracle s e n w
  let z' : ℝ×F := (z.1,z.2.2)
  let o' : ℝ×F := (o.1,o.2.2)
  have he : NSBetaCriticalFit.oracle truth e s n w=o' := by
    unfold o' o NSBetaTwoCriticalJoint.oracle NSBetaCriticalFit.oracle
    rw [(rows_eq s n w).1]
    rfl
  have hL' := hL n w z'
  rw [he] at hL'
  have hR : coefficient*o.2.1=rightRow s n w := by
    change coefficient*(rightRow s n w/coefficient)=_
    field_simp [coefficient_pos.ne']
  have hEq : quadratic s e n w o-quadratic s e n w z =
      (NSBetaCriticalJoint.quadratic truth e s n w o'-NSBetaCriticalJoint.quadratic truth e s n w z')+
      coefficient*(z.2.1-o.2.1)^2/2 := by
    unfold quadratic o' z'
    rw [← hR]
    ring
  rw [hEq]
  have h1 := (mul_le_mul_of_nonneg_right (min_le_left κl (coefficient/2))
    (sq_nonneg ‖z'-o'‖)).trans hL'
  have h2 : κ*|z.2.1-o.2.1|^2≤coefficient*(z.2.1-o.2.1)^2/2 := by
    rw [sq_abs]
    exact (mul_le_mul_of_nonneg_right (min_le_right κl (coefficient/2)) (sq_nonneg _)).trans_eq (by ring)
  have hκ0 : 0≤κ := (lt_min hκl (half_pos coefficient_pos)).le
  have hnorm : ‖z-o‖=max ‖z'-o'‖ |z.2.1-o.2.1| := by
    simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,z',o',Real.norm_eq_abs]
    ac_rfl
  rw [hnorm]
  rcases le_total ‖z'-o'‖ |z.2.1-o.2.1| with h|h
  · rw [max_eq_right h]
    exact h2.trans (le_add_of_nonneg_left ((mul_nonneg hκ0 (sq_nonneg _)).trans h1))
  · rw [max_eq_left h]
    exact h1.trans (le_add_of_nonneg_right (div_nonneg (mul_nonneg coefficient_pos.le (sq_nonneg _)) (by norm_num)))

abbrev Data (n : ℕ) := (Fin n→ℝ)×ℝ
noncomputable def floorGap (n : ℕ) := (1+|r n|)⁻¹

noncomputable def clipped (e : Fin k ↪ Fin 2) (n : ℕ) (d : Data n) (z : Z) :=
  let A := max 1 (nuisance truth e n z.2.2 0)
  let B := max 1 (nuisance truth e n z.2.2 1)
  let u := z.1/r n
  let v := z.2.1/r n
  (A-1)*(∑ i,log (max (floorGap n) (d.1 i+u)))+
    (B-1)*(∑ i,log (max (floorGap n) (1-d.1 i+v)))-
    (n:ℝ)*(A+B-1)*log (max (floorGap n) (1+u+v))-(n:ℝ)*Beta.logPartition (A,B)-d.2

theorem clipped_continuous (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : Data n×Z ↦ clipped e n x.1 x.2) := by
  let T := Data n×Z
  let A (x : T) := max 1 (nuisance truth e n x.2.2.2 0)
  let B (x : T) := max 1 (nuisance truth e n x.2.2.2 1)
  let u (x : T) := x.2.1/r n
  let v (x : T) := x.2.2.1/r n
  have hq : Continuous (fun x : T ↦ nuisance truth e n x.2.2.2) := by unfold NSBetaCriticalJoint.nuisance; fun_prop
  have hA : Continuous A := continuous_const.max ((PiLp.continuous_apply 2 _ 0).comp hq)
  have hB : Continuous B := continuous_const.max ((PiLp.continuous_apply 2 _ 1).comp hq)
  have hposA (x : T) : 0<A x := zero_lt_one.trans_le (le_max_left _ _)
  have hposB (x : T) : 0<B x := zero_lt_one.trans_le (le_max_left _ _)
  have hG : ContinuousOn (log ∘ Gamma) (Ioi (0:ℝ)) :=
    fun _ hx ↦ (Beta.analyticAt_logGamma hx).continuousAt.continuousWithinAt
  have hpart : Continuous (fun x : T ↦ Beta.logPartition (A x,B x)) := by
    have H := ((hG.comp_continuous hA hposA).add (hG.comp_continuous hB hposB)).sub
      (hG.comp_continuous (hA.add hB) (fun x ↦ add_pos (hposA x) (hposB x)))
    convert H using 1
    funext x
    exact Beta.logPartition_eq (show (A x,B x)∈UnivariateML.Beta.domain from ⟨hposA x,hposB x⟩)
  have hfloor : 0<floorGap n := by unfold floorGap; positivity
  have hu : Continuous u := by unfold u; fun_prop
  have hv : Continuous v := by unfold v; fun_prop
  have hleft : Continuous (fun x : T ↦ ∑ i,log (max (floorGap n) (x.1.1 i+u x))) := by
    apply continuous_finsetSum
    intro i _
    exact (continuous_const.max (((continuous_apply i).comp (continuous_fst.comp continuous_fst)).add hu)).log
      (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have hright : Continuous (fun x : T ↦ ∑ i,log (max (floorGap n) (1-x.1.1 i+v x))) := by
    apply continuous_finsetSum
    intro i _
    exact (continuous_const.max ((continuous_const.sub ((continuous_apply i).comp
      (continuous_fst.comp continuous_fst))).add hv)).log (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have hw : Continuous (fun x : T ↦ log (max (floorGap n) (1+u x+v x))) :=
    (continuous_const.max ((continuous_const.add hu).add hv)).log (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have H := ((((hA.sub (continuous_const (y:=(1:ℝ)))).mul hleft).add ((hB.sub (continuous_const (y:=(1:ℝ)))).mul hright)).sub
    ((continuous_const (y:=(n:ℝ))).mul (((hA.add hB).sub (continuous_const (y:=(1:ℝ)))).mul hw))).sub ((continuous_const (y:=(n:ℝ))).mul hpart)
  have HH := H.sub (continuous_snd.comp continuous_fst : Continuous (fun x : T ↦ x.1.2))
  convert HH using 1
  funext x
  unfold clipped
  dsimp [A,B,u,v]
  ring

noncomputable def data (s : IIDSample P (betaMeasure 2 2)) (n : ℕ) (w : Ω) : Data n :=
  ((fun i ↦ s.obs i w),contrast (fun i : Fin n ↦ s.obs i w) 2 2 0 0)

theorem data_measurable (s : IIDSample P (betaMeasure 2 2)) (n : ℕ) :
    AEMeasurable (data s n) P := by
  have H := NSBetaCriticalFit.data_measurable truth s n
  exact H.fst.prodMk H.snd.snd

def feasible (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2)
    (n : ℕ) (w : Ω) (z : Z) :=
  0<nuisance truth e n z.2.2 0 ∧ 0<nuisance truth e n z.2.2 1 ∧
    0<1+z.1/r n+z.2.1/r n ∧
    ∀ i : Fin n,0<s.obs i w+z.1/r n ∧ 0<1-s.obs i w+z.2.1/r n

theorem clip_eq_probability (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2) (M : ℝ) (hM : 0<M) :
    Tendsto (fun n ↦ P {w | ∃ z : Z,‖z‖≤M ∧
      (clipped e n (data s n w) z≠jointContrast s e n w z ∨ ¬feasible s e n w z)}) atTop (𝓝 0) := by
  have H := (clearance s (M+1) (by positivity)).add (clearance (reflectSample s) (M+1) (by positivity))
  rw [zero_add] at H
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (2*M+1)),
    hs.eventually (eventually_gt_atTop M),eventually_gt_atTop (0:ℕ)] with n hn hS hn0
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨z,hz,hbad⟩
  by_contra h
  obtain ⟨hx,hy,hv⟩ : |z.1|≤M ∧ |z.2.1|≤M ∧ ‖z.2.2‖≤M := by
    simpa [Prod.norm_def,Real.norm_eq_abs] using hz
  have hr : 0<r n := by linarith
  have hu : |z.1/r n|≤M/r n := by rw [abs_div,abs_of_pos hr]; gcongr
  have hv' : |z.2.1/r n|≤M/r n := by rw [abs_div,abs_of_pos hr]; gcongr
  have hfloor : 0<floorGap n := by unfold floorGap; positivity
  have hf : floorGap n≤(r n)⁻¹ := by
    unfold floorGap
    exact inv_anti₀ hr (by rw [abs_of_pos hr]; linarith)
  have hwidth : floorGap n≤1+z.1/r n+z.2.1/r n := by
    have H := (div_lt_iff₀ hr).mpr (show 2*M+1<1*r n by simpa using hn)
    rw [add_div,mul_div_assoc] at H
    linarith [neg_abs_le (z.1/r n),neg_abs_le (z.2.1/r n),show (r n)⁻¹=1/r n by rw [one_div]]
  have hleft (i : Fin n) : floorGap n≤s.obs i w+z.1/r n := by
    have H := lt_of_not_ge (fun h' ↦ h (Or.inl ⟨i,h'⟩) :
      ¬s.obs i w≤(M+1)/r n)
    rw [add_div] at H
    linarith [neg_abs_le (z.1/r n),show (r n)⁻¹=1/r n by rw [one_div]]
  have hright (i : Fin n) : floorGap n≤1-s.obs i w+z.2.1/r n := by
    have H := lt_of_not_ge (fun h' ↦ h (Or.inr ⟨i,h'⟩) :
      ¬(reflectSample s).obs i w≤(M+1)/r n)
    rw [reflectSample_obs,add_div] at H
    linarith [neg_abs_le (z.2.1/r n),show (r n)⁻¹=1/r n by rw [one_div]]
  have hq (i : Fin 2) : 1≤nuisance truth e n z.2.2 i := by
    have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have H := (nuisance_norm (p:=truth) e hn0 z.2.2 i).trans (div_le_div_of_nonneg_right hv hs'.le)
    have h1 : M/sqrt (n:ℝ)<1 := (div_lt_iff₀ hs').mpr (by linarith)
    have hi : truth i=2 := by fin_cases i <;> rfl
    rw [hi] at H
    linarith [(abs_le.mp H).1]
  apply hbad.elim
  · intro hh
    apply hh
    unfold clipped data jointContrast contrast
    dsimp only
    rw [max_eq_right (hq 0),max_eq_right (hq 1),max_eq_right hwidth]
    simp_rw [max_eq_right (hleft _),max_eq_right (hright _)]
  · intro hh
    exact hh ⟨zero_lt_one.trans_le (hq 0),zero_lt_one.trans_le (hq 1),hfloor.trans_le hwidth,
      fun i ↦ ⟨hfloor.trans_le (hleft i),hfloor.trans_le (hright i)⟩⟩


/-- Joint local maximizer for the double-critical truth. Both endpoint
coordinates have critical rate and the two Gaussian endpoint limits
are independent of each other and of the regular shape block. -/
theorem exists_joint_fit (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2) :
    ∃ m : ℕ→Ω→Z, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 coefficient⁻¹.toNNReal).prod ((gaussianReal 0 coefficient⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo truth e)⁻¹))) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast s e n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible s e n w (m n w)}) atTop (𝓝 0) := by
  have horacle := oracle_limit s e
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector
    (clipped_continuous e n)
  let m n w := select n (data s n w,oracle s e n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data_measurable s n).prodMk ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap s e
  let L := jointContrast s e
  let C n w := clipped e n (data s n w)
  have heq (M : ℝ) (hM : 0<M) : Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (clip_eq_probability s e M hM) (fun _ ↦ bot_le)
    exact fun n ↦ measure_mono (fun w ⟨z,hz,h⟩ ↦ ⟨z,hz,Or.inl h⟩)
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ δ≤|C n w z-quadratic s e n w z|}) atTop (𝓝 0) := by
    have H := (uniform_quadratic s e M δ hM hδ).add (heq M hM)
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
    intro n
    apply le_trans (measure_mono (t:={w | ∃ z,‖z‖≤M ∧ δ≤|L n w z-quadratic s e n w z|} ∪
      {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) ?_) (measure_union_le _ _)
    rintro w ⟨z,hz,herr⟩
    by_cases h : C n w z=L n w z
    · left; exact ⟨z,hz,h ▸ herr⟩
    · right; exact ⟨z,hz,h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic s e)
    (o:=oracle s e) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp heq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data s n w) (oracle s e n w) 1 zero_lt_one)
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim (η/2) hη2
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have he := clip_eq_probability s e M hM
  filter_upwards [hT,he.eventually (Iio_mem_nhds hη2)] with n hT he
  have hs : {w | ¬feasible s e n w (m n w)} ⊆
    {w | R<‖m n w‖} ∪ {w | ∃ z : Z,‖z‖≤M ∧
      (C n w z≠L n w z ∨ ¬feasible s e n w z)} := by
    intro w hw
    by_cases h : R<‖m n w‖
    · exact Or.inl h
    · exact Or.inr ⟨m n w,(le_of_not_gt h).trans (by dsimp [M]; linarith),Or.inr hw⟩
  have hhalf : η/2+η/2=η := by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact (measure_mono hs).trans_lt ((measure_union_le _ _).trans_lt (hhalf ▸ ENNReal.add_lt_add hT he))


end Asymptotics.NSBetaTwoCriticalFit
