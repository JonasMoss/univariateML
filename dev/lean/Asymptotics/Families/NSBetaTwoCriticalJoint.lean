module

public import Asymptotics.Families.NSBetaTwoCriticalScores
public import Asymptotics.Families.NSBetaTwoEdgeInteraction
import all Asymptotics.Families.Beta
import all Asymptotics.Endpoint.TriangCharacteristic

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.NSBetaTwoCriticalJoint

open NSBetaTwoCriticalScores NSBetaMixedScores NSBetaMixedContrast
open NSBetaCriticalJoint (nuisance nuisance_norm regularScore)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "Z" => ℝ×ℝ×F
local notation "r" => Endpoint.criticalRate

noncomputable def leftRow (s : IIDSample P (betaMeasure 2 2)) :=
  Endpoint.Triang.rowSum s leftScore (fun n ↦ (r n)⁻¹)
noncomputable def rightRow (s : IIDSample P (betaMeasure 2 2)) :=
  Endpoint.Triang.rowSum s rightScore (fun n ↦ (r n)⁻¹)

noncomputable def oracle (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2)
    (n : ℕ) (w : Ω) : Z :=
  (leftRow s n w/coefficient,rightRow s n w/coefficient,normalizedScore s (influence truth e) n w)

noncomputable def jointContrast (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2)
    (n : ℕ) (w : Ω) (z : Z) :=
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  let q := nuisance truth e n z.2.2
  contrast d (q 0) (q 1) (z.1/r n) (z.2.1/r n)-contrast d 2 2 0 0

noncomputable def quadratic (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2)
    (n : ℕ) (w : Ω) (z : Z) :=
  NSBetaCriticalJoint.quadratic truth e s n w (z.1,z.2.2)+
    rightRow s n w*z.2.1-coefficient*z.2.1^2/2

theorem coefficient_pos : 0<coefficient :=
  NSBetaCriticalJoint.coefficient_pos (p:=truth) (by norm_num [truth]) (by norm_num [truth])

theorem rows_eq (s : IIDSample P (betaMeasure 2 2)) (n : ℕ) (w : Ω) :
    leftRow s n w=NSBetaCriticalJoint.endpointScore truth s n w ∧
    rightRow s n w=NSBetaCriticalJoint.endpointScore truth (reflectSample s) n w := by
  constructor
  · unfold leftRow Endpoint.Triang.rowSum NSBetaCriticalJoint.endpointScore leftScore
    change (r n)⁻¹*(∑ i ∈ Finset.range n,((s.obs i w)⁻¹-3))=
      (∑ i ∈ Finset.range n,((s.obs i w)⁻¹-((2:ℝ)+2-1)/(2-1)))/r n
    norm_num
    ring
  · unfold rightRow Endpoint.Triang.rowSum NSBetaCriticalJoint.endpointScore rightScore
    simp_rw [reflectSample_obs]
    change (r n)⁻¹*(∑ i ∈ Finset.range n,((1-s.obs i w)⁻¹-3))=
      (∑ i ∈ Finset.range n,((1-s.obs i w)⁻¹-((2:ℝ)+2-1)/(2-1)))/r n
    norm_num
    ring

theorem oracle_limit (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2) :
    TendstoInDistribution (oracle s e) atTop id (fun _ ↦ P)
      ((gaussianReal 0 coefficient⁻¹.toNNReal).prod ((gaussianReal 0 coefficient⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInfo truth e)⁻¹))) := by
  let G := gaussianReal 0 coefficient.toNNReal
  let G' := gaussianReal 0 coefficient⁻¹.toNNReal
  let N := multivariateGaussian 0 (freeInfo truth e)⁻¹
  let T : Z→Z := Prod.map (fun x ↦ x/coefficient) (Prod.map (fun x ↦ x/coefficient) id)
  have hT : Continuous T := (continuous_id.div_const _).prodMap
    ((continuous_id.div_const _).prodMap continuous_id)
  have H := (joint_limit s e).continuous_comp hT
  have hm : Measurable (fun x : ℝ ↦ x/coefficient) := by fun_prop
  have hG : G.map (fun x ↦ x/coefficient)=G' := by
    unfold G G'
    rw [gaussianReal_map_div_const,zero_div]
    congr 2
    apply NNReal.eq
    simp only [NNReal.coe_div,Real.coe_toNNReal _ coefficient_pos.le,NNReal.coe_mk,
      Real.coe_toNNReal _ (inv_nonneg.mpr coefficient_pos.le)]
    field_simp [coefficient_pos.ne']
  have hmap : (G.prod (G.prod N)).map T=G'.prod (G'.prod N) := by
    unfold T
    rw [← Measure.map_prod_map _ _ hm (hm.prodMap measurable_id),
      ← Measure.map_prod_map _ _ hm measurable_id,hG,Measure.map_id]
  let : IsProbabilityMeasure ((G.prod (G.prod N)).map (T ∘ id)) :=
    (Measure.isProbabilityMeasure_map_iff (hT.measurable.comp measurable_id).aemeasurable).mpr inferInstance
  have hEq : (⟨(G.prod (G.prod N)).map (T ∘ id),inferInstance⟩ : ProbabilityMeasure Z)=
      ⟨(G'.prod (G'.prod N)).map id,inferInstance⟩ := by
    apply Subtype.ext
    change (G.prod (G.prod N)).map (T ∘ id)=(G'.prod (G'.prod N)).map id
    rw [Function.comp_id,hmap,Measure.map_id]
  refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
  exact hEq ▸ H.tendsto

theorem contrast_reflect {n : ℕ} (d : Fin n→ℝ) {a b : ℝ} (ha : 0<a) (hb : 0<b) (u v : ℝ) :
    contrast d a b u v=contrast (fun i ↦ 1-d i) b a v u := by
  have hB : Beta.logPartition (a,b)=Beta.logPartition (b,a) := by
    rw [Beta.logPartition_eq (show (a,b)∈UnivariateML.Beta.domain from ⟨ha,hb⟩),
      Beta.logPartition_eq (show (b,a)∈UnivariateML.Beta.domain from ⟨hb,ha⟩)]
    simp only [Prod.fst,Prod.snd]
    rw [add_comm (log (Gamma a)) (log (Gamma b)),add_comm a b]
  unfold contrast
  rw [hB]
  simp only [sub_sub_cancel]
  rw [show 1+u+v=1+v+u by ring,show a+b-1=b+a-1 by ring]
  ring

theorem width_split {n : ℕ} (d : Fin n→ℝ) (q : V) (x y R M : ℝ)
    (hr : 0<R) (hM : 0≤M) (hx : |x|≤M) (hy : |y|≤M)
    (hC : |q 0+q 1-1|≤5) (hRM : 4*M≤R) :
    |(contrast d (q 0) (q 1) (x/R) (y/R)-contrast d 2 2 0 0)-
      ((contrast d (q 0) (q 1) (x/R) 0-contrast d 2 2 0 0)+
       (contrast d (q 0) (q 1) 0 (y/R)-contrast d (q 0) (q 1) 0 0))|≤
      20*M^2*((n:ℝ)/R^2) := by
  have H := NSBetaTwoEdgeInteraction.scaled_split_bound d 2 2 (q 0) (q 1) x y R R M 5 hr hr hM hx hy hC hRM hRM
  convert H using 2 <;> ring


theorem clearance (s : IIDSample P (betaMeasure 2 2)) (M : ℝ) (hM : 0<M) :
    Tendsto (fun n ↦ P {w | ∃ i : Fin n,s.obs i w≤M/r n}) atTop (𝓝 0) := by
  let := isProbabilityMeasureBeta (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  have he := NSBetaEdge.edge (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  exact (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
    (Edge.Gaussian.critical_clearance he.1 s M hM)

theorem uniform_quadratic (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2)
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ z : Z,‖z‖≤M ∧
      ε≤|jointContrast s e n w z-quadratic s e n w z|}) atTop (𝓝 0) := by
  let R := reflectSample s
  have ha : truth 0=2 := rfl
  have hb : 0<truth 1 := by norm_num [truth]
  have hL := NSBetaCriticalJoint.uniform_joint ha hb e s M (ε/4) hM (by positivity)
  have hR := NSBetaCriticalJoint.uniform_endpoint ha hb R M (ε/4) hM (by positivity)
  have hX := NSBetaMixedUniform.uniform_mixed (a:=2) (b:=2) (by norm_num) (by norm_num)
    R r Endpoint.criticalRate_atTop Endpoint.GPDJoint.critical_sqrt_ratio M M (ε/4)
      hM hM (by positivity)
  have hC := clearance R (2*M+1) (by positivity)
  have H := ((hL.add hR).add hX).add hC
  simp only [add_zero] at H
  have hwidth0 := NSBetaEdge.critical_negligible.const_mul (20*M^2)
  rw [mul_zero] at hwidth0
  have hwidth := hwidth0.eventually (Iio_mem_nhds (show 0<ε/4 by positivity))
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (4*M)),
    hs.eventually (eventually_gt_atTop M),hwidth,eventually_gt_atTop (0:ℕ)] with n hrn hsn hwidth hn
  have hr : 0<r n := by linarith
  have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let A := {w | ∃ z : ℝ×F,‖z‖≤M ∧
    ε/4≤|NSBetaCriticalJoint.jointContrast truth e s n w z-NSBetaCriticalJoint.quadratic truth e s n w z|}
  let B := {w | ∃ y : ℝ,|y|≤M ∧
    ε/4≤|contrast (fun i : Fin n ↦ R.obs i w) 2 2 (y/r n) 0-
      contrast (fun i : Fin n ↦ R.obs i w) 2 2 0 0-rightRow s n w*y+coefficient*y^2/2|}
  let D := {w | ∃ u A B : ℝ,|u|≤M/r n ∧ |A-2|≤M/sqrt (n:ℝ) ∧ |B-2|≤M/sqrt (n:ℝ) ∧
    (∀ i : Fin n,|u|≤R.obs i w/2) ∧ ε/4≤|contrast (fun i : Fin n ↦ R.obs i w) A B u 0-
      contrast (fun i : Fin n ↦ R.obs i w) 2 2 u 0-
      (contrast (fun i : Fin n ↦ R.obs i w) A B 0 0-contrast (fun i : Fin n ↦ R.obs i w) 2 2 0 0)|}
  let E := {w | ∃ i : Fin n,R.obs i w≤(2*M+1)/r n}
  have hsub : {w | ∃ z : Z,‖z‖≤M ∧ ε≤|jointContrast s e n w z-quadratic s e n w z|}⊆
      ((A∪B)∪D)∪E := by
    rintro w ⟨z,hz,herr⟩
    by_contra hbad
    have hparts : |z.1|≤M ∧ |z.2.1|≤M ∧ ‖z.2.2‖≤M := by simpa [Prod.norm_def,Real.norm_eq_abs] using hz
    obtain ⟨hx,hy,hv⟩ := hparts
    let q := nuisance truth e n z.2.2
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    let b : Fin n→ℝ := fun i ↦ R.obs i w
    have hcoord (i : Fin 2) : |q i-2|≤M/sqrt (n:ℝ) :=
      by
      have H := (nuisance_norm (p:=truth) e hn z.2.2 i).trans (div_le_div_of_nonneg_right hv hs'.le)
      fin_cases i <;> exact H
    have hM1 : M/sqrt (n:ℝ)≤1 := (div_le_iff₀ hs').mpr (by linarith)
    have hq (i : Fin 2) : 0<q i := by linarith [(abs_le.mp ((hcoord i).trans hM1)).1]
    have hq5 : |q 0+q 1-1|≤5 := by
      have H := abs_le.mp ((hcoord 0).trans hM1)
      have H' := abs_le.mp ((hcoord 1).trans hM1)
      exact abs_le.mpr ⟨by linarith,by linarith⟩
    have hW := width_split d q z.1 z.2.1 (r n) M hr hM.le hx hy hq5 hrn.le
    have hW' : |jointContrast s e n w z-
      ((contrast d (q 0) (q 1) (z.1/r n) 0-contrast d 2 2 0 0)+
       (contrast d (q 0) (q 1) 0 (z.2.1/r n)-contrast d (q 0) (q 1) 0 0))|<ε/4 :=
      hW.trans_lt (by simpa using hwidth)
    let L := NSBetaCriticalJoint.jointContrast truth e s n w (z.1,z.2.2)
    let Q := NSBetaCriticalJoint.quadratic truth e s n w (z.1,z.2.2)
    have hL' : |L-Q|<ε/4 :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl ⟨(z.1,z.2.2),by
        change max ‖z.1‖ ‖z.2.2‖≤M
        rw [Real.norm_eq_abs]; exact max_le hx hv,h⟩)))
    have hB' : |contrast b 2 2 (z.2.1/r n) 0-contrast b 2 2 0 0-
      rightRow s n w*z.2.1+coefficient*z.2.1^2/2|<ε/4 :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr ⟨_,hy,h⟩)))
    have hY : |z.2.1/r n|≤M/r n := by rw [abs_div,abs_of_pos hr]; gcongr
    have hgap (i : Fin n) : |z.2.1/r n|≤R.obs i w/2 := by
      have H := lt_of_not_ge (fun h ↦ hbad (Or.inr ⟨i,h⟩)) 
      have h : 2*M/r n≤R.obs i w := by
        apply le_trans _ H.le
        exact div_le_div_of_nonneg_right (by linarith) hr.le
      rw [mul_div_assoc] at h
      linarith
    have hD' : |contrast b (q 1) (q 0) (z.2.1/r n) 0-contrast b 2 2 (z.2.1/r n) 0-
      (contrast b (q 1) (q 0) 0 0-contrast b 2 2 0 0)|<ε/4 :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨_,q 1,q 0,hY,hcoord 1,hcoord 0,hgap,h⟩))
    have he (a b' u v : ℝ) (ha : 0<a) (hb : 0<b') :
      contrast d a b' u v=contrast b b' a v u := by
      rw [contrast_reflect d ha hb u v]
      congr 1
      funext i
      exact (reflectSample_obs s i w).symm
    have hW'' : |jointContrast s e n w z-(L+
      (contrast b (q 1) (q 0) (z.2.1/r n) 0-contrast b (q 1) (q 0) 0 0))|<ε/4 := by
      rw [← he _ _ 0 _ (hq 0) (hq 1),← he _ _ 0 0 (hq 0) (hq 1)]
      exact hW'
    let U := contrast b (q 1) (q 0) (z.2.1/r n) 0-contrast b (q 1) (q 0) 0 0
    let C := contrast b 2 2 (z.2.1/r n) 0-contrast b 2 2 0 0
    let Y := rightRow s n w*z.2.1-coefficient*z.2.1^2/2
    have hE : |U-C|<ε/4 := by
      convert hD' using 2 <;> unfold U C <;> ring
    have hF : |C-Y|<ε/4 := by
      convert hB' using 2 <;> unfold C Y <;> ring
    have hEq : jointContrast s e n w z-quadratic s e n w z=
      ((jointContrast s e n w z-(L+U))+(L-Q))+((U-C)+(C-Y)) := by
      unfold quadratic Q Y
      ring
    rw [hEq] at herr
    have H := abs_add_le ((jointContrast s e n w z-(L+U))+(L-Q)) ((U-C)+(C-Y))
    have H' := abs_add_le (jointContrast s e n w z-(L+U)) (L-Q)
    have H'' := abs_add_le (U-C) (C-Y)
    linarith [herr.trans H,hW'',hL',hE,hF,H',H'']
  have hP := (measure_mono (μ:=P) hsub).trans ((measure_union_le _ _).trans
    (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl))
  have hB : B={w | ∃ y : ℝ,|y|≤M ∧
    ε/4≤|contrast (fun i : Fin n ↦ R.obs i w) (truth 0) (truth 1) (y/NSBetaCriticalJoint.rate n) 0-
      contrast (fun i : Fin n ↦ R.obs i w) (truth 0) (truth 1) 0 0-
      NSBetaCriticalJoint.endpointScore truth R n w*y+NSBetaCriticalJoint.coefficient truth*y^2/2|} := by
    ext w
    simp only [B,mem_setOf_eq,(rows_eq s n w).2,show NSBetaCriticalJoint.coefficient truth=coefficient from rfl,
      show truth 0=2 from rfl,show truth 1=2 from rfl,NSBetaCriticalJoint.rate]
    rfl
  rw [hB] at hP
  exact hP

end Asymptotics.NSBetaTwoCriticalJoint
