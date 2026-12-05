module

public import Asymptotics.Families.NSBetaCriticalJoint
public import Asymptotics.Families.SupportWindowSelector
public import Asymptotics.Families.ParetoClanCriticalFit
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaCriticalFit

open NSBetaCriticalJoint NSBetaMixedScores NSBetaMixedContrast
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def oracle (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) : ℝ×F :=
  (endpointScore p s n w/coefficient p,normalizedScore s (influence p e) n w)

theorem oracle_limit {p : V} (ha : p 0=2) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    TendstoInDistribution (oracle p e s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInfo p e)⁻¹)) := by
  have hc := coefficient_pos (p:=p) (by linarith) hb
  let Q := (gaussianReal 0 (coefficient p).toNNReal).prod (multivariateGaussian 0 (freeInfo p e)⁻¹)
  let R := (gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod (multivariateGaussian 0 (freeInfo p e)⁻¹)
  let T : ℝ×F→ℝ×F := Prod.map (fun x ↦ x/coefficient p) id
  have hT : Continuous T := (continuous_id.div_const _).prodMap continuous_id
  have H := (critical_score_joint ha hb s e).continuous_comp hT
  have hmap : Q.map T=R := by
    unfold Q R T
    rw [← Measure.map_prod_map _ _ (show Measurable (fun x : ℝ ↦ x/coefficient p) by fun_prop) measurable_id,
      Measure.map_id,gaussianReal_map_div_const,zero_div]
    congr 2
    apply NNReal.eq
    simp only [NNReal.coe_div,Real.coe_toNNReal _ hc.le,NNReal.coe_mk,
      Real.coe_toNNReal _ (inv_nonneg.mpr hc.le)]
    field_simp [hc.ne']
  let : IsProbabilityMeasure (Q.map (T ∘ id)) := (Measure.isProbabilityMeasure_map_iff (hT.measurable.comp measurable_id).aemeasurable).mpr inferInstance
  have hEq : (⟨Q.map (T ∘ id),inferInstance⟩ : ProbabilityMeasure (ℝ×F)) =
      ⟨R.map id,inferInstance⟩ := by
    apply Subtype.ext
    change Q.map (T ∘ id)=R.map id
    rw [Function.comp_id,hmap,Measure.map_id]
  refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
  exact hEq ▸ H.tendsto

theorem quadratic_gap {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ κ>0,∀ n w z,κ*‖z-oracle p e s n w‖^2≤quadratic p e s n w (oracle p e s n w)-quadratic p e s n w z := by
  let c := coefficient p
  have hc := coefficient_pos ha hb
  let I := freeInfo p e
  let J := op I
  have hI := (freeMoments ha hb s e).posDef
  let H := Face.matrixInformation hI
  let κ := min c H.curvature/2
  refine ⟨κ,half_pos (lt_min hc H.positive),?_⟩
  intro n w z
  let o := oracle p e s n w
  have hA : c*o.1=endpointScore p s n w := by
    unfold o oracle
    change c*(endpointScore p s n w/c)=_
    field_simp [show c≠0 from hc.ne']
  have hB : J o.2=regularScore p e s n w := by
    have he : o.2=op I⁻¹ (regularScore p e s n w) := by
      unfold o oracle regularScore influence normalizedScore
      rw [map_smul,map_sum]
    rw [he]
    change op I (op I⁻¹ (regularScore p e s n w))=_
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  have hEq : quadratic p e s n w o-quadratic p e s n w z =
      c*(z.1-o.1)^2/2+⟪J (z.2-o.2),z.2-o.2⟫/2 := by
    unfold quadratic
    rw [← hA,← hB]
    simp only [map_sub,inner_sub_left,inner_sub_right]
    rw [H.symmetric z.2 o.2]
    ring
  rw [hEq]
  have hκC : κ≤c/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
  have hκH : κ≤H.curvature/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
  have hh := H.lower (z.2-o.2)
  have hK : 0≤κ := (half_pos (lt_min hc H.positive)).le
  have h1 : κ*‖z.1-o.1‖^2≤c*(z.1-o.1)^2/2 := by
    rw [Real.norm_eq_abs,sq_abs]
    nlinarith [mul_le_mul_of_nonneg_right hκC (sq_nonneg (z.1-o.1))]
  have h2 : κ*‖z.2-o.2‖^2≤⟪J (z.2-o.2),z.2-o.2⟫/2 := by
    linarith [mul_le_mul_of_nonneg_right hκH (sq_nonneg ‖z.2-o.2‖)]
  change κ*max ‖z.1-o.1‖ ‖z.2-o.2‖ ^ 2 ≤ _
  by_cases h : ‖z.1-o.1‖≤‖z.2-o.2‖
  · rw [max_eq_right h]
    exact h2.trans (le_add_of_nonneg_left (by positivity))
  · rw [max_eq_left (le_of_not_ge h)]
    exact h1.trans (le_add_of_nonneg_right (div_nonneg ((mul_nonneg H.positive.le (sq_nonneg _)).trans hh) (by norm_num)))

abbrev Data (n : ℕ) := (Fin n→ℝ)×(Fin n→ℝ)×ℝ

noncomputable def floorGap (n : ℕ) := (1+|rate n|)⁻¹
noncomputable def clipped (p : V) (e : Fin k ↪ Fin 2) (n : ℕ)
    (d : Data n) (z : ℝ×F) :=
  let A := max (p 0/2) (nuisance p e n z.2 0)
  let B := max (p 1/2) (nuisance p e n z.2 1)
  let u := z.1/rate n
  (A-1)*(∑ i,log (max (floorGap n) (d.1 i+u)))+(B-1)*(∑ i,d.2.1 i)-
    (n:ℝ)*(A+B-1)*log (max (floorGap n) (1+u))-(n:ℝ)*Beta.logPartition (A,B)-d.2.2

theorem clipped_continuous {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : Data n×(ℝ×F) ↦ clipped p e n x.1 x.2) := by
  let T := Data n×(ℝ×F)
  let A (x : T) := max (p 0/2) (nuisance p e n x.2.2 0)
  let B (x : T) := max (p 1/2) (nuisance p e n x.2.2 1)
  let u (x : T) := x.2.1/rate n
  have hq : Continuous (fun x : T ↦ nuisance p e n x.2.2) := by unfold nuisance; fun_prop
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
  have hfloor : 0<floorGap n := by unfold floorGap; positivity
  have hu : Continuous u := by unfold u; fun_prop
  have hleft : Continuous (fun x : T ↦ ∑ i,log (max (floorGap n) (x.1.1 i+u x))) := by
    apply continuous_finsetSum
    intro i _
    exact (continuous_const.max (((continuous_apply i).comp (continuous_fst.comp continuous_fst)).add hu)).log
      (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have hright : Continuous (fun x : T ↦ ∑ i,x.1.2.1 i) := by fun_prop
  have hw : Continuous (fun x : T ↦ log (max (floorGap n) (1+u x))) :=
    (continuous_const.max (continuous_const.add hu)).log (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have H := ((((hA.sub (continuous_const (y:=(1:ℝ)))).mul hleft).add ((hB.sub (continuous_const (y:=(1:ℝ)))).mul hright)).sub
    ((continuous_const (y:=(n:ℝ))).mul (((hA.add hB).sub (continuous_const (y:=(1:ℝ)))).mul hw))).sub ((continuous_const (y:=(n:ℝ))).mul hpart)
  have HH := H.sub (continuous_snd.comp (continuous_snd.comp continuous_fst) : Continuous (fun x : T ↦ x.1.2.2))
  convert HH using 1
  funext x
  unfold clipped
  dsimp [A,B,u]
  ring

noncomputable def data (p : V) (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) : Data n :=
  ((fun i ↦ s.obs i w),(fun i ↦ log (1-s.obs i w)),contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0)

theorem data_measurable (p : V) (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) :
    AEMeasurable (data p s n) P := by
  have h1 : AEMeasurable (fun w (i : Fin n) ↦ s.obs i w) P := AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  have h2 : AEMeasurable (fun w (i : Fin n) ↦ log (1-s.obs i w)) P :=
    AEMeasurable.of_eval fun i ↦ ((s.law i).aemeasurable.const_sub 1).log
  have h3 : AEMeasurable (fun w ↦ contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0) P := by
    unfold contrast
    simp only [add_zero,log_one,mul_zero,sub_zero]
    exact (((Finset.aemeasurable_fun_sum (Finset.univ : Finset (Fin n)) fun i _ ↦ (s.law i).aemeasurable.log).const_mul _).add
      ((Finset.aemeasurable_fun_sum (Finset.univ : Finset (Fin n)) fun i _ ↦ ((s.law i).aemeasurable.const_sub 1).log).const_mul _)).sub_const _
  exact h1.prodMk (h2.prodMk h3)

theorem clip_eq_probability {p : V} (ha : p 0=2) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (M : ℝ) (hM : 0<M) :
    Tendsto (fun n ↦ P {w | ∃ z : ℝ×F,‖z‖≤M ∧
      (clipped p e n (data p s n w) z≠jointContrast p e s n w z ∨
       ¬(0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧ 0<1+z.1/rate n ∧
         ∀ i : Fin n,0<s.obs i w+z.1/rate n ∧ s.obs i w<1))})
      atTop (𝓝 0) := by
  have ha0 : 0<p 0 := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  have he : Edge.EdgeLaw (betaMeasure (p 0) (p 1)) (coefficient p) 2 := by
    simpa [coefficient,ha] using (NSBetaEdge.edge ha0 hb).1
  have H := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
    (Edge.Gaussian.critical_clearance he s (M+1) (by positivity))
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (M+1)),
    hs.eventually (eventually_gt_atTop (M/(min (p 0) (p 1)/2))),
    eventually_gt_atTop (0:ℕ)] with n hn hs hn0
  apply measure_mono_ae
  filter_upwards [NSBetaEdge.sample_lt_one s] with w hw
  rintro ⟨z,hz,hnot⟩
  by_contra hbad
  have hr : 0<rate n := by change 0<Endpoint.criticalRate n; linarith
  have hgap (i : Fin n) : (M+1)/rate n<s.obs i w := lt_of_not_ge fun h ↦ hbad ⟨i,h⟩
  have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hz)
  have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hz)
  have hU : |z.1/rate n|≤M/rate n := by rw [abs_div,abs_of_pos hr]; gcongr
  have hfloor : 0<floorGap n := by unfold floorGap; positivity
  have hf : floorGap n≤(rate n)⁻¹ := by
    unfold floorGap
    exact inv_anti₀ hr (by rw [abs_of_pos hr]; linarith)
  have hwidth : floorGap n≤1+z.1/rate n := by
    have h := (div_lt_iff₀ hr).mpr (show M+1<1*rate n by rw [one_mul]; exact hn)
    rw [add_div] at h
    linarith [neg_abs_le (z.1/rate n),show (rate n)⁻¹=1/rate n by rw [one_div]]
  have hL (i : Fin n) : floorGap n≤s.obs i w+z.1/rate n := by
    have h := hgap i
    rw [add_div] at h
    linarith [neg_abs_le (z.1/rate n),show (rate n)⁻¹=1/rate n by rw [one_div]]
  have hq (i : Fin 2) : p i/2≤nuisance p e n z.2 i := by
    have hmin : 0<min (p 0) (p 1)/2 := half_pos (lt_min ha0 hb)
    have hh := (div_lt_iff₀ hmin).mp hs
    have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have hbound := (nuisance_norm (p:=p) e hn0 z.2 i).trans (div_le_div_of_nonneg_right hz2 hs'.le)
    have hh' : M/sqrt (n:ℝ)<min (p 0) (p 1)/2 := (div_lt_iff₀ hs').mpr (by linarith)
    have hi : min (p 0) (p 1)≤p i := by
      fin_cases i
      · exact min_le_left _ _
      · exact min_le_right _ _
    linarith [(abs_le.mp hbound).1,hi]
  apply hnot.elim
  · intro h
    apply h
    unfold clipped data jointContrast contrast
    dsimp only
    rw [max_eq_right (hq 0),max_eq_right (hq 1),max_eq_right hwidth]
    simp_rw [max_eq_right (hL _)]
    simp
  · intro h
    exact h ⟨(half_pos ha0).trans_le (hq 0),(half_pos hb).trans_le (hq 1),
      hfloor.trans_le hwidth,fun i ↦ ⟨hfloor.trans_le (hL i),hw i⟩⟩


/-- Exact compact selection of the joint endpoint and arbitrary held-slice
shape block. The clipped criterion agrees with the actual likelihood on
bounded scaled windows with probability tending to one. -/
theorem exists_joint_fit {p : V} (ha : p 0=2) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
        0<1+(m n w).1/rate n ∧ ∀ i : Fin n,0<s.obs i w+(m n w).1/rate n ∧ s.obs i w<1)}) atTop (𝓝 0) := by
  have ha0 : 0<p 0 := by linarith
  have horacle := oracle_limit ha hb e s
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha0 hb e n)
  let m n w := select n (data p s n w,oracle p e s n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data_measurable p s n).prodMk ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap ha0 hb e s
  let L := jointContrast p e s
  let C n w := clipped p e n (data p s n w)
  have heq (M : ℝ) (hM : 0<M) : Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (clip_eq_probability ha hb e s M hM) (fun _ ↦ bot_le)
    exact fun n ↦ measure_mono (fun w ⟨z,hz,h⟩ ↦ ⟨z,hz,Or.inl h⟩)
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ δ≤|C n w z-quadratic p e s n w z|}) atTop (𝓝 0) := by
    have H := (uniform_joint ha hb e s M δ hM hδ).add (heq M hM)
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
    intro n
    apply le_trans (measure_mono (t:={w | ∃ z,‖z‖≤M ∧ δ≤|L n w z-quadratic p e s n w z|} ∪
      {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) ?_) (measure_union_le _ _)
    rintro w ⟨z,hz,herr⟩
    by_cases h : C n w z=L n w z
    · left; exact ⟨z,hz,h ▸ herr⟩
    · right; exact ⟨z,hz,h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic p e s)
    (o:=oracle p e s) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp heq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data p s n w) (oracle p e s n w) 1 zero_lt_one)
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim (η/2) hη2
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have he := clip_eq_probability ha hb e s M hM
  filter_upwards [hT,he.eventually (Iio_mem_nhds hη2)] with n hT he
  have hs : {w | ¬(0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
        0<1+(m n w).1/rate n ∧ ∀ i : Fin n,0<s.obs i w+(m n w).1/rate n ∧ s.obs i w<1)} ⊆
    {w | R<‖m n w‖} ∪ {w | ∃ z : ℝ×F,‖z‖≤M ∧
      (C n w z≠L n w z ∨
       ¬(0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧ 0<1+z.1/rate n ∧
         ∀ i : Fin n,0<s.obs i w+z.1/rate n ∧ s.obs i w<1))} := by
    intro w hw
    by_cases h : R<‖m n w‖
    · exact Or.inl h
    · exact Or.inr ⟨m n w,(le_of_not_gt h).trans (by dsimp [M]; linarith),Or.inr hw⟩
  have hhalf : η/2+η/2=η := by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact (measure_mono hs).trans_lt ((measure_union_le _ _).trans_lt (hhalf ▸ ENNReal.add_lt_add hT he))

end Asymptotics.NSBetaCriticalFit
