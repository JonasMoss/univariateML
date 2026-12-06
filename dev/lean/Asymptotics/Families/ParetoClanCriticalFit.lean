module

public import Asymptotics.Families.ParetoClanCriticalJoint
public import Asymptotics.Families.SupportQuadraticSelection
import all Asymptotics.Edge.General

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real Matrix
open scoped ENNReal NNReal InnerProductSpace Matrix
namespace Asymptotics.ParetoClanCriticalFit
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore
local notation "V" => GB2.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

@[expose] noncomputable def oracle (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) : ℝ × F :=
  (endpointScore p s n w/critCoefficient p, normalizedScore s (influence p e) n w)

theorem oracle_limit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (oracle p e s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let c := critCoefficient p
  have hc : 0<c := critCoefficient_pos p
  have H := critical_score_influence_joint hp ha s e
  let f : ℝ → ℝ := fun x ↦ c⁻¹*x
  have hf : Continuous f := continuous_const.mul continuous_id
  let T : ℝ × F → ℝ × F := Prod.map f id
  have hT : Continuous T := hf.prodMap continuous_id
  have hmap : (gaussianReal 0 c.toNNReal).map f=gaussianReal 0 c⁻¹.toNNReal := by
    unfold f
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    rw [NNReal.coe_mul,Real.coe_toNNReal _ (inv_nonneg.mpr hc.le)]
    rw [Real.coe_toNNReal _ hc.le]
    change c⁻¹^2*c=c⁻¹
    field_simp [hc.ne']
  have hprod : ((gaussianReal 0 c.toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹)).map T =
      (gaussianReal 0 c⁻¹.toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹) := by
    rw [show T=Prod.map f id from rfl,← Measure.map_prod_map _ _ hf.measurable measurable_id,Measure.map_id,hmap]
  have hj : TendstoInDistribution (fun n w ↦
    ((∑ i ∈ Finset.range n,outwardScore p (s.obs i w))/Endpoint.criticalRate n,
        normalizedScore s (influence p e) n w))
      atTop id (fun _ ↦ P) ((gaussianReal 0 c.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := H
  have h := hj.comp_of_ae_continuousAt hT.measurable (ae_of_all _ fun _ ↦ hT.continuousAt)
  have hh : TendstoInDistribution (oracle p e s) atTop T (fun _ ↦ P)
      ((gaussianReal 0 c.toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
    apply h.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      unfold oracle T f endpointScore
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (s.obs i w))]
      apply Prod.ext
      · simp [Function.comp_def,Prod.map]
        change _= _ / c
        ring
      · rfl
  refine ⟨hh.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (⟨((gaussianReal 0 c.toNNReal).prod
      (multivariateGaussian 0 (freeInformation p e)⁻¹)).map T, inferInstance⟩ : ProbabilityMeasure (ℝ × F)) =
      ⟨((gaussianReal 0 c⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)).map id,inferInstance⟩ := Subtype.ext (by
          change ((gaussianReal 0 c.toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹)).map T = ((gaussianReal 0 c⁻¹.toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹)).map id
          rw [hprod,Measure.map_id])
  exact he ▸ hh.tendsto


theorem quadratic_gap {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) :
    ∃ κ>0, ∀ n w z, κ*‖z-oracle p e s n w‖^2≤
      quadratic p e s n w (oracle p e s n w)-quadratic p e s n w z := by
  let c := critCoefficient p
  have hc := critCoefficient_pos p
  let I := freeInformation p e
  let J := op I
  have hI := (freeMoments hp e).posDef
  let H := Face.matrixInformation hI
  let κ := min c H.curvature/2
  refine ⟨κ,half_pos (lt_min hc H.positive),?_⟩
  intro n w z
  let o := oracle p e s n w
  have hA : c*o.1=endpointScore p s n w := by
    unfold o oracle; dsimp only
    field_simp [hc.ne']
    dsimp [c]
    ring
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
    change _ = _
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


local notation "Data" n => ((Fin n → ℝ) × (ℝ × F))
local notation "Window" => Metric.closedBall (0 : ℝ × F) 1

@[expose] def goodData (p : V) (n : ℕ) (d : Data n) : Prop :=
  1<n ∧ (∀ i : Fin n,(|d.2.1|+1)/Endpoint.criticalRate n<d.1 i) ∧
    (∀ j : Fin 4,(‖d.2.2‖+1)/sqrt (n:ℝ)<p j)

theorem goodData_isOpen (p : V) (n : ℕ) : IsOpen {d : Data n | goodData p n d} := by
  by_cases hn : 1<n
  · have he : {d : Data n | goodData p n d}=
        (⋂ i : Fin n,{d : Data n | (|d.2.1|+1)/Endpoint.criticalRate n<d.1 i}) ∩
        (⋂ j : Fin 4,{d : Data n | (‖d.2.2‖+1)/sqrt (n:ℝ)<p j}) := by
      ext d; simp [goodData,hn]
    rw [he]
    exact (isOpen_iInter_of_finite fun i ↦ isOpen_lt (by fun_prop) (by fun_prop)).inter
      (isOpen_iInter_of_finite fun j ↦ isOpen_lt (by fun_prop) continuous_const)
  · simp [goodData,hn]

theorem goodData_rates {p : V} {n : ℕ} {d : Data n} (hd : goodData p n d) :
    0<Endpoint.criticalRate n ∧ 0<sqrt (n:ℝ) := by
  have hn : (1:ℝ)<n := Nat.one_lt_cast.mpr hd.1
  exact ⟨sqrt_pos.mpr (mul_pos (by linarith) (log_pos hn)),sqrt_pos.mpr (by linarith)⟩

theorem goodData_feasible {p : V} {n : ℕ} {d : Data n} (hd : goodData p n d)
    (e : Fin k ↪ Fin 4) {z : ℝ × F} (hz : z∈Window) :
    scaledNuisance p e n (d.2.2+z.2)∈GB2.domain ∧
      ∀ i : Fin n,0<d.1 i+(d.2.1+z.1)/Endpoint.criticalRate n := by
  obtain ⟨hr,hs⟩ := goodData_rates hd
  have hz' : max |z.1| ‖z.2‖≤1 := by
    simpa [Metric.mem_closedBall,dist_zero_right,Prod.norm_def,Real.norm_eq_abs] using hz
  have h1 := (max_le_iff.mp hz').1
  have h2 := (max_le_iff.mp hz').2
  have hq (j : Fin 4) : 0<scaledNuisance p e n (d.2.2+z.2) j := by
    have hnorm : ‖Held.includeCoordinates e (d.2.2+z.2)‖≤‖d.2.2‖+1 := by
      rw [(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)]
      exact (norm_add_le _ _).trans (add_le_add_right h2 _)
    have hb := (PiLp.norm_apply_le (Held.includeCoordinates e (d.2.2+z.2)) j).trans hnorm
    rw [Real.norm_eq_abs] at hb
    have hbound := (mul_le_mul_of_nonneg_left (neg_abs_le (Held.includeCoordinates e (d.2.2+z.2) j))
      (inv_nonneg.mpr hs.le))
    have hbound' := mul_le_mul_of_nonneg_left hb (inv_nonneg.mpr hs.le)
    have hDj := hd.2.2 j
    rw [div_eq_inv_mul] at hDj
    change 0<p j+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e (d.2.2+z.2) j
    linarith
  refine ⟨⟨hq 0,hq 1,hq 2,hq 3⟩,?_⟩
  intro i
  have hD := hd.2.1 i
  have hA : -(|d.2.1|+1)≤d.2.1+z.1 := by linarith [neg_abs_le d.2.1,(abs_le.mp h1).1]
  have hB := div_le_div_of_nonneg_right hA hr.le
  rw [neg_div] at hB
  linarith

/-- Continuous criterion on the feasible oracle-centered box, in the
actual physical likelihood (no clipped likelihood is maximized). -/
theorem goodData_continuous {p : V} {n : ℕ} (e : Fin k ↪ Fin 4) :
    Continuous (fun y : {d : Data n // goodData p n d} × (Window : Set (ℝ × F)) ↦
      localLogLikelihood (scaledNuisance p e n (y.1.val.2.2+y.2.val.2))
        y.1.val.1 ((y.1.val.2.1+y.2.val.1)/Endpoint.criticalRate n)) := by
  let D := {d : Data n // goodData p n d}
  let E := (Window : Set (ℝ × F))
  let q (y : D×E) := scaledNuisance p e n (y.1.val.2.2+y.2.val.2)
  let g (i : Fin n) (y : D×E) := y.1.val.1 i+(y.1.val.2.1+y.2.val.1)/Endpoint.criticalRate n
  have hq : Continuous q := by
    dsimp [q,D,E,scaledNuisance]
    fun_prop
  have hqD (y : D×E) : q y∈GB2.domain :=
    (goodData_feasible y.1.prop e y.2.prop).1
  have hg (i : Fin n) : Continuous (g i) := by dsimp [g,D,E]; fun_prop
  have hgp (i : Fin n) (y : D×E) : 0<g i y :=
    (goodData_feasible y.1.prop e y.2.prop).2 i
  have hcoord (i : Fin 4) : Continuous (fun y ↦ q y i) :=
    (PiLp.continuous_apply 2 _ i).comp hq
  have hlogq (i : Fin 4) : Continuous (fun y ↦ log (q y i)) := by
    apply (hcoord i).log
    intro y
    have H := hqD y
    fin_cases i <;> first | exact H.1.ne' | exact H.2.1.ne' | exact H.2.2.1.ne' | exact H.2.2.2.ne'
  have hBeta : Continuous (fun y ↦ UnivariateML.Beta.logBeta (q y 1,q y 2)) :=
    GB2.continuousOn_logBeta.comp_continuous hq hqD
  have hgl (i : Fin n) : Continuous (fun y ↦ log (g i y)) :=
    (hg i).log fun y ↦ (hgp i y).ne'
  have he : (fun y : D×E ↦ localLogLikelihood (q y) y.1.val.1
      ((y.1.val.2.1+y.2.val.1)/Endpoint.criticalRate n)) =
      fun y ↦ ∑ i : Fin n,(GB2.logDensity (log (g i y)) (q y)-log (g i y)) := by
    funext y
    exact logLik_kernel _ _ _ (hgp · y)
  change Continuous (fun y : D×E ↦ localLogLikelihood (q y) y.1.val.1
      ((y.1.val.2.1+y.2.val.1)/Endpoint.criticalRate n))
  rw [he]
  apply continuous_finsetSum
  intro i _
  simp_rw [GB2.logDensity,GB2LogLaw.logDensity_eq]
  fun_prop (disch := intro y; positivity)


theorem data_selector (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) :
    ∃ f : (Data n) → ℝ × F, Measurable f ∧ ∀ d,goodData p n d →
      f d∈Metric.closedBall d.2 1 ∧
      IsMaxOn (fun z : ℝ × F ↦ localLogLikelihood (scaledNuisance p e n z.2) d.1
        (z.1/Endpoint.criticalRate n)) (Metric.closedBall d.2 1) (f d) := by
  classical
  let D := {d : Data n // goodData p n d}
  let E := (Window : Set (ℝ × F))
  let : CompactSpace E := isCompact_iff_compactSpace.mp (isCompact_closedBall _ _)
  let : Nonempty E := ⟨⟨0,Metric.mem_closedBall_self (by norm_num)⟩⟩
  have hL := goodData_continuous (p:=p) (n:=n) e
  obtain ⟨a,ham,ha⟩ := SupportCompactSelector.exists_measurable_argmax
    (E:=E) (D:=D) (L:=fun d z ↦ localLogLikelihood
      (scaledNuisance p e n (d.val.2.2+z.val.2)) d.val.1
      ((d.val.2.1+z.val.1)/Endpoint.criticalRate n)) isCompact_univ Set.univ_nonempty hL
  let f (d : Data n) : ℝ × F := if hd : goodData p n d then d.2+(a ⟨d,hd⟩).val else 0
  refine ⟨f,?_,?_⟩
  · have hf : Measurable (fun d : D ↦ d.val.2+(a d).val) :=
      (measurable_snd.comp measurable_subtype_coe).add (measurable_subtype_coe.comp ham)
    exact Measurable.dite (s:={d : Data n | goodData p n d}) hf
      (g:=fun _ ↦ 0) measurable_const (goodData_isOpen p n).measurableSet
  · intro d hd
    have hfd : f d=d.2+(a ⟨d,hd⟩).val := by simp [f,hd]
    rw [hfd]
    refine ⟨?_,?_⟩
    · rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
      have hh := (a ⟨d,hd⟩).prop
      change (a ⟨d,hd⟩).val∈Window at hh
      simpa only [Metric.mem_closedBall,dist_zero_right] using hh
    · intro z hz
      let z' : E := ⟨z-d.2,by change z-d.2∈Window; simpa [Metric.mem_closedBall,dist_eq_norm] using hz⟩
      have H := (ha ⟨d,hd⟩).2 (show z'∈(univ : Set E) from mem_univ _)
      change localLogLikelihood (scaledNuisance p e n (d.2.2+z'.val.2)) d.1
        ((d.2.1+z'.val.1)/Endpoint.criticalRate n) ≤
        localLogLikelihood (scaledNuisance p e n (d.2.2+(a ⟨d,hd⟩).val.2)) d.1
        ((d.2.1+(a ⟨d,hd⟩).val.1)/Endpoint.criticalRate n) at H
      have he : d.2+z'.val=z := by dsimp [z']; abel
      change localLogLikelihood (scaledNuisance p e n z.2) d.1 (z.1/Endpoint.criticalRate n)≤_
      simpa only [← Prod.snd_add,← Prod.fst_add,he] using H

@[expose] noncomputable def dataFit (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) : (Data n) → ℝ × F :=
  Classical.choose (data_selector p e n)

theorem dataFit_measurable (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) : Measurable (dataFit p e n) :=
  (Classical.choose_spec (data_selector p e n)).1

@[expose] noncomputable def fit (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) : ℝ × F :=
  dataFit p e n ((fun i : Fin n ↦ s.obs i w),oracle p e s n w)

theorem fit_aemeasurable {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (n : ℕ) :
    AEMeasurable (fit p e s n) P :=
  (dataFit_measurable p e n).comp_aemeasurable
    ((AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).prodMk
      ((oracle_limit hp ha e s).forall_aemeasurable n))


theorem goodData_probability {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P {w | ¬goodData p n ((fun i : Fin n ↦ s.obs i w),oracle p e s n w)}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  have he : Edge.EdgeLaw (distanceLaw p) (critCoefficient p) 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have ho := boundedInProbability_of_limit (oracle_limit hp ha e s)
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hTail⟩ := ho (η/2) hη2
  have hC := Edge.Gaussian.critical_clearance he s (R+1) (by linarith)
  have hC' : Tendsto (fun n ↦ P {w | ∃ i : Fin n,s.obs i w≤(R+1)/Endpoint.criticalRate n}) atTop (𝓝 0) := by
    apply (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
    exact hC
  have hs := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hpj (j : Fin 4) : 0<p j := by fin_cases j <;> first | exact hp.1 | exact hp.2.1 | exact hp.2.2.1 | exact hp.2.2.2
  have hP : ∀ᶠ n : ℕ in atTop, ∀ j : Fin 4,(R+1)/sqrt (n:ℝ)<p j := by
    rw [Filter.eventually_all]
    intro j
    filter_upwards [hs.eventually (eventually_gt_atTop ((R+1)/p j)),eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hn' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    change (R+1)/p j<sqrt (n:ℝ) at hn
    exact (div_lt_iff₀ hn').mpr (by simpa [mul_comm] using (div_lt_iff₀ (hpj j)).mp hn)
  filter_upwards [hTail,hC'.eventually (Iio_mem_nhds hη2),hP,eventually_gt_atTop (1:ℕ),
    Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hT hC hP hn hr
  let A := {w | R<‖oracle p e s n w‖}
  let B := {w | ∃ i : Fin n,s.obs i w≤(R+1)/Endpoint.criticalRate n}
  have hsub : {w | ¬goodData p n ((fun i : Fin n ↦ s.obs i w),oracle p e s n w)}⊆A∪B := by
    intro w hw
    by_contra hb
    have hnorm : ‖oracle p e s n w‖≤R := le_of_not_gt fun h ↦ hb (Or.inl h)
    rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hnorm
    apply hw
    refine ⟨hn,?_,?_⟩
    · intro i
      have hc : (R+1)/Endpoint.criticalRate n<s.obs i w :=
        lt_of_not_ge fun h ↦ hb (Or.inr ⟨i,h⟩)
      exact (div_le_div_of_nonneg_right (add_le_add_left hnorm.1 1) hr.le).trans_lt hc
    · intro j
      exact (div_le_div_of_nonneg_right (add_le_add_left hnorm.2 1) (sqrt_nonneg _)).trans_lt (hP j)
  exact (measure_mono (μ:=P) hsub).trans_lt ((measure_union_le A B).trans_lt
    ((ENNReal.add_lt_add hT hC).trans_le (by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)])))

theorem fit_max_probability {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n ↦ P {w | ¬(fit p e s n w∈Metric.closedBall (oracle p e s n w) 1 ∧
      IsMaxOn (jointContrast p e s n w) (Metric.closedBall (oracle p e s n w) 1) (fit p e s n w))})
      atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (goodData_probability hp ha e s)
    (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hg
  have H := (Classical.choose_spec (data_selector p e n)).2
    ((fun i : Fin n ↦ s.obs i w),oracle p e s n w) hg
  apply hw
  refine ⟨H.1,?_⟩
  intro z hz
  unfold jointContrast
  exact sub_le_sub_right (H.2 hz) _

/-- Joint local fit in scaled coordinates: a measurable statistic
maximizing the genuine likelihood on an oracle-centered compact
neighbourhood, and a product Gaussian limit. -/
theorem joint_fit_limit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fit p e s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬ IsLocalMax (jointContrast p e s n w) (fit p e s n w)})
        atTop (𝓝 0) := by
  obtain ⟨κ,hκ,hQ⟩ := quadratic_gap hp e s
  have horacle := oracle_limit hp ha e s
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ z : ℝ × F,‖z‖≤M ∧
        δ≤|jointContrast p e s n w z-quadratic p e s n w z|}) atTop (𝓝 0) :=
    (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
      (uniform_joint_quadratic hp ha e s M δ hM hδ)
  have H := SupportQuadraticSelection.selected_max_limit_prob
    (L:=jointContrast p e s) (C:=jointContrast p e s) (Q:=quadratic p e s)
    (o:=oracle p e s) (m:=fit p e s) (boundedInProbability_of_limit horacle)
    hκ hQ hexp (by intro M hM; simp) (fit_max_probability hp ha e s)
  refine ⟨?_,H.2⟩
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ horacle H.1 (fit_aemeasurable hp ha e s)


/-- On the high-probability selector event the joint fit is in the
strict positive-density region, so the local log maximum is a genuine
maximum of the likelihood, rather than a totalized log at contact. -/
theorem feasible_fit_probability {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (fit p e s n w).2∈GB2.domain ∧
        ∀ i : Fin n,0<s.obs i w+(fit p e s n w).1/Endpoint.criticalRate n)})
      atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (goodData_probability hp ha e s) (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hg
  let d := ((fun i : Fin n ↦ s.obs i w),oracle p e s n w)
  have H := (Classical.choose_spec (data_selector p e n)).2 d hg
  let z := fit p e s n w-d.2
  have hz : z∈Window := by
    change fit p e s n w-d.2∈Window
    simpa [fit,dataFit,d,Metric.mem_closedBall,dist_eq_norm] using H.1
  have hh := goodData_feasible hg e hz
  have he : d.2+z=fit p e s n w := by dsimp [z]; abel
  rw [← Prod.snd_add,← Prod.fst_add,he] at hh
  exact hw hh

/-- Physical lower threshold and the original free nuisance coordinates.
The selected root is a local statistic at the truth, not a global MLE. -/
@[expose] noncomputable def reportedFit (μ : ℝ) (p : V) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) : ℝ × F :=
  (μ-(fit p e s n w).1/Endpoint.criticalRate n,
    Held.freeTruth e p+(sqrt (n:ℝ))⁻¹•(fit p e s n w).2)

theorem reported_fit_limit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (μ : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fun n w ↦
      (Endpoint.criticalRate n*((reportedFit μ p e s n w).1-μ),
        sqrt (n:ℝ)•((reportedFit μ p e s n w).2-Held.freeTruth e p)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let Q := (gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)
  let T : ℝ × F→ℝ × F := Prod.map (fun x ↦ -x) id
  have hT : Continuous T := continuous_neg.prodMap continuous_id
  have hmap : Q.map T=Q := by
    unfold Q T
    rw [← Measure.map_prod_map _ _ continuous_neg.measurable measurable_id,Measure.map_id,
      gaussianReal_map_neg,neg_zero]
  have H := (joint_fit_limit hp ha e s).1.continuous_comp hT
  have H' : TendstoInDistribution (fun n w ↦ T (fit p e s n w)) atTop id (fun _ ↦ P) Q := by
    refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨Q.map (T ∘ id), inferInstance⟩ : ProbabilityMeasure (ℝ × F)) =
        ⟨Q.map id,inferInstance⟩ := Subtype.ext (by
          change Q.map (T ∘ id)=Q.map id
          rw [Function.comp_id,hmap,Measure.map_id])
    exact he ▸ H.tendsto
  refine ⟨?_,aemeasurable_id,?_⟩
  · intro n
    have hm := fit_aemeasurable hp ha e s n
    unfold reportedFit
    exact ((hm.fst.div_const _ |>.const_sub μ |>.sub_const μ).const_mul _).prodMk
      (((hm.snd.const_smul ((sqrt (n:ℝ))⁻¹)).const_add (Held.freeTruth e p) |>.sub_const (Held.freeTruth e p)).const_smul (sqrt (n:ℝ)))
  · apply H'.tendsto.congr'
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0),
      eventually_gt_atTop (0:ℕ)] with n hn hn0
    apply Subtype.ext
    apply Measure.map_congr
    exact ae_of_all _ fun w ↦ by
      have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
      unfold reportedFit T
      apply Prod.ext
      · simp only [Prod.map_fst]
        field_simp [hn.ne']
        ring
      · simp only [Prod.map_snd,id_eq,add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]

end Asymptotics.ParetoClanCriticalFit
