module

public import Asymptotics.Families.ParetoClanCriticalFit
public import Asymptotics.Families.ParetoClanFractionalClearance
public import Asymptotics.Families.SupportFractionalSelection
import all Asymptotics.Edge.General

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real Matrix
open scoped ENNReal NNReal InnerProductSpace Matrix
namespace Asymptotics.ParetoClanFractionalJoint
open ParetoClanMixed ParetoClanMixedUniform ParetoClanEdgeScore ParetoClanFractionalScore
  ParetoClanFractionalClearance
open ParetoClanCriticalJoint (scaledNuisance contrast_factorization logLik_kernel regularScore regular_quadratic_restrict)
local notation "V" => GB2.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "Data" n => ((Fin n → ℝ) × (ℝ × F))
local notation "Window" => Metric.closedBall (0 : ℝ × F) 1

@[expose] noncomputable def oracle {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) : ℝ × F :=
  (rate p n*ParetoClanFractionalFit.fit hp ha s n w, normalizedScore s (influence p e) n w)

@[expose] noncomputable def dataRadius (p : V) (n : ℕ) (d : Data n) : ℝ :=
  if hn : 0<n then
    min 1 ((Finset.univ : Finset (Fin n)).inf' ⟨⟨0,hn⟩,Finset.mem_univ _⟩
      (fun i ↦ rate p n*d.1 i+d.2.1)/2)
  else 0

theorem radius_continuous (p : V) (n : ℕ) : Continuous (dataRadius (k:=k) p n) := by
  change Continuous (fun d : Data n ↦ dataRadius p n d)
  by_cases hn : 0<n
  · simp only [dataRadius,dite_eq_left hn]
    apply continuous_const.min
    apply Continuous.div_const
    apply Continuous.finset_inf'_apply
    intro i _
    fun_prop
  · simpa [dataRadius,hn] using (continuous_const : Continuous (fun _ : Data n ↦ (0:ℝ)))

theorem radius_le_one (p : V) (n : ℕ) (d : Data n) : dataRadius p n d≤1 := by
  unfold dataRadius
  split_ifs
  · exact min_le_left _ _
  · norm_num

theorem radius_le_gap {p : V} {n : ℕ} (hn : 0<n) (d : Data n) (i : Fin n) :
    dataRadius p n d≤(rate p n*d.1 i+d.2.1)/2 := by
  rw [dataRadius,dite_eq_left hn]
  exact (min_le_right _ _).trans (div_le_div_of_nonneg_right
    (Finset.inf'_le (fun j : Fin n ↦ rate p n*d.1 j+d.2.1) (Finset.mem_univ i)) (by norm_num))

theorem radius_lower {p : V} {n : ℕ} (hn : 0<n) (d : Data n) {a : ℝ} (ha : a≤1)
    (h : ∀ i : Fin n,2*a<rate p n*d.1 i+d.2.1) : a<dataRadius p n d ∨ a=1 := by
  rw [dataRadius,dite_eq_left hn]
  by_cases he : a=1
  · exact Or.inr he
  · left
    apply lt_min (lt_of_le_of_ne ha he)
    apply (lt_div_iff₀ (by norm_num : (0:ℝ)<2)).mpr
    exact (Finset.lt_inf'_iff _).mpr (fun i _ ↦ by linarith [h i])

@[expose] def goodData (p : V) (n : ℕ) (d : Data n) : Prop :=
  0<n ∧ 0<rate p n ∧ 0<dataRadius p n d ∧
    (∀ j : Fin 4,(‖d.2.2‖+1)/sqrt (n:ℝ)<p j)

theorem goodData_isOpen (p : V) (n : ℕ) : IsOpen {d : Data n | goodData p n d} := by
  by_cases hn : 0<n ∧ 0<rate p n
  · have he : {d : Data n | goodData p n d}=
        {d : Data n | 0<dataRadius p n d} ∩
        (⋂ j : Fin 4,{d : Data n | (‖d.2.2‖+1)/sqrt (n:ℝ)<p j}) := by
      ext d; simp [goodData,hn.1,hn.2]
    rw [he]
    exact (isOpen_lt continuous_const (radius_continuous p n)).inter
      (isOpen_iInter_of_finite fun j ↦ isOpen_lt (by fun_prop) continuous_const)
  · have he : {d : Data n | goodData p n d}=∅ := by ext d; exact ⟨fun h ↦ (hn ⟨h.1,h.2.1⟩).elim,False.elim⟩
    rw [he]
    exact isOpen_empty

theorem goodData_feasible {p : V} {n : ℕ} {d : Data n} (hd : goodData p n d)
    (e : Fin k ↪ Fin 4) {z : ℝ × F} (hz : z∈Window) :
    scaledNuisance p e n (d.2.2+dataRadius p n d•z.2)∈GB2.domain ∧
      ∀ i : Fin n,0<d.1 i+(d.2.1+dataRadius p n d*z.1)/rate p n := by
  have hr := hd.2.1
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hd.1)
  have ha := hd.2.2.1
  have ha1 := radius_le_one p n d
  have hz' : max |z.1| ‖z.2‖≤1 := by
    simpa [Metric.mem_closedBall,dist_zero_right,Prod.norm_def,Real.norm_eq_abs] using hz
  have h1 := (max_le_iff.mp hz').1
  have h2 := (max_le_iff.mp hz').2
  have hq (j : Fin 4) : 0<scaledNuisance p e n (d.2.2+dataRadius p n d•z.2) j := by
    have hnorm : ‖Held.includeCoordinates e (d.2.2+dataRadius p n d•z.2)‖≤‖d.2.2‖+1 := by
      rw [(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)]
      apply (norm_add_le _ _).trans
      rw [norm_smul,Real.norm_eq_abs,abs_of_pos ha]
      exact add_le_add_right ((mul_le_of_le_one_left (norm_nonneg _) ha1).trans h2) _
    have hb := (PiLp.norm_apply_le (Held.includeCoordinates e (d.2.2+dataRadius p n d•z.2)) j).trans hnorm
    rw [Real.norm_eq_abs] at hb
    have hbound := (mul_le_mul_of_nonneg_left (neg_abs_le (Held.includeCoordinates e (d.2.2+dataRadius p n d•z.2) j))
      (inv_nonneg.mpr hs.le))
    have hbound' := mul_le_mul_of_nonneg_left hb (inv_nonneg.mpr hs.le)
    have hDj := hd.2.2.2 j
    rw [div_eq_inv_mul] at hDj
    change 0<p j+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e (d.2.2+dataRadius p n d•z.2) j
    linarith
  refine ⟨⟨hq 0,hq 1,hq 2,hq 3⟩,?_⟩
  intro i
  have hD := radius_le_gap (p:=p) hd.1 d i
  have hA : -dataRadius p n d≤dataRadius p n d*z.1 := by
    have hh := mul_le_mul_of_nonneg_left (abs_le.mp h1).1 ha.le
    simpa using hh
  have hpos : 0<rate p n*d.1 i+d.2.1+dataRadius p n d*z.1 := by linarith
  apply (div_pos hpos hr).trans_eq
  field_simp [hr.ne']
  ring

theorem goodData_continuous {p : V} {n : ℕ} (e : Fin k ↪ Fin 4) :
    Continuous (fun y : {d : Data n // goodData p n d} × (Window : Set (ℝ × F)) ↦
      localLogLikelihood (scaledNuisance p e n (y.1.val.2.2+dataRadius p n y.1.val•y.2.val.2))
        y.1.val.1 ((y.1.val.2.1+dataRadius p n y.1.val*y.2.val.1)/rate p n)) := by
  let D := {d : Data n // goodData p n d}
  let E := (Window : Set (ℝ × F))
  let q (y : D×E) := scaledNuisance p e n (y.1.val.2.2+dataRadius p n y.1.val•y.2.val.2)
  let g (i : Fin n) (y : D×E) := y.1.val.1 i+(y.1.val.2.1+dataRadius p n y.1.val*y.2.val.1)/rate p n
  have hrad : Continuous (fun y : D×E ↦ dataRadius p n y.1.val) :=
    (radius_continuous p n).comp (continuous_subtype_val.comp continuous_fst)
  have hq : Continuous q := by
    have hrad' : Continuous (fun y : {d : Data n // goodData p n d} × Window ↦ dataRadius p n y.1.val) := hrad
    dsimp [q,D,E,scaledNuisance]
    fun_prop
  have hqD (y : D×E) : q y∈GB2.domain :=
    (goodData_feasible y.1.prop e y.2.prop).1
  have hg (i : Fin n) : Continuous (g i) := by
    have hrad' : Continuous (fun y : {d : Data n // goodData p n d} × Window ↦ dataRadius p n y.1.val) := hrad
    dsimp [g,D,E]
    fun_prop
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
      ((y.1.val.2.1+dataRadius p n y.1.val*y.2.val.1)/rate p n)) =
      fun y ↦ ∑ i : Fin n,(GB2.logDensity (log (g i y)) (q y)-log (g i y)) := by
    funext y
    exact logLik_kernel _ _ _ (hgp · y)
  change Continuous (fun y : D×E ↦ localLogLikelihood (q y) y.1.val.1
      ((y.1.val.2.1+dataRadius p n y.1.val*y.2.val.1)/rate p n))
  rw [he]
  apply continuous_finsetSum
  intro i _
  simp_rw [GB2.logDensity,GB2LogLaw.logDensity_eq]
  fun_prop (disch := intro y; positivity)


theorem data_selector (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) :
    ∃ f : (Data n) → ℝ × F, Measurable f ∧ ∀ d,goodData p n d →
      f d∈Metric.closedBall d.2 (dataRadius p n d) ∧
      IsMaxOn (fun z : ℝ × F ↦ localLogLikelihood (scaledNuisance p e n z.2) d.1
        (z.1/rate p n)) (Metric.closedBall d.2 (dataRadius p n d)) (f d) := by
  classical
  let D := {d : Data n // goodData p n d}
  let E := (Window : Set (ℝ × F))
  let : CompactSpace E := isCompact_iff_compactSpace.mp (isCompact_closedBall _ _)
  let : Nonempty E := ⟨⟨0,Metric.mem_closedBall_self (by norm_num)⟩⟩
  have hL := goodData_continuous (p:=p) (n:=n) e
  obtain ⟨a,ham,ha⟩ := SupportCompactSelector.exists_measurable_argmax
    (E:=E) (D:=D) (L:=fun d z ↦ localLogLikelihood
      (scaledNuisance p e n (d.val.2.2+dataRadius p n d.val•z.val.2)) d.val.1
      ((d.val.2.1+dataRadius p n d.val*z.val.1)/rate p n)) isCompact_univ Set.univ_nonempty hL
  let f (d : Data n) : ℝ × F := if hd : goodData p n d then d.2+dataRadius p n d•(a ⟨d,hd⟩).val else 0
  refine ⟨f,?_,?_⟩
  · have hf : Measurable (fun d : D ↦ d.val.2+dataRadius p n d.val•(a d).val) :=
      (measurable_snd.comp measurable_subtype_coe).add
        (((radius_continuous p n).measurable.comp measurable_subtype_coe).smul (measurable_subtype_coe.comp ham))
    exact Measurable.dite (s:={d : Data n | goodData p n d}) hf
      (g:=fun _ ↦ 0) measurable_const (goodData_isOpen p n).measurableSet
  · intro d hd
    have hfd : f d=d.2+dataRadius p n d•(a ⟨d,hd⟩).val := by simp [f,hd]
    rw [hfd]
    refine ⟨?_,?_⟩
    · rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_eq_abs,
        abs_of_pos hd.2.2.1]
      have hh := (a ⟨d,hd⟩).prop
      change (a ⟨d,hd⟩).val∈Window at hh
      have hh' : ‖(a ⟨d,hd⟩).val‖≤1 := by simpa only [Metric.mem_closedBall,dist_zero_right] using hh
      exact mul_le_of_le_one_right hd.2.2.1.le hh'
    · intro z hz
      let r := dataRadius p n d
      have hr : 0<r := hd.2.2.1
      let z' : E := ⟨r⁻¹•(z-d.2),by
        change r⁻¹•(z-d.2)∈Window
        rw [Metric.mem_closedBall,dist_zero_right,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hr)]
        have hh : ‖z-d.2‖≤r := by simpa [dist_eq_norm,r] using hz
        have H := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hr.le)
        rwa [inv_mul_cancel₀ hr.ne'] at H⟩
      have H := (ha ⟨d,hd⟩).2 (show z'∈(univ : Set E) from mem_univ _)
      have he : d.2+r•z'.val=z := by dsimp [z']; rw [smul_smul,mul_inv_cancel₀ hr.ne',one_smul]; abel
      have he1 : d.2.1+dataRadius p n d*z'.val.1=z.1 := congrArg Prod.fst he
      have he2 : d.2.2+dataRadius p n d•z'.val.2=z.2 := congrArg Prod.snd he
      change localLogLikelihood (scaledNuisance p e n (d.2.2+dataRadius p n d•z'.val.2)) d.1
        ((d.2.1+dataRadius p n d*z'.val.1)/rate p n) ≤
        localLogLikelihood (scaledNuisance p e n (d.2.2+dataRadius p n d•(a ⟨d,hd⟩).val.2)) d.1
        ((d.2.1+dataRadius p n d*(a ⟨d,hd⟩).val.1)/rate p n) at H
      rw [he1,he2] at H
      exact H

@[expose] noncomputable def dataFit (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) : (Data n) → ℝ × F :=
  Classical.choose (data_selector p e n)

theorem dataFit_measurable (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) : Measurable (dataFit p e n) :=
  (Classical.choose_spec (data_selector p e n)).1

@[expose] noncomputable def fit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) : ℝ × F :=
  dataFit p e n ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w)


theorem oracle_limit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    TendstoInDistribution (oracle hp ha e s) atTop id (fun _ ↦ P)
      (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) :=
  fractional_fit_influence_joint hp ha ha2 s e

@[expose] noncomputable def radius {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) :=
  dataRadius p n ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w)

theorem radius_probability {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (η : ℝ≥0∞) (hη : 0<η) :
    ∃ b>0, ∀ᶠ n : ℕ in atTop,P {w | radius hp ha e s n w≤b}<η := by
  let ε := min 1 (η.toReal+1)
  by_cases ht : η=∞
  · exact ⟨1,one_pos,Eventually.of_forall fun n ↦ by rw [ht]; exact measure_lt_top _ _⟩
  have hη' : 0<η.toReal := ENNReal.toReal_pos hη.ne' ht
  obtain ⟨δ,hδ,hprob⟩ := fit_clearance hp ha ha2 s η.toReal hη'
  let b := min (1/2:ℝ) (δ/4)
  have hb : 0<b := lt_min (by norm_num) (by positivity)
  have hb1 : b<1 := (min_le_left _ _).trans_lt (by norm_num)
  have hbδ : 2*b≤δ := by have h := min_le_right (1/2:ℝ) (δ/4); dsimp [b]; linarith
  refine ⟨b,hb,?_⟩
  filter_upwards [hprob,eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hsub : {w | radius hp ha e s n w≤b}⊆
      {w | ∃ i : Fin n,rate p n*(s.obs i w+ParetoClanFractionalFit.fit hp ha s n w)≤δ} := by
    intro w hw
    by_contra hbad
    change ¬∃ i : Fin n,rate p n*(s.obs i w+ParetoClanFractionalFit.fit hp ha s n w)≤δ at hbad
    push Not at hbad
    have hh (i : Fin n) : 2*b<rate p n*s.obs i w+(oracle hp ha e s n w).1 := by
      have H := hbδ.trans_lt (hbad i)
      unfold oracle
      rw [mul_add] at H
      exact H
    have H := radius_lower (p:=p) hn0 ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w) hb1.le hh
    rcases H with H|H
    · exact H.not_ge hw
    · exact hb1.ne H
  have h := (measureReal_mono (μ:=P) hsub).trans_lt hn
  exact (ENNReal.toReal_lt_toReal (measure_ne_top P _) ht).mp h

theorem goodData_probability {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P {w | ¬goodData p n ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w)}) atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  have ho := boundedInProbability_of_limit (oracle_limit hp ha ha2 e s)
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hTail⟩ := ho (η/2) hη2
  obtain ⟨b,hb,hRad⟩ := radius_probability hp ha ha2 e s (η/2) hη2
  have hs := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hpj (j : Fin 4) : 0<p j := by fin_cases j <;> first | exact hp.1 | exact hp.2.1 | exact hp.2.2.1 | exact hp.2.2.2
  have hP : ∀ᶠ n : ℕ in atTop, ∀ j : Fin 4,(R+1)/sqrt (n:ℝ)<p j := by
    rw [Filter.eventually_all]
    intro j
    filter_upwards [hs.eventually (eventually_gt_atTop ((R+1)/p j)),eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hn' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    change (R+1)/p j<sqrt (n:ℝ) at hn
    exact (div_lt_iff₀ hn').mpr (by simpa [mul_comm] using (div_lt_iff₀ (hpj j)).mp hn)
  filter_upwards [hTail,hRad,hP,eventually_gt_atTop (0:ℕ)] with n hT hC hP hn
  let A := {w | R<‖oracle hp ha e s n w‖}
  let B := {w | radius hp ha e s n w≤b}
  have hsub : {w | ¬goodData p n ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w)}⊆A∪B := by
    intro w hw
    by_contra hbad
    have hnorm : ‖oracle hp ha e s n w‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl h)
    have hrad : b<radius hp ha e s n w := lt_of_not_ge fun h ↦ hbad (Or.inr h)
    rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hnorm
    apply hw
    refine ⟨hn,Edge.scale_pos (edge_law hp) hn,hb.trans hrad,?_⟩
    intro j
    exact (div_le_div_of_nonneg_right (add_le_add_left hnorm.2 1) (sqrt_nonneg _)).trans_lt (hP j)
  exact (measure_mono (μ:=P) hsub).trans_lt ((measure_union_le A B).trans_lt
    ((ENNReal.add_lt_add hT hC).trans_le (by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)])))

theorem fit_aemeasurable {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (n : ℕ) :
    AEMeasurable (fit hp ha e s n) P :=
  (dataFit_measurable p e n).comp_aemeasurable
    ((AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).prodMk
      (((ParetoClanFractionalFit.fit_aemeasurable hp ha s n).const_mul _).prodMk
        ((influence_clt hp e s).forall_aemeasurable n)))

@[expose] noncomputable def jointContrast (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) (z : ℝ × F) : ℝ :=
  localLogLikelihood (scaledNuisance p e n z.2) (fun i : Fin n ↦ s.obs i w) (z.1/rate p n)-
  localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0

@[expose] noncomputable def separated (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) (z : ℝ × F) : ℝ :=
  localLogLikelihood p (fun i : Fin n ↦ s.obs i w) (z.1/rate p n)-
  localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0+
    ⟪regularScore p e s n w,z.2⟫-⟪op (freeInformation p e) z.2,z.2⟫/2

theorem fit_max_probability {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n ↦ P {w | ¬(fit hp ha e s n w∈Metric.closedBall (oracle hp ha e s n w) (radius hp ha e s n w) ∧
      IsMaxOn (jointContrast p e s n w) (Metric.closedBall (oracle hp ha e s n w) (radius hp ha e s n w))
        (fit hp ha e s n w))}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (goodData_probability hp ha ha2 e s)
    (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hg
  have H := (Classical.choose_spec (data_selector p e n)).2
    ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w) hg
  apply hw
  refine ⟨H.1,?_⟩
  intro z hz
  unfold jointContrast
  exact sub_le_sub_right (H.2 hz) _


theorem sqrt_ratio {p : V} (hp : p∈GB2.domain) (ha2 : exponent p<2) :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)/rate p n) atTop (𝓝 0) := by
  have H := continuous_sqrt.continuousAt.tendsto.comp (NSBetaEdge.rate_negligible (edge_law hp) ha2)
  rw [sqrt_zero] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr : 0<rate p n := Edge.scale_pos (edge_law hp) hn
  change sqrt ((n:ℝ)/(rate p n)^2)=_
  rw [sqrt_div (Nat.cast_nonneg n),sqrt_sq hr.le]

/-- On the adaptive oracle window the first inverse moment controls the
mixed likelihood term, even when the endpoint variance is infinite. -/
theorem uniform_separated {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ z∈Metric.closedBall (oracle hp ha e s n w) (radius hp ha e s n w),
      ε≤|jointContrast p e s n w z-separated p e s n w z|}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  let r := rate p
  have ho := boundedInProbability_of_limit (oracle_limit hp ha ha2 e s)
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  by_cases ht : η=∞
  · exact Eventually.of_forall fun n ↦ by rw [ht]; exact measure_lt_top _ _
  have hη6 : 0<η/6 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hTail⟩ := ho (η/6) hη6
  obtain ⟨b,hb,hRad⟩ := radius_probability hp ha ha2 e s (η/6) hη6
  have hηr : 0<(η/6).toReal := ENNReal.toReal_pos hη6.ne' (ENNReal.div_ne_top ht (by norm_num))
  obtain ⟨δ,hδ,hNear⟩ := near_contact_limit_small (edge_law hp) s 0 ((η/6).toReal) hηr
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  let B := max 2 (max (1+M/δ) (1+M/b))
  have hB : 1≤B := (by norm_num : (1:ℝ)≤2).trans (le_max_left _ _)
  obtain ⟨ρ,hρ,hS⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  let S := Metric.closedBall p (ρ/2)
  have hSD : S⊆GB2.domain := fun q hq ↦ hS (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))
  have hN := regular_quadratic_restrict hp e s M (ε/3) hM (by positivity)
  have hC := uniform_mixedContrast hp ha s (isCompact_closedBall p (ρ/2)) hSD hB hM.le hM r
    (fun n ↦ Real.rpow_nonneg (mul_nonneg (edge_law hp).coefficient_pos.le (Nat.cast_nonneg n)) _)
    (sqrt_ratio hp ha2) (ε/3) (by positivity)
  have hC' := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp hC
  have hroot := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr (edge_law hp).distance_pos
  filter_upwards [hTail,hRad,hNear,hN.eventually (Iio_mem_nhds hη6),
    hC'.eventually (Iio_mem_nhds hη6),hroot.eventually (eventually_gt_atTop (M/(ρ/2))),
    eventually_gt_atTop (0:ℕ)] with n hT hRad hNear hN hC hnroot hn0
  have hr : 0<r n := Edge.scale_pos (edge_law hp) hn0
  let A := {w | R<‖oracle hp ha e s n w‖}
  let D := {w | radius hp ha e s n w≤b}
  let G := {w | ∃ i : Fin n,0<r n*s.obs i w ∧ r n*s.obs i w≤δ}
  let N := {w | ∃ v : F,‖v‖≤M ∧
      ε/3≤|(∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) (scaledNuisance p e n v)-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInformation p e) v,v⟫/2|}
  let C := {w | ∃ (q : V) (u : ℝ),
      (∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S) ∧ ‖q-p‖≤M/sqrt (n:ℝ) ∧ |u|≤M/r n ∧
      (∀ j : Fin n,0<s.obs j w ∧ s.obs j w/B≤s.obs j w+u ∧ s.obs j w+u≤B*s.obs j w) ∧
      ε/3≤|mixedContrast (fun j : Fin n ↦ s.obs j w) p q u|}
  have hsub : {w | ∃ z∈Metric.closedBall (oracle hp ha e s n w) (radius hp ha e s n w),
      ε≤|jointContrast p e s n w z-separated p e s n w z|} ≤ᵐ[P] ((((A∪D)∪G)∪N)∪C) := by
    filter_upwards [hpos] with w hpos
    rintro ⟨z,hz,herr⟩
    by_contra hbad
    let o := oracle hp ha e s n w
    let a := radius hp ha e s n w
    have hO : ‖o‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl (Or.inl (Or.inl (Or.inl h))))
    have ha' : b<a := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl (Or.inr h))))
    have ha1 : a≤1 := radius_le_one p n _
    have hz' : ‖z-o‖≤a := by simpa [dist_eq_norm] using hz
    have hzM : ‖z‖≤M := by
      have H := norm_add_le (z-o) o
      rw [sub_add_cancel] at H
      dsimp [M]; linarith
    rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hzM hz'
    let u := z.1/r n
    let q := scaledNuisance p e n z.2
    have hu : |u|≤M/r n := by dsimp [u]; rw [abs_div,abs_of_pos hr]; exact div_le_div_of_nonneg_right hzM.1 hr.le
    have htrue (i : Fin n) : δ<r n*s.obs i w :=
      lt_of_not_ge fun hh ↦ hbad (Or.inl (Or.inl (Or.inr ⟨i,mul_pos hr (hpos i),hh⟩)))
    have hfit (i : Fin n) : b<r n*(s.obs i w+u) := by
      have hD := radius_le_gap (p:=p) hn0 ((fun i : Fin n ↦ s.obs i w),o) i
      change a≤(r n*s.obs i w+o.1)/2 at hD
      have hZ := (abs_le.mp hz'.1).1
      change -a≤z.1-o.1 at hZ
      have he : r n*(s.obs i w+u)=r n*s.obs i w+z.1 := by dsimp [u]; field_simp [hr.ne']
      rw [he]
      linarith
    have hgap (i : Fin n) : 0<s.obs i w ∧ s.obs i w/B≤s.obs i w+u ∧ s.obs i w+u≤B*s.obs i w := by
      have hp' : 0<s.obs i w+u := (mul_pos_iff_of_pos_left hr).mp (hb.trans (hfit i))
      have hB' : 0<B := zero_lt_one.trans_le hB
      have hBMδ : 1+M/δ≤B := (le_max_left _ _).trans (le_max_right _ _)
      have hBMb : 1+M/b≤B := (le_max_right _ _).trans (le_max_right _ _)
      have hU : r n*|u|≤M := by
        have H := (le_div_iff₀ hr).mp hu
        simpa [mul_comm] using H
      have hplus : r n*(s.obs i w+u)≤B*(r n*s.obs i w) := by
        have H := mul_le_mul_of_nonneg_left (le_abs_self u) hr.le
        have h1 : M≤(M/δ)*(r n*s.obs i w) := by
          have hh := mul_le_mul_of_nonneg_left (htrue i).le (div_nonneg hM.le hδ.le)
          rw [div_mul_cancel₀ _ hδ.ne'] at hh
          exact hh
        have h2 := mul_le_mul_of_nonneg_right hBMδ (mul_nonneg hr.le (hpos i).le)
        nlinarith
      have hminus : r n*s.obs i w≤B*(r n*(s.obs i w+u)) := by
        have H := mul_le_mul_of_nonneg_left (neg_abs_le u) hr.le
        have h1 : M≤(M/b)*(r n*(s.obs i w+u)) := by
          have hh := mul_le_mul_of_nonneg_left (hfit i).le (div_nonneg hM.le hb.le)
          rw [div_mul_cancel₀ _ hb.ne'] at hh
          exact hh
        have h2 := mul_le_mul_of_nonneg_right hBMb (mul_nonneg hr.le hp'.le)
        nlinarith
      refine ⟨hpos i,(div_le_iff₀ hB').mpr ?_,?_⟩
      · apply le_of_mul_le_mul_left _ hr
        nlinarith
      · apply le_of_mul_le_mul_left _ hr
        nlinarith
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have hq : ‖q-p‖≤M/sqrt (n:ℝ) := by
      unfold q scaledNuisance
      rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs),
        (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _),div_eq_inv_mul]
      exact mul_le_mul_of_nonneg_left hzM.2 (by positivity)
    have hseg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : p+t•(q-p)∈S := by
      have hMr : M/sqrt (n:ℝ)<ρ/2 := by
        apply (div_lt_iff₀ hs).mpr
        change M/(ρ/2)<sqrt (n:ℝ) at hnroot
        simpa [mul_comm] using (div_lt_iff₀ (half_pos hρ)).mp hnroot
      rw [show S=Metric.closedBall p (ρ/2) from rfl,Metric.mem_closedBall,dist_eq_norm,
        add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_nonneg ht.1]
      exact ((mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hq).trans hMr.le
    have h2 : |(∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInformation p e) z.2,z.2⟫/2|<ε/3 :=
      lt_of_not_ge fun hh ↦ hbad (Or.inl (Or.inr ⟨z.2,hzM.2,hh⟩))
    have h3 : |mixedContrast (fun j : Fin n ↦ s.obs j w) p q u|<ε/3 :=
      lt_of_not_ge fun hh ↦ hbad (Or.inr ⟨q,u,hseg,hq,hu,hgap,hh⟩)
    have hf := contrast_factorization (p:=p) (q:=q) (fun i : Fin n ↦ s.obs i w) u
      (fun i ↦ hpos i) (fun i ↦ (div_pos (hpos i) (zero_lt_one.trans_le hB)).trans_le (hgap i).2.1)
    unfold jointContrast separated at herr
    change ε≤|localLogLikelihood q (fun i : Fin n ↦ s.obs i w) u-
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-
      (localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0+
      ⟪regularScore p e s n w,z.2⟫-⟪op (freeInformation p e) z.2,z.2⟫/2)| at herr
    rw [hf] at herr
    have hh := abs_add_le
      ((∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInformation p e) z.2,z.2⟫/2)
      (mixedContrast (fun i : Fin n ↦ s.obs i w) p q u)
    have heq : (∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
      GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
      ⟪op (freeInformation p e) z.2,z.2⟫/2+mixedContrast (fun i : Fin n ↦ s.obs i w) p q u =
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0+
      (∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-GB2.logDensity (log (s.obs i w)) p))+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p q u-
      (localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0+
      ⟪regularScore p e s n w,z.2⟫-⟪op (freeInformation p e) z.2,z.2⟫/2) := by ring
    rw [heq] at hh
    linarith
  have hG : P G<η/6 := by
    apply (ENNReal.toReal_lt_toReal (measure_ne_top P _) (ENNReal.div_ne_top ht (by norm_num))).mp
    change P.real G<(η/6).toReal
    simpa [G,r,rate,add_zero] using hNear
  have H := (measure_mono_ae hsub).trans
    ((measure_union_le _ _).trans (add_le_add_left
      ((measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _))
  apply H.trans_lt
  have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add
    (ENNReal.add_lt_add hT hRad) hG) hN) hC
  apply hh.trans_le
  have heq : η/6+η/6+η/6+η/6+η/6=(5:ℝ≥0∞)*(η/6) := by
    rw [← two_mul,← add_one_mul,← add_one_mul,← add_one_mul]; norm_num
  rw [heq]
  have hm : (5:ℝ≥0∞)*(η/6)≤6*(η/6) := by gcongr <;> norm_num
  exact hm.trans_eq
    (by rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)])


theorem quadratic_drop {f g h : ℝ → ℝ} {c : ℝ}
    (hF : ∀ t∈Icc (0:ℝ) 1,HasDerivAt f (g t) t)
    (hG : ∀ t∈Icc (0:ℝ) 1,HasDerivAt g (h t) t)
    (hbound : ∀ t∈Icc (0:ℝ) 1,h t≤ -c) (hzero : g 0=0) :
    c/2≤f 0-f 1 := by
  have hD (t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
      HasDerivAt (fun x ↦ g x+c*x) (h t+c) t := by
    have hh := (hG t ht).add ((hasDerivAt_id t).const_mul c)
    convert hh using 1
    · rfl
    · simp
  have hAnti : AntitoneOn (fun x ↦ g x+c*x) (Icc (0:ℝ) 1) :=
    antitoneOn_of_deriv_nonpos (convex_Icc _ _)
      (fun x hx ↦ (hD x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hD x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      (fun x hx ↦ by rw [(hD x (interior_subset hx)).deriv]; linarith [hbound x (interior_subset hx)])
  have hDf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
      HasDerivAt (fun x ↦ f x+c*x^2/2) (g t+c*t) t := by
    have hh := (hF t ht).add ((((hasDerivAt_id t).pow 2).const_mul c).div_const 2)
    convert hh using 1
    · rfl
    · simp
      ring
  have hAnti' : AntitoneOn (fun x ↦ f x+c*x^2/2) (Icc (0:ℝ) 1) :=
    antitoneOn_of_deriv_nonpos (convex_Icc _ _)
      (fun x hx ↦ (hDf x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hDf x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      (fun x hx ↦ by
        rw [(hDf x (interior_subset hx)).deriv]
        have hh := hAnti (show (0:ℝ)∈Icc 0 1 from ⟨le_rfl,zero_le_one⟩) (interior_subset hx)
          (interior_subset (s:=Icc (0:ℝ) 1) hx).1
        simpa [hzero] using hh)
  have hh := hAnti' (show (0:ℝ)∈Icc 0 1 from ⟨le_rfl,zero_le_one⟩)
    (show (1:ℝ)∈Icc 0 1 from ⟨zero_le_one,le_rfl⟩) zero_le_one
  simp at hh
  linarith

theorem endpoint_gap {p : V} {n : ℕ} (d : Fin n→ℝ) {t u κ : ℝ}
    (ht : ∀ i,0<d i+t) (hu : ∀ i,0<d i+u)
    (hroot : (∑ i,outwardScore p (d i+t))=0)
    (hcurv : ∀ v∈uIcc t u,
      deriv (fun a ↦ ∑ i,outwardScore p (d i+a)) v≤ -κ) :
    κ*(u-t)^2/2≤localLogLikelihood p d t-localLogLikelihood p d u := by
  let a (v : ℝ) := t+v*(u-t)
  let f (v : ℝ) := localLogLikelihood p d (a v)
  let g (v : ℝ) := (u-t)*(∑ i,outwardScore p (d i+a v))
  let h (v : ℝ) := (u-t)^2*deriv (fun a ↦ ∑ i,outwardScore p (d i+a)) (a v)
  have ha (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : a v∈uIcc t u := by
    rw [uIcc]
    constructor <;> dsimp [a]
    · by_cases H : t≤u
      · rw [min_eq_left H]; nlinarith [mul_nonneg hv.1 (sub_nonneg.mpr H)]
      · rw [min_eq_right (le_of_not_ge H)]
        nlinarith [mul_nonneg (sub_nonneg.mpr hv.2) (sub_nonneg.mpr (le_of_not_ge H))]
    · by_cases H : t≤u
      · rw [max_eq_right H]; nlinarith [mul_nonneg (sub_nonneg.mpr hv.2) (sub_nonneg.mpr H)]
      · rw [max_eq_left (le_of_not_ge H)]
        nlinarith [mul_nonneg hv.1 (sub_nonneg.mpr (le_of_not_ge H))]
  have hpos (v : ℝ) (hv : v∈Icc (0:ℝ) 1) (i : Fin n) : 0<d i+a v := by
    have hh := (ha v hv).1
    rcases min_choice t u with h|h
    · rw [h] at hh
      linarith [ht i]
    · rw [h] at hh
      linarith [hu i]
  have hDa (v : ℝ) : HasDerivAt a (u-t) v := by
    simpa [a] using ((hasDerivAt_id v).mul_const (u-t)).const_add t
  have hF (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : HasDerivAt f (g v) v := by
    have H := (localLogLikelihood_deriv p d (hpos v hv)).comp v (hDa v)
    simpa [f,g,Function.comp_def,mul_comm] using H
  have hG (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : HasDerivAt g (h v) v := by
    have hD : DifferentiableAt ℝ (fun a ↦ ∑ i,outwardScore p (d i+a)) (a v) :=
      (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦
        (outwardScore_hasDeriv (p:=p) (hpos v hv i)).comp (a v)
          ((hasDerivAt_id (a v)).const_add (d i)))).differentiableAt
    have H := (hD.hasDerivAt.comp v (hDa v)).const_mul (u-t)
    convert H using 1
    · rfl
    · unfold h; ring
  have hbound (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : h v≤ -(κ*(u-t)^2) := by
    unfold h
    have H := mul_le_mul_of_nonneg_left (hcurv (a v) (ha v hv)) (sq_nonneg (u-t))
    linarith
  have H := quadratic_drop hF hG hbound (show g 0=0 by simp [g,a,hroot])
  simpa [f,a] using H


theorem separated_gap_probability {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (ha2 : exponent p<2) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (η : ℝ≥0∞) (hη : 0<η) :
    ∃ κ>0, ∀ᶠ n in atTop,
      P {w | ∃ z∈Metric.closedBall (oracle hp ha e s n w) (radius hp ha e s n w),
        separated p e s n w (oracle hp ha e s n w)-separated p e s n w z<
          κ*‖z-oracle hp ha e s n w‖^2}<η := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  by_cases ht : η=∞
  · exact ⟨1,one_pos,Eventually.of_forall fun n ↦ by rw [ht]; exact measure_lt_top _ _⟩
  let r := rate p
  let a := (exponent p-1)/2
  have ha' : 0<a := by dsimp [a]; linarith
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hηr : 0<(η/4).toReal := ENNReal.toReal_pos hη4.ne' (ENNReal.div_ne_top ht (by norm_num))
  obtain ⟨R,hR,hTail⟩ := boundedInProbability_of_limit (oracle_limit hp ha ha2 e s) (η/4) hη4
  have hmin : Tendsto (fun m : ℕ ↦ exp (-((m:ℝ)^(exponent p)))) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
      ((tendsto_rpow_atTop (edge_law hp).exponent_pos).comp tendsto_natCast_atTop_atTop))
  obtain ⟨m,hm,hm'⟩ := ((eventually_gt_atTop (0:ℕ)).and (hmin.eventually (Iio_mem_nhds hηr))).exists
  let M := (m:ℝ)
  have hM : 0<M := Nat.cast_pos.mpr hm
  let D := M+R+1
  have hD : 0<D := by dsimp [D]; linarith
  let κe := a/(2*D^2)
  have hκe : 0<κe := by dsimp [κe]; positivity
  let I := freeInformation p e
  let J := op I
  have hI := (freeMoments hp e).posDef
  let H := Face.matrixInformation hI
  let κ := min κe H.curvature/2
  have hκ : 0<κ := half_pos (lt_min hκe H.positive)
  refine ⟨κ,hκ,?_⟩
  have hminlaw := ParetoClanEdge.minimum_survival (edge_law hp) s M hM
  have hMlim : ∀ᶠ n in atTop,P {w | ∀ i : Fin n,M/r n<s.obs i w}<η/4 := by
    filter_upwards [hminlaw.eventually (Iio_mem_nhds (show exp (-M^(exponent p))<(η/4).toReal from hm'))] with n hn
    apply (ENNReal.toReal_lt_toReal (measure_ne_top P _) (ENNReal.div_ne_top ht (by norm_num))).mp
    change P.real {w | ∀ i : Fin n,M/r n<s.obs i w}<(η/4).toReal
    have he : {w | ∀ i : Fin n,M/r n<s.obs i w}={w | ∀ i<n,M/r n<s.obs i w} := by
      ext w
      exact ⟨fun h i hi ↦ h ⟨i,hi⟩,fun h i ↦ h i i.isLt⟩
    rw [he]
    exact hn
  have hroot := ParetoClanFractionalFit.fit_localMax_prob hp ha ha2 s
  have hroot' := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp hroot
  have hsmall := (NSBetaEdge.rate_negligible (edge_law hp) ha2).const_mul (ParetoClanFractionalFit.curvatureBound p)
  rw [mul_zero] at hsmall
  filter_upwards [hTail,hMlim,hroot'.eventually (Iio_mem_nhds hη4),
    hsmall.eventually (Iio_mem_nhds hκe),eventually_gt_atTop (0:ℕ)] with n hT hMlim hRlim hsmall hn
  have hr : 0<r n := Edge.scale_pos (edge_law hp) hn
  let A := {w | R<‖oracle hp ha e s n w‖}
  let B := {w | ∀ i : Fin n,M/r n<s.obs i w}
  let C := {w | ¬((∀ i : Fin n,0<s.obs i w+ParetoClanFractionalFit.fit hp ha s n w) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ s.obs i w)) (ParetoClanFractionalFit.fit hp ha s n w) ∧
      (∑ i : Fin n,outwardScore p (s.obs i w+ParetoClanFractionalFit.fit hp ha s n w))=0)}
  have hsub : {w | ∃ z∈Metric.closedBall (oracle hp ha e s n w) (radius hp ha e s n w),
    separated p e s n w (oracle hp ha e s n w)-separated p e s n w z<κ*‖z-oracle hp ha e s n w‖^2}⊆(A∪B)∪C := by
    rintro w ⟨z,hz,hbad⟩
    by_contra hb
    let t := ParetoClanFractionalFit.fit hp ha s n w
    let u := z.1/r n
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    let o := oracle hp ha e s n w
    let rad := radius hp ha e s n w
    have ho : ‖o‖≤R := le_of_not_gt fun h ↦ hb (Or.inl (Or.inl h))
    have hz' : ‖z-o‖≤rad := by simpa [dist_eq_norm] using hz
    have hrad : rad≤1 := radius_le_one p n _
    have hC : (∀ i : Fin n,0<d i+t) ∧ IsLocalMax (localLogLikelihood p d) t ∧
        (∑ i : Fin n,outwardScore p (d i+t))=0 := not_not.mp fun h ↦ hb (Or.inr h)
    have hj : ∃ j : Fin n,d j≤M/r n := by
      by_contra! h
      exact hb (Or.inl (Or.inr h))
    obtain ⟨j,hj⟩ := hj
    have ho1 : |o.1|≤R := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using ho)
    have hz1 : |z.1-o.1|≤rad := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hz')
    have htEq : o.1=r n*t := rfl
    have hU : |z.1|≤R+1 := by
      have hh := abs_add_le (z.1-o.1) o.1
      rw [sub_add_cancel] at hh
      linarith
    have htR : |t|≤R/r n := by
      rw [htEq,abs_mul,abs_of_pos hr] at ho1
      exact (le_div_iff₀ hr).mpr (by simpa [mul_comm] using ho1)
    have huR : |u|≤(R+1)/r n := by dsimp [u]; rw [abs_div,abs_of_pos hr]; exact div_le_div_of_nonneg_right hU hr.le
    have hu : ∀ i,0<d i+u := by
      intro i
      have hradGap := radius_le_gap (p:=p) hn ((fun i : Fin n ↦ s.obs i w),o) i
      change rad≤(r n*d i+o.1)/2 at hradGap
      have hpos : 0<r n*d i+o.1 := by rw [htEq,← mul_add]; exact mul_pos hr (hC.1 i)
      have hZ := (abs_le.mp hz1).1
      have hG : 0<r n*d i+z.1 := by linarith
      have he : r n*(d i+u)=r n*d i+z.1 := by dsimp [u]; field_simp [hr.ne']
      exact (mul_pos_iff_of_pos_left hr).mp (by rwa [he])
    have hcurv (v : ℝ) (hv : v∈uIcc t u) :
        deriv (fun a ↦ ∑ i,outwardScore p (d i+a)) v≤ -κe*(r n)^2 := by
      have hpos (i : Fin n) : 0<d i+v := by
        have hh := hv.1
        rcases min_choice t u with h|h
        · rw [h] at hh; linarith [hC.1 i]
        · rw [h] at hh; linarith [hu i]
      have hvmax : v≤(R+1)/r n := hv.2.trans (max_le
        ((le_abs_self t).trans (htR.trans (div_le_div_of_nonneg_right (by linarith) hr.le)))
        ((le_abs_self u).trans huR))
      have hj' : d j+v≤D/r n := by dsimp [D]; rw [add_div (M+R) 1 (r n),add_div M R (r n)]; rw [add_div] at hvmax; linarith
      have hInv := inv_anti₀ (hpos j) hj'
      have hInv' : r n/D≤(d j+v)⁻¹ := by simpa using hInv
      have hsq := pow_le_pow_left₀ (div_nonneg hr.le hD.le) hInv' 2
      have H := score_derivative_upper hp ha d j (u:=v) hpos
      have H' := mul_le_mul_of_nonpos_left hsq (show -a≤0 by linarith)
      have hEq : a*(r n/D)^2=2*κe*(r n)^2 := by dsimp [κe]; ring
      have hsmall' : (n:ℝ)*ParetoClanFractionalFit.curvatureBound p≤κe*(r n)^2 := by
        have hh : ParetoClanFractionalFit.curvatureBound p*((n:ℝ)/(r n)^2)<κe := hsmall
        have hh' := mul_lt_mul_of_pos_right hh (sq_pos_of_pos hr)
        field_simp [hr.ne'] at hh'
        simpa [mul_comm] using hh'.le
      change _≤_
      have H'' : deriv (fun a ↦ ∑ i,outwardScore p (d i+a)) v≤
          -a*(d j+v)⁻¹^2+(n:ℝ)*ParetoClanFractionalFit.curvatureBound p := by convert H using 1 <;> ring
      linarith
    have hE := endpoint_gap (κ:=κe*(r n)^2) d hC.1 hu hC.2.2
      (fun v hv ↦ by simpa [neg_mul] using hcurv v hv)
    have hEq : κe*(r n)^2*(u-t)^2/2=κe*(z.1-o.1)^2/2 := by
      rw [htEq]
      dsimp [u]
      field_simp [hr.ne'] <;> ring
    rw [hEq] at hE
    have hJ : J o.2=regularScore p e s n w := by
      have he : o.2=op I⁻¹ (regularScore p e s n w) := by
        unfold o oracle regularScore influence normalizedScore
        rw [map_smul,map_sum]
      rw [he]
      change op I (op I⁻¹ (regularScore p e s n w))=_
      rw [← mul_apply_eq_comp,← map_mul,
        Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
      rfl
    have hQ : separated p e s n w o-separated p e s n w z=
        (localLogLikelihood p d t-localLogLikelihood p d u)+
          ⟪J (z.2-o.2),z.2-o.2⟫/2 := by
      have he : o.1/r n=t := by rw [htEq,mul_div_cancel_left₀ _ hr.ne']
      unfold separated
      rw [he,← hJ]
      simp only [map_sub,inner_sub_left,inner_sub_right]
      rw [H.symmetric z.2 o.2]
      change _=_
      ring
    have hκE : κ≤κe/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
    have hκH : κ≤H.curvature/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
    have hh := H.lower (z.2-o.2)
    have h1 : κ*‖z.1-o.1‖^2≤localLogLikelihood p d t-localLogLikelihood p d u := by
      rw [Real.norm_eq_abs,sq_abs]
      apply le_trans _ hE
      nlinarith [mul_le_mul_of_nonneg_right hκE (sq_nonneg (z.1-o.1))]
    have h2 : κ*‖z.2-o.2‖^2≤⟪J (z.2-o.2),z.2-o.2⟫/2 := by
      linarith [mul_le_mul_of_nonneg_right hκH (sq_nonneg ‖z.2-o.2‖)]
    change separated p e s n w o-separated p e s n w z<κ*‖z-o‖^2 at hbad
    rw [hQ,Prod.norm_def] at hbad
    change _<κ*(max ‖z.1-o.1‖ ‖z.2-o.2‖)^2 at hbad
    by_cases h : ‖z.1-o.1‖≤‖z.2-o.2‖
    · rw [max_eq_right h] at hbad
      linarith [mul_nonneg hκ.le (sq_nonneg ‖z.1-o.1‖)]
    · rw [max_eq_left (le_of_not_ge h)] at hbad
      linarith [mul_nonneg hκ.le (sq_nonneg ‖z.2-o.2‖)]
  have hP := (measure_mono (μ:=P) hsub).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  apply hP.trans_lt
  have hh := ENNReal.add_lt_add (ENNReal.add_lt_add hT hMlim) hRlim
  apply hh.trans_le
  have he : η/4+η/4+η/4=(3:ℝ≥0∞)*(η/4) := by rw [← two_mul,← add_one_mul]; norm_num
  rw [he]
  have hm : (3:ℝ≥0∞)*(η/4)≤4*(η/4) := by gcongr <;> norm_num
  exact hm.trans_eq (by rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)])


/-- Joint fractional endpoint and ordinary regular nuisance local fit.
The adaptive compact maximum is an actual local maximum with
probability tending to one. The limit is a product, not merely a pair
of marginal asymptotic laws. -/
theorem joint_fit_limit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    TendstoInDistribution (fit hp ha e s) atTop id (fun _ ↦ P)
      (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (fit hp ha e s n w)})
        atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  have H := SupportFractionalSelection.selected_max_limit
    (L:=jointContrast p e s) (Q:=separated p e s)
    (o:=oracle hp ha e s) (m:=fit hp ha e s) (a:=radius hp ha e s)
    (radius_probability hp ha ha2 e s) (separated_gap_probability hp ha ha2 e s)
    (uniform_separated hp ha ha2 e s) (fit_max_probability hp ha ha2 e s)
  exact ⟨tendstoInDistribution_of_tendstoInMeasure_sub _ _
    (oracle_limit hp ha ha2 e s) H.1 (fit_aemeasurable hp ha ha2 e s),H.2⟩

theorem feasible_fit_probability {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (fit hp ha e s n w).2∈GB2.domain ∧
        ∀ i : Fin n,0<s.obs i w+(fit hp ha e s n w).1/rate p n)})
      atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (goodData_probability hp ha ha2 e s) (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hg
  let d := ((fun i : Fin n ↦ s.obs i w),oracle hp ha e s n w)
  have H := (Classical.choose_spec (data_selector p e n)).2 d hg
  let a := dataRadius p n d
  have ha' : 0<a := hg.2.2.1
  let z := a⁻¹•(fit hp ha e s n w-d.2)
  have hz : z∈Window := by
    rw [Metric.mem_closedBall,dist_zero_right,show z=a⁻¹•(fit hp ha e s n w-d.2) from rfl,
      norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr ha')]
    have hfit : ‖fit hp ha e s n w-d.2‖≤a := by
      simpa [fit,dataFit,a,d,Metric.mem_closedBall,dist_eq_norm] using H.1
    have hh := mul_le_mul_of_nonneg_left hfit (inv_nonneg.mpr ha'.le)
    rwa [inv_mul_cancel₀ ha'.ne'] at hh
  have hh := goodData_feasible hg e hz
  have he : d.2+a•z=fit hp ha e s n w := by
    dsimp [z]
    rw [smul_smul,mul_inv_cancel₀ ha'.ne',one_smul]
    abel
  have h1 : d.2.1+dataRadius p n d*z.1=(fit hp ha e s n w).1 := congrArg Prod.fst he
  have h2 : d.2.2+dataRadius p n d•z.2=(fit hp ha e s n w).2 := congrArg Prod.snd he
  rw [h1,h2] at hh
  exact hw hh


@[expose] noncomputable def reportedFit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (μ : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) : ℝ × F :=
  (μ-(fit hp ha e s n w).1/rate p n,
    Held.freeTruth e p+(sqrt (n:ℝ))⁻¹•(fit hp ha e s n w).2)

theorem reported_fit_limit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (μ : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (fun x ↦ -Endpoint.poissonRoot (exponent p) x)
    TendstoInDistribution (fun n w ↦
      (rate p n*((reportedFit hp ha μ e s n w).1-μ),
        sqrt (n:ℝ)•((reportedFit hp ha μ e s n w).2-Held.freeTruth e p)))
      atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let P0 := Endpoint.poissonLaw (exponent p)
  let L0 := P0.map (Endpoint.poissonRoot (exponent p))
  let L := P0.map (fun x ↦ -Endpoint.poissonRoot (exponent p) x)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure P0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (exponent p)).neg.aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure P0)
  let Q0 := L0.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)
  let Q := L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)
  let T : ℝ × F→ℝ × F := Prod.map (fun x ↦ -x) id
  have hT : Continuous T := continuous_neg.prodMap continuous_id
  have hmap : Q0.map T=Q := by
    unfold Q0 Q T L0 L
    rw [← Measure.map_prod_map _ _ continuous_neg.measurable measurable_id,Measure.map_id,
      Measure.map_map continuous_neg.measurable (Endpoint.measurable_poissonRoot (exponent p))]
    rfl
  have H := (joint_fit_limit hp ha ha2 e s).1.continuous_comp hT
  have H' : TendstoInDistribution (fun n w ↦ T (fit hp ha e s n w)) atTop id (fun _ ↦ P) Q := by
    refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨Q0.map (T ∘ id), inferInstance⟩ : ProbabilityMeasure (ℝ × F)) =
        ⟨Q.map id,inferInstance⟩ := Subtype.ext (by
          change Q0.map (T ∘ id)=Q.map id
          rw [Function.comp_id,hmap,Measure.map_id])
    exact he ▸ H.tendsto
  refine ⟨?_,aemeasurable_id,?_⟩
  · intro n
    have hm := fit_aemeasurable hp ha ha2 e s n
    unfold reportedFit
    exact ((hm.fst.div_const _ |>.const_sub μ |>.sub_const μ).const_mul _).prodMk
      (((hm.snd.const_smul ((sqrt (n:ℝ))⁻¹)).const_add (Held.freeTruth e p) |>.sub_const (Held.freeTruth e p)).const_smul (sqrt (n:ℝ)))
  · apply H'.tendsto.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hr : 0<rate p n := Edge.scale_pos (edge_law hp) hn
    apply Subtype.ext
    apply Measure.map_congr
    exact ae_of_all _ fun w ↦ by
      have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
      unfold reportedFit T
      apply Prod.ext
      · simp only [Prod.map_fst]
        field_simp [hr.ne']
        ring
      · simp only [Prod.map_snd,id_eq,add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]

end Asymptotics.ParetoClanFractionalJoint
