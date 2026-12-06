module

public import Asymptotics.Families.ParetoClanMixedUniform
public import Asymptotics.Families.ParetoClanCriticalQuadratic
public import Asymptotics.Families.SupportRegularQuadratic
public import Asymptotics.Families.SupportMixedFit
import all Asymptotics.Edge.General

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal NNReal InnerProductSpace Matrix
namespace Asymptotics.ParetoClanCriticalJoint
open ParetoClanMixed ParetoClanMixedUniform ParetoClanEdgeScore ParetoClanCriticalQuadratic
local notation "V" => GB2.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

@[expose] noncomputable def logSample (p : V) (s : IIDSample P (distanceLaw p)) :
    IIDSample P (GB2.law p) := log_map_distance p ▸ Threshold.mapSample s log measurable_log

theorem logSample_obs (p : V) (s : IIDSample P (distanceLaw p)) (i : ℕ) (w : Ω) :
    (logSample p s).obs i w=log (s.obs i w) :=
  SupportEdge.transport_obs (log_map_distance p) _ i w

@[expose] noncomputable def critCoefficient (p : V) :=
  ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2

theorem critCoefficient_pos (p : V) : 0<critCoefficient p := div_pos (exp_pos _) two_pos

@[expose] noncomputable def scaledNuisance (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) (v : F) : V :=
  p+(sqrt (n:ℝ))⁻¹•Held.includeCoordinates e v

@[expose] noncomputable def jointContrast (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) (z : ℝ × F) : ℝ :=
  localLogLikelihood (scaledNuisance p e n z.2) (fun i : Fin n ↦ s.obs i w) (z.1/Endpoint.criticalRate n)-
  localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0

@[expose] noncomputable def endpointScore (p : V) (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) :=
  (∑ i : Fin n,outwardScore p (s.obs i w))/Endpoint.criticalRate n

@[expose] noncomputable def regularScore (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) :=
  normalizedScore s (freeScore p e) n w

@[expose] noncomputable def quadratic (p : V) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) (z : ℝ × F) : ℝ :=
  z.1*endpointScore p s n w-critCoefficient p*z.1^2/2+
    ⟪regularScore p e s n w,z.2⟫-⟪op (freeInformation p e) z.2,z.2⟫/2

theorem logLik_kernel {n : ℕ} (q : V) (x : Fin n→ℝ) (u : ℝ)
    (hx : ∀ i,0<x i+u) :
    localLogLikelihood q x u = ∑ i, (GB2.logDensity (log (x i+u)) q-log (x i+u)) := by
  unfold localLogLikelihood
  apply Finset.sum_congr rfl
  intro i _
  rw [ParetoClanMoving.density,ite_eq_left (show -u<x i by linarith [hx i]),
    log_exp,sub_neg_eq_add]
  rfl

theorem contrast_factorization {p q : V} {n : ℕ} (d : Fin n→ℝ) (u : ℝ)
    (hd : ∀ i,0<d i) (hu : ∀ i,0<d i+u) :
    localLogLikelihood q d u-localLogLikelihood p d 0 =
      (localLogLikelihood p d u-localLogLikelihood p d 0)+
      (∑ i : Fin n,(GB2.logDensity (log (d i)) q-GB2.logDensity (log (d i)) p))+
      mixedContrast d p q u := by
  rw [logLik_kernel q d u hu,logLik_kernel p d u hu,logLik_kernel p d 0 (by simpa using hd)]
  unfold mixedContrast
  simp only [add_zero,Finset.sum_sub_distrib]
  ring

theorem regular_quadratic_restrict {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v : F, ‖v‖≤M ∧
      ε≤|(∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) (scaledNuisance p e n v)-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInformation p e) v,v⟫/2|}) atTop (𝓝 0) := by
  let A := Held.includeCoordinates e
  let ss := logSample p s
  have H := SupportRegularQuadratic.uniform_quadratic (GB2.localLikelihood hp) ss
    (op (GB2.information p)) (GB2.mean_hessian hp) M ε hM hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  refine ⟨A v,?_ ,?_⟩
  · simpa [A,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)] using hv
  · have hscore : ⟪normalizedScore ss (fun y ↦ GB2.score y p) n w,A v⟫=
        ⟪regularScore p e s n w,v⟫ := by
      unfold regularScore normalizedScore
      simp only [freeScore,nuisanceScore]
      rw [real_inner_smul_left,real_inner_smul_left,sum_inner,sum_inner]
      congr 1
      apply Finset.sum_congr rfl
      intro i _
      rw [show ss.obs i w=log (s.obs i w) from logSample_obs p s i w]
      exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
    have hinfo : ⟪op (GB2.information p) (A v),A v⟫=⟪op (freeInformation p e) v,v⟫ := by
      rw [← Held.information_quadratic A (GB2.information p),
        show Held.information A (GB2.information p)=freeInformation p e from by simpa [A,freeInformation] using Held.includeCoordinates_information e (GB2.information p)]
    change ε≤|sampleLogLikelihood ss GB2.logDensity n w (scaledNuisance p e n v)-
      sampleLogLikelihood ss GB2.logDensity n w p-
      ⟪normalizedScore ss (fun y ↦ GB2.score y p) n w,A v⟫+
      ⟪op (GB2.information p) (A v),A v⟫/2|
    rw [hscore,hinfo]
    unfold sampleLogLikelihood
    simp_rw [show ∀ i : ℕ, ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
    rw [← Finset.sum_sub_distrib,← Fin.sum_univ_eq_sum_range]
    exact herr


/-- The actual joint criterion has an additive two-rate quadratic
expansion on every bounded local window. -/
theorem uniform_joint_quadratic {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | ∃ z : ℝ × F, ‖z‖≤M ∧
      ε≤|jointContrast p e s n w z-quadratic p e s n w z|}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let r := Endpoint.criticalRate
  let c := critCoefficient p
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rw [mul_comm (p 1) (p 0),ha] at h
    exact h
  obtain ⟨ρ,hρ,hS⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  let S := Metric.closedBall p (ρ/2)
  have hSD : S⊆GB2.domain := by
    intro q hq
    exact hS (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))
  let δ := ε/4
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hQ := uniform_critical_quadratic hp ha s M δ hM hδ
  have hN := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp
    (regular_quadratic_restrict hp e s M δ hM hδ)
  have hC := uniform_mixedContrast hp (show 1<p 0*p 1 by rw [ha]; norm_num) s
    (isCompact_closedBall p (ρ/2)) hSD (B:=2) (by norm_num) hM.le hM r
    (fun _ ↦ sqrt_nonneg _) Endpoint.GPDJoint.critical_sqrt_ratio δ hδ
  have hG := Edge.Gaussian.critical_clearance he s (2*M) (by positivity)
  have hroot := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hlim := ((hQ.add hN).add hC).add hG
  simp only [ENNReal.toReal_zero,zero_add,Function.comp_def,measureReal_def] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ measureReal_nonneg) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0),
    hroot.eventually (eventually_gt_atTop (M/(ρ/2))),eventually_gt_atTop (0:ℕ)] with n hn hnroot hn0
  let E := {w | ∃ v : ℝ, |v|≤M ∧
      δ≤|localLogLikelihood p (fun i : Fin n ↦ s.obs i w) (v/r n)-
        localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-v*endpointScore p s n w+c*v^2/2|}
  let N := {w | ∃ v : F, ‖v‖≤M ∧
      δ≤|(∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) (scaledNuisance p e n v)-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInformation p e) v,v⟫/2|}
  let C := {w | ∃ (q : V) (u : ℝ),
      (∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S) ∧ ‖q-p‖≤M/sqrt (n:ℝ) ∧ |u|≤M/r n ∧
      (∀ j : Fin n,0<s.obs j w ∧ s.obs j w/2≤s.obs j w+u ∧ s.obs j w+u≤2*s.obs j w) ∧
      δ≤|mixedContrast (fun j : Fin n ↦ s.obs j w) p q u|}
  let G := {w | ∃ i : Fin n,s.obs i w≤(2*M)/r n}
  have hsub : {w | ∃ z : ℝ × F, ‖z‖≤M ∧
      ε≤|jointContrast p e s n w z-quadratic p e s n w z|} ⊆ ((E∪N)∪C)∪G := by
    rintro w ⟨z,hz,herr⟩
    by_contra hb
    rw [Prod.norm_def, max_le_iff,Real.norm_eq_abs] at hz
    have hclear (i : Fin n) : 2*M/r n<s.obs i w :=
      lt_of_not_ge fun h ↦ hb (Or.inr ⟨i,h⟩)
    let u := z.1/r n
    let q := scaledNuisance p e n z.2
    have hu : |u|≤M/r n := by dsimp [u]; rw [abs_div,abs_of_pos hn]; exact div_le_div_of_nonneg_right hz.1 hn.le
    have hD (i : Fin n) : 0<s.obs i w := (div_pos (by positivity) hn).trans (hclear i)
    have hgap (i : Fin n) : 0<s.obs i w ∧ s.obs i w/2≤s.obs i w+u ∧
        s.obs i w+u≤2*s.obs i w := by
      have H : |u|<s.obs i w/2 := hu.trans_lt (by linarith [hclear i,show 2*M/r n=2*(M/r n) by ring])
      refine ⟨hD i,?_ ,?_⟩ <;> linarith [abs_lt.mp H]
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have hq : ‖q-p‖≤M/sqrt (n:ℝ) := by
      unfold q scaledNuisance
      rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs),
        (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _),div_eq_inv_mul]
      exact mul_le_mul_of_nonneg_left hz.2 (by positivity)
    have hseg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : p+t•(q-p)∈S := by
      have hMr : M/sqrt (n:ℝ)<ρ/2 := by
        apply (div_lt_iff₀ hs).mpr
        change M/(ρ/2)<sqrt (n:ℝ) at hnroot
        simpa [mul_comm] using (div_lt_iff₀ (half_pos hρ)).mp hnroot
      rw [show S=Metric.closedBall p (ρ/2) from rfl,Metric.mem_closedBall,dist_eq_norm,
        add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_nonneg ht.1]
      exact ((mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hq).trans hMr.le
    have h1 : |localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
        localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-z.1*endpointScore p s n w+c*z.1^2/2|<δ :=
      lt_of_not_ge fun hh ↦ hb (Or.inl (Or.inl (Or.inl ⟨z.1,hz.1,hh⟩)))
    have h2 : |(∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInformation p e) z.2,z.2⟫/2|<δ :=
      lt_of_not_ge fun hh ↦ hb (Or.inl (Or.inl (Or.inr ⟨z.2,hz.2,hh⟩)))
    have h3 : |mixedContrast (fun j : Fin n ↦ s.obs j w) p q u|<δ :=
      lt_of_not_ge fun hh ↦ hb (Or.inl (Or.inr ⟨q,u,hseg,hq,hu,hgap,hh⟩))
    have hfactor := contrast_factorization (p:=p) (q:=q) (fun i : Fin n ↦ s.obs i w) u
      hD (fun i ↦ (half_pos (hD i)).trans_le (hgap i).2.1)
    change ε≤|localLogLikelihood q (fun i : Fin n ↦ s.obs i w) u-
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-quadratic p e s n w z| at herr
    rw [hfactor,quadratic] at herr
    have hsum := abs_add_le
      (localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
        localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-z.1*endpointScore p s n w+c*z.1^2/2+
        ((∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInformation p e) z.2,z.2⟫/2))
      (mixedContrast (fun i : Fin n ↦ s.obs i w) p q u)
    have hsum' := abs_add_le
      (localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
        localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-z.1*endpointScore p s n w+c*z.1^2/2)
      ((∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInformation p e) z.2,z.2⟫/2)
    have hEq : (localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
        localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-z.1*endpointScore p s n w+c*z.1^2/2+
        ((∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-
        GB2.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInformation p e) z.2,z.2⟫/2))+mixedContrast (fun i : Fin n ↦ s.obs i w) p q u =
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) u-
      localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0+
      (∑ i : Fin n,(GB2.logDensity (log (s.obs i w)) q-GB2.logDensity (log (s.obs i w)) p))+
        mixedContrast (fun i : Fin n ↦ s.obs i w) p q u-
        (z.1*endpointScore p s n w-critCoefficient p*z.1^2/2+
        ⟪regularScore p e s n w,z.2⟫-⟪op (freeInformation p e) z.2,z.2⟫/2) := by unfold c; ring
    rw [hEq] at hsum
    dsimp [δ] at *
    linarith
  exact (measureReal_mono (μ:=P) hsub).trans
    ((measureReal_union_le _ _).trans (add_le_add_left
      ((measureReal_union_le _ _).trans (add_le_add_left (measureReal_union_le _ _) _)) _))

end Asymptotics.ParetoClanCriticalJoint
