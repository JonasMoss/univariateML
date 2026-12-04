module

public import Asymptotics.Families.StudentHeldSmallDf
public import Asymptotics.ExpFamily.DataTransform
public import Mathlib.Probability.Independence.InfinitePi
import Mathlib.Probability.Independence.Integration
import Mathlib.MeasureTheory.Group.Measure
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.HalfStudentHeld

open StudentCommon
open StudentHeld (slice)
open StudentHeldSmallDf (lstPositiveDomain)

def reflect (μ x : ℝ) : ℝ := 2*μ-x
noncomputable def fold (μ x : ℝ) : ℝ := μ+|x-μ|

theorem reflect_measurable (μ : ℝ) : Measurable (reflect μ) := by unfold reflect; fun_prop
theorem fold_measurable (μ : ℝ) : Measurable (fold μ) := by unfold fold; fun_prop

theorem reflect_reflect (μ x : ℝ) : reflect μ (reflect μ x) = x := by unfold reflect; ring

theorem fold_pair (μ x : ℝ) :
    (fold μ x=x ∧ reflect μ (fold μ x)=reflect μ x) ∨
    (fold μ x=reflect μ x ∧ reflect μ (fold μ x)=x) := by
  rcases le_total μ x with h|h
  · have he : fold μ x=x := by unfold fold; rw [abs_of_nonneg (sub_nonneg.mpr h)]; ring
    exact Or.inl ⟨he,by rw [he]⟩
  · have he : fold μ x=reflect μ x := by unfold fold reflect; rw [abs_of_nonpos (sub_nonpos.mpr h)]; ring
    exact Or.inr ⟨he,by rw [he,reflect_reflect]⟩

noncomputable def reflectEquiv (μ : ℝ) : ℝ ≃ᵐ ℝ where
  toFun := reflect μ
  invFun := reflect μ
  left_inv := reflect_reflect μ
  right_inv := reflect_reflect μ
  measurable_toFun := reflect_measurable μ
  measurable_invFun := reflect_measurable μ

theorem reflect_logDensity (p : V) (x : ℝ) :
    lstLogDensity (reflect (p 0) x) p = lstLogDensity x p := by
  unfold lstLogDensity Face.StudentT.logDensity lstChart reflect
  simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_fin_one,Matrix.cons_val_succ]
  have he : (2*p 0-x-p 0)*Real.exp (-Real.log (p 1)) =
      -((x-p 0)*Real.exp (-Real.log (p 1))) := by ring
  rw [he,neg_sq]

theorem reflect_law (p : V) : (lstLaw p).map (reflect (p 0)) = lstLaw p := by
  let e := reflectEquiv (p 0)
  have he : (volume : Measure ℝ).map e = volume := by
    exact (volume.measurePreserving_sub_left (2*p 0)).map_eq
  unfold lstLaw StudentCommon.law
  change (volume.withDensity (fun x ↦ ENNReal.ofReal (StudentCommon.density (lstChart p) x))).map e = _
  rw [IIDSample.map_withDensity_equiv e ((measurable_density _).ennreal_ofReal),he]
  congr 1
  funext x
  change ENNReal.ofReal (Real.exp (lstLogDensity (reflect (p 0) x) p)) =
      ENNReal.ofReal (Real.exp (lstLogDensity x p))
  rw [reflect_logDensity]

noncomputable def halfLaw (p : V) : Measure ℝ := (lstLaw p).map (fold (p 0))
noncomputable def halfLogDensity (x : ℝ) (p : V) : ℝ := lstLogDensity x p+Real.log 2

theorem lst_probability {p : V} (hp : p ∈ lstPositiveDomain) : IsProbabilityMeasure (lstLaw p) := by
  unfold lstLaw
  apply StudentSmallDf.law_isProbabilityMeasure
  exact (inv_pos.mpr hp.2).le

theorem half_probability {p : V} (hp : p ∈ lstPositiveDomain) : IsProbabilityMeasure (halfLaw p) := by
  letI := lst_probability hp
  constructor
  unfold halfLaw
  rw [Measure.map_apply (fold_measurable _) MeasurableSet.univ,preimage_univ,measure_univ]

/-- A fair reflection of a folded observation has the original symmetric
law. This identity holds including a possible atom at the reflection center. -/
theorem half_mix {p : V} (A : Set ℝ) (hA : MeasurableSet A) :
    halfLaw p A + halfLaw p ((reflect (p 0)) ⁻¹' A) = lstLaw p A + lstLaw p A := by
  unfold halfLaw
  rw [Measure.map_apply (fold_measurable _) hA,
    Measure.map_apply (fold_measurable _) ((reflect_measurable _) hA)]
  have he : (lstLaw p) ((reflect (p 0)) ⁻¹' A) = lstLaw p A := by
    rw [← Measure.map_apply (reflect_measurable _) hA,reflect_law]
  have hEq : lstLaw p A+lstLaw p A=lstLaw p A+lstLaw p ((reflect (p 0)) ⁻¹' A) := by rw [he]
  rw [hEq]
  let ν := lstLaw p
  have h1 : MeasurableSet ((fold (p 0)) ⁻¹' A) := (fold_measurable _) hA
  have h2 : MeasurableSet ((fold (p 0)) ⁻¹' ((reflect (p 0)) ⁻¹' A)) :=
    (fold_measurable _) ((reflect_measurable _) hA)
  have h3 : MeasurableSet ((reflect (p 0)) ⁻¹' A) := (reflect_measurable _) hA
  rw [← lintegral_indicator_one (μ := ν) h1,← lintegral_indicator_one (μ := ν) h2,
    ← lintegral_indicator_one (μ := ν) h3,← lintegral_indicator_one (μ := ν) hA,
    ← lintegral_add_left (f := (fold (p 0) ⁻¹' A).indicator (1 : ℝ → ℝ≥0∞))
      (measurable_const.indicator h1) ((fold (p 0) ⁻¹' reflect (p 0) ⁻¹' A).indicator 1),
    ← lintegral_add_left (f := A.indicator (1 : ℝ → ℝ≥0∞))
      (measurable_const.indicator hA) ((reflect (p 0) ⁻¹' A).indicator 1)]
  apply lintegral_congr
  intro x
  rcases fold_pair (p 0) x with ⟨h,h'⟩|⟨h,h'⟩
  · by_cases hx : x ∈ A <;> by_cases hy : reflect (p 0) x ∈ A <;>
      simp [Set.indicator,Set.mem_preimage,h,h',hx,hy,reflect_reflect]
  · by_cases hx : x ∈ A <;> by_cases hy : reflect (p 0) x ∈ A <;>
      simp [Set.indicator,Set.mem_preimage,h,h',hx,hy,reflect_reflect]

noncomputable def coin : Measure (Fin 2) :=
  (2:ℝ≥0∞)⁻¹ • Measure.dirac 0 + (2:ℝ≥0∞)⁻¹ • Measure.dirac 1

noncomputable instance : IsProbabilityMeasure coin := by
  constructor
  simp [coin,ENNReal.inv_two_add_inv_two]

noncomputable def coins : Measure (ℕ → Fin 2) := Measure.infinitePi (fun _ ↦ coin)

noncomputable instance : IsProbabilityMeasure coins := by unfold coins; infer_instance

theorem coin_integral (f : Fin 2 → ℝ≥0∞) :
    (∫⁻ i, f i ∂coin) = (2:ℝ≥0∞)⁻¹*f 0+(2:ℝ≥0∞)⁻¹*f 1 := by
  unfold coin
  rw [lintegral_add_measure,lintegral_smul_measure,lintegral_smul_measure,
    lintegral_dirac' _ Measurable.of_discrete,lintegral_dirac' _ Measurable.of_discrete]
  rfl

def signed (μ : ℝ) (i : Fin 2) (x : ℝ) : ℝ := if i=0 then x else reflect μ x

theorem signed_measurable (μ : ℝ) : Measurable (fun z : ℝ × Fin 2 ↦ signed μ z.2 z.1) := by
  unfold signed
  apply Measurable.ite (measurable_snd (measurableSet_singleton _))
  · fun_prop
  · exact (reflect_measurable _).comp measurable_fst

theorem signed_fold_logDensity (x : ℝ) (p : V) (μ : ℝ) (hp : p 0=μ) (i : Fin 2) :
    lstLogDensity (signed μ i x) p = lstLogDensity x p := by
  unfold signed
  split
  · rfl
  · rw [← hp,reflect_logDensity]

/-- A measurable version of the original half-observation sequence. -/
noncomputable def cleanSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (sample : IIDSample P (halfLaw p)) : IIDSample P (halfLaw p) where
  obs i := (sample.law i).aemeasurable.mk (sample.obs i)
  independent := sample.independent.congr (fun i ↦ (sample.law i).aemeasurable.ae_eq_mk)
  law i := (sample.law i).congr (sample.law i).aemeasurable.ae_eq_mk.symm

theorem clean_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (s : IIDSample P (halfLaw p)) (i : ℕ) : Measurable ((cleanSample s).obs i) :=
  (s.law i).aemeasurable.measurable_mk


noncomputable def liftObs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (s : IIDSample P (halfLaw p)) (i : ℕ) (w : Ω × (ℕ → Fin 2)) : ℝ :=
  signed (p 0) (w.2 i) ((cleanSample s).obs i w.1)

theorem liftObs_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (s : IIDSample P (halfLaw p)) (i : ℕ) : Measurable (liftObs s i) := by
  unfold liftObs
  exact (signed_measurable _).comp (((clean_measurable s i).comp measurable_fst).prodMk
    ((measurable_pi_apply i).comp measurable_snd))

theorem liftObs_measure {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (s : IIDSample P (halfLaw p)) (i : ℕ) (A : Set ℝ) (hA : MeasurableSet A) :
    P.prod coins ((liftObs s i) ⁻¹' A) = lstLaw p A := by
  rw [Measure.prod_apply_symm ((liftObs_measurable s i) hA)]
  let f : Fin 2 → ℝ≥0∞ := fun b ↦ (halfLaw p) ((signed (p 0) b) ⁻¹' A)
  have he (w : ℕ → Fin 2) :
      P ((fun x ↦ (x,w)) ⁻¹' (liftObs s i) ⁻¹' A) = f (w i) := by
    change P (((cleanSample s).obs i) ⁻¹' ((signed (p 0) (w i)) ⁻¹' A)) = _
    have hm : Measurable (signed (p 0) (w i)) := by
      unfold signed
      split
      · exact measurable_id
      · exact reflect_measurable _
    rw [← Measure.map_apply (clean_measurable s i) (hm hA),((cleanSample s).law i).map_eq]
  simp_rw [he]
  rw [← lintegral_map Measurable.of_discrete (measurable_pi_apply i),coins,
    Measure.infinitePi_map_eval,coin_integral]
  unfold f signed
  simp only [show (0:Fin 2)=0 from rfl,ite_true,show (1:Fin 2) ≠ 0 by decide,ite_false,
    preimage_id]
  change (2:ℝ≥0∞)⁻¹*halfLaw p A+2⁻¹*halfLaw p (reflect (p 0) ⁻¹' A)=_
  rw [← mul_add,half_mix A hA,← two_mul,← mul_assoc,ENNReal.inv_mul_cancel (by norm_num) (by norm_num),one_mul]

theorem liftObs_independent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (s : IIDSample P (halfLaw p)) : iIndepFun (liftObs s) (P.prod coins) := by
  classical
  apply iIndepFun_iff_measure_inter_preimage_eq_mul.mpr
  intro S A hA
  let f (i : ℕ) (b : Fin 2) := P (((cleanSample s).obs i) ⁻¹' ((signed (p 0) b) ⁻¹' A i))
  have hmeas (i : ℕ) (b : Fin 2) : Measurable (signed (p 0) b) := by
    unfold signed
    split
    · exact measurable_id
    · exact reflect_measurable _
  have hl : MeasurableSet (⋂ i ∈ S, liftObs s i ⁻¹' A i) :=
    MeasurableSet.biInter S.finite_toSet.countable (fun i hi ↦ liftObs_measurable s i (hA i hi))
  have he (w : ℕ → Fin 2) :
      P ((fun x ↦ (x,w)) ⁻¹' (⋂ i ∈ S, liftObs s i ⁻¹' A i)) = ∏ i ∈ S, f i (w i) := by
    have heq : (fun x ↦ (x,w)) ⁻¹' (⋂ i ∈ S, liftObs s i ⁻¹' A i) =
      ⋂ i ∈ S, (cleanSample s).obs i ⁻¹' ((signed (p 0) (w i)) ⁻¹' A i) := by
      ext x
      simp [liftObs]
    rw [heq]
    exact (cleanSample s).independent.measure_inter_preimage_eq_mul S
      (fun i hi ↦ hmeas i (w i) (hA i hi))
  rw [Measure.prod_apply_symm hl]
  simp_rw [he]
  have hcoin : iIndepFun (fun i (w : ℕ → Fin 2) ↦ w i) coins := by
    unfold coins
    exact iIndepFun_infinitePi (X := fun _ b ↦ b) (fun _ ↦ measurable_id)
  have hind : iIndepFun (fun i (w : ℕ → Fin 2) ↦ f i (w i)) coins :=
    hcoin.comp f (fun _ ↦ Measurable.of_discrete)
  rw [lintegral_prod_eq_prod_lintegral_of_indepFun S _ hind
    (fun i ↦ (Measurable.of_discrete : Measurable (f i)).comp (measurable_pi_apply i))]
  apply Finset.prod_congr rfl
  intro i hi
  rw [Measure.prod_apply_symm (liftObs_measurable s i (hA i hi))]
  rfl

noncomputable def liftSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (s : IIDSample P (halfLaw p)) :
    IIDSample (P.prod coins) (lstLaw p) where
  obs := liftObs s
  independent := liftObs_independent s
  law i := ⟨(liftObs_measurable s i).aemeasurable, by
    apply Measure.ext
    intro A hA
    rw [Measure.map_apply (liftObs_measurable s i) hA,liftObs_measure s i A hA]⟩


def liftEstimator {Ω E : Type*} [MeasurableSpace Ω] [MeasurableSpace E]
    (m : EstimatorSequence Ω E) : EstimatorSequence (Ω × (ℕ → Fin 2)) E :=
  ⟨fun n w ↦ m.estimate n w.1,fun n ↦ (m.measurable_estimate n).comp measurable_fst⟩

theorem fst_map {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω) :
    (P.prod coins).map Prod.fst = P := by
  rw [Measure.map_fst_prod,measure_univ,one_smul]

theorem clean_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (s : IIDSample P (halfLaw p)) :
    ∀ᵐ w ∂P.prod coins, ∀ i, (cleanSample s).obs i w.1 = s.obs i w.1 := by
  have h : ∀ᵐ ω ∂P, ∀ i, (cleanSample s).obs i ω = s.obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk.symm
  exact ae_of_ae_map (f := (Prod.fst : Ω × (ℕ → Fin 2) → Ω)) measurable_fst.aemeasurable (by rwa [fst_map])

theorem lifted_maximizes {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (s : IIDSample P (halfLaw p)) (e : Fin k ↪ Fin 3) (hhold : (0 : Fin 3) ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s (fun x z ↦ halfLogDensity x (slice e p z))
      (slice e p ⁻¹' lstPositiveDomain) m) :
    MaximizesInProbability (liftSample s) (fun x z ↦ lstLogDensity x (slice e p z))
      (slice e p ⁻¹' lstPositiveDomain) (liftEstimator m) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  let D := slice e p ⁻¹' lstPositiveDomain
  let B : Set Ω := {ω | ¬ (m.estimate n ω ∈ D ∧
    IsMaxOn (sampleLogLikelihood s (fun x z ↦ halfLogDensity x (slice e p z)) n ω) D (m.estimate n ω))}
  have hle : (P.prod coins) (Prod.fst ⁻¹' B) ≤ P B := by
    have h := Measure.le_map_apply (μ := P.prod coins) measurable_fst.aemeasurable B
    rwa [fst_map] at h
  apply le_trans ?_ hle
  apply measure_mono_ae
  filter_upwards [clean_ae s] with w hw
  intro hbad
  by_contra hgood
  have hgood' : m.estimate n w.1 ∈ D ∧
    IsMaxOn (sampleLogLikelihood s (fun x z ↦ halfLogDensity x (slice e p z)) n w.1) D (m.estimate n w.1) := by
      exact not_not.mp hgood
  have hl (z : EuclideanSpace ℝ (Fin k)) :
      sampleLogLikelihood s (fun x z ↦ halfLogDensity x (slice e p z)) n w.1 z =
      sampleLogLikelihood (liftSample s) (fun x z ↦ lstLogDensity x (slice e p z)) n w z+
        ∑ _ ∈ Finset.range n, Real.log 2 := by
    have hμ : (slice e p z) 0 = p 0 := Held.chart_held e p z hhold
    unfold sampleLogLikelihood halfLogDensity
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    have h := signed_fold_logDensity ((cleanSample s).obs i w.1) (slice e p z) (p 0) hμ (w.2 i)
    change lstLogDensity (s.obs i w.1) (slice e p z)+Real.log 2 =
      lstLogDensity (signed (p 0) (w.2 i) ((cleanSample s).obs i w.1)) (slice e p z)+Real.log 2
    rw [h,hw i]
  apply hbad
  refine ⟨hgood'.1,?_⟩
  intro z hz
  have h := hgood'.2 hz
  change sampleLogLikelihood s (fun x z ↦ halfLogDensity x (slice e p z)) n w.1 z ≤
    sampleLogLikelihood s (fun x z ↦ halfLogDensity x (slice e p z)) n w.1 (m.estimate n w.1) at h
  rw [hl z,hl (m.estimate n w.1)] at h
  exact (add_le_add_iff_right _).mp h

/-- Both half-t rows with held threshold: the arbitrary positive df
Student held theorem applies after independent fair reflection. The
estimator itself never depends on the added signs. -/
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ lstPositiveDomain) (s : IIDSample P (halfLaw p))
    (e : Fin k ↪ Fin 3) (hhold : (0 : Fin 3) ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s (fun x z ↦ halfLogDensity x (slice e p z))
      (slice e p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix e e) := by
  have h := StudentHeldSmallDf.lst_held_mle_limit hp (liftSample s) e
    (Or.inl hhold) (liftEstimator m) (lifted_maximizes s e hhold m hm)
  let J := ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix e e)
  let t := Held.freeTruth e p
  have hd : AsymptoticallyNormal P m.estimate t J⁻¹ := by
    have he (n : ℕ) : (P.prod coins).map (rootNError (liftEstimator m).estimate t n) =
        P.map (rootNError m.estimate t n) := by
      have hM : Measurable (rootNError m.estimate t n) := by
        unfold rootNError
        exact (measurable_const (a := Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)
      change (P.prod coins).map (rootNError m.estimate t n ∘ Prod.fst) = _
      rw [← Measure.map_map hM measurable_fst,fst_map]
    refine ⟨fun n ↦ by
      unfold rootNError
      exact ((measurable_const (a := Real.sqrt (n:ℝ))).smul
        ((m.measurable_estimate n).sub measurable_const)).aemeasurable,
      aemeasurable_id,?_⟩
    have hdist := h.2.2.tendsto
    apply hdist.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext (he n)
  exact ⟨consistent_of_rootN_limit hd,h.2.1,hd⟩

end Asymptotics.HalfStudentHeld
