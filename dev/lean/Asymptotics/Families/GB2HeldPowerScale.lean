module

public import Asymptotics.Families.BetaPrimeLocal
public import Asymptotics.ExpFamily.DataTransform
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GB2.HeldPowerScale

noncomputable section

abbrev Free := EuclideanSpace ℝ (Fin 2)

/-- Free coordinates in dossier order: upper beta shape q, lower beta shape p. -/
def domain : Set Free := {w | 0 < w 0 ∧ 0 < w 1}

def bpParam (w : Free) : BetaPrime.Parameter :=
  WithLp.toLp 2 ![w 1,w 0,1]

theorem bpParam_mem {w : Free} (hw : w ∈ domain) : bpParam w ∈ BetaPrime.domain :=
  ⟨hw.2,hw.1,one_pos⟩

def logDensity (v a : ℝ) (y : ℝ) (w : Free) : ℝ :=
  GB2LogLaw.logDensity v a (w 1) (w 0) y

def law (v a : ℝ) (w : Free) : Measure ℝ :=
  GB2LogLaw.law v a (w 1) (w 0)

theorem logDensity_eq (v a y : ℝ) (w : Free) :
    logDensity v a y w = log a+BetaPrime.logDensity (a*(y-v)) (bpParam w) := by
  unfold logDensity BetaPrime.logDensity
  simp only [GB2LogLaw.logDensity_eq]
  change _ = log a+(log 1-UnivariateML.Beta.logBeta (w 1,w 0)+
    w 1*(1*(a*(y-v)-log 1))-(w 1+w 0)*log (1+exp (1*(a*(y-v)-log 1))))
  simp only [log_one,one_mul,sub_zero,zero_sub]
  ring

theorem law_map {v a : ℝ} (ha : 0 < a) (w : Free) :
    (law v a w).map (fun y ↦ a*(y-v)) = BetaPrime.law (bpParam w) := by
  let f : ℝ → ℝ := fun y ↦ a*(y-v)
  have hf : Measurable f := by dsimp [f]; fun_prop
  have hi : Function.Injective f := by
    intro x y he
    dsimp [f] at he
    linarith [mul_left_cancel₀ ha.ne' he]
  have hsur : Function.Surjective f := by
    intro y
    refine ⟨y/a+v,?_⟩
    dsimp [f]; field_simp; ring
  have hd (y : ℝ) : HasDerivAt f a y :=
    by simpa using (((hasDerivAt_id y).sub_const v).const_mul a)
  ext S hS
  rw [Measure.map_apply hf hS]
  change (volume.withDensity (fun y ↦ ENNReal.ofReal (exp (logDensity v a y w)))) (f ⁻¹' S) =
    (volume.withDensity (fun y ↦ ENNReal.ofReal (exp (BetaPrime.logDensity y (bpParam w))))) S
  rw [withDensity_apply _ (hf hS),withDensity_apply _ hS]
  have h := lintegral_image_eq_lintegral_abs_deriv_mul (hf hS)
    (fun y _ ↦ (hd y).hasDerivWithinAt) hi.injOn
    (fun y ↦ ENNReal.ofReal (exp (BetaPrime.logDensity y (bpParam w))))
  rw [hsur.image_preimage] at h
  rw [h]
  apply lintegral_congr
  intro y
  rw [logDensity_eq,exp_add,exp_log ha,ENNReal.ofReal_mul ha.le,abs_of_pos ha]

def e : Fin 2 ↪ Fin 3 where
  toFun i := if i = 0 then 1 else 0
  inj' := by intro i j h; fin_cases i <;> fin_cases j <;> simp_all

open Asymptotics.Held

theorem freeTruth_eq (w : Free) : freeTruth e (bpParam w) = w := by
  ext i; fin_cases i <;> rfl

theorem chart_eq (w z : Free) :
    chart (includeCoordinates e) (bpParam w) (freeTruth e (bpParam w)) z = bpParam z := by
  ext i
  fin_cases i
  · exact chart_free e (bpParam w) z 1
  · exact chart_free e (bpParam w) z 0
  · have h : (2 : Fin 3) ∉ range e := by
      rintro ⟨j,hj⟩
      fin_cases j <;> simp [e] at hj
    exact chart_held e (bpParam w) z h

theorem domain_eq {w : Free} (hw : w ∈ domain) :
    (point (includeCoordinates e)
      (LocalDensity.interior BetaPrime.regularDensity (bpParam w) (bpParam_mem hw))
      (freeTruth e (bpParam w))).domain = domain := by
  ext z
  change chart (includeCoordinates e) (bpParam w) (freeTruth e (bpParam w)) z ∈
    BetaPrime.domain ↔ z ∈ domain
  rw [chart_eq]
  change (0 < z 1 ∧ 0 < z 0 ∧ 0 < (1:ℝ)) ↔ (0 < z 0 ∧ 0 < z 1)
  exact ⟨fun h ↦ ⟨h.2.1,h.1⟩,fun h ↦ ⟨h.2,h.1,one_pos⟩⟩

def information (w : Free) : Matrix (Fin 2) (Fin 2) ℝ :=
  (BetaPrime.information (bpParam w)).submatrix e e

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def poweredSample {v a : ℝ} (ha : 0 < a) {w : Free} (sample : IIDSample P (law v a w)) :
    IIDSample P (BetaPrime.law (bpParam w)) where
  obs i := (fun y ↦ a*(y-v)) ∘ sample.obs i
  independent := sample.independent.comp (fun _ y ↦ a*(y-v)) (fun _ ↦ by fun_prop)
  law i := by
    have h := (sample.mapObservations (e := fun y ↦ a*(y-v)) (by fun_prop)).law i
    change HasLaw ((fun y ↦ a*(y-v)) ∘ sample.obs i) ((law v a w).map (fun y ↦ a*(y-v))) P at h
    rw [law_map ha w] at h
    exact h

theorem sampleLogLikelihood_eq {v a : ℝ} (ha : 0 < a) {w : Free}
    (sample : IIDSample P (law v a w)) (n : ℕ) (ω : Ω) (z : Free) :
    sampleLogLikelihood sample (logDensity v a) n ω z =
      (n:ℝ)*log a + sampleLogLikelihood (poweredSample ha sample)
        (fun y z ↦ BetaPrime.logDensity y (bpParam z)) n ω z := by
  unfold sampleLogLikelihood
  simp_rw [logDensity_eq]
  simp [Finset.sum_add_distrib,poweredSample]

theorem mle_limit [IsProbabilityMeasure P] {v a : ℝ} (ha : 0 < a) {w : Free}
    (hw : w ∈ domain) (sample : IIDSample P (law v a w))
    (m : EstimatorSequence Ω Free)
    (hm : MaximizesInProbability sample (logDensity v a) domain m) :
    Consistent P m.estimate w ∧ Efficient P m.estimate w (information w) := by
  have hmax : MaximizesInProbability (poweredSample ha sample)
      (fun y z ↦ BetaPrime.logDensity y (bpParam z)) domain m := by
    have he (n : ℕ) : {ω | ¬ (m.estimate n ω ∈ domain ∧
        IsMaxOn (sampleLogLikelihood (poweredSample ha sample)
          (fun y z ↦ BetaPrime.logDensity y (bpParam z)) n ω) domain (m.estimate n ω))} =
      {ω | ¬ (m.estimate n ω ∈ domain ∧
        IsMaxOn (sampleLogLikelihood sample (logDensity v a) n ω) domain (m.estimate n ω))} := by
      ext ω
      apply not_congr
      constructor <;> intro hfit <;> refine ⟨hfit.1,?_⟩
      · intro z hz
        change sampleLogLikelihood sample (logDensity v a) n ω z ≤
          sampleLogLikelihood sample (logDensity v a) n ω (m.estimate n ω)
        rw [sampleLogLikelihood_eq ha sample, sampleLogLikelihood_eq ha sample]
        exact add_le_add_right (hfit.2 hz) _
      · intro z hz
        have hh := hfit.2 hz
        change sampleLogLikelihood sample (logDensity v a) n ω z ≤
          sampleLogLikelihood sample (logDensity v a) n ω (m.estimate n ω) at hh
        rw [sampleLogLikelihood_eq ha sample, sampleLogLikelihood_eq ha sample] at hh
        change sampleLogLikelihood (poweredSample ha sample) (fun y z ↦ BetaPrime.logDensity y (bpParam z)) n ω z ≤
          sampleLogLikelihood (poweredSample ha sample) (fun y z ↦ BetaPrime.logDensity y (bpParam z)) n ω (m.estimate n ω)
        linarith
    unfold MaximizesInProbability at hm ⊢
    simpa only [he] using hm
  have he :
      MaximizesInProbability (poweredSample ha sample)
        (fun y z ↦ BetaPrime.logDensity y (chart (includeCoordinates e) (bpParam w)
          (freeTruth e (bpParam w)) z))
        (point (includeCoordinates e)
          (LocalDensity.interior BetaPrime.regularDensity (bpParam w) (bpParam_mem hw))
          (freeTruth e (bpParam w))).domain m := by
    simp_rw [chart_eq,domain_eq hw]
    exact hmax
  have h := BetaPrime.Held.mle_limit (bpParam_mem hw) (poweredSample ha sample) e m he
  simpa only [freeTruth_eq,information] using h

theorem slice_chart_eq {k : ℕ} (j : Fin k ↪ Fin 2) (w : Free)
    (z : EuclideanSpace ℝ (Fin k)) :
    chart (includeCoordinates (j.trans e)) (bpParam w) (freeTruth (j.trans e) (bpParam w)) z =
      bpParam (chart (includeCoordinates j) w (freeTruth j w) z) := by
  have he (i : Fin 2) (t : Free) : bpParam t (e i) = t i := by fin_cases i <;> rfl
  ext i
  by_cases hi : i ∈ range e
  · obtain ⟨l,rfl⟩ := hi
    rw [he]
    by_cases hl : l ∈ range j
    · obtain ⟨r,rfl⟩ := hl
      rw [chart_free j]
      exact chart_free (j.trans e) _ _ r
    · rw [chart_held j w z hl]
      have hn : e l ∉ range (j.trans e) := by
        rintro ⟨r,hr⟩
        exact hl ⟨r,e.injective hr⟩
      rw [chart_held (j.trans e) (bpParam w) z hn,he]
  · have hn : i ∉ range (j.trans e) := by
      rintro ⟨r,hr⟩
      exact hi ⟨j r,hr⟩
    rw [chart_held (j.trans e) (bpParam w) z hn]
    fin_cases i
    · exfalso; exact hi ⟨1,rfl⟩
    · exfalso; exact hi ⟨0,rfl⟩
    · rfl

theorem slice_truth_eq {k : ℕ} (j : Fin k ↪ Fin 2) (w : Free) :
    freeTruth (j.trans e) (bpParam w) = freeTruth j w := by
  ext i
  change bpParam w (e (j i)) = w (j i)
  generalize j i = r
  fin_cases r <;> rfl

theorem bpParam_mem_iff (w : Free) : bpParam w ∈ BetaPrime.domain ↔ w ∈ domain := by
  constructor
  · intro h
    exact ⟨h.2.1,h.1⟩
  · exact bpParam_mem

theorem slice_domain_eq {k : ℕ} (j : Fin k ↪ Fin 2) {w : Free} (hw : w ∈ domain) :
    (point (includeCoordinates (j.trans e))
      (LocalDensity.interior BetaPrime.regularDensity (bpParam w) (bpParam_mem hw))
      (freeTruth (j.trans e) (bpParam w))).domain =
      {z | chart (includeCoordinates j) w (freeTruth j w) z ∈ domain} := by
  ext z
  change chart (includeCoordinates (j.trans e)) (bpParam w)
    (freeTruth (j.trans e) (bpParam w)) z ∈ BetaPrime.domain ↔ _
  rw [slice_chart_eq,bpParam_mem_iff]
  rfl

theorem slice_logLikelihood_eq {k : ℕ} (j : Fin k ↪ Fin 2) {v a : ℝ}
    (ha : 0 < a) {w : Free} (sample : IIDSample P (law v a w)) (n : ℕ) (ω : Ω)
    (z : EuclideanSpace ℝ (Fin k)) :
    sampleLogLikelihood sample
      (fun y z ↦ logDensity v a y (chart (includeCoordinates j) w (freeTruth j w) z)) n ω z =
      (n:ℝ)*log a + sampleLogLikelihood (poweredSample ha sample)
        (fun y z ↦ BetaPrime.logDensity y
          (chart (includeCoordinates (j.trans e)) (bpParam w) (freeTruth (j.trans e) (bpParam w)) z))
        n ω z := by
  simp_rw [sampleLogLikelihood,slice_chart_eq]
  simp_rw [logDensity_eq]
  simp [Finset.sum_add_distrib,poweredSample]

/-- Any subset of the two beta shapes may be free when the power and scale
are held. Information is in the selected reported shape coordinates. -/
theorem slice_mle_limit {k : ℕ} [IsProbabilityMeasure P] {v a : ℝ}
    (ha : 0 < a) {w : Free} (hw : w ∈ domain)
    (sample : IIDSample P (law v a w)) (j : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity v a y (chart (includeCoordinates j) w (freeTruth j w) z))
      {z | chart (includeCoordinates j) w (freeTruth j w) z ∈ domain} m) :
    Consistent P m.estimate (freeTruth j w) ∧
      Efficient P m.estimate (freeTruth j w) ((information w).submatrix j j) := by
  let D : Set (EuclideanSpace ℝ (Fin k)) :=
    {z | chart (includeCoordinates j) w (freeTruth j w) z ∈ domain}
  let L := fun y z ↦ logDensity v a y (chart (includeCoordinates j) w (freeTruth j w) z)
  let K := fun y z ↦ BetaPrime.logDensity y (chart (includeCoordinates (j.trans e))
    (bpParam w) (freeTruth (j.trans e) (bpParam w)) z)
  have he (n : ℕ) (ω : Ω) (z : EuclideanSpace ℝ (Fin k)) :
      sampleLogLikelihood sample L n ω z =
        (n:ℝ)*log a+sampleLogLikelihood (poweredSample ha sample) K n ω z :=
    slice_logLikelihood_eq j ha sample n ω z
  have hmax : MaximizesInProbability (poweredSample ha sample) K D m := by
    have hset (n : ℕ) : {ω | ¬ (m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood (poweredSample ha sample) K n ω) D (m.estimate n ω))} =
      {ω | ¬ (m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood sample L n ω) D (m.estimate n ω))} := by
      ext ω
      apply not_congr
      constructor <;> intro hfit <;> refine ⟨hfit.1,?_⟩
      · intro z hz
        change sampleLogLikelihood sample L n ω z ≤ sampleLogLikelihood sample L n ω (m.estimate n ω)
        rw [he,he]
        exact add_le_add_right (hfit.2 hz) _
      · intro z hz
        have hh := hfit.2 hz
        change sampleLogLikelihood sample L n ω z ≤ sampleLogLikelihood sample L n ω (m.estimate n ω) at hh
        rw [he,he] at hh
        change sampleLogLikelihood (poweredSample ha sample) K n ω z ≤
          sampleLogLikelihood (poweredSample ha sample) K n ω (m.estimate n ω)
        linarith
    change MaximizesInProbability sample L D m at hm
    unfold MaximizesInProbability at hm ⊢
    simpa only [hset] using hm
  have hmax' :
      MaximizesInProbability (poweredSample ha sample) K
        (point (includeCoordinates (j.trans e))
          (LocalDensity.interior BetaPrime.regularDensity (bpParam w) (bpParam_mem hw))
          (freeTruth (j.trans e) (bpParam w))).domain m := by
    rw [slice_domain_eq j hw]
    exact hmax
  have h := BetaPrime.Held.mle_limit (bpParam_mem hw) (poweredSample ha sample) (j.trans e) m hmax'
  rw [slice_truth_eq] at h
  exact h


end
end Asymptotics.GB2.HeldPowerScale
