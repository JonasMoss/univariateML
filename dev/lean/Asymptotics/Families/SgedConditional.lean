module

public import Asymptotics.Basic.ConditionalDecision
public import Asymptotics.Families.SgedAffineLaw
public import Asymptotics.Families.SgedScalarProduct
public import Asymptotics.Families.SgedHard
public import Asymptotics.Families.SgedSoft
public import Asymptotics.Families.SgedFirst

set_option linter.style.header false

/-! # Selection probabilities and conditional laws at uniform truth

Both endpoint profiles have the same positive chance of selecting a
hard boundary. Their independence makes every joint decision possible.
Conditioning the joint estimator law on any of the four exact sample
decisions therefore gives a well-defined limiting conditional law.

## Deviations

The conditional laws are given by normalized bounded continuous test
integrals. The probability of a hard edge is specified by its Poisson
optimization problem. There is no numerical approximation here.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SgedAffine
open SgedFree SgedScalar
open BhattRace (Path law)
open Threshold (uniformLaw)

noncomputable def hardProbability := law {w | winner w true = 0}

theorem hard_bounds : 0 < hardProbability ∧ hardProbability < 1 :=
  ⟨hard_pos true, hard_lt_one true⟩

noncomputable def chance (b : Bool) : ℝ≥0∞ :=
  if b then hardProbability else 1 - hardProbability

theorem chance_pos (b : Bool) : 0 < chance b := by
  cases b
  · exact tsub_pos_of_lt hard_bounds.2
  · exact hard_bounds.1

def event (l r : Bool) : Set Path := {w | face l r (winner w true,winner w false)}

theorem event_prob (l r : Bool) : law (event l r) = chance l * chance r := by
  have h : IdentDistrib (fun w ↦ winner w true) (fun w ↦ winner w false) law law :=
    ⟨(winner_measurable _).aemeasurable, (winner_measurable _).aemeasurable,
      (winner_law true).trans (winner_law false).symm⟩
  exact face_product SgedScalar.independent h l r

theorem event_pos (l r : Bool) : 0 < law (event l r) := by
  rw [event_prob]
  exact ENNReal.mul_pos (chance_pos _).ne' (chance_pos _).ne'

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {L B : ℝ}

def selected (e : EstimatorSequence Ω Trial) (l r : Bool) (n : ℕ) : Set Ω :=
  {ω | face l r (temps (e.estimate n ω))}

theorem probabilities (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ SgedData.win (fun i : Fin n ↦ s.obs i.val ω)
      (e.estimate n ω)}) atTop (𝓝 0)) (l r : Bool) :
    Tendsto (fun n ↦ P (selected e l r n)) atTop (𝓝 (chance l * chance r)) := by
  rw [← event_prob]
  exact selection hB s e hf l r

theorem face_meas {D : Type*} [MeasurableSpace D] (l r : Bool)
    {f : D → ℝ × ℝ} (hf : Measurable f) : MeasurableSet {x | face l r (f x)} := by
  have h₁ := measurableSet_eq_fun hf.fst (measurable_const (a := (0 : ℝ)))
  have h₂ := measurableSet_eq_fun hf.snd (measurable_const (a := (0 : ℝ)))
  cases l <;> cases r <;> simp only [face, Bool.false_eq_true, iff_false, iff_true, ofPred_and]
  · exact h₁.compl.inter h₂.compl
  · exact h₁.compl.inter h₂
  · exact h₁.inter h₂.compl
  · exact h₁.inter h₂

abbrev Report := ((ℝ × ℝ) × ℝ × ℝ) × (ℝ × ℝ) × ℝ × ℝ × ℝ

/-- The entire joint law conditional on each of the four fitted components. -/
theorem conditional (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ SgedData.win (fun i : Fin n ↦ s.obs i.val ω)
      (e.estimate n ω)}) atTop (𝓝 0)) (l r : Bool) (f : BoundedContinuousFunction Report ℝ) :
    Tendsto (fun n ↦ (∫ ω in selected e l r n,
      f (report L B (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)) ∂P) /
        P.real (selected e l r n)) atTop
      (𝓝 ((∫ w in event l r, f (target w (winner w)) ∂law) / law.real (event l r))) := by
  classical
  let g : Report → ℝ := fun a ↦ SgedFree.select l a.2.1.1 * SgedFree.select r a.2.1.2
  have hg : Continuous g :=
    ((select_continuous l).comp continuous_snd.fst.fst).mul
      ((select_continuous r).comp continuous_snd.fst.snd)
  refine BinaryDecision.conditional (joint hB s e hf) (selected e l r) (event l r) g hg
    ?_ ?_ ?_ (face_meas l r ((winner_measurable true).prodMk (winner_measurable false)))
    (event_pos l r) f
  · intro n ω
    change SgedFree.select l (flags (temps (e.estimate n ω))).1 *
      SgedFree.select r (flags (temps (e.estimate n ω))).2 = _
    rw [SgedFree.indicator]
    by_cases h : face l r (temps (e.estimate n ω)) <;> simp [selected,h]
  · intro w
    change SgedFree.select l (flags (winner w true,winner w false)).1 *
      SgedFree.select r (flags (winner w true,winner w false)).2 = _
    rw [SgedFree.indicator]
    by_cases h : face l r (winner w true,winner w false) <;> simp [event,h]
  · intro n
    exact face_meas l r ((show Measurable temps by unfold temps; fun_prop).comp
      (e.measurable_estimate n))

/-- Moment errors when fitting just the uniform to the sample extremes.
The inputs are the first two endpoint arrivals, one from each side. -/
noncomputable def extremeErrors (a : ℝ × ℝ) :=
  ((a.1 - a.2) / 2, -(a.1 + a.2) / Real.sqrt 12)

noncomputable def extremes (w : Path) :=
  (BhattExperiment.base false w true, BhattExperiment.base false w false)

/-- Conditioning on selection of the uniform leaves the law of the
limiting midpoint and range errors unchanged. -/
theorem uniform_errors (f : BoundedContinuousFunction (ℝ × ℝ) ℝ) :
    (∫ w in event true true, f (target w (winner w)).2.2.2 ∂law) /
      law.real (event true true) = ∫ w, f (extremeErrors (extremes w)) ∂law := by
  let F (u : ℝ × ℝ) := f (extremeErrors u)
  let E : Set (ℝ × ℝ) := {t | face true true t}
  have hE : MeasurableSet E := face_meas true true measurable_id
  have hB : MeasurableSet (event true true) :=
    face_meas true true ((winner_measurable true).prodMk (winner_measurable false))
  have hF : Measurable F := f.continuous.measurable.comp (by unfold extremeErrors; fun_prop)
  have he : Measurable extremes :=
    (BhattSelector.base_measurable false true).prodMk (BhattSelector.base_measurable false false)
  have hi : IndepFun (F ∘ extremes) ((event true true).indicator (1 : Path → ℝ)) law :=
    first_pair.comp hF (measurable_const.indicator hE : Measurable (E.indicator (1 : ℝ × ℝ → ℝ)))
  have h := hi.integral_fun_mul_eq_mul_integral
    (hF.comp he).aestronglyMeasurable (measurable_const.indicator hB).aestronglyMeasurable
  rw [integral_indicator_one hB] at h
  have heq (w : Path) : (event true true).indicator
      (fun w ↦ f (target w (winner w)).2.2.2) w =
      (F ∘ extremes) w * (event true true).indicator (1 : Path → ℝ) w := by
    by_cases hw : w ∈ event true true
    · have hl : winner w true = 0 := hw.1.mpr rfl
      have hr : winner w false = 0 := hw.2.mpr rfl
      rw [Set.indicator_of_mem hw, Set.indicator_of_mem hw]
      simp [F, extremes, extremeErrors, target, SgedFree.displacement, SgedFreeMoments.result,
        hl, hr, sub_eq_add_neg,add_comm]
    · simp [hw]
  rw [← integral_indicator hB]
  simp_rw [heq]
  rw [h, mul_div_cancel_right₀ _ (show law.real (event true true) ≠ 0 from
    (ENNReal.toReal_pos (event_pos true true).ne'
    (measure_ne_top _ _)).ne')]
  rfl

theorem conditional_uniform (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ SgedData.win (fun i : Fin n ↦ s.obs i.val ω)
      (e.estimate n ω)}) atTop (𝓝 0)) (f : BoundedContinuousFunction (ℝ × ℝ) ℝ) :
    Tendsto (fun n ↦ (∫ ω in selected e true true n,
      f (report L B (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)).2.2.2 ∂P) /
        P.real (selected e true true n)) atTop
      (𝓝 (∫ w, f (extremeErrors (extremes w)) ∂law)) := by
  rw [← uniform_errors]
  exact conditional hB s e hf true true
    (f.compContinuous ⟨fun x : Report ↦ x.2.2.2, by fun_prop⟩)

end Asymptotics.SgedAffine
