module

public import Asymptotics.Families.GB2EdgeConditional

set_option linter.style.header false

/-! # One-sided GB2 and fixed-minimum Feller–Pareto on the data scale

For a held minimum μ the observation is μ plus the exponential of
the log observation. At power truth the log observation is reflected
about the log endpoint. Standardizing before sorting gives the unit
exponential experiment exactly. The finite likelihood agrees with
the chart up to a common data term.

## Deviations

The truth law is given by its exponential representation. The selector
compares the explicit closure competitors in the edge experiment.
No numerical optimization algorithm is assumed to implement it.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

def observation (rev : Bool) (e R μ z : ℝ) := μ + exp (e + signed rev z / R)

def originalLaw (rev : Bool) (e R μ : ℝ) := (expMeasure 1).map (observation rev e R μ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {rev : Bool} {e R μ : ℝ}

theorem distance_observation (hR : 0 < R) (z : ℝ) :
    distance rev e R μ (observation rev e R μ z) = z := by
  cases rev <;> simp [distance,observation,signed,mul_div_cancel₀ _ hR.ne']

theorem observation_distance (hR : 0 < R) {x : ℝ} (hx : μ < x) :
    observation rev e R μ (distance rev e R μ x) = x := by
  have he : signed rev (R * signed rev (log (x-μ) - e)) = R * (log (x-μ) - e) := by
    cases rev <;> simp only [signed,Bool.false_eq_true,ite_false,ite_true]
    ring
  rw [observation,distance,he,mul_div_cancel_left₀ _ hR.ne',
    show e + (log (x-μ) - e) = log (x-μ) by ring,exp_log (sub_pos.mpr hx),add_sub_cancel]

theorem distance_measurable : Measurable (distance rev e R μ) := by
  unfold distance signed
  cases rev <;> simp only [Bool.false_eq_true,ite_false,ite_true] <;> fun_prop

theorem distance_law (hR : 0 < R) :
    HasLaw (distance rev e R μ) (expMeasure 1) (originalLaw rev e R μ) := by
  have hd : Measurable (distance rev e R μ) := distance_measurable
  have ht : Measurable (observation rev e R μ) := by
    unfold observation signed
    cases rev <;> simp only [Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
  refine ⟨hd.aemeasurable,?_⟩
  rw [originalLaw,Measure.map_map hd ht,show distance rev e R μ ∘ observation rev e R μ =
    id from funext (distance_observation hR),Measure.map_id]

def distances (hR : 0 < R) (s : IIDSample P (originalLaw rev e R μ)) :
    IIDSample P (expMeasure 1) where
  obs i := distance rev e R μ ∘ s.obs i
  independent := s.independent.comp (fun _ ↦ distance rev e R μ)
    (fun _ ↦ distance_measurable)
  law i := (distance_law hR).comp (s.law i)

/-- For every finite trial the score differs from the original likelihood
by the same term, including the fixed-minimum Jacobian. -/
theorem physical_score (hR : 0 < R) {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℝ) (y : Fin n → ℝ) (hy : ∀ i, y i = distance rev e R μ (x i))
    {r : ℝ} (hr : 0 < r) (F : Option Trial → ℝ) (p : Trial)
    (hu : 0 < p.u) (hk : 0 < p.k) :
    let v := ((n : ℝ)*y ⟨0,hn⟩,report r F (some p),r)
    ∑ i, logExcessDensity (physicalFit rev e R n v) μ (x i) =
      (∑ i, (log R - log (x i - μ))) + chartScore (centered hn y) r (some p) := by
  intro v
  have hw := p.pos
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hv : 0 < v.2.1.2.1 := div_pos (mul_pos hw hu) hr
  have hv' : 0 < v.2.1.2.2.1 := div_pos (mul_pos hw hk) hr
  rw [chartScore,← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [recover_density rev e μ _ hR hn (show 0 < v.2.2 from hr) hv hv',← hy]
  simp only [v,report,centered]
  congr 2 <;> field_simp
  ring

/-- A failure to attain the maximum never counts as an interior fit. -/
def FiniteOnSuccess (f : Reports) : Prop :=
  ∀ n y, finiteBranch (f n y).2.1 → y ∈ attainable n

theorem select_on_success :
    ∃ f : Reports, (∀ n, Measurable (f n)) ∧ Selected f ∧ FiniteOnSuccess f := by
  classical
  obtain ⟨g,hm,hs⟩ := exists_selected
  let f : Reports := fun n y ↦ if y ∈ attainable n then g n y else 0
  refine ⟨f,fun n ↦ Measurable.ite (attainable_measurable n) (hm n) measurable_const,?_,?_⟩
  · intro n hn y hy
    simpa only [f,ite_eq_left hy] using hs n hn y hy
  · intro n y hy
    by_contra hn
    simp [f,hn,finiteBranch,axisFlags] at hy

/-- One estimator works for all bounded continuous tests. The event
of an interior selection has positive limiting probability. -/
theorem original_global (hR : 0 < R) (s : IIDSample P (originalLaw rev e R μ)) :
    let d := distances hR s
    Tendsto (fun n ↦ P {ω | OrderedArrivals.ordered d n ω ∉ attainable n}) atTop (𝓝 0) ∧
    ∃ f : Reports, (∀ n, Measurable (f n)) ∧ Selected f ∧ FiniteOnSuccess f ∧ EdgeLaw d f ∧
      Tendsto (fun n ↦ P (selectedFinite d f n)) atTop (𝓝 interiorProbability) ∧
      0 < interiorProbability ∧
      ∀ test : BoundedContinuousFunction Physical ℝ,
        Tendsto (fun n ↦ (∫ ω in selectedFinite d f n,
          test (rescale rev e R n (physicalFit rev e R n (estimate d f n ω))) ∂P) /
            P.real (selectedFinite d f n)) atTop
          (𝓝 ((∫ z in finiteEvent, test (finiteLimit rev R z.1) ∂edgeMeasure) /
            edgeMeasure.real finiteEvent)) := by
  intro d
  obtain ⟨f,hm,hs,ha⟩ := select_on_success
  have hf := selected_law d f hm hs
  exact ⟨attainment_probability d,f,hm,hs,ha,hf,(hf.interior d).1,interior_pos,
    hf.conditional rev e hR⟩

end
end Asymptotics.GB2Edge
end
