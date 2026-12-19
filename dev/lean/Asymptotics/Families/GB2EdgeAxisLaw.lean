module

public import Asymptotics.Families.GB2EdgeNonstationary
public import Asymptotics.Families.GB2EdgeClassify

set_option linter.style.header false

/-! # Exact one-sided GB2 model choices

The pair of exact zero-width indicators converges jointly with the
estimator. Almost sure nonstationarity of the gamma winner gives the
second indicator. The first needs only the strict double Pareto join
inequalities.

## Deviations

ExactFit assumes comparison with moving trials and consistency on
the exponential coupling. The iid sample consists of standardized log
distances. No selection probability is assumed positive.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

/-- A one records a vanishing width. The pair (1,0) denotes double
Pareto, (0,1) inverse transformed gamma, (0,0) GB2 and (1,1) hard. -/
def axisFlags (w : Report) : ℝ × ℝ :=
  (if w.2.1 = 0 then 1 else 0, if w.2.2.1 = 0 then 1 else 0)

theorem axisFlags_measurable : Measurable axisFlags := by
  unfold axisFlags
  apply Measurable.prodMk <;>
    apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const) <;>
    exact measurable_const

def kinkDecision (w : Report) : ℝ := if axisFlags w = (1,0) then 1 else 0

theorem kinkDecision_measurable : Measurable kinkDecision :=
  Measurable.ite (measurableSet_eq_fun axisFlags_measurable measurable_const)
    measurable_const measurable_const

variable {F : ℕ → Path → Statistic} {x : Path}

theorem ExactFit.stable (hc : ExactFit F x) (h : Arrival (marks x)) (hi : Unique x)
    (hs : ¬ Stationary (marks x)) :
    ∀ᶠ n in atTop, axisFlags (F n x).2.1 = axisFlags (winner x) := by
  filter_upwards [hc.first_zero h hi,hc.second_zero h hi hs] with n hu hk
  simp only [axisFlags,hu,hk]

theorem ExactFit.kink (hc : ExactFit F x) (h : Arrival (marks x)) (hi : Unique x) :
    ∀ᶠ n in atTop, kinkDecision (F n x).2.1 = kinkDecision (winner x) := by
  by_cases hs : Stationary (marks x)
  · obtain ⟨q,hk,hq,_⟩ := hs
    obtain ⟨t,ht,he⟩ := winner_spec x h
    have hw : (winner x).2.1 ≠ 0 := by
      have hu : q.u = 1 := by simpa only [hk,add_zero] using q.unit
      rw [he, hi.unique ht hq]
      simp [report,hu,q.pos.ne']
    filter_upwards [hc.first_zero h hi] with n hn
    simp [kinkDecision,axisFlags,hn,hw]
  filter_upwards [hc.stable h hi hs] with n hn
  simp [kinkDecision,hn]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)
    (hm : ∀ n, Measurable (f n)) (hc : ∀ᵐ x ∂stdExpSpace, ExactFit (fun n ↦ f n ∘ row n) x)

include hc in
private theorem kink_ae :
    ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop,
      kinkDecision (f n (row n x)).2.1 = kinkDecision (winner x) := by
  filter_upwards [hc,arrival_ae,ae_unique] with x hx ha hu
  exact hx.kink ha hu

include hm hc in
theorem kink_joint :
    TendstoInDistribution (fun n ω ↦ (standardize n (f n (OrderedArrivals.ordered s n ω)),
      kinkDecision (f n (OrderedArrivals.ordered s n ω)).2.1)) atTop
      (fun z : Path × ℝ ↦ ((z.1 0, winner z.1, z.2), kinkDecision (winner z.1)))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) :=
  joint_law_classify s f hm (hc.mono fun _ h ↦ h.coupled) kinkDecision
    kinkDecision_measurable (kink_ae f hc)

include hm hc in
theorem kink_probability :
    Tendsto (fun n ↦ P {ω | axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1 = (1,0)})
      atTop (𝓝 (stdExpSpace {x | axisFlags (winner x) = (1,0)})) := by
  simpa [kinkDecision] using
    classify_probability s f hm (hc.mono fun _ h ↦ h.coupled) kinkDecision
      kinkDecision_measurable (kink_ae f hc) (fun w ↦ by unfold kinkDecision; split <;> simp)

include hc in
theorem flags_ae :
    ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, axisFlags (f n (row n x)).2.1 = axisFlags (winner x) := by
  filter_upwards [hc,arrival_ae,ae_unique,ae_nonstationary] with x hx ha hu h0
  exact hx.stable ha hu h0

include hm hc in
theorem axis_joint :
    TendstoInDistribution (fun n ω ↦ (standardize n (f n (OrderedArrivals.ordered s n ω)),
      axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1)) atTop
      (fun z : Path × ℝ ↦ ((z.1 0, winner z.1, z.2), axisFlags (winner z.1)))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) :=
  joint_law_classify s f hm (hc.mono fun _ h ↦ h.coupled) axisFlags
    axisFlags_measurable (flags_ae f hc)

include hm hc in
theorem axis_probability (a : ℝ × ℝ) :
    Tendsto (fun n ↦ P {ω | axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1 = a})
      atTop (𝓝 (stdExpSpace {x | axisFlags (winner x) = a})) := by
  let c (w : Report) : ℝ := if axisFlags w = a then 1 else 0
  have hcm : Measurable c :=
    Measurable.ite (measurableSet_eq_fun axisFlags_measurable measurable_const)
      measurable_const measurable_const
  have he : ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, c (f n (row n x)).2.1 = c (winner x) :=
    (flags_ae f hc).mono fun _ h ↦ h.mono fun _ hn ↦ by simp [c,hn]
  simpa [c] using classify_probability s f hm (hc.mono fun _ h ↦ h.coupled) c hcm he
    (fun w ↦ by unfold c; split <;> simp)

end
end Asymptotics.GB2Edge
end
