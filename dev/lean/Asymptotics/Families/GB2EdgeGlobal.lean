module

public import Asymptotics.Families.GB2EdgeEscapes
public import Asymptotics.Families.GB2EdgeAxisLaw

set_option linter.style.header false

/-! # Global one-sided GB2 law from finite sample comparisons

The input is a measurable report on sorted standardized log excesses.
It need only describe a maximizer on the edge chart when the other
orientations cannot beat the unit exponential. A deterministic spacing
argument rules out those orientations and derives consistency.

## Deviations

The finite sample comparisons hold almost everywhere under the sorted
sample law for all sufficiently large sizes. Existence and measurability
of a choice are assumptions. The theorem is in standardized coordinates,
with the lower exponential endpoint already profiled at the minimum.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {n : ℕ}

/-- Likelihood on a sample of log excesses already centered at its minimum. -/
def chartScore (z : Fin n → ℝ) (r : ℝ) : Option Trial → ℝ
  | none => ∑ i, (log r - r * z i)
  | some q => ∑ i, trialLog r (q.w*q.u/(n*r)) (q.w*q.k/(n*r)) (z i - q.w*q.b/(n*r))

/-- The recorded gain is relative to the best hard exponential fit. -/
def ChartReport (m : ℝ) (z : Fin n → ℝ) (v : Statistic) : Prop :=
  ∃ r > (0:ℝ), ∃ q, (∀ a > (0:ℝ), ∀ t, chartScore z a t ≤ chartScore z r q) ∧
    v = (m, report r (fun t ↦ chartScore z r t - chartScore z (n / ∑ i, z i) none) q, r)

/-- Sufficient finite sample comparisons for an exact closure fit.
The report can be arbitrary if an opposite orientation competes with
the unit exponential at the sample minimum. -/
def GlobalReport (hn : 0 < n) (y : Fin n → ℝ) (v : Statistic) : Prop :=
  let z := fun i ↦ y i - y ⟨0,hn⟩
  ChartReport (n * y ⟨0,hn⟩) z v ∨
    (∃ g, Reverse g ∧ chartScore z 1 none ≤ ∑ i, g (z i)) ∨
    ∃ r c : ℝ, 0 < r ∧ (∀ i, z i ≤ c) ∧
      chartScore z 1 none ≤ ∑ i, (log r - r*(c-z i))

private theorem score_eq (E : Path) (n : ℕ) (r : ℝ) (q : Option Trial) :
    chartScore (fun i : Fin n ↦ excess E n i) r q = logLik E n r q := by
  cases q with
  | none => exact Fin.sum_univ_eq_sum_range (fun i ↦ log r - r * excess E n i) n
  | some q => exact Fin.sum_univ_eq_sum_range (fun i ↦
      trialLog r (q.w*q.u/(n*r)) (q.w*q.k/(n*r)) (excess E n i - q.w*q.b/(n*r))) n

private theorem chart_eventually {x : Path} (h : Arrival (marks x)) :
    ∀ᶠ n in atTop, ∀ (hn : 0 < n) (v : Statistic), GlobalReport hn (row n x) v →
      ∃ r > (0:ℝ), ∃ q, (∀ a > (0:ℝ), ∀ t,
        logLik (marks x) n a t ≤ logLik (marks x) n r q) ∧
        v = (x 0, report r (improvement (marks x) n r) q, r) := by
  filter_upwards [exclude_reverse h,exclude_upper h,eventually_gt_atTop 1] with n hg hu hn'
  intro hn v hv
  have he : ranks hn (row n x) = (x 0, fun i : Fin n ↦ depth (marks x) n i) := ranks_eq x hn
  have hm : n * row n x ⟨0,hn⟩ = x 0 := congrArg Prod.fst he
  have hz : (fun i ↦ row n x i - row n x ⟨0,hn⟩) =
      (fun i : Fin n ↦ excess (marks x) n i) := by
    funext i
    rw [excess,eq_div_iff (by positivity),mul_comm]
    exact congrFun (congrArg Prod.snd he) i
  have hs : (n:ℝ) / ∑ i : Fin n, excess (marks x) n i = hardRate (marks x) n := by
    rw [Fin.sum_univ_eq_sum_range (excess (marks x) n)]
    unfold excess
    rw [hardRate_sum h.strict hn']
    field_simp [(hardRate_pos h.strict n).ne']
  unfold GlobalReport at hv
  rw [hz,hm] at hv
  rcases hv with hv | ⟨g,hg',hw⟩ | ⟨r,c,hr,hc,hw⟩
  · unfold ChartReport at hv
    simp only [hs,score_eq] at hv
    exact hv
  · rw [score_eq] at hw
    exact False.elim ((hg g hg').not_ge hw)
  · rw [score_eq] at hw
    exact False.elim ((hu r c hr hc).not_ge hw)

theorem global_exact {x : Path} (h : Arrival (marks x)) {F : ℕ → Path → Statistic}
    (hf : ∀ᶠ n in atTop, ∀ hn : 0 < n, GlobalReport hn (row n x) (F n x)) :
    ExactFit F x := by
  have hs : ∀ᶠ n in atTop, ∃ r > (0:ℝ), ∃ q, (∀ a > (0:ℝ), ∀ t,
      logLik (marks x) n a t ≤ logLik (marks x) n r q) ∧
      F n x = (x 0, report r (improvement (marks x) n r) q, r) := by
    filter_upwards [chart_eventually h,hf,eventually_gt_atTop 0] with n hc hv hn
    exact hc hn _ (hv hn)
  obtain ⟨m,hm⟩ := eventually_atTop.mp hs
  choose r hr q hw he using fun n ↦ hm (max m n) (le_max_left _ _)
  have hw' : ∀ᶠ n in atTop, ∀ a > (0:ℝ), ∀ t, logLik (marks x) n a t ≤
      logLik (marks x) n (r n) (q n) := by
    filter_upwards [eventually_ge_atTop m] with n hn
    simpa only [max_eq_right hn] using hw n
  obtain ⟨tr,tw⟩ := global_consistency h hr
    (hw'.mono fun n hn ↦ hn _ (hardRate_pos h.strict n) none)
  apply exact_of_global h hr tr tw hw'
  filter_upwards [eventually_ge_atTop m] with n hn
  simpa only [max_eq_right hn] using he n

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)

/-- Purely finite sample condition under the sorted iid law. -/
def GlobalFit : Prop :=
  ∀ᶠ n in atTop, ∀ hn : 0 < n, ∀ᵐ y ∂P.map (OrderedArrivals.ordered s n),
    GlobalReport hn y (f n y)

/-- The finite comparisons need only hold on sample sets eventually
visited by almost every spacing path. -/
theorem exact_ae_on (G : ∀ n : ℕ, Set (Fin n → ℝ))
    (hg : ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, row n x ∈ G n)
    (hf : ∀ᶠ n in atTop, ∀ hn : 0 < n, ∀ᵐ y ∂P.map (OrderedArrivals.ordered s n),
      y ∈ G n → GlobalReport hn y (f n y)) :
    ∀ᵐ x ∂stdExpSpace, ExactFit (fun n ↦ f n ∘ row n) x := by
  obtain ⟨m,hm⟩ := eventually_atTop.mp hf
  have he (n : ℕ) : ∀ᵐ x ∂stdExpSpace, m ≤ n → ∀ hn : 0 < n,
      row n x ∈ G n → GlobalReport hn (row n x) (f n (row n x)) := by
    by_cases h : m ≤ n ∧ 0 < n
    · have hh := hm n h.1 h.2
      rw [(ordered_law s n).map_eq] at hh
      filter_upwards [ae_of_ae_map (row_measurable n).aemeasurable hh] with x hx
      exact fun _ _ ↦ hx
    exact ae_of_all _ fun _ hn hn' ↦ False.elim (h ⟨hn,hn'⟩)
  filter_upwards [arrival_ae,ae_all_iff.mpr he,hg] with x h hx hv
  apply global_exact h
  filter_upwards [eventually_ge_atTop m,hv] with n hn ha hn'
  exact hx n hn hn' ha

theorem exact_ae (hf : GlobalFit s f) :
    ∀ᵐ x ∂stdExpSpace, ExactFit (fun n ↦ f n ∘ row n) x :=
  exact_ae_on s f (fun _ ↦ Set.univ)
    (ae_of_all _ fun _ ↦ Eventually.of_forall fun _ ↦ trivial)
    (hf.mono fun _ hn hn' ↦ (hn hn').mono fun _ he _ ↦ he)

theorem global_joint (hm : ∀ n, Measurable (f n)) (hf : GlobalFit s f) :
    TendstoInDistribution (fun n ω ↦ (standardize n (f n (OrderedArrivals.ordered s n ω)),
      axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1)) atTop
      (fun z : Path × ℝ ↦ ((z.1 0, winner z.1, z.2), axisFlags (winner z.1)))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) :=
  axis_joint s f hm (exact_ae s f hf)

theorem global_probability (hm : ∀ n, Measurable (f n)) (hf : GlobalFit s f) (a : ℝ × ℝ) :
    Tendsto (fun n ↦ P {ω | axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1 = a})
      atTop (𝓝 (stdExpSpace {x | axisFlags (winner x) = a})) :=
  axis_probability s f hm (exact_ae s f hf) a

end
end Asymptotics.GB2Edge
end
