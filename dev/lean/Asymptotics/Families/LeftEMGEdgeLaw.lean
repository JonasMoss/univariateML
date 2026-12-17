module

public import Asymptotics.Basic.PathwiseTransfer
public import Asymptotics.Families.LeftEMGEdgeWinner
public import Asymptotics.Families.LeftEMGEdgeSampleLaw
public import Asymptotics.Families.LeftEMGEdgeJoint

set_option linter.style.header false

/-! # Joint weak law for the rate-profiled EMG chart

Under translated exponential truth the first arrival and the smoothing
winner are observed jointly with an independent standard Gaussian score.
The report includes the physical location, width and rate in local units,
the first depth, gain over the hard fit, exact hard decision, twice the
log likelihood ratio against truth and the rate correction relative to
the hard MLE.

## Deviations

The chart restricts the shifted displacement to at most n/40 in true
spacing units. The empirical mean clamp used to define the selector
is eventually inactive on the coupling. The theorem does not establish
that an unrestricted global maximizer enters the chart.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.LeftEMGEdgeLaw
open LeftEMGEdgeWindow LeftEMGEdgeWinner LeftEMGEdgeSample LeftEMGEdgeRecovery
open Twopiece4GedPathLaw Twopiece4GedProfilePath

abbrev Edge := ℝ × Point × ℝ × ℝ
abbrev Report := (ℝ × ℝ × ℝ × ℝ) × ℝ × ℝ × ℝ × ℝ

noncomputable def edge (x : Path) : Edge :=
  (x 0, winner x, value x, if winner x = 0 then 1 else 0)

theorem edge_measurable : Measurable edge := by
  exact (measurable_pi_apply 0).prodMk (measurable_winner.prodMk (measurable_value.prodMk
    (Measurable.ite (measurableSet_eq_fun measurable_winner measurable_const)
      measurable_const measurable_const)))

noncomputable def outcome (q : Edge × ℝ) : Report :=
  let (y, p, g, b) := q.1
  ((y + p.1, p.2, q.2, y), g, b, 2 * g + 2 * y + q.2 ^ 2, p.1)

noncomputable def target (q : Path × ℝ) : Report := outcome (edge q.1, q.2)

noncomputable def report (n : ℕ) (y m : ℝ) (p : Point) (g : ℝ) : Report :=
  let a := rate (m - p.1 / n) (p.2 / n)
  ((y + offset n m p.1 p.2, p.2, sqrt n * (a - 1), y), g,
    if p = 0 then 1 else 0,
    2 * (g + y + n * (bulk m 0 m⁻¹ - bulk m 0 1)), n * (a - m⁻¹))

/-- All sample choices on the same coupling give the same distributional
limit. We need measurability only of the reported vector. -/
theorem race_law {Y : ℕ → Path → Report} (hm : ∀ n, Measurable (Y n))
    (hw : ∀ᵐ x ∂stdExpSpace, ∃ w : ℕ → Point, ∀ᶠ n in atTop,
      w n ∈ insert 0 (chart n) ∧ IsMaxOn (sample x (centered x) n) (insert 0 (chart n)) (w n) ∧
      Y n x = report n (x 0) (centered x n) (w n) (sample x (centered x) n (w n))) :
    TendstoInDistribution Y atTop target (fun _ ↦ stdExpSpace)
      (stdExpSpace.prod (gaussianReal 0 1)) := by
  have hG : Continuous outcome := by unfold outcome; fun_prop
  refine limit_of_pathwise_subsequences hG (LeftEMGEdgeJoint.joint edge_measurable)
    (fun n ↦ edge_measurable.prodMk (LeftGammaJointRace.bulk_meas n).neg) hm ?_
  filter_upwards [hw, centered_ae, edge_selection, unique, unique_winner] with x h hx hs hu ha
  obtain ⟨w, hw'⟩ := h
  obtain ⟨ha₁,ha₂⟩ := (ha (winner x)).mpr rfl
  have ht := hs hu _ ha₁ ha₂ _ hx w (hw'.mono fun _ h ↦ ⟨h.1, h.2.1⟩)
  intro u hmono z hz
  have he : z.1 = edge x := tendsto_nhds_unique hz.fst_nhds tendsto_const_nhds
  have hN := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hmono.tendsto_atTop
  have hE := tendsto_const_nhds (x := x 0) (f := (atTop : Filter ℕ))
  have hZ : Tendsto (fun j ↦ sqrt (u j) * (1 - (centered x (u j) + x 0 / u j)))
      atTop (𝓝 z.2) := hz.snd_nhds.congr fun j ↦ (centered_bulk (u j) x).symm
  have hwc := ht.comp hmono.tendsto_atTop
  have hmc := hx.comp hmono.tendsto_atTop
  have hr := recovery_limit hN hmc hE hwc.fst_nhds.fst_nhds.fst_nhds
    hwc.fst_nhds.fst_nhds.snd_nhds hZ
  have hl := likelihood_ratio_limit hN hmc hE hwc.fst_nhds.snd_nhds hZ
  have hlaw := hr.prodMk_nhds (hwc.fst_nhds.snd_nhds.prodMk_nhds
    (hwc.snd_nhds.fst_nhds.prodMk_nhds (hl.prodMk_nhds hwc.snd_nhds.snd_nhds)))
  unfold outcome
  rw [he]
  apply hlaw.congr'
  filter_upwards [hmono.tendsto_atTop.eventually hw'] with j hj
  exact hj.2.2.symm

/-- The normalized report on an ordinary, unordered sample. The value at
sample size zero is arbitrary. -/
noncomputable def statistic (e c : ℝ) (n : ℕ) (y : Fin n → ℝ) : Report :=
  if hn : 0 < n then
    report n (n * c * (first hn y - e)) (mean c hn y) (fit c n y)
      (objective c hn y (fit c n y))
  else 0

theorem statistic_measurable (e c : ℝ) (n : ℕ) : Measurable (statistic e c n) := by
  unfold statistic
  by_cases hn : 0 < n
  · have hf := fit_measurable c n
    have h₁ := (first_continuous hn).measurable
    have h₂ := (mean_continuous c hn).measurable
    have h₃ : Measurable (fun y ↦ objective c hn y (fit c n y)) :=
      (objective_measurable c hn).comp (measurable_id.prodMk hf)
    have h₄ : Measurable (fun y ↦ if fit c n y = 0 then (1 : ℝ) else 0) :=
      Measurable.ite (measurableSet_eq_fun hf measurable_const) measurable_const measurable_const
    simp only [dite_eq_left hn, report, offset, rate, bulk]
    fun_prop
  · simp only [dite_eq_right hn]
    exact measurable_const

theorem statistic_perm (e c : ℝ) (n : ℕ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    statistic e c n (y ∘ σ) = statistic e c n y := by
  simp only [statistic, first_perm, mean_perm, fit_perm, objective_perm]

theorem chart_law (e : ℝ) {c : ℝ} (hc : 0 < c) :
    TendstoInDistribution (fun n ↦ statistic e c n ∘ obs e c n) atTop target
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
  apply race_law (fun n ↦ (statistic_measurable e c n).comp (obs_measurable e c n))
  filter_upwards [fit_ae e hc, centered_ae, raw_positive] with x hf hm hx
  refine ⟨fun n ↦ fit c n (obs e c n x), ?_⟩
  filter_upwards [hf, eventually_gt_atTop 0, hm.eventually
    (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1))] with n hw hn hmn
  refine ⟨hw.1, hw.2, ?_⟩
  rw [Function.comp_apply, statistic, dite_eq_left hn, obs_min hn e hc hx,
    mean_obs e hc hn hx, objective_obs e hc hn hx hmn]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {e c : ℝ}

/-- Joint estimator and decision law on the chart at any translated
exponential truth. The regular coordinate is independent of the entire
limiting spacing experiment. -/
theorem iid_chart_law (hc : 0 < c) (s : IIDSample P (translated e c)) :
    TendstoInDistribution (fun n ω ↦ statistic e c n (fun i ↦ s.obs i.val ω)) atTop target
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have h := chart_law e hc
  have hm (n : ℕ) := (statistic_measurable e c n).comp_aemeasurable
    (AEMeasurable.of_eval (f := fun ω ↦ fun i : Fin n ↦ s.obs i.val ω)
      (fun i ↦ (s.law i.val).aemeasurable))
  refine ⟨hm, h.aemeasurable_limit, ?_⟩
  apply h.tendsto.congr
  intro n
  exact Subtype.ext (iid_law hc s (statistic_measurable e c n) (statistic_perm e c n)).symm

end Asymptotics.LeftEMGEdgeLaw
