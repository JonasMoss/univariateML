module

public import Asymptotics.Families.LeftEMGEdgeSample
public import Asymptotics.Basic.SmoothingSelector
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-!
# A symmetric measurable selector for the finite EMG edge chart

Sort the observations before invoking the selector. On the smooth chart,
clamping the mean excess at 19/20 keeps the profiled rate continuous on
the entire data space. Almost surely on the exponential coupling the
clamp is inactive eventually, and the selector then maximizes the actual
profile and gives priority to the sharp fit.

## Deviations

The selector uses the true rate as an input to the localized chart.
The result is about this chart. Proving localization for unrestricted
global fits and handling inputs without attainment are separate tasks.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeSample
open Twopiece4GedPathLaw Twopiece4GedProfilePath
open LeftEMGEdgeRace LeftEMGEdgeRecovery LeftEMGEdgeWindow

variable {n : ℕ}

noncomputable def mean (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :=
  (∑ i, c * (y i - first hn y)) / n

theorem mean_continuous (c : ℝ) (hn : 0 < n) : Continuous (mean c hn) := by
  have h := first_continuous hn
  unfold mean
  fun_prop

theorem mean_perm (c : ℝ) (hn : 0 < n) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    mean c hn (y ∘ σ) = mean c hn y := by
  unfold mean
  rw [first_perm]
  exact congrArg (fun a : ℝ ↦ a / n) (Equiv.sum_comp σ (fun i ↦ c * (y i - first hn y)))

theorem mean_obs (e : ℝ) {c : ℝ} (hc : 0 < c) (hn : 0 < n) {x : ℕ → ℝ}
    (hx : ∀ i, 0 < x i) : mean c hn (obs e c n x) = centered x n := by
  rw [mean, obs_sum hn e hc hx, mul_div_cancel_left₀ _ (Nat.cast_pos.mpr hn).ne']

noncomputable def trial (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (p : Point) :=
  gain n (max (19 / 20) (mean c hn y)) p.1 p.2 -
    ∑ i, loss (((n : ℝ) * c * (y i - first hn y) - p.1) / p.2)

noncomputable def objective (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (p : Point) :=
  if 0 < p.2 then trial c hn y p else 0

theorem objective_perm (c : ℝ) (hn : 0 < n) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    objective c hn (y ∘ σ) = objective c hn y := by
  ext p
  unfold objective trial
  simp only [mean_perm, first_perm, Function.comp_apply]
  rw [Equiv.sum_comp σ
    (fun i ↦ loss (((n : ℝ) * c * (y i - first hn y) - p.1) / p.2))]

theorem objective_measurable (c : ℝ) (hn : 0 < n) :
    Measurable (Function.uncurry (objective c hn)) := by
  have h₁ := (first_continuous hn).measurable
  have h₂ := (mean_continuous c hn).measurable
  have h₃ := loss_continuous.measurable
  unfold Function.uncurry objective trial gain rate bulk
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd) ?_ measurable_const
  fun_prop

theorem trial_continuous (c : ℝ) (hn : 0 < n) :
    ContinuousOn (Function.uncurry (trial c hn)) (univ ×ˢ chart n) := by
  intro z hz
  apply ContinuousAt.continuousWithinAt
  have h₁ := first_continuous hn
  have h₂ := mean_continuous c hn
  have h₃ := loss_continuous
  have ht : 0 < z.2.2 := hz.2.1
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let m := max (19 / 20) (mean c hn z.1)
  have hm : 19 / 20 ≤ m := le_max_left _ _
  have hp : z.2.1 / n ≤ 1 / 40 :=
    (div_le_iff₀ hN).mpr (by linarith only [hz.2.2])
  have hu : 0 < m - z.2.1 / n := by linarith
  have hm' : 0 < m := by linarith
  have hR := rate_pos hu (z.2.2 / n)
  have hD : 0 < m - z.2.1 / n +
      sqrt ((m - z.2.1 / n) ^ 2 + 4 * (z.2.2 / n) ^ 2) := by positivity
  unfold Function.uncurry trial gain bulk rate
  unfold rate at hR
  unfold m at *
  fun_prop (disch := first | exact ht.ne' | exact hN.ne' | exact hm'.ne' |
    exact (inv_pos.mpr hm').ne' | exact hR.ne' | exact hD.ne' | positivity)

theorem chart_sigma (n : ℕ) : IsSigmaCompact (chart n) := by
  have he : chart n = range (fun p : Point ↦ (min p.1 ((n : ℝ) / 40), exp p.2)) := by
    ext p
    constructor
    · intro hp
      exact ⟨(p.1, log p.2), Prod.ext (min_eq_left hp.2) (exp_log hp.1)⟩
    · rintro ⟨q,rfl⟩
      exact ⟨exp_pos _, min_le_right _ _⟩
  rw [he]
  exact isSigmaCompact_range (by fun_prop)

theorem exists_fit (c : ℝ) (hn : 0 < n) :
    ∃ f : (Fin n → ℝ) → Point, Measurable f ∧ ∀ y, f y ∈ insert 0 (chart n) ∧
      ((∃ p ∈ insert (0 : Point) (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) p) →
        IsMaxOn (objective c hn y) (insert 0 (chart n)) (f y) ∧
        (f y = 0 ↔ IsMaxOn (objective c hn y) (insert 0 (chart n)) 0)) := by
  have hg : UpperSemicontinuousOn
      (Function.uncurry (fun y p ↦ (trial c hn y p : EReal))) (univ ×ˢ chart n) :=
    (continuous_coe_real_ereal.comp_continuousOn (trial_continuous c hn)).upperSemicontinuousOn
  have h0 : (0, 1) ∈ chart n := ⟨zero_lt_one, by change (0 : ℝ) ≤ n / 40; positivity⟩
  obtain ⟨f, hf, hs⟩ := SmoothingWinner.selector (0 : Point) (chart_sigma n) ⟨_,h0⟩
    (objective_measurable c hn) hg
  refine ⟨f, hf, fun y ↦ ⟨(hs y).1, (hs y).2 ?_⟩⟩
  intro p hp
  rw [objective, ite_eq_left hp.1]

noncomputable def fit (c : ℝ) (n : ℕ) (y : Fin n → ℝ) : Point :=
  if hn : 0 < n then (exists_fit c hn).choose (y ∘ Tuple.sort y) else 0

theorem fit_measurable (c : ℝ) (n : ℕ) : Measurable (fit c n) := by
  unfold fit
  by_cases hn : 0 < n
  · simp only [dite_eq_left hn]
    exact (exists_fit c hn).choose_spec.1.comp
      (Measurable.of_eval (fun i ↦ by
        rw [show (fun y : Fin n → ℝ ↦ (y ∘ Tuple.sort y) i) = TauCeti.orderStatistic i from
          funext fun y ↦ (TauCeti.orderStatistic_def i y).symm]
        exact TauCeti.measurable_orderStatistic i)
        (f := fun y : Fin n → ℝ ↦ y ∘ Tuple.sort y))
  · simp only [dite_eq_right hn]
    exact measurable_const

theorem fit_perm (c : ℝ) (n : ℕ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    fit c n (y ∘ σ) = fit c n y := by
  unfold fit
  rw [Tuple.comp_perm_comp_sort_eq_comp_sort]

theorem fit_spec (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :
    fit c n y ∈ insert 0 (chart n) ∧
      ((∃ p ∈ insert (0 : Point) (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) p) →
        IsMaxOn (objective c hn y) (insert 0 (chart n)) (fit c n y) ∧
        (fit c n y = 0 ↔ IsMaxOn (objective c hn y) (insert 0 (chart n)) 0)) := by
  have h := (exists_fit c hn).choose_spec.2 (y ∘ Tuple.sort y)
  rw [objective_perm] at h
  rwa [fit, dite_eq_left hn]

theorem objective_obs (e : ℝ) {c : ℝ} (hc : 0 < c) (hn : 0 < n) {x : ℕ → ℝ}
    (hx : ∀ i, 0 < x i) (hm : 19 / 20 ≤ centered x n) :
    objective c hn (obs e c n x) = sample x (centered x) n := by
  funext p
  unfold objective trial sample
  rw [mean_obs e hc hn hx, max_eq_right hm, ← sample_race hn x hx p.2 p.1]
  split_ifs
  · congr 1
    apply Finset.sum_congr rfl
    intro i _
    rw [first_race hn x hx, ← obs_scaled hn e hc x i, ← obs_min hn e hc hx]
    ring_nf
  · rfl

theorem fit_ae (e : ℝ) {c : ℝ} (hc : 0 < c) :
    ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, fit c n (obs e c n x) ∈ insert 0 (chart n) ∧
      IsMaxOn (sample x (centered x) n) (insert 0 (chart n)) (fit c n (obs e c n x)) := by
  filter_upwards [raw_positive, centered_ae, attainment] with x hx hm ha
  filter_upwards [eventually_gt_atTop 0, (ha _ hm).1,
    hm.eventually (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1))] with n hn hmax h
  have hs := fit_spec c hn (obs e c n x)
  rw [objective_obs e hc hn hx h] at hs
  exact ⟨hs.1, (hs.2 hmax).1⟩

#print axioms fit_measurable
#print axioms fit_perm
#print axioms fit_ae
end Asymptotics.LeftEMGEdgeSample
