module

public import Asymptotics.Families.LeftEMGEdgeFullReport
public import Asymptotics.Basic.ExtendedArgmax
import TauCeti.Data.Fin.Tuple.OrderStatistic
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # A data-only EMG selector

A measurable optimization over the entire open EMG family is compared
with the empirical translated exponential. Sorting makes the tie rule
symmetric. Neither the true endpoint nor the true rate enters the rule.

## Deviations

The rule is total on nonempty samples. Its optimality over the entire
three-branch closure is asserted on the localization event. On other
samples it need not maximize, and a constant sample gives a zero mean
excess. The sharp branch takes priority in exact ties.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftEMGEdgeFull
open EMGRegular LeftEMGEdgeSample Twopiece4GedProfilePath LeftEMGEdgeRecovery

variable {n : ℕ} {e c : ℝ} {y : Fin n → ℝ}

private theorem smooth_sigma : IsSigmaCompact domain := by
  let f (x : Fin 3 → ℝ) : Parameter := WithLp.toLp 2 ![x 0, exp (x 1), exp (x 2)]
  have hf : Continuous f := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_apply 0
    · exact (continuous_apply 1).rexp
    · exact (continuous_apply 2).rexp
  have he : domain = range f := by
    ext p
    constructor
    · intro hp
      refine ⟨![p 0, log (p 1), log (p 2)], ?_⟩
      ext i
      fin_cases i <;> simp [f, exp_log hp.1, exp_log hp.2]
    · rintro ⟨x, rfl⟩
      exact ⟨exp_pos _, exp_pos _⟩
  rw [he]
  exact isSigmaCompact_range hf

noncomputable def smoothValue (y : Fin n → ℝ) (p : Parameter) :=
  ∑ i, logDensity (y i) p

private theorem smooth_continuous (n : ℕ) :
    ContinuousOn (Function.uncurry (smoothValue (n := n))) (univ ×ˢ domain) := by
  unfold Function.uncurry smoothValue
  apply continuousOn_finsetSum
  intro i _ z hz
  apply ContinuousAt.continuousWithinAt
  apply ContinuousAt.log (f := fun a : (Fin n → ℝ) × Parameter ↦ density a.2 (a.1 i))
    _ (density_pos hz.2 _).ne'
  have hc := UnivariateML.SkewLSGaussian.cdf_continuous
  have hs : 0 < z.2 1 := hz.2.1
  unfold density UnivariateML.SkewLSEMG.density
  fun_prop (disch := exact hs.ne')

theorem smooth_exists (n : ℕ) :
    ∃ b : (Fin n → ℝ) → Parameter, Measurable b ∧ ∀ y, b y ∈ domain ∧
      ((∃ p ∈ domain, IsMaxOn (smoothValue y) domain p) →
        IsMaxOn (smoothValue y) domain (b y)) := by
  let F (y : Fin n → ℝ) (p : Parameter) := (smoothValue y p : EReal)
  have hne : domain.Nonempty := ⟨WithLp.toLp 2 ![0,1,1], one_pos, one_pos⟩
  have hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ domain) :=
    (continuous_coe_real_ereal.comp_continuousOn (smooth_continuous n)).upperSemicontinuousOn
  obtain ⟨b,hb,hs⟩ := exists_measurable_argmax_when_attained smooth_sigma hne (F := F)
    (fun _ hk _ _ ↦ hu.mono (prod_mono Subset.rfl hk))
  refine ⟨b,hb,fun y ↦ ⟨(hs y).1, ?_⟩⟩
  rintro ⟨p,hp,hw⟩
  have h : IsMaxOn (F y) domain p := fun _ hq ↦ EReal.coe_le_coe (hw hq)
  exact fun _ hq ↦ EReal.coe_le_coe_iff.mp ((hs y).2 ⟨p,hp,h⟩ hq)

noncomputable def smoothFit (y : Fin n → ℝ) : Parameter :=
  (smooth_exists n).choose (y ∘ Tuple.sort y)

private theorem smooth_measurable (n : ℕ) : Measurable (smoothFit (n := n)) := by
  apply (smooth_exists n).choose_spec.1.comp
  apply Measurable.of_eval
  intro i
  rw [show (fun y : Fin n → ℝ ↦ (y ∘ Tuple.sort y) i) = TauCeti.orderStatistic i from
    funext fun y ↦ (TauCeti.orderStatistic_def i y).symm]
  exact TauCeti.measurable_orderStatistic i

private theorem smooth_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    smoothValue (y ∘ σ) = smoothValue y := by
  funext p
  exact Equiv.sum_comp σ (fun i ↦ logDensity (y i) p)

private theorem smooth_spec (y : Fin n → ℝ) :
    smoothFit y ∈ domain ∧
    ((∃ p ∈ domain, IsMaxOn (smoothValue y) domain p) →
      IsMaxOn (smoothValue y) domain (smoothFit y)) := by
  have h := (smooth_exists n).choose_spec.2 (y ∘ Tuple.sort y)
  rw [smooth_perm] at h
  exact h

noncomputable def empiricalHard (hn : 0 < n) (y : Fin n → ℝ) : Model :=
  .hard (first hn y) (mean 1 hn y)⁻¹

/-- A symmetric choice taking priority on the sharp face, without either
population parameter as an input. -/
noncomputable def selector (hn : 0 < n) (y : Fin n → ℝ) : Model :=
  if likelihood y (empiricalHard hn y) < smoothValue y (smoothFit y)
  then .smooth (smoothFit y) else empiricalHard hn y

private theorem empiricalHard_perm (hn : 0 < n) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    likelihood (y ∘ σ) (empiricalHard hn (y ∘ σ)) = likelihood y (empiricalHard hn y) := by
  unfold empiricalHard
  rw [mean_perm, first_perm, likelihood, likelihood]
  exact Equiv.sum_comp σ (fun i ↦ log (mean 1 hn y)⁻¹ - (mean 1 hn y)⁻¹ * (y i - first hn y))

theorem selector_perm (hn : 0 < n) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    selector hn (y ∘ σ) = selector hn y := by
  unfold selector smoothFit
  rw [smooth_perm, empiricalHard_perm, Tuple.comp_perm_comp_sort_eq_comp_sort]
  unfold empiricalHard
  rw [mean_perm, first_perm]

private theorem rate_eq (hc : 0 < c) (hn : 0 < n) (y : Fin n → ℝ) :
    c * (mean c hn y)⁻¹ = (mean 1 hn y)⁻¹ := by
  have he : mean c hn y = c * mean 1 hn y := by
    simp [mean, ← Finset.mul_sum, mul_div_assoc]
  rw [he, mul_inv, ← mul_assoc, mul_inv_cancel₀ hc.ne', one_mul]

private theorem hard_feasible (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y) :
    empiricalHard hn y ∈ feasible hn y := by
  unfold empiricalHard
  rw [← rate_eq hc]
  exact ⟨le_rfl, mul_pos hc (inv_pos.mpr (by linarith))⟩

private theorem selector_feasible (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y) :
    selector hn y ∈ feasible hn y := by
  unfold selector
  split
  · exact (smooth_spec y).1
  exact hard_feasible hc hn hm

private theorem selector_ge (hn : 0 < n) (y : Fin n → ℝ) :
    likelihood y (empiricalHard hn y) ≤ likelihood y (selector hn y) ∧
    smoothValue y (smoothFit y) ≤ likelihood y (selector hn y) := by
  unfold selector
  split
  next h => exact ⟨h.le, le_rfl⟩
  next h => exact ⟨le_rfl, not_lt.mp h⟩

/-- Global optimality follows from existence of any global optimizer
on the hard or smooth branch. -/
private theorem selector_dominates (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y)
    {z : Model} (hz : z ∈ feasible hn y) (hw : IsMaxOn (likelihood y) (feasible hn y) z)
    (hbranch : (∃ p, z = .smooth p) ∨ ∃ L a, z = .hard L a) :
    likelihood y z ≤ likelihood y (selector hn y) := by
  rcases hbranch with ⟨p,rfl⟩ | ⟨L,a,rfl⟩
  · have hs : IsMaxOn (smoothValue y) domain p :=
      fun q hq ↦ hw (show Model.smooth q ∈ feasible hn y from hq)
    exact ((smooth_spec y).2 ⟨p,hz,hs⟩ hz).trans (selector_ge hn y).2
  · obtain ⟨hL,ha⟩ := hard_identified hc hn hm hz.1 hz.2 hw
    rw [hL,ha,rate_eq hc]
    exact (selector_ge hn y).1

theorem selector_global (hc : 0 < c) (hn : 0 < n) (he : e < first hn y)
    (hm : 19 / 20 ≤ mean c hn y) (hfar : FarLoss e c y) :
    selector hn y ∈ feasible hn y ∧
      IsMaxOn (likelihood y) (feasible hn y) (selector hn y) := by
  obtain ⟨hz,hw⟩ := global_max hc hn he.le hm hfar
  have hb : (∃ p, estimate c hn y = .smooth p) ∨ ∃ L a, estimate c hn y = .hard L a := by
    unfold estimate decode
    split
    · exact Or.inl ⟨_,rfl⟩
    exact Or.inr ⟨_,_,rfl⟩
  have h := selector_dominates hc hn hm hz hw hb
  exact ⟨selector_feasible hc hn hm,fun _ hq ↦ (hw hq).trans h⟩

private theorem smooth_value_measurable (n : ℕ) :
    Measurable (fun y : Fin n → ℝ ↦ smoothValue y (smoothFit y)) := by
  have h := smooth_measurable n
  have hc := UnivariateML.SkewLSGaussian.cdf_continuous.measurable
  unfold smoothValue logDensity density UnivariateML.SkewLSEMG.density
  fun_prop

private theorem hard_value_measurable (hn : 0 < n) :
    Measurable (fun y : Fin n → ℝ ↦ likelihood y (empiricalHard hn y)) := by
  have h₁ := (first_continuous hn).measurable
  have h₂ := (mean_continuous 1 hn).measurable
  simp only [empiricalHard, likelihood]
  fun_prop

theorem selector_parameters_measurable (hn : 0 < n) :
    Measurable (fun y ↦ parameters (selector hn y)) := by
  have h₁ := (first_continuous hn).measurable
  have h₂ := (mean_continuous 1 hn).measurable
  have h := smooth_measurable n
  have hs : Measurable (fun y : Fin n → ℝ ↦ parameters (.smooth (smoothFit y))) := by
    simp only [parameters]
    fun_prop
  have he : Measurable (fun y : Fin n → ℝ ↦ parameters (empiricalHard hn y)) := by
    simp only [empiricalHard, parameters]
    fun_prop
  simp only [selector, apply_ite parameters]
  exact Measurable.ite (measurableSet_lt (hard_value_measurable hn) (smooth_value_measurable n))
    hs he

theorem selector_likelihood_measurable (hn : 0 < n) :
    Measurable (fun y ↦ likelihood y (selector hn y)) := by
  simp only [selector, apply_ite (likelihood _)]
  exact Measurable.ite (measurableSet_lt (hard_value_measurable hn) (smooth_value_measurable n))
    (smooth_value_measurable n) (hard_value_measurable hn)

theorem selector_report_measurable (e c : ℝ) (hn : 0 < n) :
    Measurable (fun y ↦ physicalReport e c hn y (selector hn y)) := by
  have h₁ := (first_continuous hn).measurable
  have h₂ := (mean_continuous c hn).measurable
  have hp := selector_parameters_measurable hn
  have hv := selector_likelihood_measurable hn
  have ht : Measurable (fun y : Fin n → ℝ ↦ likelihood y (.hard e c)) := by
    simp only [likelihood]
    fun_prop
  let p (y : Fin n → ℝ) := parameters (selector hn y)
  let v (y : Fin n → ℝ) := likelihood y (selector hn y)
  have he (y : Fin n → ℝ) : physicalReport e c hn y (selector hn y) =
      ((n * c * ((p y).1 - e), n * c * (p y).2.1, sqrt n * ((p y).2.2.1 / c - 1),
        n * c * (first hn y - e)), v y - hardValue c hn y, (p y).2.2.2,
       2 * (v y - likelihood y (.hard e c)), n * ((p y).2.2.1 / c - (mean c hn y)⁻¹)) := by
    unfold physicalReport p v
    rcases parameters (selector hn y) with ⟨μ,σ,a,b⟩
    rfl
  simp_rw [he]
  change Measurable p at hp
  change Measurable v at hv
  unfold hardValue bulk
  fun_prop

theorem likelihood_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (z : Model) :
    likelihood (y ∘ σ) z = likelihood y z := by
  cases z with
  | smooth p => exact Equiv.sum_comp σ (fun i ↦ logDensity (y i) p)
  | hard L a => exact Equiv.sum_comp σ (fun i ↦ log a - a * (y i - L))
  | gaussian m s => exact Equiv.sum_comp σ (fun i ↦ log (normalDensity m s (y i)))

theorem physicalReport_perm (e c : ℝ) (hn : 0 < n) (σ : Equiv.Perm (Fin n))
    (y : Fin n → ℝ) (z : Model) :
    physicalReport e c hn (y ∘ σ) z = physicalReport e c hn y z := by
  simp only [physicalReport, likelihood_perm, first_perm, hardValue, mean_perm]

theorem selector_report_perm (e c : ℝ) (hn : 0 < n) (σ : Equiv.Perm (Fin n))
    (y : Fin n → ℝ) :
    physicalReport e c hn (y ∘ σ) (selector hn (y ∘ σ)) =
      physicalReport e c hn y (selector hn y) := by
  rw [selector_perm, physicalReport_perm]

/-- The choice takes the hard branch exactly when the best hard fit
maximizes over the entire closure, including a possible smooth tie. -/
theorem selector_hard_iff (hc : 0 < c) (hn : 0 < n) (he : e < first hn y)
    (hm : 19 / 20 ≤ mean c hn y) (hfar : FarLoss e c y) :
    selector hn y = empiricalHard hn y ↔
      IsMaxOn (likelihood y) (feasible hn y) (empiricalHard hn y) := by
  constructor
  · intro h
    exact h ▸ (selector_global hc hn he hm hfar).2
  intro h
  have hw := h (show Model.smooth (smoothFit y) ∈ feasible hn y from (smooth_spec y).1)
  exact ite_eq_right (not_lt.mpr hw)

end Asymptotics.LeftEMGEdgeFull
