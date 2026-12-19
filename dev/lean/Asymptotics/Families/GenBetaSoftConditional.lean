module

public import Asymptotics.Families.GenBetaSoftLaw
public import Asymptotics.Basic.ConditionalMap
public import Asymptotics.Families.GenBetaSoftPositive

set_option linter.style.header false

/-! # Physical shape parameters on finite selection

The fitted width determines the power and lower shape after scaling.
The transition location determines the exponential growth of the upper
shape. A joint flag lets us divide by width only on the finite branch.

## Deviations

The true shift and rate are positive. The conditional law uses bounded
continuous test functions and exact selection of a finite fit.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

open LeftGammaClosure LeftGammaJointRace Twopiece4GedGlobalPoisson Twopiece4GedPathLaw

def finite (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) :=
  {ω | (m.estimate n ω).2 ≠ 0}

/-- On the ordinary branch these are n p, a/n and (log q)/n. -/
def physical (r : ℝ) (m : EstimatorSequence Ω (ℝ × ℝ)) (Q : EstimatorSequence Ω ℝ)
    (n : ℕ) (ω : Ω) : ℝ × ℝ × ℝ :=
  ((m.estimate n ω).1 / r * (m.estimate n ω).2, r / (m.estimate n ω).2, log (Q.estimate n ω) / n)

def physicalLimit (r c : ℝ) (z : Z × ℝ) : ℝ × ℝ × ℝ :=
  (globalShape z.1, r / globalShape z.1, c * r / globalShape z.1)

theorem physical_eq (hn : 0 < n) (hr : 0 < r) (ω : Ω) {a p : ℝ} (ha : 0 < a)
    (hv : m.estimate n ω = (p * a, n * r / a)) (Q : EstimatorSequence Ω ℝ) :
    physical r m Q n ω = (n * p, a / n, log (Q.estimate n ω) / n) := by
  unfold physical
  rw [hv]
  have hn' : (0:ℝ) < n := by positivity
  simp only [Prod.mk.injEq, and_true]
  constructor <;> field_simp

private theorem complement {X : Type*} (t : X → ℝ) (x : X) :
    1 - hardBranch (t x) = {y | t y ≠ 0}.indicator (fun _ ↦ (1 : ℝ)) x := by
  by_cases he : t x = 0 <;> simp [hardBranch, he]

theorem Global.conditional (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c)
    (test : BoundedContinuousFunction (ℝ × ℝ × ℝ) ℝ) :
    let B := {z : Z × ℝ | globalShape z.1 ≠ 0}
    Tendsto (fun n ↦ (∫ ω in finite m n, test (physical r m Q n ω) ∂P) / P.real (finite m n))
      atTop (𝓝 ((∫ z in B, test (physicalLimit r c z) ∂jointLaw) / jointLaw.real B)) := by
  intro B
  have h := hw.joint hr hc
  refine BinaryDecision.conditional_map h (finite m) B (fun y ↦ 1 - y.2) (by fun_prop)
    ?_ ?_ finite_positive (physical r m Q) (physicalLimit r c) ?_ ?_ ?_ test
  · intro n ω
    exact complement (fun x ↦ (m.estimate n x).2) ω
  · intro z
    exact complement (fun u : Z × ℝ ↦ globalShape u.1) z
  · intro n
    have hm := m.measurable_estimate n
    have hq := Q.measurable_estimate n
    apply Measurable.aemeasurable
    unfold physical
    fun_prop
  · have ht : AEMeasurable (fun z : Z × ℝ ↦ globalShape z.1) jointLaw :=
      h.aemeasurable_limit.fst.fst.fst
    exact ht.prodMk ((aemeasurable_const.div ht).prodMk (aemeasurable_const.div ht))
  filter_upwards with z hz u ω hu hω hy
  change globalShape z.1 ≠ 0 at hz
  let t (j : ℕ) := (m.estimate (u j) (ω j)).2
  let A (j : ℕ) := (m.estimate (u j) (ω j)).1
  have ht : Tendsto t atTop (𝓝 (globalShape z.1)) := hy.fst_nhds.fst_nhds.fst_nhds
  have hn := tendsto_natCast_atTop_atTop (R := ℝ) |>.comp hu
  have hA : Tendsto A atTop (𝓝 r) := by
    have he : Tendsto (fun j ↦ sqrt (u j : ℝ) * (A j - r)) atTop (𝓝 (-r * z.2)) :=
      hy.fst_nhds.snd_nhds
    have hh := (he.div_atTop (tendsto_sqrt_atTop.comp hn)).add_const r
    rw [zero_add] at hh
    apply hh.congr'
    filter_upwards [hu.eventually (eventually_gt_atTop (0:ℕ))] with j hj
    change sqrt (u j : ℝ) * (A j - r) / sqrt (u j : ℝ) + r = A j
    rw [mul_div_cancel_left₀ _ (by positivity), sub_add_cancel]
  have hs : Tendsto (fun j ↦ scaled s c m Q (u j) (ω j)) atTop
      (𝓝 (-(globalTuple z.1).2)) := hy.fst_nhds.fst_nhds.snd_nhds
  have hl : Tendsto (fun j ↦ log (Q.estimate (u j) (ω j)) / u j) atTop
      (𝓝 (c * r / globalShape z.1)) := by
    have hh := ((hs.div_atTop hn).add_const (c*r)).div ht hz
    rw [zero_add] at hh
    apply hh.congr'
    filter_upwards [hu.eventually (eventually_gt_atTop (0:ℕ)), hω] with j hj hmem
    have hj' : 0 < (u j : ℝ) := by positivity
    change (m.estimate (u j) (ω j)).2 ≠ 0 at hmem
    change (scaled s c m Q (u j) (ω j) / (u j : ℝ) + c * r) /
      (m.estimate (u j) (ω j)).2 = log (Q.estimate (u j) (ω j)) / u j
    rw [scaled, transition, ite_eq_right hmem]
    field_simp
    ring
  have h₁ := (hA.div_const r).mul ht
  rw [div_self hr.ne', one_mul] at h₁
  exact h₁.prodMk_nhds ((tendsto_const_nhds.div ht hz).prodMk_nhds hl)

end
end Asymptotics.GenBetaSoft
end
