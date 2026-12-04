module

public import Asymptotics.Basic.Model
public import UnivariateML.Family.Shape2Fatigue

set_option linter.style.header false

public section

open Set MeasureTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.FatigueObstruction

/-- No finite additive tolerance can make a candidate competitive on the
unrestricted positive-support parameter domain, including on nonconstant
samples. The likelihood here is the mean log density. -/
theorem no_finite_slack {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (p : ℝ × ℝ × ℝ) (slack : ℝ) :
    ∃ q : ℝ × ℝ × ℝ, 0 < q.1 ∧ 0 < q.2.1 ∧ (∀ i, q.2.2 < x i) ∧
      UnivariateML.Fatigue.logLik (fun i ↦ x i - p.2.2) p.1 p.2.1 + slack <
      UnivariateML.Fatigue.logLik (fun i ↦ x i - q.2.2) q.1 q.2.1 := by
  obtain ⟨a,b,μ,ha,hb,hμ,h⟩ :=
    UnivariateML.Shape2Fatigue.all_free_unbounded hn x
      (UnivariateML.Fatigue.logLik (fun i ↦ x i - p.2.2) p.1 p.2.1 + slack)
  exact ⟨(a,b,μ),ha,hb,hμ,h⟩

/-- The failure is deterministic, hence also holds for every observation
law: the probability of finding even a finite-slack maximizer is zero
at every positive sample size. -/
theorem success_probability_zero {Ω : Type*} [MeasurableSpace Ω]
    (P : Measure Ω) {n : ℕ} (hn : 0 < n) (x : Ω → Fin n → ℝ)
    (p : Ω → ℝ × ℝ × ℝ) (slack : Ω → ℝ) :
    P {ω | ∀ q : ℝ × ℝ × ℝ, 0 < q.1 → 0 < q.2.1 →
      (∀ i, q.2.2 < x ω i) →
      UnivariateML.Fatigue.logLik (fun i ↦ x ω i - q.2.2) q.1 q.2.1 ≤
        UnivariateML.Fatigue.logLik (fun i ↦ x ω i - (p ω).2.2)
          (p ω).1 (p ω).2.1 + slack ω} = 0 := by
  have h : {ω | ∀ q : ℝ × ℝ × ℝ, 0 < q.1 → 0 < q.2.1 →
      (∀ i, q.2.2 < x ω i) →
      UnivariateML.Fatigue.logLik (fun i ↦ x ω i - q.2.2) q.1 q.2.1 ≤
        UnivariateML.Fatigue.logLik (fun i ↦ x ω i - (p ω).2.2)
          (p ω).1 (p ω).2.1 + slack ω} = ∅ := by
    apply Set.eq_empty_iff_forall_notMem.mpr
    intro ω hw
    obtain ⟨q,ha,hb,hμ,hgt⟩ := no_finite_slack hn (x ω) (p ω) (slack ω)
    exact hgt.not_ge (hw q ha hb hμ)
  rw [h, measure_empty]

end Asymptotics.FatigueObstruction
end
