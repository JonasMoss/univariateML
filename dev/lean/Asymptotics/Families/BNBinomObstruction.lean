module

public import Asymptotics.Confine.Basic
public import UnivariateML.Family.Discrete3BNBinom

set_option linter.style.header false

public section

open Set MeasureTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.BNBinomObstruction

/-- The full labelled parameter space cannot separate an off-diagonal truth
from its exchanged label, even for a single finite sample. -/
theorem no_strict_separation {n : ℕ} (x : Fin n → ℕ)
    {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (hne : r ≠ b) :
    ¬ (∀ q : ℝ × ℝ × ℝ, 0 < q.1 → 0 < q.2.1 → 0 < q.2.2 →
      q ≠ (r,a,b) →
      UnivariateML.Discrete3BNBinom.logLikelihood x q.1 q.2.1 q.2.2 <
        UnivariateML.Discrete3BNBinom.logLikelihood x r a b) := by
  intro h
  have h' := h (b,a,r) hb ha hr (fun he ↦ hne (congrArg Prod.fst he).symm)
  exact (lt_irrefl _) (by simpa only [UnivariateML.Discrete3BNBinom.logLikelihood_swap x b a r] using h')

/-- Use the existing one-count likelihood as the log mass, with the
coordinate order (size, alpha, beta). -/
@[expose] noncomputable def logDensity (k : ℕ) (p : ℝ × ℝ × ℝ) : ℝ :=
  UnivariateML.Discrete3BNBinom.logLikelihood (fun _ : Fin 1 ↦ k) p.1 p.2.1 p.2.2

theorem logDensity_swap (k : ℕ) (r a b : ℝ) :
    logDensity k (r,a,b) = logDensity k (b,a,r) :=
  UnivariateML.Discrete3BNBinom.logLikelihood_swap _ r a b

/-- Even one exchanged parameter cannot be separated from the truth
by a positive mean likelihood gap, regardless of sample size. -/
theorem no_excludes_swapped {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ}
    (sample : IIDSample P ν) (r a b : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ¬ Excludes P (meanGap sample logDensity (r,a,b)) {(b,a,r)} δ := by
  rintro ⟨G,hG,h⟩
  have he (n : ℕ) : G n = ∅ := by
    apply Set.eq_empty_iff_forall_notMem.mpr
    intro ω hw
    have hh := h n ω hw (b,a,r) (by simp)
    unfold meanGap at hh
    simp only [logDensity_swap _ r a b, sub_self] at hh
    exact (not_lt_of_ge hδ.le) hh
  simp only [he, compl_empty, measure_univ] at hG
  exact one_ne_zero (tendsto_nhds_unique tendsto_const_nhds hG)

end Asymptotics.BNBinomObstruction
end
