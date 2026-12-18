module

public import Asymptotics.Families.NSBetaPairRegularLaw

set_option linter.style.header false

/-!
# Two free beta endpoints when at least one is nonregular

Each shape selects its own normalization and marginal law. The pair is
independent in the limit. The theorem supplies measurable attainment
and applies to every sequence attaining the strict maximum with
probability tending to one.

## Deviations

Both shapes are held above one, with at least one at most two. Errors
point outwards on standardized support (0,1). The case of two ordinary
endpoints uses a joint information matrix instead of this product law.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.NSBetaPair
open NSBetaPairRegular NSBetaPairFractional Endpoint
open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)

noncomputable def rate (a b : ℝ) : ℕ → ℝ :=
  if a < 2 then NSBetaFractionalClearance.rate a b
  else if a = 2 then criticalRate else regularRate

noncomputable def marginal (a b : ℝ) : ProbabilityMeasure ℝ :=
  if a < 2 then
    let := poissonLaw_probability a
    ⟨(poissonLaw a).map (poissonRoot a),
      (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
        inferInstance⟩
  else if a = 2 then ⟨NSBetaPairCritical.normal b,inferInstance⟩
  else ⟨normal a b,inferInstance⟩

/-- Product limit for the global MLE, including unequal rates and
either order of the shapes. -/
theorem global {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {a b : ℝ} (ha : 1 < a) (hb : 1 < b) (hfast : min a b ≤ 2)
    (s : IIDSample P (betaMeasure a b)) :
    Law s (rate a b) (rate b a)
      ((marginal a b : Measure ℝ).prod (marginal b a : Measure ℝ)) := by
  have ha0 := zero_lt_one.trans ha
  have hb0 := zero_lt_one.trans hb
  let t := reflect ha0 hb0 s
  have ht : ∀ i w, t.obs i w = 1 - s.obs i w := reflect_obs ha0 hb0 s
  have hs (i : ℕ) (w : Ω) : s.obs i w = 1 - t.obs i w := by rw [ht,sub_sub_cancel]
  rcases lt_trichotomy a 2 with h|rfl|h
  · rcases lt_trichotomy b 2 with k|rfl|k
    · simp only [rate,marginal,ite_true,h,k]
      exact ⟨exists_exact ha h hb k s,fun _ hm ↦ limit ha h hb k s hm⟩
    · simp only [rate,marginal,ite_true,ite_false,h,lt_self_iff_false]
      exact ⟨(NSBetaPairCritical.fractional_critical ha h s).exists_exact,
        fun _ hm ↦ NSBetaPairCritical.fractional_critical_limit ha h s hm⟩
    · simp only [rate,marginal,ite_true,h,k.not_gt,k.ne']
      exact (fractional ha h k s t ht).1
  · rcases lt_trichotomy b 2 with k|rfl|k
    · simp only [rate,marginal,ite_true,ite_false,k,lt_self_iff_false]
      exact ⟨(NSBetaPairCritical.critical_fractional hb k s).exists_exact,
        fun _ hm ↦ NSBetaPairCritical.critical_fractional_limit hb k s hm⟩
    · simp only [rate,marginal,ite_true,ite_false,lt_self_iff_false]
      exact ⟨(NSBetaPairCritical.both_located s).exists_exact,
        fun _ hm ↦ NSBetaPairCritical.both_limit s hm⟩
    · simp only [rate,marginal,ite_true,ite_false,k.not_gt,k.ne',lt_self_iff_false]
      exact (critical k s t ht).1
  · rcases lt_trichotomy b 2 with k|rfl|k
    · simp only [rate,marginal,ite_true,ite_false,k,h.not_gt,h.ne']
      exact (fractional hb k h t s hs).2
    · simp only [rate,marginal,ite_true,ite_false,h.not_gt,h.ne',lt_self_iff_false]
      exact (critical h t s hs).2
    · exact (hfast.not_gt (lt_min h k)).elim

end Asymptotics.NSBetaPair
end
