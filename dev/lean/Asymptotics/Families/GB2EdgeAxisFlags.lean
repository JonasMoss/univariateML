module

public import Asymptotics.Families.GB2EdgeAxisExclusion

set_option linter.style.header false

/-! # Eventual exact width decisions on the spacing coupling

For any unique winner, the first width eventually vanishes exactly
when the limiting first width vanishes. If the analogous statement for
the second width fails, the winner is a stationary gamma trial.

## Deviations

Both statements require comparison with moving competitors at the
fitted rate. Only the second decision needs a nonstationarity assumption.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

/-- The possible obstruction to exact selection on the gamma axis. -/
def Stationary (E : Path) : Prop :=
  ∃ q : Trial, q.k = 0 ∧ Wins (limit E) (some q) ∧ inward E q.w (q.w*q.b) = 0

variable {x : Path} {F : ℕ → Path → Statistic}

private theorem hard_zero (hc : ExactFit F x) (h : Arrival (marks x)) (hi : Unique x)
    (hq : Wins (limit (marks x)) none) :
    ∀ᶠ n in atTop, (F n x).2.1.2.1 = 0 ∧ (F n x).2.1.2.2.1 = 0 := by
  obtain ⟨ρ,p,hp,he⟩ := hc.coupled
  filter_upwards [he,(hp.selection h (fun _ hs ↦ hi.unique hs hq)).2] with n hn hh
  rw [hn,hh.mpr rfl]
  exact ⟨rfl,rfl⟩

theorem ExactFit.first_zero (hc : ExactFit F x) (h : Arrival (marks x)) (hi : Unique x) :
    ∀ᶠ n in atTop, (F n x).2.1.2.1 = 0 ↔ (winner x).2.1 = 0 := by
  obtain ⟨q,hq,he⟩ := winner_spec x h
  rw [he]
  cases q with
  | none =>
    filter_upwards [hard_zero hc h hi hq] with n hn
    exact iff_of_true hn.1 rfl
  | some q =>
    have ht := hc.converges h hi hq
    rcases q.left.eq_or_lt with hu|hu
    · have hk : q.k = 1 := by simpa only [← hu,zero_add] using q.unit
      have hw : (report 1 (limit (marks x)) (some q)).2.2.1 ≠ 0 := by
        simp [report,hk,q.pos.ne']
      have hf : ¬ ∃ᶠ n in atTop, inside (F n x).2.1 := by
        intro hf
        have hs := extract_interior hc ht hf
        simp only [report,← hu,hk,mul_zero,mul_one,div_one] at hs
        exact exclude_kink h hu.symm hq hs.some
      filter_upwards [not_frequently.mp hf,ht.snd_nhds.snd_nhds.fst_nhds.eventually_ne hw]
        with n hn hk'
      exact iff_of_true (Classical.byContradiction fun h' ↦ hn ⟨h',hk'⟩) (by simp [report,← hu])
    · have hw : (report 1 (limit (marks x)) (some q)).2.1 ≠ 0 := by
        simp [report,hu.ne',q.pos.ne']
      filter_upwards [ht.snd_nhds.fst_nhds.eventually_ne hw] with n hn
      exact iff_of_false hn hw

theorem ExactFit.second_zero (hc : ExactFit F x) (h : Arrival (marks x)) (hi : Unique x)
    (hs : ¬ Stationary (marks x)) :
    ∀ᶠ n in atTop, (F n x).2.1.2.2.1 = 0 ↔ (winner x).2.2.1 = 0 := by
  obtain ⟨q,hq,he⟩ := winner_spec x h
  rw [he]
  cases q with
  | none =>
    filter_upwards [hard_zero hc h hi hq] with n hn
    exact iff_of_true hn.2 rfl
  | some q =>
    have ht := hc.converges h hi hq
    rcases q.right.eq_or_lt with hk|hk
    · have hu : q.u = 1 := by simpa only [← hk,add_zero] using q.unit
      have hw : (report 1 (limit (marks x)) (some q)).2.1 ≠ 0 := by
        simp [report,hu,q.pos.ne']
      have hf : ¬ ∃ᶠ n in atTop, inside (F n x).2.1 := by
        intro hf
        have ht' := extract_interior hc ht hf
        simp only [report,← hk,hu,mul_zero,mul_one,div_one] at ht'
        exact hs ⟨q,hk.symm,hq,stationary_of_interior h hk.symm hq ht'.some⟩
      filter_upwards [not_frequently.mp hf,ht.snd_nhds.fst_nhds.eventually_ne hw]
        with n hn hu'
      exact iff_of_true (Classical.byContradiction fun h' ↦ hn ⟨hu',h'⟩) (by simp [report,← hk])
    · have hw : (report 1 (limit (marks x)) (some q)).2.2.1 ≠ 0 := by
        simp [report,hk.ne',q.pos.ne']
      filter_upwards [ht.snd_nhds.snd_nhds.fst_nhds.eventually_ne hw] with n hn
      exact iff_of_false hn hw

end
end Asymptotics.GB2Edge
end
