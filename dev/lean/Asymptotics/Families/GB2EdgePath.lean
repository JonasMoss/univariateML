module

public import Asymptotics.Families.GB2EdgeFree
public import Asymptotics.Families.GB2EdgeBaseline

set_option linter.style.header false

/-! # The one-sided GB2 path theorem

The centered log observations are the exponential order statistics minus
their minimum. The first mark gives the scaled minimum. The reference rate
and the hard fitted log likelihood are computed from these observations.

## Deviations

The theorem assumes consistency in rate and total physical width and
eventual comparison with each fixed local trial. The latter follows from
global maximization over the edge chart. Limit uniqueness is a hypothesis
only for the report and exact hard decision. GB2EdgeLaw transfers the result to
iid data. The two separate open-axis decisions require additional work.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

variable {E : ℕ → ℝ} {N : ℕ → ℕ} {ρ : ℕ → ℝ} {p : ℕ → Option Trial}

/-- Fitting the hard law over its rate, after placing the endpoint at the first mark. -/
theorem hard_best (h : Arrival E) {m : ℕ} (hm : 1 < m) {a : ℝ} (ha : 0 < a) :
    logLik E m a none ≤ logLik E m (hardRate E m) none := by
  have he := fitted_gain E (by omega : 0 < m) ha (hardRate_pos h.strict m)
    (hardRate_sum h.strict hm) none
  rw [← sub_nonpos, he, net, sample, zero_sub]
  exact neg_nonpos.mpr (loss_nonneg _ ha (hardRate_pos h.strict m))

/-- Comparison with each fixed direction, contact and total width at the fitted
hard rate suffices. There is no assumed rate of convergence or compact box. -/
theorem path_fit (h : Arrival E) (hN : Tendsto N atTop atTop)
    (hρ : ∀ n, 0 < ρ n) (tρ : Tendsto ρ atTop (𝓝 1))
    (hs : Tendsto (fun n ↦ width (p n) / (N n : ℝ)) atTop (𝓝 0))
    (hc : ∀ t, ∀ᶠ n in atTop, logLik E (N n) (hardRate E (N n)) t ≤
      logLik E (N n) (ρ n) (p n)) :
    FreeFit E N ρ (hardRate E ∘ N) p := by
  refine ⟨hN,hρ,fun n ↦ hardRate_pos h.strict (N n),tρ,
    (hardRate_limit h.growth).comp hN,hs,?_,hc⟩
  filter_upwards [hN.eventually (eventually_gt_atTop 1)] with n hn
  exact hardRate_sum h.strict hn

def improvement (E : ℕ → ℝ) (m : ℕ) (a : ℝ) (q : Option Trial) :=
  logLik E m a q - logLik E m (hardRate E m) none

/-- Every consistent global chart fit on the spacing coupling has the same
first-order rate error as the hard fit and the same limiting gain even in
case of ties. Under uniqueness the report converges jointly and the hard
decision stabilizes on the path. -/
theorem path_law (h : Arrival E) (hN : Tendsto N atTop atTop)
    (hρ : ∀ n, 0 < ρ n) (tρ : Tendsto ρ atTop (𝓝 1))
    (hs : Tendsto (fun n ↦ width (p n) / (N n : ℝ)) atTop (𝓝 0))
    (hw : ∀ᶠ n in atTop, ∀ a > (0 : ℝ), ∀ t,
      logLik E (N n) a t ≤ logLik E (N n) (ρ n) (p n)) :
    Tendsto (fun n ↦ √(N n : ℝ) * (ρ n - hardRate E (N n))) atTop (𝓝 0) ∧
    (∃ q, Wins (limit E) q) ∧
    (∀ q, Wins (limit E) q →
      Tendsto (fun n ↦ improvement E (N n) (ρ n) (p n)) atTop (𝓝 (limit E q))) ∧
    (∀ q, (∀ s, Wins (limit E) s → s = q) →
      Tendsto (fun n ↦ report (ρ n) (improvement E (N n) (ρ n)) (p n))
        atTop (𝓝 (report 1 (limit E) q)) ∧
      ∀ᶠ n in atTop, p n = none ↔ q = none) := by
  have hf := path_fit h hN hρ tρ hs
    (fun t ↦ hw.mono fun n hn ↦ hn _ (hardRate_pos h.strict (N n)) t)
  exact ⟨hf.rate_limit h, attained h, fun _ hq ↦ hf.gain_limit h hq,
    fun _ hi ↦ hf.selection h hi⟩

end
end Asymptotics.GB2Edge
end
