module

public import Asymptotics.Families.SkewTHalfHard
public import Asymptotics.Families.SkewTHalfRegret
public import Asymptotics.Families.SkewTHalfWin

set_option linter.style.header false

/-! # Exact gain over the optimized hard half-Student fit

The chart compares a smooth fit to a hard fit with matching nuisance
parameters. The hard optimum can improve this reference value. Subtracting
that improvement gives the exact log likelihood ratio for the two fits.

## Deviations

The identity assumes that the unrestricted fit has positive likelihood
and positive inward slant. It allows the inclusive hard endpoint.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfGain

open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (D density)
open Twopiece4GedProfilePath (first)
open SkewTHalfHard SkewTHalfWin SkewTHalfLocalization SkewTHalfProfile
open SkewTHalfAgreement SkewTHalfRegret

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t C : ℝ}

/-- The hard maximizer has positive likelihood, attains the sample
minimum and dominates the matched hard log likelihood for every
admissible nuisance pair. -/
theorem hard_optimum (s : IIDSample P (Q b t)) {n : ℕ} (hn : 0 < n) (ω : Ω) {r : V}
    (hr : hardFit s n ω r) :
    0 < (∏ i, density (data s n ω i) r) ∧ r 0 = first hn (data s n ω) ∧
    log (∏ i, density (data s n ω i) r) = hardLog n (data s n ω) r ∧
    ∀ q ∈ D, hardLog n (data s n ω) q ≤ hardLog n (data s n ω) r := by
  have he (v : V) : (∏ i, density (data s n ω i) v) =
      ∏ i ∈ Finset.range n, density (s.obs i ω) v :=
    Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) v) n
  have hmax (v : V) (hv : v ∈ D) (hs : v 2 = 1) :
      (∏ i, density (data s n ω i) v) ≤ ∏ i, density (data s n ω i) r := by
    rw [he, he]
    exact hr.2.2 v hv hs
  have hp : 0 < ∏ i, density (data s n ω i) r := by
    obtain ⟨v,hv,hs,hp,_⟩ := hard_realize hn (data s n ω) hr.1.1 hr.1.2.2
    exact hp.trans_le (hmax v hv hs)
  obtain ⟨hl,hrlog⟩ := hard_location hn hr.1 hr.2.1 hp hmax
  rw [← hardLog_eq hn _ hr.1] at hrlog
  refine ⟨hp, hl, hrlog, ?_⟩
  intro q hq
  obtain ⟨v,hv,hs,hvp,hlog⟩ := hard_realize hn (data s n ω) hq.1 hq.2.2
  rw [hardLog_eq hn _ hq, ← hlog, ← hrlog]
  exact log_le_log hvp (hmax v hv hs)

/-- The gain after maximizing separately on the hard face. -/
theorem gain_eq (hc : 0 < C) (s : IIDSample P (Q b t)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {q r : V} (hq : win (data s n ω) q) (hr : hardFit s n ω r) :
    log (∏ i, density (data s n ω i) q) - log (∏ i, density (data s n ω i) r) =
      (report C n (data s n ω) q).2.2.1 - regret n (data s n ω) q r := by
  obtain ⟨_,_,hrlog,hbest⟩ := hard_optimum s hn ω hr
  have he := profile_eq hc hn hq.1 hq.2.1 hq.2.2.1 hq.2.2.2
  rw [hrlog, regret, max_eq_right (sub_nonneg.mpr (hbest q hq.1))]
  simp only [report, sample_eq _ hn _ hq.1, low, dite_eq_left hn, he, hardLog_eq hn _ hq.1]
  ring

end Asymptotics.SkewTHalfGain
