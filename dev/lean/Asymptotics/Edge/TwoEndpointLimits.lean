module

public import Asymptotics.Edge.PoissonContrast
public import Asymptotics.Edge.TwoEndpoint

set_option linter.style.header false

/-!
# Limit peaks for the two-endpoint likelihood theorem

These are the limit-side hypotheses of `TwoEndpoint.law` and
`TwoEndpoint.law_of_rows` for independent fractional edges. The exponents
may differ. A line constraint is imposed before maximizing. Pairing any
peak with a Gaussian block adjoins the direction preserving the endpoints.

## Deviations

This verifies the limit geometry only. The sample-side conditions must
still be checked in the family's own coordinates.
-/

public section

open MeasureTheory Set Asymptotics.Endpoint
namespace Asymptotics.Edge.TwoEndpoint

variable {α β c J : ℝ}

theorem fractional (hα : 1 < α) (ha : α < 2) :
    ∀ᵐ x ∂poissonLaw α, Peak {t | poissonFeasible α x t}
      (poissonLogLimit α x) (poissonRoot α x) := by
  filter_upwards [poissonContrast_ae hα ha, poissonLog_argmax_ae hα ha] with x hx hm
  refine ⟨?_,hx.continuousOn,hm.2.1,hm.2.2⟩
  obtain ⟨m,_,he⟩ := hx.clearance
  rw [show {t | poissonFeasible α x t} = Ioi (-m) from Set.ext he]
  exact isOpen_Ioi

theorem fractional_free (hα : 1 < α) (ha : α < 2) (hβ : 1 < β) (hb : β < 2) :
    ∀ᵐ p ∂(poissonLaw α).prod (poissonLaw β),
      Peak ({t | poissonFeasible α p.1 t} ×ˢ {t | poissonFeasible β p.2 t})
        (fun z ↦ poissonLogLimit α p.1 z.1 + poissonLogLimit β p.2 z.2)
        (poissonRoot α p.1, poissonRoot β p.2) := by
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (fractional hα ha),
    Measure.quasiMeasurePreserving_snd.ae (fractional hβ hb)] with p hp hq
  exact hp.prod hq

theorem fractional_line (hα : 1 < α) (ha : α < 2) (hβ : 1 < β) (hb : β < 2)
    (hc : c ≠ 0) :
    ∀ᵐ p ∂(poissonLaw α).prod (poissonLaw β),
      Peak (PoissonPair.domain α β c p.1 p.2) (PoissonPair.logLik α β c p.1 p.2)
        (PoissonPair.root α β c p) := by
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (poissonContrast_ae hα ha),
    Measure.quasiMeasurePreserving_snd.ae (poissonContrast_ae hβ hb)] with p hx hy
  exact ⟨PoissonPair.isOpen hx hy c, PoissonPair.continuousOn hx hy c,
    PoissonPair.root_mem hx hy hc, fun _ ht ↦ PoissonPair.strict_max hx hy hc ht⟩

/-- The regular score may have any distribution. In particular, take
a centered Gaussian with variance J for a regular shape coordinate. -/
theorem with_regular {Ω E : Type*} [MeasurableSpace Ω] [TopologicalSpace E]
    {P : Measure Ω} {S : Ω → Set E} {F : Ω → E → ℝ} {b : Ω → E}
    (hp : ∀ᵐ x ∂P, Peak (S x) (F x) (b x)) (hJ : 0 < J) (Q : Measure ℝ) :
    ∀ᵐ p ∂P.prod Q, Peak (S p.1 ×ˢ univ)
      (fun z ↦ F p.1 z.1 + quadratic J p.2 z.2) (b p.1,p.2/J) := by
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae hp] with p h
  exact h.prod (gaussian hJ _)

end Asymptotics.Edge.TwoEndpoint
