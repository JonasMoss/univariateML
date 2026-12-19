module

public import Asymptotics.Families.GB2EdgeGammaMoments
public import Asymptotics.Families.GB2EdgeMomentNull

set_option linter.style.header false

/-! # Strict inward inequality at a gamma winner

Recover the log height and inverse width from the measurable winning
report. A zero inward derivative would make this pair satisfy all three
moment equations. The null-section theorem rules out that event.

## Deviations

The almost sure statement concerns winning trials in the limiting
experiment. No claim is made about other stationary points.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

/-- Nonstationarity is a property of the Poisson experiment alone. -/
theorem ae_nonstationary : ∀ᵐ x ∂stdExpSpace, ¬ Stationary (marks x) := by
  let a (x : Path) : Parameters := ((winner x).1 / (winner x).2.1, 1 / (winner x).2.1)
  have hm : Measurable a :=
    (winner_measurable.fst.div winner_measurable.snd.fst).prodMk
      (measurable_const.div winner_measurable.snd.fst)
  filter_upwards [arrival_ae,winner_ae,ae_no_matches gammaC hm] with x hx hw hbad
  rintro ⟨q,hk,hq,hs⟩
  have hu : q.u = 1 := by simpa only [hk,add_zero] using q.unit
  have he : a x = (q.b, 1 / q.w) := by
    simp [a, hw _ hq, report, hu, mul_div_cancel_left₀ _ q.pos.ne']
  apply hbad
  rw [he]
  exact ⟨one_div_pos.mpr q.pos, hx.strict (by decide : 1 < 2), hx.strict (by decide : 2 < 3),
    moment_eq hx hk hq hs⟩

theorem ae_inward_neg : ∀ᵐ x ∂stdExpSpace, ∀ q : Trial, q.k = 0 →
    Wins (limit (marks x)) (some q) → inward (marks x) q.w (q.w * q.b) < 0 := by
  filter_upwards [arrival_ae,ae_nonstationary] with x h he q hk hq
  exact lt_of_le_of_ne (inward_nonpos h hk hq) (fun hz ↦ he ⟨q,hk,hq,hz⟩)

end
end Asymptotics.GB2Edge
end
