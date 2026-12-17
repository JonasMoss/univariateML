module

public import Asymptotics.Families.GB2NormalQuadraticFit
public import Asymptotics.Families.GB2NormalScore
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # From GB2 likelihood comparisons to the joint law

Remove strips about the cubic and quartic score hyperplanes before
choosing the comparison tolerance. Outside those strips the deterministic
comparison forces exact agreement of the branch indicators. Neither
uniqueness nor a tie convention enters the argument.

## Deviations

For each fixed tolerance the two trial comparisons, the error bounds at
the fit and projected trial, the relative error bound for moving to the
face and the fitted normal value approximation must hold with probability
tending to one. Applying this to GB2 still requires likelihood analysis.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GB2NormalScore
open GB2NormalQuadratic EMGNormalMoments Face

/-- The criterion is twice the local log likelihood ratio. The baseline
is the corresponding value for the fitted lognormal. -/
def Compared (z : V) (y : Report) (d : ℝ) : Prop :=
  ∃ (L : Chart → ℝ) (u v x h b : ℝ), Comparison z L u v x h d d ∧
    |b - objective z (normalFit z)| ≤ d ∧
    y = ((u,v,x,h), L (u,v,x,h) - b, L (u,v,x,h), flags (component x h))

theorem Compared.bound {z : V} {y : Report} {d ε : ℝ}
    (hy : Compared z y d) (he : 0 < ε) (hd : 2 * d < ε) (hd' : 18 * d < ε ^ 2)
    (hx : 18 * d < (z 2) ^ 2) (hh : 18 * d < (z 3) ^ 2) (hh' : d < |z 3|) :
    ‖y - result z‖ < ε := by
  obtain ⟨L,u,v,x,h,b,c,hb,rfl⟩ := hy
  have ho := c.orientation (by unfold signed; linarith only [hx,sq_nonneg (z 2)])
  have hi := c.interior (by linarith only [hh,sq_nonneg (z 3)])
    (by linarith only [hh',abs_nonneg (z 3)])
  have hw : component x h = winner z := by
    simp only [component, winner_eq, hi, ho.1, ho.2]
  simp only [result, fit, Prod.norm_def, Prod.fst_sub, Prod.snd_sub, Real.norm_eq_abs,
    max_lt_iff, hw, sub_self, norm_zero]
  refine ⟨⟨?_,?_,?_,?_⟩, (c.relative hb).trans_lt (by linarith only [hd]),
    c.value.trans_lt (by linarith only [he,hd]), he⟩
  all_goals
    apply lt_of_pow_lt_pow_left₀ 2 he.le
    rw [sq_abs]
    linarith only [c.close, hd', sq_nonneg (u - (z 0 - signed z)),
      sq_nonneg (v - (z 1/2 - height z/2)), sq_nonneg (x - signed z), sq_nonneg (h - height z)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

/-- The comparison error is chosen after controlling the score strips.
The witnesses in the comparison need not be measurable. -/
theorem likelihood_limit (s : IIDSample P N) (Y : ℕ → Ω → Report)
    (hm : ∀ n, AEMeasurable (Y n) P)
    (hc : ∀ d : ℝ, 0 < d → ∀ᶠ w in highProbability P,
      Compared (normalizedScore s score w.1 w.2) (Y w.1 w.2) d) :
    TendstoInDistribution Y atTop result (fun _ => P) law := by
  apply transfer s Y hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h => .of_forall fun _ => h.trans_le bot_le, ?_⟩
  intro η hη
  have hd := ENNReal.half_pos hη.ne'
  have hq := ENNReal.half_pos hd.ne'
  obtain ⟨a,ha,hA⟩ := cubic_strip s hq
  obtain ⟨b,hb,hB⟩ := quartic_strip s hq
  let d := min (min (ε/3) (ε^2/20)) (min (a^2/18) (min (b^2/18) b))
  have hp : 0 < d := by unfold d; positivity
  have hdle : d ≤ min (min (ε/3) (ε^2/20)) (min (a^2/18) (min (b^2/18) b)) := le_rfl
  simp only [le_min_iff] at hdle
  obtain ⟨⟨de,de'⟩,da,db,db'⟩ := hdle
  have hG := highProbability_iff.mp (hc d hp)
  filter_upwards [hA,hB,hG.eventually (gt_mem_nhds hd)] with n hs ht hg
  have hs' := ENNReal.add_lt_add (ENNReal.add_lt_add hs ht) hg
  rw [ENNReal.add_halves, ENNReal.add_halves] at hs'
  refine (measure_mono ?_).trans_lt ((measure_union_le _ _).trans_lt
    ((add_le_add_left (measure_union_le _ _) _).trans_lt hs'))
  intro ω hw
  by_contra he
  have hopt := not_not.mp (not_or.mp he).2
  obtain ⟨hx,hh⟩ := not_or.mp (not_or.mp he).1
  have hx' : a < |normalizedScore s score n ω 2| := by
    rw [at_coordinate]
    exact lt_of_not_ge hx
  have hh' : b < |normalizedScore s score n ω 3| := by
    rw [at_coordinate]
    exact lt_of_not_ge hh
  simp only [sub_zero, Set.mem_ofPred_eq] at hw
  apply not_lt_of_ge hw
  apply Compared.bound hopt hε (by linarith only [de,hε]) (by linarith only [de',sq_pos_of_pos hε])
  · have h := pow_lt_pow_left₀ hx' ha.le (by decide : (2:ℕ) ≠ 0)
    rw [sq_abs] at h
    linarith only [da,h]
  · have h := pow_lt_pow_left₀ hh' hb.le (by decide : (2:ℕ) ≠ 0)
    rw [sq_abs] at h
    linarith only [db,h]
  · exact db'.trans_lt hh'

end Asymptotics.GB2NormalScore
