module

public import Asymptotics.Families.FKMLUniqueScoreAffine
import Asymptotics.Families.FKMLUniqueRigid
import Asymptotics.Families.TukeyUniqueRigid
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Local identification from spatial log scores

An interval of equal scores determines the FKML parameters up to the
uniform exception. The diagonal case with a common shape above one
has a separate uniform exception at shape two.
-/

public section
open Filter Topology Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

namespace Asymptotics.FKMLUnique

variable {q r : Chart} {x a : ℝ}

private theorem same_chart {u : ℝ} (hs : q.1.2 = r.1.2) (hp : q.2 = r.2)
    (he : physical q u = physical r u) : q = r := by
  rw [physical, physical, hs, hp] at he
  exact Prod.ext (Prod.ext (add_right_cancel he) hs) hp

theorem identify_low (hq : q.2.1 ≤ 1 ∧ q.2.2 ≤ 1) (hr : r.2.1 ≤ 1 ∧ r.2.2 ≤ 1)
    (hi : (q, x) ∈ inside) (hj : (r, x) ∈ inside)
    (he : ∀ᶠ y in 𝓝 x, score (q, y) = score (r, y)) :
    q = r ∨ (q.2 = (1, 1) ∧ r.2 = (1, 1)) := by
  obtain ⟨u, c, e, hu, hv, hc, hmatch, hd⟩ := score_affine hi hj he
  rcases affine_rigid hq.1 hq.2 hr.1 hr.2 hc hi.1 hj.1 hu hv hd with
    ⟨ha, hb, hA, hB⟩ | ⟨rfl, rfl, hs, ha, hb⟩
  · exact .inr ⟨Prod.ext ha hb, Prod.ext hA hB⟩
  · rw [one_mul, add_zero] at hmatch
    exact .inl (same_chart hs (Prod.ext ha hb) hmatch)

theorem identify_high (ha : 1 < a) (hq : q.2 = (a, a)) (hr : r.2 = (a, a))
    (hi : (q, x) ∈ inside) (hj : (r, x) ∈ inside)
    (he : ∀ᶠ y in 𝓝 x, score (q, y) = score (r, y)) :
    q = r ∨ a = 2 := by
  by_cases ht : a = 2
  · exact .inr ht
  obtain ⟨u, c, e, hu, hv, hc, hmatch, hd⟩ := score_affine hi hj he
  rw [hq, hr] at hd
  obtain ⟨rfl, rfl, hs⟩ := TukeyUnique.affine_rigid ha ht hi.1 hj.1 hc hu hv hd
  rw [one_mul, add_zero] at hmatch
  exact .inl (same_chart hs (hq.trans hr.symm) hmatch)

end Asymptotics.FKMLUnique
