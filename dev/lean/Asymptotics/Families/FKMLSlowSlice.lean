module

public import Asymptotics.Families.FKMLMixedHeld
public import Asymptotics.Families.FKMLSlowBasic
public import Asymptotics.Families.FKMLSlowWindow
import all Asymptotics.Families.FKMLMixedHeld
import all Asymptotics.Families.FKMLCollapse
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Oriented likelihood and coordinates for the slow FKML shape

## Deviations
Issue #114. The scalar step changes only the shape opposite the fast
endpoint. Reflection of the likelihood applies to all admissible trials.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {a b : Option ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem slow_move (d : Bool) (_hq : q ∈ domain) (z : Chart)
    (hz : z ∈ domain ∩ holds (some q.1.1) (some q.1.2) a b)
    (ht : side d a b = some (orient d q).2.1) :
    move (orient d q) (((orient d z).2.2 - (orient d q).2.2) • slowAxis) = orient d z := by
  have hm : z.1 = q.1 := Prod.ext hz.2.1.1 hz.2.1.2
  have he : (orient d z).1 = (orient d q).1 := by cases d <;> simp [orient, hm]
  have hs : (orient d z).2.1 ∈ allowed (side d a b) := ((fixed_holds d).mpr hz.2).2.1
  rw [ht] at hs
  change (orient d z).2.1 = (orient d q).2.1 at hs
  apply Prod.ext
  · simp [move, slowAxis, he]
  apply Prod.ext <;> simp [move, slowAxis, hs]

theorem orient_density (d : Bool) (q : Chart) {z : Chart} (hz : z ∈ domain) (u : ℝ) :
    density (physical (orient d q) (mark d u)) (orient d z) = density (physical q u) z := by
  rw [orient_physical]
  cases d
  · rfl
  exact Collapse.reflect_density z hz _

theorem slow_density (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain) {w : Ω}
    (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1) (z : Chart) (hz : z ∈ domain)
    {h : ScoreSpace} (he : move (orient d q) h = orient d z) (i : ℕ) :
    density (physical (orient d q) ((fromSide s d).obs i w)) (move (orient d q) h) =
      density ((observed s hq).obs i w) z := by
  rw [he, fromSide_obs s d hw i]
  exact orient_density d q hz _

theorem slow_total (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain) {w : Ω}
    (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1) (z : Chart) (hz : z ∈ domain)
    {h : ScoreSpace} (he : move (orient d q) h = orient d z) {n : ℕ}
    (hp : ∀ i < n, 0 < density ((observed s hq).obs i w) z) :
    extendedTotal (observed s hq) logE n w z =
      ((∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) h : ℝ) : EReal) := by
  rw [total_real _ _ _ _ hp]
  simp only [logAt, slow_density s d hq hw z hz he]

theorem slow_slice (d : Bool) (q z : Chart) (a b : Option ℝ) (n : ℕ) :
    slice (fixed d (some q.1.2) a b) (orient d q) (orient d z) n =
    (√(n : ℝ) * ((orient d z).2.2 - (orient d q).2.2)) •
      (EuclideanSpace.single 2 1 : V) := by
  ext i
  fin_cases i <;> simp [slice, fixed, free]

theorem slow_slice_norm (d : Bool) (q z : Chart) (a b : Option ℝ) (n : ℕ) :
    ‖slice (fixed d (some q.1.2) a b) (orient d q) (orient d z) n‖ =
      √(n : ℝ) * |(orient d z).2.2 - (orient d q).2.2| := by
  simp [slow_slice, norm_smul, abs_of_nonneg (sqrt_nonneg _)]

end Asymptotics.FKMLMixed
