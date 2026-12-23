module

public import Asymptotics.Families.FKMLJointLimit
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape stationarity under a restriction on the FKML shapes

A feasible line of shapes leaves both endpoints fixed. Differentiating
the local likelihood along the line gives a vanishing directional score.

## Deviations
The constraint need only contain the true shapes and the tested line.
-/

@[expose] public section
noncomputable section
open MeasureTheory Filter Topology Set RealInnerProductSpace Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem stationary_at (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (C : Set (ℝ × ℝ)) (hc : (t, r) ∈ C) {S : Set Chart} (hS : RegularChart t r S)
    {q : Chart} {n : ℕ} {w : Ω} (hq : q ∈ S)
    (hmax : IsMaxOn (likelihood s t r n w) (S ∩ {z | z.2 ∈ C}) q)
    (v : ℝ × ℝ) (hv : ∀ y : ℝ, q.2 + y • v ∈ C) :
    ⟪vec (∑ j ∈ Finset.range n, fittedScore t r q (s.obs j w)),vec v⟫ = 0 := by
  let a := fun y : ℝ ↦ (q.1, q.2 + y • v)
  have ha : ContinuousAt a 0 := by unfold a; fun_prop
  have h0 : a 0 = q := by simp [a]
  have hf := supported ht hr s (hmax (show truth t r ∈ S ∩ {z | z.2 ∈ C} from ⟨hS.mem,hc⟩))
  have he := local_log s a ha (n := n) (w := w) (t := t) (r := r) (by rwa [h0])
  have hm : IsLocalMax (fun y : ℝ ↦ ∑ j ∈ Finset.range n,
      endpointLog (q.2.1+y*v.1) (q.2.2+y*v.2) (spanUnits t r q)
        (distance t r (s.obs j w) q) 0) 0 := by
    have hmem := ha.eventually (hS.opened.eventually_mem (show a 0 ∈ S by rwa [h0]))
    filter_upwards [he,hmem] with y hy hs
    have h : likelihood s t r n w (a y) ≤ likelihood s t r n w (a 0) := by
      rw [h0]
      exact hmax (show a y ∈ S ∩ {z | z.2 ∈ C} from ⟨hs,hv y⟩)
    rw [hy, he.self_of_nhds, EReal.coe_le_coe_iff] at h
    exact h
  obtain ⟨ha',hb'⟩ := hS.shapes _ hq
  have hsum : ∑ j ∈ Finset.range n, project v (fittedScore t r q (s.obs j w)) = 0 := by
    apply hm.hasDerivAt_eq_zero
    apply HasDerivAt.fun_sum
    intro i hi
    have hd := hf i (Finset.mem_range.mp hi)
    have hL := hd.1.trans hd.2
    obtain ⟨hp,hp'⟩ := trial_eq ha' hb' hL hd
    exact log_deriv ha' hb' hL hd hp hp' v
  simpa [project,vec,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,Prod.fst_sum,
    Prod.snd_sum,Finset.sum_add_distrib,← Finset.mul_sum] using hsum

theorem stationary [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (C : Set (ℝ × ℝ)) (hc : (t, r) ∈ C) {S : Set Chart} (hS : RegularChart t r S)
    (Q : ℕ → Ω → Chart)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (likelihood s t r i.1 i.2) (S ∩ {q | q.2 ∈ C}) (Q i.1 i.2)) :
    ∀ᶠ i in highProbability P, ∀ v : ℝ × ℝ, (∀ y : ℝ, (Q i.1 i.2).2 + y • v ∈ C) →
      ⟪vec (∑ j ∈ Finset.range i.1, fittedScore t r (Q i.1 i.2) (s.obs j i.2)),vec v⟫ = 0 := by
  filter_upwards [hmax] with i hi
  exact stationary_at s (by linarith [ht.1]) (by linarith [hr.1]) C hc hS hi.1.1 hi.2

end Asymptotics.FKMLProfile
