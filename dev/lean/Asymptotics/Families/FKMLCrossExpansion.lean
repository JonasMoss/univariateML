module

public import Asymptotics.Families.FKMLHeldSharp
import all Asymptotics.Families.FKMLJointMixed
import all Asymptotics.Families.FKMLJointAssembly
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape score expansion with one or more constrained endpoints

The mixed score error only uses the tightness of the scaled displacement
and reciprocal gap bounds. These conditions also allow a fixed endpoint.

## Deviations
Chart convergence, endpoint tightness and both weight bounds are hypotheses.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLJoint
namespace Asymptotics.FKMLCross

variable {t r K L : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart}
    (hc : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (htight : BoundedInProbability P (report t r Q))
    (hK : 0 < K) (hL : 0 < L)
    (hleft : ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ inside (s.obs j i.2)) i.1 (toChart t r (Q i.1 i.2)).1.1 ∧
      (∑ j ∈ Finset.range i.1, Mixed.weight (gap t r (inside (s.obs j i.2)))
        (toChart t r (Q i.1 i.2)).1.1) ≤ K * i.1)
    (hright : ∀ᶠ i in highProbability P,
      Interior r t (fun j ↦ 1 - inside (s.obs j i.2)) i.1 (toChart t r (Q i.1 i.2)).1.2 ∧
      (∑ j ∈ Finset.range i.1, Mixed.weight (gap r t (1 - inside (s.obs j i.2)))
        (toChart t r (Q i.1 i.2)).1.2) ≤ L * i.1)

include ht hr hc htight hK hL hleft hright

private theorem mixed_small (hb : MixedBound t r) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ x ∈ Icc (0:ℝ) 1,
      let q := shapePath t r (toChart t r (Q i.1 i.2)) x
      ‖(√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r q (s.obs j i.2)) -
        (√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r ((0,0),q.2)
          (s.obs j i.2))‖ ≤ ε := by
  obtain ⟨C,hC,U,hU,hbound⟩ := hb
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp hU
  let Z := fun n w ↦ toChart t r (Q n w)
  apply highProbability_of_bounded htight
  intro R hR
  have he := ((Mixed.rate_zero ht.1 K L).add (Mixed.rate_zero hr.1 K L)).const_mul (C*R*(1+K+L))
  rw [zero_add,mul_zero] at he
  filter_upwards [hleft,hright,hc.eventually (Metric.ball_mem_nhds _ (lt_min ha zero_lt_one)),
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (he.eventually (gt_mem_nhds hε))] with i hi hj hq hn hi'
  intro hR' x hx
  let q := Z i.1 i.2
  have hq' : dist q (truth t r) < min a 1 := Metric.mem_ball.mp hq
  have hpath := hsub (Metric.mem_ball.mpr ((Mixed.path_dist t r q hx).trans_lt
    (lt_min_iff.mp hq').1))
  have hsmall := (lt_min_iff.mp hq').2.le
  rw [dist_eq_norm] at hsmall
  have h1 : |q.1.1| ≤ 1 := le_trans (by simp [truth,Prod.norm_def,Real.norm_eq_abs]) hsmall
  have h2 : |q.1.2| ≤ 1 := le_trans (by simp [truth,Prod.norm_def,Real.norm_eq_abs]) hsmall
  rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hR'
  intro z
  refine le_trans (Mixed.estimate (p:=fun j ↦ s.obs j i.2) (f:=fun j ↦ fittedScore t r z
    (s.obs j i.2)) (g:=fun j ↦ fittedScore t r ((0,0),z.2) (s.obs j i.2))
    ht hr hK hL hC (Nat.cast_pos.mpr hn) h1 h2 hi.1 hj.1 hi.2 hj.2 hR'.1 hR'.2 ?_) hi'.le
  intro j hj'
  exact hbound _ hpath _ (hi.1 j hj').2 (hj.1 j hj').2

open Assembly

theorem expansion : ScoreExpansion s t r Q := by
  have hH := hessian_control s ht hr (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info ht hr)
  intro ε hε
  obtain ⟨δ,hδ,hcontrol⟩ := hH ε hε
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hf : (Frac ×ˢ Frac : Set Pair) ∈ 𝓝 (t,r) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨ht,hr⟩
  obtain ⟨d,hd,hsub⟩ := Metric.mem_nhds_iff.mp hf
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr
      (ae_restrict_mem measurableSet_Ioo)
  filter_upwards [mixed_small s ht hr hc htight hK hL hleft hright (mixed_bound ht hr) ε hε,
    hcontrol,hp,
    highProbability_atTop P (eventually_gt_atTop 0),
    hc.eventually (Metric.ball_mem_nhds _ (lt_min hd hδ))] with i hmixed hH' hp' hn hq
  intro x hx
  let q := toChart t r (Q i.1 i.2)
  let v := q.2 - (t,r)
  have hc' (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      (line t r v y).1 ∈ Frac ∧ (line t r v y).2 ∈ Frac ∧ ∀ u : Pair, ‖u‖ ≤ 1 →
        ‖variation s t r (line t r v y).1 (line t r v y).2 i.1 i.2 u‖ ≤ ε := by
    have hh := (Mixed.path_dist t r q hy).trans_lt (Metric.mem_ball.mp hq)
    rw [Prod.dist_eq] at hh
    have he : dist (line t r v y) (t,r) < min d δ := (le_max_right _ _).trans_lt hh
    have hz := hsub (Metric.mem_ball.mpr (lt_min_iff.mp he).1)
    exact ⟨hz.1,hz.2,hH' _ _ (lt_min_iff.mp he).2⟩
  have hu := Assembly.path_bound s ht0 hr0 (Nat.cast_pos.mpr hn) hε hp' hc' hx
  rw [mul_add,mul_one]
  have hsum := add_le_add (hmixed x hx) hu
  rw [← dist_eq_norm,← dist_eq_norm] at hsum
  rw [← dist_eq_norm]
  exact (dist_triangle _ _ _).trans hsum

end Asymptotics.FKMLCross
