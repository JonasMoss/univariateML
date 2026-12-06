module

public import Asymptotics.Families.NIGNormalChartInverse
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology
namespace Asymptotics.NIGBoundaryHeldChart
open NIGNormalConeChart NIGNormalChartInverse

/-- The small root of the held-location constraint, including the case of
zero displacement. Unlike the large root, this joins the normal apex. -/
noncomputable def smallRoot (D v b : ℝ) :=
  2*D*b/(sqrt v+sqrt (v-4*D^2*b))

theorem smallRoot_relation {D v b : ℝ} (hv : 0<v)
    (hb : 0≤b) (hdisc : 0≤v-4*D^2*b) :
    D*((smallRoot D v b)^2+b)=sqrt v*smallRoot D v b := by
  let s := sqrt v
  let t := sqrt (v-4*D^2*b)
  have hs : 0<s := sqrt_pos.mpr hv
  have ht : 0≤t := sqrt_nonneg _
  have hst : 0<s+t := add_pos_of_pos_of_nonneg hs ht
  have hs2 : s^2=v := sq_sqrt hv.le
  have ht2 : t^2=v-4*D^2*b := sq_sqrt hdisc
  change D*((2*D*b/(s+t))^2+b)=s*(2*D*b/(s+t))
  field_simp [hst.ne']
  ring_nf
  nlinarith only [congrArg (fun x : ℝ ↦ x*D*b) hs2,
    congrArg (fun x : ℝ ↦ x*D*b) ht2]

/-- Positive finite-scale points of the held-location ray are realized
by genuine physical parameters, not just formal tangent directions. -/
theorem held_mu_small_root_onto (c v b μ : ℝ) (hv : 0<v) (hb : 0<b)
    (hdisc : 0≤v-4*(c-μ)^2*b) :
    ∃ α β δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      A α β δ γ=smallRoot (c-μ) v b ∧ B α δ γ=b :=
  held_location_chart_onto c v _ b μ hv hb (smallRoot_relation hv hb.le hdisc)

/-- Exact accessible doubly-held chart: the variance and B are free,
while the mean and A are determined. -/
theorem held_both_onto (β μ v b : ℝ) (hv : 0<v) (hb : 0<b) :
    ∃ α δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=μ+β*v/(1+β^2*v*b) ∧
      A α β δ γ=β*sqrt v*b ∧ B α δ γ=b := by
  apply doubly_held_chart_onto _ v _ b β μ hv hb rfl
  have hs := sq_sqrt hv.le
  have hp : 0<1+β^2*v*b := by positivity
  rw [add_sub_cancel_left]
  field_simp [hp.ne']
  rw [hs]
  ring

#print axioms smallRoot_relation
#print axioms held_mu_small_root_onto
#print axioms held_both_onto
end Asymptotics.NIGBoundaryHeldChart
end
