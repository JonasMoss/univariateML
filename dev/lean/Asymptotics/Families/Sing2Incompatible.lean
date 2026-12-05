module

public import Asymptotics.Basic.Model
public import UnivariateML.Family.NIG2Escape
public import UnivariateML.Family.Shape2GEV
import Mathlib.Topology.Algebra.Order.Field

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.Sing2Incompatible

/-- A held finite tilt cannot approach the zero-scale positive-side-scale
IG corner (including rate zero). -/
theorem held_tilt_no_levy (u : ℕ → UnivariateML.NIG2Escape.Param) (b h : ℝ)
    (hh : 0 < h) (hb : ∀ n, (u n).2.1 = b)
    (hd : Tendsto (fun n ↦ (u n).2.2.1) atTop (𝓝 0))
    (hs : Tendsto (fun n ↦ (u n).1*(u n).2.2.1^2) atTop (𝓝 h))
    (hr : Tendsto (fun n ↦ (u n).1-|(u n).2.1|) atTop (𝓝 0)) : False := by
  have ha : Tendsto (fun n ↦ (u n).1) atTop (𝓝 |b|) := by
    simpa only [hb,sub_add_cancel,zero_add] using hr.add (tendsto_const_nhds (x:=|b|))
  have hz : Tendsto (fun n ↦ (u n).1*(u n).2.2.1^2) atTop (𝓝 0) := by
    simpa using ha.mul (hd.pow 2)
  exact hh.ne' (tendsto_nhds_unique hs hz)

/-- Any dominated truth has zero probability of even a single observation
at the held minimum, hence cannot generate the half-contact trace. -/
theorem gev_no_held_contact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (hv : ν ≪ volume) (s : IIDSample P ν) (m : ℝ) :
    ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≠ m := by
  apply ae_all_iff.mpr
  intro i
  apply ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ x ≠ m) by fun_prop)).mpr
  rw [ae_iff]
  simpa using hv (show volume ({m} : Set ℝ) = 0 by simp)

end Asymptotics.Sing2Incompatible
end
