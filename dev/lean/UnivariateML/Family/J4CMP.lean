module

public import UnivariateML.Family.HeldSweepCMP

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Fixed-rate CMP Bernoulli limit and strict supremum. -/

@[expose] public section

namespace UnivariateML.J4CMP

open Set Filter Real
open scoped Topology

/-- Atlas cmp / lambda / failure. The Bernoulli height is
strictly unattained and is approached at infinite dispersion. -/
theorem held_rate {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) {r : ℝ} (hr : 0 < r) :
    let D := {ν : ℝ | (r, ν) ∈ CMP.rateDomain}
    let b := ∏ i, r ^ x i / (1 + r)
    Tendsto (fun ν ↦ CMP.likelihood x r ν) atTop (𝓝 b) ∧
    IsLUB (CMP.likelihood x r '' D) b ∧ ∀ ν ∈ D, CMP.likelihood x r ν < b := by
  refine ⟨?_, HeldSweepCMP.held_rate_binary_supremum hn x hx hr⟩
  simpa only [hx, ite_true] using HeldSweepCMP.held_rate_bernoulli_path x hr

end UnivariateML.J4CMP
end
