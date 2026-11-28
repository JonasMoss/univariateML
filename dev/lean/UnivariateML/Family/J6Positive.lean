module

public import UnivariateML.Family.Transfers2
public import UnivariateML.Family.Transfers3
public import UnivariateML.Family.TransformedGamma
public import UnivariateML.Family.Weibull

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Filter Set
open scoped Topology

namespace UnivariateML

variable {n : ℕ}

private theorem j6_exists_iff {α : Type*} {l : α → ℝ} {D : Set α} {P : Prop}
    (hm : P → ∃! p, p ∈ D ∧ IsMaxOn l D p)
    (hu : ¬ P → ¬ BddAbove (l '' D)) :
    (∃ p ∈ D, IsMaxOn l D p) ↔ P := by
  refine ⟨?_, fun h ↦ (hm h).exists⟩
  rintro ⟨p, _, hp⟩
  by_contra h
  exact hu h ⟨l p, by rintro _ ⟨q, hq, rfl⟩; exact hp hq⟩

private theorem j6_unbounded_path {α : Type*} {l : α → ℝ} {D : Set α} {p : ℝ → α}
    (hd : ∀ᶠ t in atTop, p t ∈ D) (ht : Tendsto (l ∘ p) atTop atTop) :
    ¬ BddAbove (l '' D) := by
  rintro ⟨M, hM⟩
  obtain ⟨t, hD, hgt⟩ := (hd.and (ht.eventually_gt_atTop M)).exists
  exact hgt.not_ge (hM (mem_image_of_mem l hD))

private theorem j6_constant_of_not_nonconstant (hn : 0 < n) {x : Fin n → ℝ}
    (h : ¬ ∃ i j, x i ≠ x j) :
    x = fun _ ↦ x ⟨0, hn⟩ :=
  funext fun i ↦ not_ne_iff.mp fun hi ↦ h ⟨i, ⟨0, hn⟩, hi⟩

namespace Nakagami

/-- Atlas naka / all free / criterion. A finite maximum exists exactly on
nonconstant positive samples. -/
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p) ↔
      ∃ i j, x i ≠ x j :=
  j6_exists_iff (jointMLE hn hx) (joint_unbounded hn hx)

/-- Atlas naka / scale / criterion. A held second moment gives attainment
exactly when some squared observation differs from it. -/
theorem j6_heldScale_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {Ω : ℝ} (hΩ : 0 < Ω) :
    (∃ m ∈ Ioi 0, IsMaxOn (fun k ↦ logLik x k Ω) (Ioi 0) m) ↔
      ∃ i, squared x i ≠ Ω := by
  apply j6_exists_iff
  · intro h
    obtain ⟨⟨m, hm, hu⟩, he⟩ := heldScale hn hx hΩ h
    exact ⟨m, ⟨hm.1, (he m hm.1).mpr hm.2⟩,
      fun k hk ↦ hu k ⟨hk.1, (he k hk.1).mp hk.2⟩⟩
  · intro h
    exact j6_unbounded_path (p := id) (eventually_gt_atTop 0)
      (constant_unbounded hn hx hΩ (by simpa using h))

end Nakagami

namespace ParetoIII

/-- Atlas pareto3 / min / criterion. With the threshold held, a finite
maximum exists exactly when the positive excesses are nonconstant. -/
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∀ i, μ < x i) :
    (∃ p ∈ LogLogistic.domain, IsMaxOn (logLik x μ) LogLogistic.domain p) ↔
      ∃ i j, x i ≠ x j :=
  j6_exists_iff (jointMLE_iff hn hx).mpr (joint_unbounded hn hx)

/-- Atlas pareto3 / min+scale / criterion. Finite attainment holds
exactly when some excess differs from the held scale. -/
theorem j6_heldScale_criterion (hn : 0 < n) {x : Fin n → ℝ} {μ σ : ℝ}
    (hx : ∀ i, μ < x i) (hσ : 0 < σ) :
    (∃ γ ∈ Ioi 0, IsMaxOn (fun k ↦ logLik x μ (k, σ)) (Ioi 0) γ) ↔
      ∃ i, x i - μ ≠ σ :=
  j6_exists_iff (heldScale_unique_iff hn hx hσ).mpr
    (fun h ↦ heldScale_unbounded hn hσ (by simpa using h))

end ParetoIII

namespace NonstandardBeta

/-- Atlas nsbeta / max+min / criterion. In the open held interval, a
two-shape maximum exists exactly for nonconstant data. -/
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} {a b : ℝ} (hab : a < b)
    (hx : ∀ i, x i ∈ Ioo a b) :
    (∃ p ∈ Beta.domain, IsMaxOn (logLik x a b) Beta.domain p) ↔ ∃ i j, x i ≠ x j :=
  j6_exists_iff (jointMLE_iff hn hab hx).mpr (joint_unbounded hn hab hx)

end NonstandardBeta

namespace Weibull

/-- Atlas weibull / all free / criterion. A maximum exists exactly
for nonconstant positive data. -/
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply j6_exists_iff (jointMLE hn hx)
  intro h
  let c := x ⟨0, hn⟩
  have hc : 0 < c := hx _
  rw [j6_constant_of_not_nonconstant hn h]
  exact j6_unbounded_path (p := fun k ↦ (k, c))
    ((eventually_gt_atTop (0 : ℝ)).mono fun k hk ↦ ⟨hk, hc⟩)
    (constant_unbounded hn hc)

/-- Atlas weibull / scale / criterion. A maximum exists with scale held
exactly when some observation differs from the held value. -/
theorem j6_heldScale_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {lam : ℝ} (hl : 0 < lam) :
    (∃ k ∈ Ioi 0, IsMaxOn (fun t ↦ logLik x t lam) (Ioi 0) k) ↔ ∃ i, x i ≠ lam :=
  j6_exists_iff (heldScale hn hx hl) fun h ↦
    j6_unbounded_path (p := id) (eventually_gt_atTop 0)
      (heldScale_unbounded hn hl (by simpa using h))

end Weibull

namespace TransformedGamma

/-- Atlas trgamma / shape2 / criterion. At fixed power, finite attainment
holds exactly for nonconstant positive data. -/
theorem j6_heldPower_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {p : ℝ} (hp : 0 < p) :
    (∃ q ∈ Gamma.domain, IsMaxOn (fun r : ℝ × ℝ ↦ logLik x r.1 p r.2) Gamma.domain q) ↔
      ∃ i j, x i ≠ x j := by
  apply j6_exists_iff (fun h ↦ heldPower hn hx h hp)
  intro h
  let c := x ⟨0, hn⟩
  let y : Fin n → ℝ := fun _ ↦ c
  rw [j6_constant_of_not_nonconstant hn h]
  exact j6_unbounded_path (p := fun k ↦ (k, scale y k p))
    ((eventually_gt_atTop (0 : ℝ)).mono fun k hk ↦ ⟨hk, Real.exp_pos _⟩)
    (heldPower_constant_unbounded hn c hp)

/-- Atlas trgamma / shape1 / criterion. Holding the Gamma shape gives a
finite maximum exactly for nonconstant positive data. -/
theorem j6_heldShape_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {k : ℝ} (hk : 0 < k) :
    (∃ q ∈ Gamma.domain, IsMaxOn (fun r : ℝ × ℝ ↦ logLik x k r.1 r.2) Gamma.domain q) ↔
      ∃ i j, x i ≠ x j := by
  apply j6_exists_iff (fun h ↦ heldShape hn hx h hk)
  intro h
  let c := x ⟨0, hn⟩
  have hc : 0 < c := hx _
  rw [j6_constant_of_not_nonconstant hn h]
  exact j6_unbounded_path (p := fun p ↦ (p, c))
    ((eventually_gt_atTop (0 : ℝ)).mono fun p hp ↦ ⟨hp, hc⟩)
    (heldShape_constant_unbounded hn c k)

end TransformedGamma

end UnivariateML

end
