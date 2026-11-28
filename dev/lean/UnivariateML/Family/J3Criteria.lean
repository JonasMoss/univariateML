module

public import UnivariateML.Family.LocScaleInstances
public import UnivariateML.Family.LogLogistic
public import UnivariateML.Family.Kumaraswamy
public import UnivariateML.Family.Transfers
public import UnivariateML.Family.Transfers3
public import UnivariateML.Family.TransformedGamma
public import UnivariateML.Family.Weibull

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter

namespace UnivariateML.J3Criteria

variable {n : ℕ}

private theorem criterion {α : Type*} {f : α → ℝ} {D : Set α} {P : Prop}
    (yes : P → ∃! p, p ∈ D ∧ IsMaxOn f D p)
    (no : ¬ P → ¬ BddAbove (f '' D)) :
    (∃ p ∈ D, IsMaxOn f D p) ↔ P := by
  refine ⟨?_, fun h ↦ (yes h).exists⟩
  rintro ⟨p, _, hp⟩
  exact not_not.mp fun h ↦ no h ⟨f p, by
    rintro _ ⟨q, hq, rfl⟩
    exact hp hq⟩

private theorem constant_sample (hn : 0 < n) {x : Fin n → ℝ}
    (h : ¬ ∃ i j, x i ≠ x j) : x = fun _ ↦ x ⟨0, hn⟩ :=
  funext fun i ↦ not_ne_iff.mp fun hi ↦ h ⟨i, ⟨0, hn⟩, hi⟩

private theorem path_unbounded {α : Type*} {D : Set α} {f : α → ℝ}
    (p : ℝ → α) (hp : ∀ᶠ t in atTop, p t ∈ D)
    (hl : Tendsto (fun t ↦ f (p t)) atTop atTop) : ¬ BddAbove (f '' D) := by
  rintro ⟨M, hM⟩
  obtain ⟨t, ht, hgt⟩ := (hp.and (hl.eventually_gt_atTop M)).exists
  exact hgt.not_ge (hM ⟨p t, ht, rfl⟩)

/-- Atlas gumbel, all free, criterion: the joint fit attains exactly off constant data. -/
theorem gumbel (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p ∈ LocationScale.domain, IsMaxOn (LocationScale.logLik LocScaleInstances.gumbelLoss x) LocationScale.domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (LocScaleInstances.gumbel_existsUnique_mle)
  intro h
  rw [constant_sample hn h]
  exact LocationScale.not_bddAbove_logLik_constant LocScaleInstances.gumbelLoss hn (x ⟨0, hn⟩)

/-- Atlas llogis, all free, criterion: the joint fit attains exactly off constant data. -/
theorem loglogistic (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∃ p ∈ LogLogistic.domain, IsMaxOn (LogLogistic.logLik x) LogLogistic.domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (LogLogistic.jointMLE hx)
  intro h
  let c := x ⟨0, hn⟩
  have hc := hx ⟨0, hn⟩
  rw [constant_sample hn h]
  exact LogLogistic.constant_unbounded hn hc

/-- Atlas kumar, all free, criterion: the joint fit attains exactly off constant data. -/
theorem kumaraswamy (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, x i ∈ Ioo 0 1) :
    (∃ p ∈ Kumaraswamy.domain, IsMaxOn (fun q ↦ Kumaraswamy.logLik x q.1 q.2) Kumaraswamy.domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (Kumaraswamy.existsUnique_joint hn hx)
  intro h
  let c := x ⟨0, hn⟩
  have hc := hx ⟨0, hn⟩
  rw [constant_sample hn h]
  exact Kumaraswamy.constant_unbounded hn hc

/-- Atlas invgamma, all free, criterion: the joint fit attains exactly off constant data. -/
theorem inverse_gamma (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∃ p ∈ Gamma.domain, IsMaxOn (fun q ↦ Transfer.InvGamma.logLik x q.1 q.2) Gamma.domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (Transfer.InvGamma.jointMLE hn hx)
  intro h
  let c := x ⟨0, hn⟩
  have hc := hx ⟨0, hn⟩
  rw [constant_sample hn h]
  apply path_unbounded (fun t ↦ (t, t / c⁻¹)) ?_ (Transfer.InvGamma.constant_unbounded hn hc)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact ⟨ht, div_pos ht (inv_pos.mpr hc)⟩

/-- Atlas invweibull, all free, criterion: the joint fit attains exactly off constant data. -/
theorem inverse_weibull (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∃ p ∈ Weibull.domain, IsMaxOn (fun q ↦ Weibull.Inverse.logLik x q.1 q.2) Weibull.domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (Weibull.Inverse.jointMLE hn hx)
  intro h
  let c := x ⟨0, hn⟩
  have hc := hx ⟨0, hn⟩
  rw [constant_sample hn h]
  apply path_unbounded (fun t ↦ (t, c)) ?_ (Weibull.Inverse.constant_unbounded hn hc)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact ⟨ht, hc⟩

/-- Atlas pareto3, min, criterion: the joint fit attains exactly off constant positive excesses. -/
theorem pareto_iii (hn : 0 < n) (x : Fin n → ℝ) {μ : ℝ} (hx : ∀ i, μ < x i) :
    (∃ p ∈ LogLogistic.domain,
      IsMaxOn (ParetoIII.logLik x μ) LogLogistic.domain p) ↔ ∃ i j, x i ≠ x j :=
  criterion (ParetoIII.jointMLE_iff hn hx).mpr (ParetoIII.joint_unbounded hn hx)

/-- Atlas llogis, scale, criterion: a shape fit attains exactly off data equal to held scale. -/
theorem loglogistic_held_scale (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {α : ℝ} (ha : 0 < α) :
    (∃ β ∈ Ioi (0 : ℝ), IsMaxOn (fun b ↦ LogLogistic.logLik x (b, α)) (Ioi 0) β) ↔
      ∃ i, x i ≠ α := by
  apply criterion (LogLogistic.heldScale_unique hn hx ha)
  intro h
  have hx' : x = fun _ ↦ α := funext fun i ↦ not_ne_iff.mp fun hi ↦ h ⟨i, hi⟩
  rw [hx']
  exact LogLogistic.heldScale_unbounded hn ha

/-- Atlas invweibull, scale, criterion: a shape fit attains exactly off data equal to held scale. -/
theorem inverse_weibull_held_scale (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {α : ℝ} (ha : 0 < α) :
    (∃ β ∈ Ioi (0 : ℝ), IsMaxOn (fun b ↦ Weibull.Inverse.logLik x b α) (Ioi 0) β) ↔
      ∃ i, x i ≠ α := by
  apply criterion (Weibull.Inverse.heldScale hn hx ha)
  intro h
  apply path_unbounded id (eventually_gt_atTop (0 : ℝ))
  exact Weibull.Inverse.heldScale_unbounded hn ha (fun i ↦ not_ne_iff.mp fun hi ↦ h ⟨i, hi⟩)

/-- Atlas invtrgamma, shape1, criterion: with positive shape held, only constants fail. -/
theorem inverse_transformed_gamma_shape (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {k : ℝ} (hk : 0 < k) :
    (∃ p ∈ Gamma.domain,
      IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x k q.1 q.2) Gamma.domain p) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (fun h ↦ InverseTransformedGamma.heldShape hn hx h hk)
  intro h
  let c := x ⟨0, hn⟩
  have hc := hx ⟨0, hn⟩
  rw [constant_sample hn h]
  apply path_unbounded (fun t ↦ (t, c)) ?_
    (InverseTransformedGamma.heldShape_constant_unbounded hn c k)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact ⟨ht, hc⟩

/-- Atlas invtrgamma, shape2, criterion: with positive power held, only constants fail. -/
theorem inverse_transformed_gamma_power (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {p : ℝ} (hp : 0 < p) :
    (∃ a ∈ Gamma.domain,
      IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x q.1 p q.2) Gamma.domain a) ↔
      ∃ i j, x i ≠ x j := by
  apply criterion (fun h ↦ InverseTransformedGamma.heldPower hn hx h hp)
  intro h
  let c := x ⟨0, hn⟩
  rw [constant_sample hn h]
  apply path_unbounded
    (fun t ↦ (t, (TransformedGamma.scale (fun _ : Fin n ↦ c⁻¹) t p)⁻¹)) ?_
    (InverseTransformedGamma.heldPower_constant_unbounded hn c hp)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact ⟨ht, inv_pos.mpr (Real.exp_pos _)⟩

end UnivariateML.J3Criteria

end
