module

public import Asymptotics.Families.Rate2EndpointCriterion

set_option linter.style.header false

/-! # Exact half-face selection for SGED with the mean held

At fixed opposite temperature q, write the objective as D(z,p) minus
the left penalty times a nonnegative coefficient. Here z is the common
displacement in the mean-adjusted chart and p is the left temperature.
The two hard-face comparisons distinguish a binding first mark from
strict slack. Reflection interchanges the two sides.

## Deviations

These deterministic results require the indicated derivative bounds on D.
The binding argument requires the unweighted left penalty below one half
and a feasible hard comparison at the first mark. The bounds and the
localization of the maximizing fit are separate probabilistic steps.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFreeHeld

variable {n : ℕ} {Y : Fin n → ℝ} {q z p l : ℝ}

/-- Unweighted sum on the potentially hard side. The hard constraint is
checked separately when p = 0. The width l is 1 + 2z/n. -/
noncomputable def penalty (Y : Fin n → ℝ) (q z p l : ℝ) : ℝ :=
  if p = 0 then 0 else
    ∑ i, (max (1 - (Y i + z) / ((n / (p + q)) * (p * l))) 0) ^ ((n : ℝ) / (p + q))

theorem penalty_nonneg : 0 ≤ penalty Y q z p l := by
  unfold penalty
  split
  · exact le_rfl
  · exact Finset.sum_nonneg fun _ _ ↦ Real.rpow_nonneg (le_max_right _ _) _

/-- A single mark within half a normalized temperature of contact costs
at least one half, uniformly over the fitted exponent. -/
theorem clearance (hp : 0 < p) (hl : 0 < l) (hv : 1 ≤ (n : ℝ) / (p + q))
    (hs : penalty Y q z p l < 1 / 2) (i : Fin n) : p * l / 2 < Y i + z := by
  let v := (n : ℝ) / (p + q)
  have h : 0 < v := zero_lt_one.trans_le hv
  rw [penalty, ite_eq_right hp.ne'] at hs
  have hb := Finset.single_le_sum (f := fun j ↦
    (max (1 - (Y j + z) / (v * (p * l))) 0) ^ v)
    (fun j _ ↦ Real.rpow_nonneg (le_max_right _ _) _) (Finset.mem_univ i)
  by_contra! hsmall
  let u := (Y i + z) / (v * (p * l))
  have hu : v * u ≤ 1 / 2 := by
    unfold u
    rw [mul_comm v (p * l), ← div_div, mul_div_cancel₀ _ h.ne']
    exact (div_le_iff₀ (mul_pos hp hl)).mpr (by linarith)
  have hu' : -1 ≤ -u := by
    have : v * u ≤ v * 1 := by linarith only [hu, show 1 ≤ v from hv]
    linarith only [(mul_le_mul_iff_right₀ h).mp this]
  have hpow := one_add_mul_self_le_rpow_one_add hu' hv
  rw [← sub_eq_add_neg, mul_neg] at hpow
  have hbase : 0 ≤ 1-u := by linarith only [hu']
  rw [max_eq_left hbase] at hb
  exact (not_lt_of_ge (le_trans (show 1 / 2 ≤ 1 + -(v * u) by linarith only [hu])
    (hpow.trans hb))) hs

private theorem change_le {f : ℝ → ℝ} {a b k : ℝ} (hab : a ≤ b)
    (hd : ∀ x ∈ Icc a b, DifferentiableAt ℝ f x)
    (hb : ∀ x ∈ Ioo a b, deriv f x ≤ k) :
    f b - f a ≤ k * (b - a) := by
  rcases hab.eq_or_lt with rfl | h
  · simp
  obtain ⟨x,hx,he⟩ := exists_deriv_eq_slope f h
    (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ (hd x (Ioo_subset_Icc_self hx)).differentiableWithinAt)
  exact (div_le_iff₀ (sub_pos.mpr h)).mp (he ▸ hb x hx : (f b - f a) / (b - a) ≤ k)

variable {D : ℝ → ℝ → ℝ} {K a b : ℝ}

/-- Binding comparison. The gain from reducing z to contact dominates
the cost of dropping p. In particular the fitted z is *exactly* the
contact displacement, including when both temperatures approach zero. -/
theorem binding (i : Fin n) (hp : 0 ≤ p) (hl : 0 < l)
    (hv : 1 ≤ (n : ℝ) / (p + q)) (hs : penalty Y q z p l < 1 / 2)
    (hfeas : p = 0 → -Y i ≤ z) (hk : 0 ≤ K)
    (hwin : D (-Y i) 0 ≤ D z p - K * penalty Y q z p l)
    (ha : 0 < a) (hb : b ≤ a * (l / 2))
    (hz : ∀ x ∈ Icc (-Y i) z, DifferentiableAt ℝ (fun u ↦ D u 0) x)
    (hz' : ∀ x ∈ Ioo (-Y i) z, deriv (fun u ↦ D u 0) x ≤ -a)
    (hd : ∀ x ∈ Icc 0 p, DifferentiableAt ℝ (D z) x)
    (hd' : ∀ x ∈ Ioo 0 p, deriv (D z) x ≤ b) :
    p = 0 ∧ z = -Y i := by
  have hle := hwin.trans (sub_le_self _ (mul_nonneg hk penalty_nonneg))
  have hgap : 0 < p → p * l / 2 < Y i + z := fun h ↦ clearance h hl hv hs i
  have hbound : -Y i ≤ z := by
    rcases hp.eq_or_lt with h | h
    · exact hfeas h.symm
    · linarith only [hgap h, mul_pos h hl]
  have h₁ : D z 0 - D (-Y i) 0 ≤ -a * (z - -Y i) := change_le hbound hz hz'
  have h₂ := change_le hp hd hd'
  have h₃ : z - -Y i ≤ p * l / 2 := by
    apply le_of_mul_le_mul_left _ ha
    linarith only [h₁, h₂, hle, mul_le_mul_of_nonneg_right hb hp]
  have he : p = 0 := by
    by_contra h
    linarith only [hgap (lt_of_le_of_ne hp (Ne.symm h)), h₃]
  exact ⟨he, by rw [he] at h₃; linarith only [h₃, hbound]⟩

/-- In the slack case, a negative derivative excludes every positive
temperature in the comparison interval. -/
theorem slack_negative (hp : 0 ≤ p) (hk : 0 ≤ K)
    (hwin : D z 0 ≤ D z p - K * penalty Y q z p l)
    (hd : ∀ x ∈ Icc 0 p, DifferentiableAt ℝ (D z) x)
    (hd' : ∀ x ∈ Ioo 0 p, deriv (D z) x < 0) :
    p = 0 := by
  by_contra h
  have hm : StrictAntiOn (D z) (Icc 0 p) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc ..)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
    rw [interior_Icc]
    exact hd'
  exact (hm (left_mem_Icc.mpr hp) (right_mem_Icc.mpr hp) (hp.lt_of_ne (Ne.symm h))).not_ge
    (hwin.trans (sub_le_self _ (mul_nonneg hk penalty_nonneg)))

/-- Strict slack leaves an entire interval of positive temperatures on
which *every* left base is nonpositive. An increasing smooth part at zero
therefore defeats the exact half fit, regardless of the coefficient K.
The upper bound b can be any positive feasibility radius. -/
theorem slack_positive (hl : 0 < l) (hq : 0 < q) (hb : 0 < b)
    (hn : 0 < n) (ha : 0 < a) (hslack : ∀ i, a ≤ Y i + z)
    {d : ℝ} (hd : HasDerivAt (D z) d 0) (hd' : 0 < d) (C : ℝ → ℝ) :
    ∃ p ∈ Ioo 0 b, D z 0 < D z p - C p * penalty Y q z p l := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have ht := (continuousAt_dslope_same.mpr hd.differentiableAt).tendsto
  rw [dslope_same, hd.deriv] at ht
  have hlim : Tendsto (fun u : ℝ ↦ (n / (u + q)) * (u * l)) (𝓝 0) (𝓝 0) := by
    have ht' : Tendsto (fun u : ℝ ↦ (n / (u + q)) * (u * l)) (𝓝 0)
        (𝓝 ((n / ((0 : ℝ) + q)) * (0 * l))) := by
      apply ContinuousAt.tendsto
      fun_prop (disch := positivity)
    simpa using ht'
  have hnear : ∀ᶠ u : ℝ in 𝓝[>] 0, u < b ∧ (n / (u + q)) * (u * l) < a ∧
      0 < dslope (D z) 0 u := by
    apply eventually_nhdsWithin_of_eventually_nhds
    filter_upwards [gt_mem_nhds hb, hlim.eventually (gt_mem_nhds ha),
      ht.eventually (lt_mem_nhds hd')] with u h₁ h₂ h₃ using ⟨h₁,h₂,h₃⟩
  obtain ⟨u,hu,hb',hs,ht'⟩ := ((show ∀ᶠ u : ℝ in 𝓝[>] 0, 0 < u from
    self_mem_nhdsWithin).and hnear).exists
  have hu' : 0 < u := hu
  have hzero : penalty Y q z u l = 0 := by
    rw [penalty, ite_eq_right hu'.ne']
    refine Finset.sum_eq_zero fun i _ ↦ ?_
    rw [max_eq_right (sub_nonpos.mpr ((one_le_div (by positivity)).mpr
      (hs.le.trans (hslack i)))), zero_rpow (by positivity)]
  refine ⟨u, ⟨hu', hb'⟩, ?_⟩
  rw [hzero, mul_zero, sub_zero]
  rw [dslope_of_ne _ hu'.ne', slope_def_field, sub_zero] at ht'
  exact sub_pos.mp ((div_pos_iff_of_pos_right hu').mp ht')

end Asymptotics.SgedFreeHeld
