module

public import UnivariateML.Family.GK

/-!
# Nonattainment at fixed scale for constant g-and-k data

Every feasible point can be improved. Away from zero halve the normal
coordinate, doubling the skew to keep the product fixed. At zero take the
product to be −1 and a small positive coordinate instead.

## Deviations

This proves nonattainment for constant samples, with arbitrary fixed or free
tail exponent. It does not compute the exact supremum or classify nonconstant
samples.
-/

@[expose] public section

namespace UnivariateML.GKScale

open Real GQuantile GK Set Filter
open scoped Topology

noncomputable section

private def factor (u : ℝ) := (9 * exp u + 1) / (5 * (exp u + 1))

private def slope (u : ℝ) :=
  ((9 * exp u + 1) * (exp u + 1) + 8 * u * exp u) / (5 * (exp u + 1)^2)

/-- Jacobian at a specified skew-coordinate product u. -/
private def atProduct (u σ k z : ℝ) :=
  σ * exp (k * log (1 + z^2)) *
    (slope u + k * (2 * z^2 / (1 + z^2) * factor u))

private theorem product_eq (g σ k z : ℝ) :
    jac (shape g) σ k z = atProduct (g*z) σ k z := by
  dsimp [jac, shape, atProduct, factor, slope]
  ring

private theorem decrease {σ k : ℝ} (hs : 0 < σ) (hk : 0 ≤ k) (g z : ℝ) :
    jac (shape (2*g)) σ k (z/2) ≤ jac (shape g) σ k z := by
  rw [product_eq, product_eq, show (2*g)*(z/2) = g*z by ring]
  have hq : (z/2)^2 ≤ z^2 := by nlinarith [sq_nonneg z]
  have hd : 0 < slope (g*z) := by
    have h := (regular (g*z)).monoD 1
    simpa [shape, slope] using h
  have hf : 0 < factor (g*z) := by unfold factor; positivity
  have hr : 2 * (z/2)^2 / (1 + (z/2)^2) ≤ 2 * z^2 / (1 + z^2) := by
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    linarith
  unfold atProduct
  have he := log_le_log (by positivity : 0 < 1 + (z/2)^2)
    (add_le_add_right hq (1 : ℝ))
  exact mul_le_mul
    (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_left he hk)) hs.le)
    (add_le_add_right (mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_right hr hf.le) hk) _) (by positivity) (by positivity)

private theorem improve_center {σ k : ℝ} (hs : 0 < σ) (g : ℝ) :
    ∃ b y, score (shape g) σ k 0 < score (shape b) σ k y := by
  have hd : 0 < slope (-1) := by
    have h := (regular (-1)).monoD 1
    simpa [shape, slope] using h
  have hlt : slope (-1) < 1 := by
    unfold slope
    rw [div_lt_iff₀ (by positivity)]
    have h : exp (-1) < 1 := exp_lt_one_iff.mpr (by norm_num)
    nlinarith [exp_pos (-1)]
  let f := atProduct (-1) σ k
  have cf : Continuous f := by
    unfold f atProduct
    fun_prop (disch := intros; positivity)
  have h0 : f 0 = σ * slope (-1) := by simp [f, atProduct]
  have hp : 0 < f 0 := by rw [h0]; exact mul_pos hs hd
  have he : f 0 < σ := by rw [h0]; exact mul_lt_of_lt_one_right hs hlt
  let L := fun z : ℝ ↦ -(z^2)/2 - log (f z)
  have hL : ContinuousAt L 0 :=
    ((continuousAt_id.pow 2).neg.div_const 2).sub (cf.continuousAt.log hp.ne')
  have hb : score (shape g) σ k 0 < L 0 := by
    rw [score, (regular g).at_zero]
    exact sub_lt_sub_left (log_lt_log hp he) _
  have hex : ∀ᶠ z in 𝓝[>] (0 : ℝ), score (shape g) σ k 0 < L z :=
    (hL.eventually (Ioi_mem_nhds hb)).filter_mono nhdsWithin_le_nhds
  obtain ⟨z, hz, h⟩ := ((eventually_mem_set.mpr self_mem_nhdsWithin).and hex).exists
  have hz0 : 0 < z := hz
  refine ⟨-1/z, z, ?_⟩
  conv_rhs => rw [score, product_eq, div_mul_cancel₀ _ hz0.ne']
  exact h

private theorem improve {σ k : ℝ} (hs : 0 < σ) (hk : 0 ≤ k) (g z : ℝ) :
    ∃ b y, score (shape g) σ k z < score (shape b) σ k y := by
  by_cases hz : z = 0
  · subst z
    exact improve_center hs g
  refine ⟨2*g, z/2, ?_⟩
  have hl := log_le_log ((regular (2*g)).positive hs hk (z/2)) (decrease hs hk g z)
  unfold score
  linarith [sq_pos_of_ne_zero hz]

variable {n : ℕ}

theorem constant_no_maximum (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) (ha : ∀ i, x i = a)
    (H : Holds) (free : ∀ μ σ g k, H μ σ g k → ∀ m b, H m σ b k) :
    ¬ ∃ v, IsGreatest (values shape x H) v := by
  rintro ⟨v, ⟨μ, σ, g, k, z, hH, hs, hk, hx, _, rfl⟩, hmax⟩
  let j : Fin n := ⟨0, hn⟩
  have he (i : Fin n) : z i = z j :=
    (increasing g μ hs hk).injective (by rw [hx i, hx j, ha i, ha j])
  obtain ⟨b, y, hy⟩ := improve hs hk g (z j)
  let m := a - forward (shape b) 0 σ k y
  have hmy (i : Fin n) : forward (shape b) m σ k y = x i := by
    rw [ha i]
    simp [m, forward]
  have hm : (∑ _i : Fin n, score (shape b) σ k y) ∈ values shape x H :=
    ⟨m, σ, b, k, fun _ ↦ y, free μ σ g k hH m b, hs, hk, hmy,
      fun _ ↦ (regular b).positive hs hk y, rfl⟩
  refine (not_lt_of_ge (hmax hm)) (Finset.sum_lt_sum_of_nonempty ⟨j, Finset.mem_univ _⟩ ?_)
  intro i _
  rw [he i]
  exact hy

theorem held_scale (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) (ha : ∀ i, x i = a)
    (σ : ℝ) :
    ¬ ∃ v, IsGreatest (values shape x fun _ s _ _ ↦ s = σ) v :=
  constant_no_maximum hn x a ha _ (fun _ _ _ _ h _ _ ↦ h)

theorem held_scale_tail (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) (ha : ∀ i, x i = a)
    (σ k : ℝ) :
    ¬ ∃ v, IsGreatest (values shape x fun _ s _ u ↦ s = σ ∧ u = k) v :=
  constant_no_maximum hn x a ha _ (fun _ _ _ _ h _ _ ↦ h)

end
end UnivariateML.GKScale
end
