module

public import UnivariateML.Generic.GQuantile

/-!
# g-and-k

The skew factor is the exponential-ratio form of 1 + (4/5) tanh(gz/2).
The derivative stays strictly positive on the entire k ≥ 0 branch.
A free scale and tail permit a spike at any observation.

## Deviations

The results use the feasible quantile graph and omit the normalizing constant.
They cover unrestricted fits, skew held, a held median at a datum, and
constant-data scale collapse. They do not classify all other holds.
-/

@[expose] public section

namespace UnivariateML.GK

open Real Set GQuantile

noncomputable section

def shape (g : ℝ) : Shape where
  B z := z * ((9 * exp (g*z) + 1) / (5 * (exp (g*z) + 1)))
  D z := ((9 * exp (g*z) + 1) * (exp (g*z) + 1) + 8 * g*z * exp (g*z)) /
    (5 * (exp (g*z) + 1)^2)
  L z := log (1 + z^2)
  P z := 2*z / (1 + z^2)

private theorem log_eight : log 8 < 9/4 := by
  rw [log_lt_iff_lt_exp (by norm_num)]
  rw [show (9/4 : ℝ) = (16 : ℕ) * (9 / 64 : ℝ) by norm_num, exp_nat_mul]
  refine lt_of_lt_of_le ?_ (pow_le_pow_left₀ (by norm_num : (0 : ℝ) ≤ 9/64 + 1)
    (add_one_le_exp (9/64)) 16)
  norm_num

/-- A supporting line for exp at log 8 suffices. -/
private theorem numerator (u : ℝ) :
    0 < (9 * exp u + 1) * (exp u + 1) + 8 * u * exp u := by
  have h := add_one_le_exp (-u - log 8)
  rw [exp_sub, exp_log (by norm_num : (0 : ℝ) < 8)] at h
  have low : 0 < exp (-u) + 10 + 8*u := by linarith [log_eight]
  have h' := mul_pos low (exp_pos u)
  rw [add_mul, add_mul, ← exp_add, neg_add_cancel, exp_zero] at h'
  linarith [sq_nonneg (exp u)]

theorem deriv_B (g z : ℝ) :
    HasDerivAt (shape g).B ((shape g).D z) z := by
  have he := ((hasDerivAt_id' z).const_mul g).exp
  have hn := (he.const_mul 9).add_const 1
  have hd := (he.add_const 1).const_mul 5
  convert (hasDerivAt_id' z).mul (hn.div hd (by dsimp; positivity)) using 1 <;> try rfl
  dsimp [shape]
  field_simp
  ring

theorem deriv_L (g z : ℝ) : HasDerivAt (shape g).L ((shape g).P z) z := by
  convert (((hasDerivAt_id' z).pow 2).const_add 1).log (by dsimp; positivity) using 1 <;> try rfl
  simp [shape]

theorem regular (g : ℝ) : Regular (shape g) := by
  constructor
  · exact continuous_iff_continuousAt.mpr fun z ↦ (deriv_B g z).continuousAt
  · exact continuous_iff_continuousAt.mpr fun z ↦ (deriv_L g z).continuousAt
  · dsimp [shape]
    fun_prop (disch := intros; positivity)
  · dsimp [shape]
    fun_prop (disch := intros; positivity)
  · dsimp [shape]
    exact mul_neg_of_neg_of_pos (by norm_num) (by positivity)
  · dsimp [shape]
    positivity
  · simp [shape]
  · norm_num [shape]
  · simp [shape]
  · norm_num [shape]
  · intro z hz
    dsimp [shape]
    exact log_le_log (by positivity) (by nlinarith [hz.1, hz.2])
  · exact log_pos (by norm_num)
  · intro z
    dsimp [shape]
    rw [mul_assoc 8 g z]
    exact div_pos (numerator _) (by positivity)
  · intro z
    dsimp [shape]
    rw [div_mul_eq_mul_div, ← mul_assoc, mul_assoc 2 z z]
    have : 0 ≤ z*z := mul_self_nonneg _
    positivity

theorem increasing (g μ : ℝ) {σ k : ℝ} (hσ : 0 < σ) (hk : 0 ≤ k) :
    StrictMono (forward (shape g) μ σ k) :=
  strict (regular g) (deriv_B g) (deriv_L g) μ hσ hk

variable {n : ℕ}

theorem held_median_skew (x : Fin n → ℝ) (j : Fin n) (g : ℝ) :
    ¬ BddAbove (values shape x fun μ _ b _ ↦ μ = x j ∧ b = g) :=
  collapse (regular g) x j fun _ _ ↦ ⟨rfl, rfl⟩

theorem held_median (x : Fin n → ℝ) (j : Fin n) :
    ¬ BddAbove (values shape x fun μ _ _ _ ↦ μ = x j) :=
  collapse (regular 0) x j fun _ _ ↦ rfl

theorem held_skew (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) :
    ¬ BddAbove (values shape x fun _ _ b _ ↦ b = g) :=
  collapse (regular g) x ⟨0, hn⟩ fun _ _ ↦ rfl

theorem all_free (hn : 0 < n) (x : Fin n → ℝ) :
    ¬ BddAbove (values shape x fun _ _ _ _ ↦ True) :=
  collapse (regular 0) x ⟨0, hn⟩ fun _ _ ↦ trivial

theorem at_median (x : Fin n → ℝ) (j : Fin n) (hc : ∀ i, x i = x j)
    (g : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    ¬ BddAbove (values shape x fun μ _ b c ↦ μ = x j ∧ b = g ∧ c = k) :=
  constant (regular g) x j hc hk fun _ ↦ ⟨rfl, rfl, rfl⟩

end
end UnivariateML.GK
end
