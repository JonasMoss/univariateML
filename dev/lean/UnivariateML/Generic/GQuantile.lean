module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.Topology.Order.IntermediateValue
public import Mathlib.Tactic.Linarith
public import Mathlib.Tactic.FieldSimp
public import Mathlib.Tactic.Positivity
public import Mathlib.Tactic.GCongr
public import Mathlib.Tactic.FunProp
public import Mathlib.Tactic.Ring

/-!
# Gaussian quantile transforms and a collapsing scale

Write the standardized transform as `B(z) exp(k L(z))`. A single observation at
the median suffices for unbounded likelihood when scale and tail are free.
The path keeps every latent normal coordinate in [-1,1] by first choosing a
sample-dependent scale multiplier.

## Deviations

We work on the graph of the transform and use the log likelihood up to the
constant −n log(2π)/2. The Jacobian formulas are explicit inputs. This finite
sample result does not require surjectivity or a change-of-variables theorem.
-/

@[expose] public section

namespace UnivariateML.GQuantile

open Real Set

noncomputable section

structure Shape where
  B : ℝ → ℝ
  D : ℝ → ℝ
  L : ℝ → ℝ
  P : ℝ → ℝ

def forward (s : Shape) (μ σ k z : ℝ) : ℝ :=
  μ + σ * exp (k * s.L z) * s.B z

def jac (s : Shape) (σ k z : ℝ) : ℝ :=
  σ * exp (k * s.L z) * (s.D z + k * (s.P z * s.B z))

def score (s : Shape) (σ k z : ℝ) : ℝ :=
  -(z ^ 2) / 2 - log (jac s σ k z)

abbrev Holds := ℝ → ℝ → ℝ → ℝ → Prop

variable {n : ℕ}

/-- Feasible finite log likelihood values, with holds ordered μ, σ, g, tail. -/
def values (S : ℝ → Shape) (x : Fin n → ℝ) (H : Holds) : Set ℝ :=
  {l | ∃ (μ σ g k : ℝ) (z : Fin n → ℝ),
    H μ σ g k ∧ 0 < σ ∧ 0 ≤ k ∧ (∀ i, forward (S g) μ σ k (z i) = x i) ∧
    (∀ i, 0 < jac (S g) σ k (z i)) ∧ (∑ i, score (S g) σ k (z i)) = l}

theorem values_mono (S : ℝ → Shape) (x : Fin n → ℝ) {H H' : Holds}
    (h : ∀ μ σ g k, H μ σ g k → H' μ σ g k) :
    values S x H ⊆ values S x H' := by
  rintro _ ⟨μ, σ, g, k, z, hH, hs, hk, hx, hj, rfl⟩
  exact ⟨μ, σ, g, k, z, h _ _ _ _ hH, hs, hk, hx, hj, rfl⟩

/-- A quadratic gain at one point dominates finitely many linear costs. -/
theorem spike (V : Set ℝ) (j : Fin n) {a : ℝ} (ha : 0 < a) (C : ℝ)
    (h : ∀ t : ℝ, 1 ≤ t → ∃ v : Fin n → ℝ, (∑ i, v i) ∈ V ∧
      a * t ^ 2 - C * t ≤ v j ∧ ∀ i, -(C * t) ≤ v i) :
    ¬ BddAbove V := by
  rintro ⟨M, hM⟩
  obtain ⟨t, ht⟩ := exists_gt (max 1 ((|M| + n * C) / a))
  obtain ⟨ht1, ht2⟩ := max_lt_iff.mp ht
  have ht0 : 0 < t := by linarith
  have hlarge := mul_lt_mul_of_pos_right ((div_lt_iff₀ ha).mp ht2) ht0
  obtain ⟨v, hv, hj, hi⟩ := h t ht1.le
  have hsum : (∑ i : Fin n, ((if i = j then a * t ^ 2 else 0) - C * t)) ≤
      ∑ i, v i := by
    refine Finset.sum_le_sum fun i _ ↦ ?_
    by_cases e : i = j
    · simpa [e] using hj
    · simpa [e] using hi i
  rw [Finset.sum_sub_distrib] at hsum
  simp only [Finset.sum_ite_eq', Finset.mem_univ, ite_true, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hsum
  have hMt : M ≤ |M| * t := (le_abs_self M).trans (le_mul_of_one_le_right (abs_nonneg _) ht1.le)
  linarith [show (∑ i, v i) ≤ M from hM hv]

/-- A polynomial Jacobian bound is sufficient on the spike path. -/
theorem score_bound (s : Shape) {σ k z R A t : ℝ} (ht : 1 ≤ t)
    (hz : z ^ 2 ≤ R) (hj : 0 < jac s σ k z)
    (hb : jac s σ k z ≤ A * t ^ 2) (hA : 0 < A) :
    -((|R| + |log A| + 2) * t) ≤ score s σ k z := by
  have ht0 : 0 < t := by linarith
  have h := log_le_log hj hb
  rw [log_mul hA.ne' (by positivity), log_pow, Nat.cast_ofNat] at h
  unfold score
  linarith [log_le_sub_one_of_pos ht0, le_abs_self R, le_abs_self (log A),
    abs_nonneg R, le_mul_of_one_le_right (abs_nonneg R) ht,
    le_mul_of_one_le_right (abs_nonneg (log A)) ht]

structure Regular (s : Shape) : Prop where
  contB : Continuous s.B
  contL : Continuous s.L
  contD : Continuous s.D
  contP : Continuous s.P
  left : s.B (-1) < 0
  right : 0 < s.B 1
  center : s.B 0 = 0
  slope : s.D 0 = 1
  zero : s.L 0 = 0
  even : s.L (-1) = s.L 1
  up : ∀ z ∈ Icc (-1 : ℝ) 1, s.L z ≤ s.L 1
  growth : 0 < s.L 1
  monoD : ∀ z, 0 < s.D z
  monoP : ∀ z, 0 ≤ s.P z * s.B z

theorem Regular.positive {s : Shape} (hs : Regular s) {σ k : ℝ}
    (hσ : 0 < σ) (hk : 0 ≤ k) (z : ℝ) : 0 < jac s σ k z := by
  exact mul_pos (mul_pos hσ (exp_pos _))
    (add_pos_of_pos_of_nonneg (hs.monoD z) (mul_nonneg hk (hs.monoP z)))

theorem Regular.at_zero {s : Shape} (hs : Regular s) (σ k : ℝ) :
    jac s σ k 0 = σ := by
  simp [jac, hs.zero, hs.slope, hs.center]

/-- A single multiplier makes the transformed endpoints bracket the sample. -/
theorem bracket {s : Shape} (hs : Regular s) (x : Fin n → ℝ) (j : Fin n) :
    ∃ C : ℝ, 0 < C ∧ ∀ i, x j + C * s.B (-1) ≤ x i ∧ x i ≤ x j + C * s.B 1 := by
  let r (i : Fin n) := max ((x i - x j) / s.B (-1)) ((x i - x j) / s.B 1)
  obtain ⟨m, _, hm⟩ := Finset.exists_max_image Finset.univ r ⟨j, Finset.mem_univ _⟩
  refine ⟨max 1 (r m), lt_of_lt_of_le zero_lt_one (le_max_left _ _), ?_⟩
  intro i
  have h : r i ≤ max 1 (r m) := (hm i (Finset.mem_univ _)).trans (le_max_right _ _)
  obtain ⟨hl, hu⟩ := max_le_iff.mp h
  constructor
  · linarith [(div_le_iff_of_neg hs.left).mp hl]
  · linarith [(div_le_iff₀ hs.right).mp hu]

/-- Unbounded with skew held and median fixed at any observation. -/
theorem collapse {S : ℝ → Shape} {g : ℝ} (hs : Regular (S g))
    (x : Fin n → ℝ) (j : Fin n) {H : Holds} (allow : ∀ σ k, H (x j) σ g k) :
    ¬ BddAbove (values S x H) := by
  let s := S g
  obtain ⟨C, hC, hc⟩ := bracket hs x j
  let b (z : ℝ) := s.D z + s.P z * s.B z
  have cb : Continuous b := hs.contD.add (hs.contP.mul hs.contB)
  obtain ⟨w, _, hw⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (show (-1 : ℝ) ≤ 1 by norm_num)) cb.continuousOn
  have bw : 0 < b w := add_pos_of_pos_of_nonneg (hs.monoD _) (hs.monoP _)
  let A := C * b w
  let K := |(1 : ℝ)| + |log A| + 2
  refine spike _ j hs.growth (K + |log C|) ?_
  intro t ht
  have ht0 : 0 < t := by linarith
  have ht2 : 1 ≤ t ^ 2 := one_le_pow₀ ht
  let σ := C * exp (-(t ^ 2 * s.L 1))
  have hσ : 0 < σ := mul_pos hC (exp_pos _)
  have hc1 : σ * exp (t ^ 2 * s.L 1) = C := by
    unfold σ
    rw [mul_assoc, ← exp_add, neg_add_cancel, exp_zero, mul_one]
  let f := forward s (x j) σ (t ^ 2)
  have cf : Continuous f :=
    continuous_const.add ((continuous_const.mul
      (continuous_const.mul hs.contL).rexp).mul hs.contB)
  have hex (i : Fin n) : ∃ z ∈ Icc (-1 : ℝ) 1, f z = x i ∧ (i = j → z = 0) := by
    by_cases he : i = j
    · refine ⟨0, by constructor <;> norm_num, ?_, fun _ ↦ rfl⟩
      simp [he, f, forward, s, hs.center]
    · have hb : x i ∈ Icc (f (-1)) (f 1) := by
        change x i ∈ Icc (x j + σ * exp (t ^ 2 * s.L (-1)) * s.B (-1))
          (x j + σ * exp (t ^ 2 * s.L 1) * s.B 1)
        rw [show s.L (-1) = s.L 1 from hs.even, hc1]
        exact hc i
      obtain ⟨z, hz, hz'⟩ := intermediate_value_Icc (by norm_num) cf.continuousOn hb
      exact ⟨z, hz, hz', fun h ↦ (he h).elim⟩
  choose z hz hx hj using hex
  have hp (i : Fin n) := hs.positive hσ (sq_nonneg t) (z i)
  refine ⟨fun i ↦ score s σ (t ^ 2) (z i),
    ⟨x j, σ, g, t ^ 2, z, allow _ _, hσ, sq_nonneg _, hx, hp, rfl⟩, ?_, ?_⟩
  · change _ ≤ score (S g) σ (t ^ 2) (z j)
    rw [hj j rfl, score, hs.at_zero]
    unfold σ
    rw [log_mul hC.ne' (exp_pos _).ne', log_exp]
    have hK : 0 ≤ K := by unfold K; positivity
    unfold s
    linarith [mul_nonneg hK ht0.le, le_abs_self (log C),
      le_mul_of_one_le_right (abs_nonneg (log C)) ht]
  · intro i
    have hi : z i ^ 2 ≤ 1 := by nlinarith [(hz i).1, (hz i).2]
    have hsc : σ * exp (t ^ 2 * s.L (z i)) ≤ C := by
      apply le_trans _ hc1.le
      exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr
        (mul_le_mul_of_nonneg_left (hs.up _ (hz i)) (sq_nonneg _))) hσ.le
    have hD : s.D (z i) + t ^ 2 * (s.P (z i) * s.B (z i)) ≤ b w * t ^ 2 := by
      have hbw : b (z i) ≤ b w := hw (hz i)
      have hd : 0 < s.D (z i) := hs.monoD _
      have := mul_le_mul_of_nonneg_right hbw (sq_nonneg t)
      unfold b at this ⊢
      linarith [le_mul_of_one_le_right hd.le ht2]
    have hJ : jac s σ (t ^ 2) (z i) ≤ A * t ^ 2 := by
      rw [show A * t ^ 2 = C * (b w * t ^ 2) by unfold A; ring]
      exact mul_le_mul hsc hD
        (add_nonneg (hs.monoD _).le (mul_nonneg (sq_nonneg _) (hs.monoP _))) hC.le
    have hb : -(K * t) ≤ score s σ (t ^ 2) (z i) :=
      score_bound s ht hi (hp i) hJ (mul_pos hC bw)
    linarith [mul_nonneg (abs_nonneg (log C)) ht0.le]

/-- The input formulas give the Jacobian by the product and chain rules. -/
theorem derivative {s : Shape} (μ σ k z : ℝ)
    (hB : HasDerivAt s.B (s.D z) z) (hL : HasDerivAt s.L (s.P z) z) :
    HasDerivAt (forward s μ σ k) (jac s σ k z) z := by
  convert ((((hL.const_mul k).exp.const_mul σ).mul hB).const_add μ) using 1
  · rfl
  unfold jac
  ring

theorem strict {s : Shape} (hs : Regular s)
    (hB : ∀ z, HasDerivAt s.B (s.D z) z) (hL : ∀ z, HasDerivAt s.L (s.P z) z)
    (μ : ℝ) {σ k : ℝ} (hσ : 0 < σ) (hk : 0 ≤ k) : StrictMono (forward s μ σ k) := by
  apply strictMono_of_deriv_pos
  intro z
  rw [(derivative μ σ k z (hB z) (hL z)).deriv]
  exact hs.positive hσ hk z

/-- Constant data at the median give unboundedness for any fixed shapes. -/
theorem constant {S : ℝ → Shape} {g : ℝ} (hs : Regular (S g))
    (x : Fin n → ℝ) (j : Fin n) (hc : ∀ i, x i = x j)
    {k : ℝ} (hk : 0 ≤ k) {H : Holds} (allow : ∀ σ, H (x j) σ g k) :
    ¬ BddAbove (values S x H) := by
  refine spike _ j (show (0 : ℝ) < 1 by norm_num) 0 ?_
  intro t _
  let σ := exp (-(t ^ 2))
  have h0 : score (S g) σ k 0 = t ^ 2 := by
    rw [score, hs.at_zero]
    simp [σ]
  refine ⟨fun _ ↦ score (S g) σ k 0,
    ⟨x j, σ, g, k, fun _ ↦ 0, allow _, exp_pos _, hk, ?_, ?_, rfl⟩, ?_, ?_⟩
  · intro i
    simp [forward, hs.center, hc i]
  · exact fun _ ↦ hs.positive (exp_pos _) hk _
  · simp [h0]
  · intro _
    simp [h0, sq_nonneg]

end
end UnivariateML.GQuantile
end
