module

public import Mathlib.Analysis.SpecialFunctions.Trigonometric.Series
public import Mathlib.Algebra.BigOperators.Expect
public import Mathlib.Analysis.InnerProductSpace.PiL2

set_option linter.style.header false

/-!
# Signed sums on a fixed sample

## Deviations

The estimates are deterministic in the observation vectors. No sample
measurability or VC assumption is used here.
-/

@[expose] public section
open Finset Real
open scoped BigOperators
namespace Asymptotics.Intrinsic

variable {n : ℕ}

noncomputable def signed (σ : Fin n → Bool) (v : Fin n → ℝ) :=
  ∑ i, if σ i then v i else -v i

theorem signed_exp (v : Fin n → ℝ) :
    (𝔼 σ, exp (signed σ v)) ≤ exp ((∑ i, (v i) ^ 2) / 2) := by
  rw [Fintype.expect_eq_sum_div_card, div_le_iff₀ (by positivity)]
  simp only [signed, Real.exp_sum, Fintype.card_fun, Fintype.card_fin,
    Fintype.card_bool, Nat.cast_pow, Nat.cast_ofNat]
  rw [← Fintype.prod_sum (fun i (b : Bool) ↦ exp (if b then v i else -v i)),
    Finset.sum_div, Real.exp_sum, show (2 : ℝ) ^ n = ∏ _ : Fin n, (2 : ℝ) by simp,
    ← Finset.prod_mul_distrib]
  apply Finset.prod_le_prod₀ (fun i _ ↦ Finset.sum_nonneg fun _ _ ↦ (exp_pos _).le)
  intro i _
  simpa [Fintype.sum_bool, Real.cosh_eq, div_le_iff₀] using cosh_le_exp_half_sq (v i)

theorem signed_abs_exp (v : Fin n → ℝ) (h : ∑ i, (v i) ^ 2 ≤ 2) :
    (𝔼 σ, exp |signed σ v|) ≤ 2 * exp 1 := by
  have hg (w : Fin n → ℝ) (hw : ∑ i, (w i) ^ 2 ≤ 2) :
      (𝔼 σ, exp (signed σ w)) ≤ exp 1 :=
    (signed_exp w).trans (exp_le_exp.mpr (by linarith))
  rw [two_mul]
  refine le_trans ?_ (add_le_add (hg v h) (hg (-v) (by simpa using h)))
  rw [← expect_add_distrib]
  apply expect_le_expect
  intro σ _
  have he : signed σ (-v) = -signed σ v := by
    simp only [signed, ← sum_neg_distrib, Pi.neg_apply]
    exact sum_congr rfl fun i _ ↦ by split <;> rfl
  rw [he, abs_eq_max_neg, Real.exp_monotone.map_max]
  exact max_le (le_add_of_nonneg_right (exp_pos _).le) (le_add_of_nonneg_left (exp_pos _).le)

/-- A common majorant for the signed sums of an entire finite family.
Only its log cardinality enters the mean bound. -/
theorem signed_max (D : Finset (Fin n → ℝ)) {c : ℝ} (hc : 0 ≤ c)
    (hcard : (D.card : ℝ) ≤ exp c) (hv : ∀ v ∈ D, ∑ i, (v i) ^ 2 ≤ 2) :
    ∃ B : (Fin n → Bool) → ℝ, (∀ σ, 0 ≤ B σ) ∧ (𝔼 σ, B σ) ≤ c + 2 ∧
      ∀ σ, ∀ v ∈ D, |signed σ v| ≤ B σ := by
  let f (σ : Fin n → Bool) (v : Fin n → ℝ) := exp |signed σ v| * exp (-(c + 1))
  refine ⟨fun σ ↦ c + ∑ v ∈ D, f σ v, fun σ ↦ add_nonneg hc
    (sum_nonneg fun _ _ ↦ mul_nonneg (exp_pos _).le (exp_pos _).le), ?_, ?_⟩
  · rw [expect_add_distrib, Fintype.expect_const, expect_sum_comm]
    apply add_le_add_right
    refine le_trans (sum_le_card_nsmul D _ (2 * exp 1 * exp (-(c + 1))) ?_) ?_
    · intro v h
      unfold f
      rw [← expect_mul]
      exact mul_le_mul_of_nonneg_right (signed_abs_exp v (hv v h)) (exp_pos _).le
    rw [nsmul_eq_mul]
    refine (mul_le_mul_of_nonneg_right hcard (by positivity)).trans ?_
    rw [show exp c * (2 * exp 1 * exp (-(c + 1))) =
      2 * (exp c * exp 1 * exp (-(c + 1))) by ring, ← exp_add, ← exp_add]
    simp
  · intro σ v h
    have hh := single_le_sum (f := f σ)
      (fun _ _ ↦ mul_nonneg (exp_pos _).le (exp_pos _).le) h
    have he : f σ v = exp (|signed σ v| + -(c + 1)) := (exp_add _ _).symm
    linarith [add_one_le_exp (|signed σ v| + -(c + 1))]

theorem signed_sub (σ : Fin n → Bool) (v w : Fin n → ℝ) :
    signed σ (v - w) = signed σ v - signed σ w := by
  simp only [signed, ← sum_sub_distrib, Pi.sub_apply]
  exact sum_congr rfl fun i _ ↦ by split <;> ring

theorem signed_mul (σ : Fin n → Bool) (a : ℝ) (v : Fin n → ℝ) :
    signed σ (a • v) = a * signed σ v := by
  simp only [signed, mul_sum, Pi.smul_apply, smul_eq_mul]
  exact sum_congr rfl fun i _ ↦ by split <;> ring


local notation "W" => EuclideanSpace ℝ (Fin n)

/-- At scale k use pairs of consecutive net points. Discard long edges
before applying the exponential bound. -/
theorem signed_edges (D E : Finset W) {a c : ℝ} (ha : 0 < a) (hc : 0 ≤ c)
    (hcard : (D.card : ℝ) * E.card ≤ exp c) :
    ∃ B : (Fin n → Bool) → ℝ, (∀ σ, 0 ≤ B σ) ∧ (𝔼 σ, B σ) ≤ a * (c + 2) ∧
      ∀ σ, ∀ v ∈ D, ∀ w ∈ E, ‖v - w‖ ≤ a →
        |signed σ v.ofLp - signed σ w.ofLp| ≤ B σ := by
  classical
  let G := (D ×ˢ E).filter fun u ↦ ‖u.1 - u.2‖ ≤ a
  let f (u : W × W) := (a⁻¹ • (u.1 - u.2)).ofLp
  have hsize : ((G.image f).card : ℝ) ≤ exp c := by
    refine le_trans ?_ hcard
    exact_mod_cast (card_image_le.trans (card_filter_le _ _)).trans (card_product D E).le
  have hsq : ∀ v ∈ G.image f, ∑ i, (v i) ^ 2 ≤ 2 := by
    intro v hv
    obtain ⟨u, hu, rfl⟩ := mem_image.mp hv
    have hh : ‖a⁻¹ • (u.1 - u.2)‖ ≤ 1 := by
      rw [norm_smul, norm_inv, Real.norm_of_nonneg ha.le, inv_mul_le_iff₀ ha, mul_one]
      exact (mem_filter.mp hu).2
    have hh' := pow_le_pow_left₀ (norm_nonneg _) hh 2
    simp only [EuclideanSpace.norm_sq_eq, Real.norm_eq_abs, sq_abs, one_pow] at hh'
    exact hh'.trans (by norm_num)
  obtain ⟨M, hm, hmean, hdom⟩ := signed_max _ hc hsize hsq
  refine ⟨fun σ ↦ a * M σ, fun σ ↦ mul_nonneg ha.le (hm σ), ?_, ?_⟩
  · rw [← mul_expect]
    exact mul_le_mul_of_nonneg_left hmean ha.le
  intro σ v hv w hw he
  have hh := hdom σ (f (v, w)) (mem_image_of_mem f
    (mem_filter.mpr ⟨mem_product.mpr ⟨hv, hw⟩, he⟩))
  change |signed σ (a⁻¹ • (v.ofLp - w.ofLp))| ≤ M σ at hh
  rwa [signed_mul, signed_sub, abs_mul, abs_inv, abs_of_pos ha, inv_mul_le_iff₀ ha] at hh

/-- A uniform Euclidean cover of the vector class. The entropy budget
c 2^k at resolution a 4^(-k) includes every polynomial covering bound. -/
def SignCover {ι : Type*} (v : ι → W) (a c : ℝ) : Prop :=
  ∀ k : ℕ, ∃ D : Finset W, (D.card : ℝ) ≤ exp (c * 2 ^ k) ∧
    ∀ t, ∃ w ∈ D, ‖v t - w‖ ≤ a / 4 ^ k

theorem signed_error (σ : Fin n → Bool) (v w : W) :
    |signed σ v.ofLp - signed σ w.ofLp| ≤ n * ‖v - w‖ := by
  rw [← signed_sub]
  refine (abs_sum_le_sum_abs _ _).trans ?_
  have hh := sum_le_card_nsmul (univ : Finset (Fin n))
    (fun i ↦ |if σ i then (v.ofLp - w.ofLp) i else -(v.ofLp - w.ofLp) i|)
    ‖v - w‖ (fun i _ ↦ by
      have h := PiLp.norm_apply_le (v - w) i
      rw [Real.norm_eq_abs] at h
      split
      · exact h
      · rw [abs_neg]
        exact h)
  simpa only [card_univ, Fintype.card_fin, nsmul_eq_mul] using hh

theorem SignCover.chain {ι : Type*} {v : ι → W} {a c : ℝ} (h : SignCover v a c)
    (ha : 0 < a) (hc : 0 ≤ c) (hv : ∀ t, ‖v t‖ ≤ a) :
    ∃ B : (Fin n → Bool) → ℝ, (∀ σ, 0 ≤ B σ) ∧ (𝔼 σ, B σ) ≤ a * (12 * c + 9) ∧
      ∀ σ t, |signed σ (v t).ofLp| ≤ B σ := by
  classical
  have hn (k : ℕ) : ∃ D : Finset W, (D.card : ℝ) ≤ exp (c * 2 ^ k) ∧
      ∀ t, ∃ w ∈ D, ‖v t - w‖ ≤ a / 4 ^ k ∧ (k = 0 → w = 0) := by
    by_cases hk : k = 0
    · subst k
      refine ⟨{0}, by simpa using Real.one_le_exp_iff.mpr hc, fun t ↦ ?_⟩
      exact ⟨0, by simp, by simpa using hv t, fun _ ↦ rfl⟩
    obtain ⟨D, hd, hw⟩ := h k
    refine ⟨D, hd, fun t ↦ ?_⟩
    obtain ⟨w, hm, he⟩ := hw t
    exact ⟨w, hm, he, fun heq ↦ (hk heq).elim⟩
  choose D hd hw using hn
  choose w hm he hz using hw
  have hedge (k : ℕ) := signed_edges (D (k+1)) (D k)
    (show 0 < 2 * a / 4 ^ k by positivity) (show 0 ≤ 3 * c * 2 ^ k by positivity)
    (by
      refine (mul_le_mul (hd _) (hd _) (by positivity) (exp_pos _).le).trans ?_
      rw [← exp_add, pow_succ]
      exact le_of_eq (congrArg exp (by ring)))
  choose M hp hb hl using hedge
  obtain ⟨N, hN⟩ := pow_unbounded_of_one_lt (n : ℝ) (by norm_num : (1 : ℝ) < 4)
  refine ⟨fun σ ↦ a + ∑ k ∈ range N, M k σ,
    fun σ ↦ add_nonneg ha.le (sum_nonneg fun k _ ↦ hp k σ), ?_, ?_⟩
  · rw [expect_add_distrib, Fintype.expect_const, expect_sum_comm]
    let u (k : ℕ) := a * (12 * c + 8) / 2 ^ k
    have step (k : ℕ) : (𝔼 σ, M k σ) ≤ u k - u (k+1) := by
      refine (hb k).trans ?_
      unfold u
      rw [pow_succ, show (4 : ℝ) ^ k = (2 ^ k) ^ 2 by rw [← pow_mul, mul_comm, pow_mul]; norm_num]
      have hh : (1 : ℝ) ≤ 2 ^ k := one_le_pow₀ (by norm_num)
      field_simp
      nlinarith [mul_le_mul_of_nonneg_left hh ha.le]
    have ht := sum_le_sum (s := range N) (fun k _ ↦ step k)
    rw [sum_range_sub'] at ht
    have hu : 0 ≤ u N := by unfold u; positivity
    have hu0 : u 0 = a * (12 * c + 8) := by simp [u]
    linarith
  intro σ t
  let f (k : ℕ) := signed σ (w k t).ofLp
  have hf : f 0 = 0 := by simp [f, hz 0 t rfl, signed]
  have step (k : ℕ) : |f (k+1) - f k| ≤ M k σ := by
    apply hl k σ _ (hm _ _) _ (hm _ _)
    refine (norm_sub_le_norm_sub_add_norm_sub _ (v t) _).trans ?_
    rw [norm_sub_rev (w _ _) (v t)]
    refine (add_le_add (he (k+1) t) (he k t)).trans ?_
    rw [pow_succ]
    field_simp
    linarith
  have ht := (abs_sum_le_sum_abs _ _).trans (sum_le_sum (s := range N) (fun k _ ↦ step k))
  rw [sum_range_sub, hf, sub_zero] at ht
  have herr : |signed σ (v t).ofLp - f N| ≤ a := by
    refine (signed_error σ (v t) (w N t)).trans ?_
    refine (mul_le_mul_of_nonneg_left (he N t) (by positivity : 0 ≤ (n : ℝ))).trans ?_
    rw [← mul_div_assoc, div_le_iff₀ (by positivity), mul_comm a]
    exact mul_le_mul_of_nonneg_right hN.le ha.le
  simpa only [sub_zero] using (abs_sub_le (signed σ (v t).ofLp) (f N) 0).trans
    (add_le_add herr (by simpa using ht : |f N - 0| ≤ ∑ k ∈ range N, M k σ))

/-- At mesh J/4^k allow at most exp(c)^(k+1) points. -/
def PolynomialCover {ι : Type*} (v : ι → W) (J c : ℝ) : Prop :=
  ∀ k : ℕ, ∃ D : Finset W, (D.card : ℝ) ≤ exp (c * (k + 1 : ℝ)) ∧
    ∀ t, ∃ w ∈ D, ‖v t - w‖ ≤ J / 4 ^ k

/-- Start the chain at depth m. The two costs are O(m F) and O(m J/4^m)
for a small radius F and the larger scale J used for covering. -/
theorem PolynomialCover.localize {ι : Type*} {v : ι → W} {J c F : ℝ}
    (h : PolynomialCover v J c) (hc : 0 ≤ c) (hJ : 0 < J)
    (hF : 0 ≤ F) (hv : ∀ t, ‖v t‖ ≤ F) (m : ℕ) :
    ∃ B : (Fin n → Bool) → ℝ, (∀ σ, 0 ≤ B σ) ∧
      (𝔼 σ, B σ) ≤ (F + J / 4 ^ m) * (12 * (c * (m + 1 : ℝ)) + 9) ∧
      ∀ σ t, |signed σ (v t).ofLp| ≤ B σ := by
  have hcov : SignCover v (F + J / 4 ^ m) (c * (m + 1 : ℝ)) := by
    intro k
    obtain ⟨D, hd, hw⟩ := h (m+k)
    refine ⟨D, hd.trans (exp_le_exp.mpr ?_), fun t ↦ ?_⟩
    · rw [Nat.cast_add, mul_assoc]
      apply mul_le_mul_of_nonneg_left _ hc
      have hk : (k : ℝ) + 1 ≤ 2 ^ k := by
        clear hd hw
        induction k with
        | zero => norm_num
        | succ k ih => rw [Nat.cast_succ, pow_succ]; linarith [Nat.cast_nonneg (α := ℝ) k]
      nlinarith [mul_le_mul_of_nonneg_left hk (Nat.cast_nonneg (α := ℝ) m),
        mul_nonneg (Nat.cast_nonneg (α := ℝ) m) (Nat.cast_nonneg (α := ℝ) k)]
    obtain ⟨w, hm, he⟩ := hw t
    refine ⟨w, hm, he.trans ?_⟩
    rw [pow_add, div_mul_eq_div_div]; gcongr; linarith
  exact hcov.chain (by positivity) (by positivity)
    fun t ↦ (hv t).trans (le_add_of_nonneg_right (by positivity))

end Asymptotics.Intrinsic
end
