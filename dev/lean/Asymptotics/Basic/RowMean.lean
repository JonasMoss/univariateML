module
public import Asymptotics.Basic.Limit
import Mathlib.MeasureTheory.Function.LpSpace.InfiniteSum
import Mathlib.Analysis.PSeries
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

/-! # A strong law for arbitrarily coupled sample means

Each row has the distribution of an iid sample mean. Its relation to
other rows is unrestricted, as in a coupling of ordered samples.
A finite fourth moment gives summable fourth moments of the deviations.

## Deviations

This sufficient condition asks for a fourth moment. Ordinary nested iid
samples have a strong law under weaker integrability assumptions.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.RowMean

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem int_pow {X : Ω → ℝ} (h : MemLp X 4 P)
    {k : ℕ} (hk : k ≤ 4) : Integrable (fun x ↦ X x ^ k) P := by
  have h' : MemLp X k P := h.mono_exponent (by exact_mod_cast hk)
  exact h'.integrable_norm_pow'.mono'
    (h.aestronglyMeasurable.aemeasurable.pow_const k).aestronglyMeasurable
    (ae_of_all _ fun x ↦ by rw [norm_pow])

private theorem plus {X Y : Ω → ℝ} (hi : IndepFun X Y P)
    (hX : MemLp X 4 P) (hY : MemLp Y 4 P)
    (h₁ : (∫ x, X x ∂P) = 0) (h₂ : (∫ x, Y x ∂P) = 0) :
    (∫ x, (X x + Y x)^2 ∂P) = (∫ x, X x^2 ∂P) + (∫ x, Y x^2 ∂P) ∧
    (∫ x, (X x + Y x)^4 ∂P) = (∫ x, X x^4 ∂P) + (∫ x, Y x^4 ∂P) +
      6 * (∫ x, X x^2 ∂P) * (∫ x, Y x^2 ∂P) := by
  have hm (j k : ℕ) (hj : j ≤ 4) (hk : k ≤ 4) :
      Integrable (fun x ↦ X x^j * Y x^k) P ∧
      (∫ x, X x^j * Y x^k ∂P) = (∫ x, X x^j ∂P) * (∫ x, Y x^k ∂P) := by
    have h : IndepFun (fun x ↦ X x^j) (fun x ↦ Y x^k) P :=
      hi.comp (measurable_id.pow_const j) (measurable_id.pow_const k)
    exact ⟨h.integrable_mul (int_pow hX hj) (int_pow hY hk),
      h.integral_mul_eq_mul_integral (int_pow hX hj).1 (int_pow hY hk).1⟩
  obtain ⟨h11, e11⟩ := hm 1 1 (by decide) (by decide)
  obtain ⟨h13, e13⟩ := hm 1 3 (by decide) (by decide)
  obtain ⟨h31, e31⟩ := hm 3 1 (by decide) (by decide)
  obtain ⟨h22, e22⟩ := hm 2 2 (by decide) (by decide)
  constructor
  · simp_rw [show ∀ a b : ℝ, (a+b)^2 = a^2 + b^2 + 2 * (a^1*b^1) from
      fun a b ↦ by ring]
    rw [integral_add ((int_pow hX (by decide : 2 ≤ 4)).fun_add (int_pow hY (by decide : 2 ≤ 4)))
        (h11.const_mul 2), integral_add (int_pow hX (by decide)) (int_pow hY (by decide)),
      integral_const_mul, e11]
    simp only [pow_one, h₁, zero_mul, mul_zero, add_zero]
  · simp_rw [show ∀ a b : ℝ, (a+b)^4 = a^4 + b^4 +
        (4 * (a^1*b^3) + 4 * (a^3*b^1) + 6 * (a^2*b^2)) from fun a b ↦ by ring]
    rw [integral_add ((int_pow hX (le_refl 4)).fun_add (int_pow hY (le_refl 4)))
        (((h13.const_mul 4).fun_add (h31.const_mul 4)).fun_add (h22.const_mul 6)),
      integral_add (int_pow hX le_rfl) (int_pow hY le_rfl),
      integral_add ((h13.const_mul 4).fun_add (h31.const_mul 4)) (h22.const_mul 6),
      integral_add (h13.const_mul 4) (h31.const_mul 4), integral_const_mul, integral_const_mul,
      integral_const_mul, e13, e31, e22]
    simp only [pow_one, h₁, h₂, zero_mul, mul_zero, zero_add, mul_assoc]

private theorem fourth {X : ℕ → Ω → ℝ} (hi : iIndepFun X P) (hp : ∀ n, MemLp (X n) 4 P)
    (he : ∀ n, IdentDistrib (X n) (X 0) P P) (hm : (∫ x, X 0 x ∂P) = 0) (n : ℕ) :
    (∫ x, (∑ i ∈ Finset.range n, X i x)^4 ∂P) =
      n * (∫ x, X 0 x^4 ∂P) + 3 * n * (n-1 : ℝ) * (∫ x, X 0 x^2 ∂P)^2 := by
  let S (k : ℕ) (x : Ω) := ∑ i ∈ Finset.range k, X i x
  have h (k : ℕ) :
      (∫ x, (S k x)^2 ∂P) = k * (∫ x, X 0 x^2 ∂P) ∧
      (∫ x, (S k x)^4 ∂P) =
        k * (∫ x, X 0 x^4 ∂P) + 3 * k * (k-1 : ℝ) * (∫ x, X 0 x^2 ∂P)^2 := by
    induction k with
    | zero => simp [S]
    | succ k ih =>
      have hi' : IndepFun (S k) (X k) P := by
        simpa only [S, ← Finset.sum_apply] using
          hi.indepFun_finsetSum_of_notMem₀ (fun i ↦ (hp i).aestronglyMeasurable.aemeasurable)
            (Finset.notMem_range_self (n := k))
      have hp' : MemLp (S k) 4 P := memLp_finsetSum _ (fun i _ ↦ hp i)
      have hs : (∫ x, S k x ∂P) = 0 := by
        unfold S
        rw [integral_finsetSum _ (fun i _ ↦ (hp i).integrable (by norm_num))]
        exact Finset.sum_eq_zero fun i _ ↦ (he i).integral_eq.trans hm
      have hpow (j : ℕ) : (∫ x, X k x ^ j ∂P) = ∫ x, X 0 x ^ j ∂P :=
        ((he k).comp (measurable_id.pow_const j)).integral_eq
      have ha := plus hi' hp' (hp k) hs ((he k).integral_eq.trans hm)
      simp only [show ∀ x, S (k+1) x = S k x + X k x from fun x ↦ Finset.sum_range_succ _ k,
        ha.1, ha.2, ih.1, ih.2, hpow, Nat.cast_succ]
      constructor <;> ring
  exact (h n).2

variable {Ξ : Type*} [MeasurableSpace Ξ] {R : Measure Ξ} [IsProbabilityMeasure R]

/-- A strong law under arbitrary coupling across rows. Only the individual
row distributions of the centered statistics are used. -/
theorem tendsto_zero {X : ℕ → Ω → ℝ} (hi : iIndepFun X P) (hp : ∀ n, MemLp (X n) 4 P)
    (he : ∀ n, IdentDistrib (X n) (X 0) P P) (hm : (∫ x, X 0 x ∂P) = 0)
    {A : ℕ → Ξ → ℝ} (hA : ∀ n, IdentDistrib (A n)
      (fun x ↦ (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, X i x) R P) :
    ∀ᵐ w ∂R, Tendsto (fun n ↦ A n w) atTop (𝓝 0) := by
  let Z (n : ℕ) (w : Ξ) := A n w ^ 4
  let M (n : ℕ) := ∫ w, ‖Z n w‖ ∂R
  let a := ∫ x, X 0 x ^ 4 ∂P
  let v := ∫ x, X 0 x ^ 2 ∂P
  have hI (n : ℕ) : Integrable (Z n) R := by
    apply int_pow _ (le_refl 4)
    apply (hA n).symm.memLp_snd
    exact (memLp_finsetSum _ (fun i _ ↦ hp i)).const_mul _
  have hM (n : ℕ) : 0 ≤ M n := integral_nonneg fun _ ↦ norm_nonneg _
  have hB (n : ℕ) : M n ≤ (a + 3*v^2) * ((n : ℝ)^2)⁻¹ := by
    have h := ((hA n).comp (measurable_id.pow_const 4)).integral_eq
    change (∫ w, Z n w ∂R) =
      ∫ x, ((n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, X i x)^4 ∂P at h
    have heq : M n = ∫ w, Z n w ∂R := integral_congr_ae <|
      ae_of_all _ fun _ ↦ Real.norm_of_nonneg (by unfold Z; positivity)
    rw [heq, h]
    simp_rw [mul_pow]
    rw [integral_const_mul, fourth hi hp he hm]
    change (n : ℝ)⁻¹ ^ 4 * (n * a + 3 * n * (n-1 : ℝ) * v^2) ≤ _
    by_cases hn : n = 0
    · simp [hn]
    have hN : 1 ≤ (n : ℝ) := Nat.one_le_cast.mpr (Nat.pos_of_ne_zero hn)
    have hn' : 0 < (n : ℝ) := by linarith
    have ha : 0 ≤ a := integral_nonneg fun _ ↦ by positivity
    field_simp
    nlinarith only [mul_le_mul_of_nonneg_right hN ha, sq_nonneg v]
  have hs : Summable M :=
    Summable.of_nonneg_of_le hM hB
      ((Real.summable_nat_pow_inv.mpr (show 1 < 2 by decide)).mul_left _)
  have hsum : ∑' n, eLpNorm (Z n) 1 R ≠ ⊤ := by
    simp_rw [fun n ↦ eLpNorm_one_eq_lintegral_eNorm (hI n).1,
      fun n ↦ (ofReal_integral_norm_eq_lintegral_eNorm (hI n)).symm]
    rw [← ENNReal.ofReal_tsum_of_nonneg hM hs]
    exact ENNReal.ofReal_ne_top
  filter_upwards [summable_norm_of_tsum_eLpNorm_ne_top le_rfl hsum] with w hw
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  have ht := hw.tendsto_atTop_zero.sqrt.sqrt
  simpa only [Z, norm_pow, show 4 = 2 * 2 from rfl, pow_mul, sqrt_sq_eq_abs,
    ← pow_abs, abs_norm, sqrt_zero] using ht

/-- The statistic in each row has the law of a sample mean. -/
theorem tendsto {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : T → ℝ} (hf : Measurable f) (hp : MemLp f 4 ν)
    {A : ℕ → Ξ → ℝ} (hA : ∀ n, IdentDistrib (A n) (empiricalMean s f n) R P) :
    ∀ᵐ w ∂R, Tendsto (fun n ↦ A n w) atTop (𝓝 (∫ z, f z ∂ν)) := by
  let m := ∫ z, f z ∂ν
  let g (z : T) := f z - m
  let X (i : ℕ) := g ∘ s.obs i
  have hg : Measurable g := hf.sub_const _
  have hX : iIndepFun X P := s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)
  have hL (i : ℕ) : MemLp (X i) 4 P :=
    (s.law i).memLp_comp (hp.sub (memLp_const m))
  have hD (i : ℕ) : IdentDistrib (X i) (X 0) P P :=
    ((s.law i).identDistrib (s.law 0)).comp hg
  have h0 : (∫ x, X 0 x ∂P) = 0 := by
    change (∫ x, g (s.obs 0 x) ∂P) = 0
    rw [← integral_map (s.law 0).aemeasurable hg.aestronglyMeasurable, (s.law 0).map_eq]
    unfold g
    rw [integral_sub (hp.integrable (by norm_num)) (integrable_const _),
      integral_const, probReal_univ, one_smul]
    exact sub_self _
  let B (n : ℕ) (w : Ξ) := A n w - (n : ℝ)⁻¹ * n * m
  have hB (n : ℕ) : IdentDistrib (B n)
      (fun x ↦ (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, X i x) R P := by
    have h := (hA n).comp (measurable_id.sub_const ((n : ℝ)⁻¹ * n * m))
    convert h using 1
    · rfl
    funext x
    simp only [Function.comp_apply, X, g, empiricalMean, smul_eq_mul, id_eq,
      Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    ring
  filter_upwards [tendsto_zero hX hL hD h0 hB] with w hw
  have h := hw.add_const m
  rw [zero_add] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  simp [B, hn.ne']

end Asymptotics.RowMean
end
