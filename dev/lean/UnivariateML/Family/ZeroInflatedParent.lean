module

public import UnivariateML.Family.Zero6Inflated

/-! With the parent fixed, inflation is the only remaining coordinate.
Deviations: the result takes the parent masses as inputs. Compatibility
requires positive mass for each observed positive count, and no positive
counts at a parent concentrated at zero. -/

@[expose] public section

open Set
namespace UnivariateML.Zero6Inflated

open Truncation

/-- For any fixed compatible parent, inflation is either completely
unidentified or uniquely determined by the clipped zero frequency. -/
theorem fixed_parent {P : Type*} {z k : ℕ} (hn : 0 < z + k) (x : Fin k → ℕ)
    (mass : P → ℕ → ℝ) (p : P) (hf : mass p 0 ∈ Icc (0 : ℝ) 1)
    (hp : ∀ i, 0 < mass p (x i)) (ha : mass p 0 = 1 → k = 0) :
    let f := mass p 0
    let F := fun r ↦ likelihood z x mass (p, r)
    let r₀ := (max f (zeroFraction z k) - f) / (1 - f)
    (∃ r ∈ Icc (0 : ℝ) 1, IsMaxOn F (Icc 0 1) r ∧ 0 < F r) ∧
    ∀ r ∈ Icc (0 : ℝ) 1, IsMaxOn F (Icc 0 1) r ↔ f = 1 ∨ r = r₀ := by
  intro f F r₀
  have he (r : ℝ) : F r = (f + (1-f)*r)^z * ∏ i, (1-r)*mass p (x i) := by
    simp only [F, likelihood, effective, f]
    rw [show r + (1-r)*mass p 0 = mass p 0 + (1-mass p 0)*r by ring]
  rcases hf.2.eq_or_lt with h | h
  · have hflat (r : ℝ) : F r = 1 := by
      rw [he, show f = 1 from h, Finset.prod_mul_distrib]
      have hk := ha h
      have : IsEmpty (Fin k) := hk.symm ▸ inferInstanceAs (IsEmpty (Fin 0))
      simp
    have hm (r : ℝ) : IsMaxOn F (Icc 0 1) r :=
      fun s _ ↦ le_of_eq ((hflat s).trans (hflat r).symm)
    exact ⟨⟨0, by simp, hm _, by rw [hflat]; norm_num⟩, fun r _ ↦
      ⟨fun _ ↦ Or.inl h, fun _ ↦ hm r⟩⟩
  have hlt : f < 1 := h
  have hd : 0 < 1 - f := sub_pos.mpr hlt
  have hL : 0 < ∏ i, mass p (x i) / (1-f) :=
    Finset.prod_pos fun i _ ↦ div_pos (hp i) hd
  have hm (r : ℝ) (hr : r ∈ Icc (0 : ℝ) 1) :
      IsMaxOn F (Icc 0 1) r ↔ f = 1 ∨ r = r₀ := by
    have eqn : F = fun s ↦
        bernoulli z k (f + (1-f)*s) * ∏ i, mass p (x i) / (1-f) := by
      funext s
      rw [he]
      exact Trunc3Zero.inflated_factorization z x f s hlt (mass p)
    rw [eqn, Trunc3Zero.inflated_clip hn hf.1 hlt hr hL, or_iff_right hlt.ne]
    unfold r₀
    rw [eq_div_iff hd.ne']
    constructor <;> intro h' <;> linarith
  have hsum : 0 < (z : ℝ) + k := by exact_mod_cast hn
  have hz : zeroFraction z k ≤ 1 := (div_le_one hsum).mpr (by simp)
  have hr : r₀ ∈ Icc (0 : ℝ) 1 := by
    exact ⟨div_nonneg (sub_nonneg.mpr (le_max_left _ _)) hd.le,
      (div_le_one hd).mpr (sub_le_sub (max_le hlt.le hz) (le_refl f))⟩
  have H := (hm r₀ hr).mpr (Or.inr rfl)
  refine ⟨⟨r₀, hr, H, lt_of_lt_of_le ?_ (H (a := 1/2) (by constructor <;> norm_num))⟩, hm⟩
  rw [he]
  have h0 : 0 ≤ f := hf.1
  exact mul_pos (pow_pos (by positivity) _) (Finset.prod_pos fun i _ ↦
    mul_pos (by norm_num) (hp i))

end UnivariateML.Zero6Inflated
