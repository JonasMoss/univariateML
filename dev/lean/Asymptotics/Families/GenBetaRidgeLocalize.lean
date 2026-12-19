module

public import Asymptotics.Families.GenBetaRidgeLikelihood

set_option linter.style.header false

/-! # Localization by a fixed-power likelihood boundary

Concavity interpolates from any nonnegative trial to the true rate and
shape, whose gain is zero. Strict negativity on a diamond boundary
therefore confines every nonnegative trial to its interior.

## Deviations

Only the power is held fixed. The result is deterministic and uses
only the feasible part of the boundary.
-/

public section
open Real Set
namespace Asymptotics.GenBetaRidge

theorem localize_radius {n : ℕ} (x : Fin n → ℝ) {a R : ℝ} (ha : 0 < a) (hR : 0 < R)
    (h : ∀ u v : ℝ, 0 < 1 + u → 0 < 1 + v → |u| + |v| = R →
      gain x a (1 + u) (1 + v) < 0)
    {l q : ℝ} (hl : 0 < l) (hq : 0 < q) (hw : 0 ≤ gain x a l q) :
    |l - 1| + |q - 1| < R := by
  by_contra! hout
  let t := R / (|l - 1| + |q - 1|)
  have hd := hR.trans_le hout
  have ht : 0 < t := div_pos hR hd
  have ht' : 0 ≤ 1 - t := sub_nonneg.mpr ((div_le_one hd).mpr hout)
  have hp {y : ℝ} (hy : 0 < y) : 0 < 1 + t * (y - 1) := by
    linarith [mul_pos ht hy]
  have he : |t * (l - 1)| + |t * (q - 1)| = R := by
    rw [abs_mul, abs_mul, abs_of_pos ht, ← mul_add, div_mul_cancel₀ _ hd.ne']
  have hz : gain x a 1 1 = 0 := by simp [gain, point, partition]
  have hm : (l, q) ∈ Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ) := ⟨hl, hq⟩
  have h₀ : ((1, 1) : ℝ × ℝ) ∈ Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ) := ⟨one_pos, one_pos⟩
  have hc := (gain_concave x ha).2 hm h₀ ht.le ht' (by ring)
  simp only [Prod.fst_add, Prod.snd_add, Prod.smul_fst, Prod.smul_snd,
    smul_eq_mul, hz, mul_zero, add_zero, mul_one] at hc
  have hb := h _ _ (hp hl) (hp hq) he
  rw [show 1 + t * (l - 1) = t * l + (1 - t) by ring,
      show 1 + t * (q - 1) = t * q + (1 - t) by ring] at hb
  exact hb.not_ge ((mul_nonneg ht.le hw).trans hc)

theorem compact_localize {n : ℕ} (x : Fin n → ℝ) {a : ℝ} (ha : 0 < a)
    (h : ∀ u v : ℝ, 0 < 1 + u → 0 < 1 + v → |u| + |v| = 1 →
      gain x a (1 + u) (1 + v) < 0)
    {l q : ℝ} (hl : 0 < l) (hq : 0 < q) (hw : 0 ≤ gain x a l q) :
    |l - 1| + |q - 1| < 1 :=
  localize_radius x ha one_pos h hl hq hw

#print axioms compact_localize

end Asymptotics.GenBetaRidge
end
