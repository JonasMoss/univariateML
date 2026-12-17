module

public import Asymptotics.Basic.BoundaryQuadratic
public import Asymptotics.Families.NormalFaceFit

set_option linter.style.header false

/-!
# Comparing a normal fit to positive convolution widths

The expansion is relative to the normal at the same total mean and
standard deviation. Recenter its remainder at the fitted normal to make
the exact shape decision. Only the leading shape power and information
constant depend on the family.

## Deviations

This is a local deterministic theorem in standardized coordinates. The
sample expansion, two moment bounds and smallness of the comparison box
are hypotheses. An exterior likelihood bound is needed for a global win.
-/

@[expose] public section
open Filter Topology

namespace Asymptotics.NormalFaceFit
open BoundaryQuadratic

variable {n k : ℕ} {x : Fin n → ℝ} {a v r b C δ z m s t : ℝ}
  {gain : ℝ → ℝ → ℝ → ℝ}

/-- The gain over the normal at the same total mean and scale. -/
def Expansion (gain : ℝ → ℝ → ℝ → ℝ) (k : ℕ) (b C r z δ : ℝ) : Prop :=
  ∀ ⦃m s t : ℝ⦄, |m| ≤ δ → |s - 1| ≤ δ → 0 < t → t ≤ δ →
    |gain m s t - t^k * (z - b * t^k)| ≤
      C * t^k * ((r + |m| + |s - 1|)^2 + t * (r + |m| + |s - 1| + t^k))

/-- Sample conditions shared by all trials, with a the fitted or held mean. -/
structure Comparison (x : Fin n → ℝ) (a : ℝ) (gain : ℝ → ℝ → ℝ → ℝ)
    (k : ℕ) (b C r z δ : ℝ) : Prop where
  first_le : |first x| ≤ r
  second_le : |second x - 1| ≤ r
  center : a = first x ∨ a = 0
  small : 2 * r ≤ δ
  radius : δ ≤ 1 / 4
  constant_pos : 0 < C
  expand : Expansion gain k b C r z δ

noncomputable def excess (x : Fin n → ℝ) (a : ℝ) (gain : ℝ → ℝ → ℝ → ℝ)
    (m s t : ℝ) :=
  normal x m s - normal x a (scale x a) + gain m s t

namespace Comparison

variable (h : Comparison x a gain k b C r z δ)
include h

theorem radius_nonneg : 0 ≤ δ :=
  by linarith [h.small, (abs_nonneg _).trans h.first_le]

theorem normal_fit : 0 < scale x a ∧ (scale x a)^2 = second x - a^2 ∧
    |a| ≤ r ∧ |scale x a - 1| ≤ 2 * r :=
  fitted h.first_le h.second_le h.center (by linarith [h.small,h.radius])

theorem remainder (hm : |m| ≤ δ) (hs : |s - 1| ≤ δ) (ht : 0 < t) (ht' : t ≤ δ) :
    |gain m s t - t^k * (z - b * t^k)| ≤
      (4 * C * δ) * t^k * (4 * r + (|m - a| + |s - scale x a|) + t^k) := by
  obtain ⟨_,_,ha,hv⟩ := h.normal_fit
  apply (h.expand hm hs ht ht').trans
  have hr := (abs_nonneg _).trans h.first_le
  have hC := h.constant_pos
  let L := r + |m| + |s - 1|
  let R := 4 * r + (|m - a| + |s - scale x a|) + t^k
  have hL : 0 ≤ L := by unfold L; positivity
  have h₁ : L ≤ 3 * δ := by unfold L; linarith [h.small]
  have h₂ : L + t^k ≤ R := by
    have hma := abs_sub_le m a 0
    rw [sub_zero, sub_zero] at hma
    unfold L R
    linarith [abs_sub_le s (scale x a) 1]
  have h₃ : L^2 + t * (L + t^k) ≤ 4 * δ * R := by
    have hd := h.radius_nonneg
    nlinarith only [mul_le_mul_of_nonneg_right h₁ hL,
      mul_le_mul_of_nonneg_right ht' (show 0 ≤ L + t^k by positivity),
      mul_le_mul_of_nonneg_left h₂ hd, mul_nonneg hd (pow_nonneg ht.le k)]
  exact (mul_le_mul_of_nonneg_left h₃ (show 0 ≤ C * t^k by positivity)).trans (by
    unfold R
    exact le_of_eq (by ring))

theorem upper (ha : a = first x ∨ (a = 0 ∧ m = 0))
    (hm : |m| ≤ δ) (hs : |s - 1| ≤ δ) (ht : 0 < t) (ht' : t ≤ δ) :
    Upper b (1 / 16) (4 * C * δ) (4 * r) z (|m - a| + |s - scale x a|) (t^k)
      (excess x a gain m s t) := by
  obtain ⟨hv,he,_⟩ := h.normal_fit
  obtain ⟨h₁,h₂⟩ := abs_le.mp hs
  have hc := cost ha hv he (by linarith [h.radius]) (by linarith [h.radius])
  have H := (abs_le.mp (h.remainder hm hs ht ht')).2
  unfold excess Upper
  linarith

theorem trial (ht : 0 < t) (ht' : t ≤ δ) :
    t^k * (z - b * t^k) - 4 * C * δ * t^k * (4 * r + t^k) ≤ excess x a gain a (scale x a) t := by
  obtain ⟨_,_,ha,hv⟩ := h.normal_fit
  have H := (abs_le.mp (h.remainder (ha.trans (by linarith [h.small,h.radius_nonneg]))
    (hv.trans h.small) ht ht')).1
  simp only [sub_self, abs_zero, add_zero] at H
  unfold excess
  linarith

/-- Uniform exclusion down to arbitrarily small positive shape. -/
theorem negative (hc : 4 * C * δ ≤ 1 / 16) (hb : 2 * (4 * C * δ) < b)
    (hz : z ≤ -(4 * C * δ) * (4 * r)) (ha : a = first x ∨ (a = 0 ∧ m = 0))
    (hm : |m| ≤ δ) (hs : |s - 1| ≤ δ) (ht : 0 < t) (ht' : t ≤ δ) :
    excess x a gain m s t < 0 := by
  have := h.constant_pos
  have hd := h.radius_nonneg
  exact exclude (h.upper ha hm hs ht ht') (pow_pos ht k) (by positivity) hc hb hz

/-- Positive score gives a strict improvement at the fitted nuisance value. -/
theorem positive (hd : 0 < δ) (hk : 0 < k) (hz : 4 * C * δ * (4 * r) < z) :
    ∃ t : ℝ, 0 < t ∧ t ≤ δ ∧ 0 < excess x a gain a (scale x a) t := by
  have hl : ∀ᶠ t : ℝ in 𝓝 0, 4 * C * δ * (4 * r + t^k) < z - b * t^k := by
    apply (isOpen_lt (by fun_prop : Continuous fun t : ℝ => 4 * C * δ * (4 * r + t^k))
      (by fun_prop : Continuous fun t : ℝ => z - b * t^k)).eventually_mem
    simpa [zero_pow hk.ne'] using hz
  have hpos : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
  have hlt : ∀ᶠ t : ℝ in 𝓝[>] 0, t < δ := mem_nhdsWithin_of_mem_nhds (gt_mem_nhds hd)
  obtain ⟨t,ht,ht',ht''⟩ := (hpos.and (hlt.and (hl.filter_mono nhdsWithin_le_nhds))).exists
  exact ⟨t,ht,le_of_lt ht',improve (pow_pos ht k) ht'' (h.trial ht (le_of_lt ht'))⟩

/-- A positive-width optimizer can be compared directly with the projected
trial. If the projection vanishes, only the fitted normal is needed. -/
theorem optimizer {t₀ c : ℝ} (hc : 0 < c) (hc₀ : c ≤ 1 / 16) (hb : c ≤ b)
    (he : 8 * (4 * C * δ) ≤ c) (ha : a = first x ∨ (a = 0 ∧ m = 0))
    (hm : |m| ≤ δ) (hs : |s - 1| ≤ δ) (ht : 0 < t) (ht' : t ≤ δ)
    (hp : t₀ ^ k = projected b z) (ht₀ : 0 ≤ t₀) (hd : t₀ ≤ δ) (hk : 0 < k)
    (hn : 0 ≤ excess x a gain m s t)
    (hopt : 0 < t₀ → excess x a gain a (scale x a) t₀ ≤ excess x a gain m s t) :
    let w := projected b z
    let d := |m - a| + |s - scale x a|
    let e := 4 * C * δ * ((4 * r)^2 + w^2)
    c * (d^2 + (t^k - w)^2) ≤ 12 * e ∧
      |excess x a gain m s t - b * w^2| ≤ 5 * e := by
  have hU : Upper b c (4 * C * δ) (4 * r) z (|m - a| + |s - scale x a|) (t^k)
      (excess x a gain m s t) := by
    have H := h.upper ha hm hs ht ht'
    unfold Upper at H ⊢
    nlinarith only [H,mul_le_mul_of_nonneg_right hc₀ (sq_nonneg (|m - a| + |s - scale x a|))]
  have hl : t₀^k * (z - b * t₀^k) - 4 * C * δ * t₀^k * (4 * r + t₀^k) ≤
      excess x a gain m s t := by
    rcases ht₀.eq_or_lt with h₀ | h₀
    · simpa [← h₀, zero_pow hk.ne'] using hn
    · exact (h.trial h₀ hd).trans (hopt h₀)
  have := h.constant_pos
  have := h.radius_nonneg
  have H := localization hU (pow_pos ht k).le (by positivity) hc hb he hp hl
  rw [hp] at H
  exact ⟨H.1.trans_eq (by ring), H.2.trans_eq (by ring)⟩

end Comparison
end Asymptotics.NormalFaceFit
