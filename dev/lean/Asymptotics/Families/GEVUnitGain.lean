module

public import Asymptotics.Families.GEVUnitShift

set_option linter.style.header false

/-!
# Two bounds on the held-scale likelihood gain

The upper error is zero at depth zero. A trial at the positive part of
the score supplies a matching lower value up to an additive error.

## Deviations

Deterministic inequalities on a sample with controlled moments and
curvature. Only the score and the scaled extreme need a fixed bound.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b d e : ℝ}

variable {u m K C ε δ t z q L B g J N w y r : ℝ}

/-- The regular loss per unit of clearance is q. Moving from truth to
contact at the fitted exponent instead of one adds k per unit of gap.
The upper comparison only requires a one-sided bound on this difference. -/
theorem upper_separate {k : ℝ} (ha : 0 < a) (ht : 0 ≤ t) (hy : 0 ≤ y) (hr : 0 ≤ r)
    (hr' : r ≤ C) (hw : 0 ≤ w) (hK : 0 < K) (htw : t = N * w)
    (hq : 1 / 2 ≤ q) (hq' : -k ≤ w * K) (hl : L ≤ ε * sqrt y)
    (hb : B ≤ J * (2 * z * t - t ^ 2) + 2 * ε * t ^ 2)
    (he : g = B + 2 * t * L - 2 * a⁻¹ * (q * y + k * r))
    (hε : 2 * ε + a * ε ^ 2 ≤ δ * J) (hN : 2 * a⁻¹ * K * C ≤ δ * J * N) :
    g ≤ J*(2*z*t - t^2 + δ*(t + t^2)) := by
  have hi := inv_pos.mpr ha
  have hsq := mul_nonneg hi.le (sq_nonneg (sqrt y - a*ε*t))
  have hm : 2*t*(ε * sqrt y) ≤ a⁻¹*y + a*ε^2*t^2 := by
    rw [sub_sq, sq_sqrt hy, mul_add, mul_sub] at hsq
    field_simp at hsq ⊢
    linarith
  have hy' := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hq hy)
    (show 0 ≤ 2*a⁻¹ by positivity)
  have hr'' : 2*a⁻¹*(-k*r) ≤ δ*J*t := by
    rw [htw]
    have h := mul_le_mul hq' hr' hr (mul_nonneg hw hK.le)
    linarith only [mul_le_mul_of_nonneg_left h (show 0 ≤ 2*a⁻¹ by positivity),
      mul_le_mul_of_nonneg_right hN hw]
  linarith only [he,hb,hm,hy',hr'',mul_le_mul_of_nonneg_left hl (show 0 ≤ 2*t by positivity),
    mul_le_mul_of_nonneg_right hε (sq_nonneg t)]

theorem upper_scalar (ha : 0 < a) (ht : 0 ≤ t) (hy : 0 ≤ y) (hr : 0 ≤ r)
    (hr' : r ≤ C) (hw : 0 ≤ w) (hK : 0 < K) (htw : t = N * w)
    (hq : 1 / 2 ≤ q) (hq' : q ≤ 1 + w * K) (hl : L ≤ ε * sqrt y)
    (hb : B ≤ J * (2 * z * t - t ^ 2) + 2 * ε * t ^ 2)
    (he : g = B + 2 * t * L - 2 * a⁻¹ * (q * y + (1 - q) * r))
    (hε : 2 * ε + a * ε ^ 2 ≤ δ * J) (hN : 2 * a⁻¹ * K * C ≤ δ * J * N) :
    g ≤ J*(2*z*t - t^2 + δ*(t + t^2)) := by
  exact upper_separate ha ht hy hr hr' hw hK htw hq
    (k := 1 - q) (by linarith only [hq']) hl hb he hε hN

theorem lower_separate {k : ℝ} (ha : 0 < a) (ht : t = max z 0) (ht' : t ≤ C)
    (hr : 0 ≤ r) (hr' : r ≤ C) (hε : 0 < ε)
    (hq : q ≤ 2) (hk : k ≤ ε) (hl : -ε ≤ L)
    (hb : J * (2 * z * t - t ^ 2) - 2 * ε * t ^ 2 ≤ B)
    (he : g = B + 2 * t * L - 2 * a⁻¹ * (q * ε + k * r))
    (hsmall : 2 * ε * C ^ 2 + 2 * C * ε + 2 * a⁻¹ * (2 * ε + ε * C) ≤ δ * J) :
    J * (max z 0)^2 ≤ g + δ*J := by
  have ht0 : 0 ≤ t := ht.symm ▸ le_max_right z 0
  have ht2 : 2*z*t - t^2 = t^2 := by
    rw [ht]
    rcases le_total z 0 with h | h
    · simp [max_eq_right h]
    rw [max_eq_left h]
    ring
  rw [ht2] at hb
  have hL : -(2*C*ε) ≤ 2*t*L := by
    linarith only [mul_le_mul_of_nonneg_left hl (show 0 ≤ 2*t by positivity),
      mul_le_mul_of_nonneg_right ht' hε.le]
  have hv : q*ε + k*r ≤ 2*ε + ε*C := by
    exact add_le_add (mul_le_mul_of_nonneg_right hq hε.le)
      (mul_le_mul hk hr' hr hε.le)
  rw [← ht]
  linarith only [hb,hL,he,hsmall,
    mul_le_mul_of_nonneg_left hv (show 0 ≤ 2*a⁻¹ by positivity),
    mul_le_mul_of_nonneg_left (pow_le_pow_left₀ ht0 ht' 2) (show 0 ≤ 2*ε by positivity)]

theorem lower_scalar (ha : 0 < a) (ht : t = max z 0) (ht' : t ≤ C)
    (hr : 0 ≤ r) (hr' : r ≤ C) (hε : 0 < ε) (hε' : ε ≤ 1 / 2)
    (hq : |q - 1| ≤ ε) (hl : -ε ≤ L)
    (hb : J * (2 * z * t - t ^ 2) - 2 * ε * t ^ 2 ≤ B)
    (he : g = B + 2 * t * L - 2 * a⁻¹ * (q * ε + (1 - q) * r))
    (hsmall : 2 * ε * C ^ 2 + 2 * C * ε + 2 * a⁻¹ * (2 * ε + ε * C) ≤ δ * J) :
    J * (max z 0)^2 ≤ g + δ*J := by
  obtain ⟨hu,hu'⟩ := abs_le.mp hq
  exact lower_separate ha ht ht' hr hr' hε (q := q) (k := 1 - q)
    (by linarith) (by linarith) hl hb he hsmall

structure Control (D : Fin n → ℝ) (a m z K C ε δ η : ℝ) : Prop where
  size : 0 < n
  scale : 0 < a
  minimum : 0 < m
  lower : ∀ i, m ≤ D i
  gap : n * m ≤ C
  radius : 0 < η
  bound : 0 < K
  moment : ∑ i, GPDJoint.Unit.moment (D i) ≤ n * K
  small : 0 < ε
  half : ε ≤ 1/2
  upperError : 2*ε + a*ε^2 ≤ δ * info a
  lowerError : 2*ε*C^2 + 2*C*ε + 2*a⁻¹*(2*ε + ε*C) ≤ δ * info a
  sizeError : 2*a⁻¹*K*C ≤ δ * info a * sqrt n
  smooth : ∀ b : ℝ, 1 ≤ b → b < 1 + η →
    let t := sqrt n * (b-1)
    |2 * (objective D a 0 b - objective D a 0 1) - info a * (2*z*t - t^2)| ≤ 2*ε*t^2
  regular : ∀ b u : ℝ, 1 ≤ b → b < 1 + η → |u| < η → (∀ i, 0 ≤ D i + u) →
    |drift D a u b - 1| ≤ ε ∧ drift D a u b ≤ 1 + (b-1)*K


variable {D : Fin n → ℝ} {η : ℝ}

theorem Control.upper (H : Control D a m z K C ε δ η)
    (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η)
    (hs : (m + u = 0 ∧ b = 1) ∨ 0 < m + u)
    (hr : 2 * (m + u) ^ (1 / 4 : ℝ) * K ≤ ε) :
    let t := sqrt n * (b-1)
    gain D a m u b ≤ info a * (2*z*t - t^2 + δ*(t + t^2)) := by
  intro t
  rcases hs with ⟨h,hb₁⟩ | h
  · have he : u = -m := by linarith
    simp [t, gain, he, hb₁]
  have hL := GPDJoint.Unit.shift_upper D H.size H.minimum H.lower h H.moment hr
  obtain ⟨q,hq,hq',he⟩ := gain_identity D H.size H.scale hb H.minimum H.lower h hu
    (fun x ↦ H.regular b x hb hb')
  have hB := (abs_le.mp (H.smooth b hb hb')).2
  have ht : 0 ≤ t := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hb)
  refine upper_scalar H.scale ht (mul_nonneg (Nat.cast_nonneg n) h.le)
    (mul_nonneg (Nat.cast_nonneg n) H.minimum.le) H.gap (sub_nonneg.mpr hb) H.bound
    (N := sqrt n) rfl (q := q) ?_ hq' hL (B := 2 * (objective D a 0 b - objective D a 0 1))
    ?_ ?_ H.upperError H.sizeError
  · linarith only [(abs_le.mp hq).1,H.half]
  · linarith only [hB]
  rw [he, div_eq_mul_inv]
  unfold t
  ring

theorem Control.trial (H : Control D a m z K C ε δ η)
    (hz : max z 0 ≤ C) (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η)
    (ht : sqrt n * (b - 1) = max z 0) (hh : m + u = ε / n)
    (hl : -ε ≤ logShift D m (ε / n)) :
    info a * (max z 0)^2 ≤ gain D a m u b + δ * info a := by
  have hn : 0 < (n : ℝ) := by exact_mod_cast H.size
  have h : 0 < m+u := hh.symm ▸ div_pos H.small hn
  obtain ⟨q,hq,_,he⟩ := gain_identity D H.size H.scale hb H.minimum H.lower h hu
    (fun x ↦ H.regular b x hb hb')
  have hB := (abs_le.mp (H.smooth b hb hb')).1
  rw [← hh] at hl
  refine lower_scalar H.scale ht (ht.trans_le hz)
    (mul_nonneg (Nat.cast_nonneg n) H.minimum.le) H.gap H.small H.half hq hl
    (B := 2 * (objective D a 0 b - objective D a 0 1)) ?_ ?_ H.lowerError
  · linarith only [hB]
  rw [he, div_eq_mul_inv]
  have hε : (n : ℝ)*(m+u) = ε := by rw [hh, mul_div_cancel₀ _ hn.ne']
  linear_combination -2*a⁻¹*q*hε

theorem Control.winner (H : Control D a m z K C ε δ η)
    (hz : max z 0 ≤ C) (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η)
    (hs : (m + u = 0 ∧ b = 1) ∨ 0 < m + u)
    (hr : 2 * (m + u) ^ (1 / 4 : ℝ) * K ≤ ε)
    (hsize : C / sqrt n < η) (hscale : (C + ε) / n < η)
    (hl : -ε ≤ logShift D m (ε / n))
    (hm : IsMaxOn (fitLikelihood D) (heldScaleDomain a 1) (candidate a u b)) :
    let t := sqrt n * (b-1)
    let U := 2*z*t - t^2 + δ*(t + t^2)
    0 ≤ U ∧ (max z 0)^2 ≤ U + δ := by
  intro t U
  have hn : 0 < (n : ℝ) := by exact_mod_cast H.size
  have hp := H.scale
  have hw (i) : 0 < D i + u ∨ (D i + u = 0 ∧ b = 1) := by
    rcases hs with ⟨h,hb₁⟩ | h
    · rcases (H.lower i).eq_or_lt with he | he
      · exact Or.inr ⟨by linarith, hb₁⟩
      exact Or.inl (by linarith)
    exact Or.inl (by linarith [H.lower i])
  obtain ⟨hw₁,hw₂⟩ := log_product hp hb D hw
  have hcmp (x y : ℝ) (hy : 1 ≤ y)
      (hx : ∀ i, 0 < D i + x ∨ (D i + x = 0 ∧ y = 1)) :
      objective D a x y ≤ objective D a u b := by
    obtain ⟨h1,h2⟩ := log_product hp hy D hx
    have h := Real.strictMonoOn_log.monotoneOn h1 hw₁ (hm (candidate_mem hp hy x))
    rw [h2, hw₂] at h
    exact h
  have hcontact : objective D a (-m) 1 ≤ objective D a u b := by
    apply hcmp _ _ le_rfl
    intro i
    rcases (H.lower i).eq_or_lt with he | he
    · exact Or.inr ⟨by linarith, rfl⟩
    exact Or.inl (by linarith)
  have hU : gain D a m u b ≤ info a * U := H.upper hb hb' hu hs hr
  have hJ := info_pos hp
  have hε := H.small
  let x := ε / n - m
  let y := 1 + max z 0 / sqrt n
  have hx : m + x = ε / n := by unfold x; ring
  have hy : 1 ≤ y := le_add_of_nonneg_right (div_nonneg (le_max_right _ _) (sqrt_nonneg _))
  have hy' : y < 1 + η := by
    unfold y
    exact add_lt_add_right ((div_le_div_of_nonneg_right hz (sqrt_nonneg _)).trans_lt hsize) _
  have hx' : |x| < η := by
    have hC := (le_max_right z 0).trans hz
    have hm' : m ≤ C / n := (le_div_iff₀ hn).mpr (by linarith only [H.gap])
    rw [add_div] at hscale
    unfold x
    exact abs_lt.mpr ⟨by linarith [div_pos hε hn], by linarith [H.minimum]⟩
  have ht : sqrt n * (y-1) = max z 0 := by
    rw [show y-1 = max z 0 / sqrt n by unfold y; ring, mul_div_cancel₀ _ (by positivity)]
  have hT := H.trial hz hy hy' hx' ht hx hl
  have hfit := hcmp x y hy (fun i ↦ Or.inl (by linarith [div_pos hε hn,H.lower i]))
  unfold gain at hU hT
  constructor
  · exact nonneg_of_mul_nonneg_right (by linarith only [hU,hcontact] : 0 ≤ info a * U) hJ
  apply le_of_mul_le_mul_left _ hJ
  linarith only [hfit,hT,hU]

end Asymptotics.Endpoint.GEV.UnitScale

end
