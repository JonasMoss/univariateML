module

public import Asymptotics.Families.GEVFullShift
public import Asymptotics.Families.GEVFullInfo
public import Asymptotics.Endpoint.UnitSpacing
import all Asymptotics.Families.GEVHeldChord

set_option linter.style.header false

/-!
# The profiled likelihood at its global maximum

Compare the winner with contact and a positive-clearance trial.
The fixed-endpoint expansion now has an error linear in depth as
well as a quadratic term. Both errors vanish at zero depth.

## Deviations

These deterministic bounds require local control of the winning
parameters, but no rate of convergence for either one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a b d e m u : ℝ}

variable {K C ε δ z : ℝ}

structure Control (D : Fin n → ℝ) (a m z K C ε δ η : ℝ) : Prop where
  size : 0 < n
  scale : 0 < a
  minimum : 0 < m
  lower : ∀ i, m ≤ D i
  gap : n * m ≤ C
  radius : 0 < η
  localShape : η ≤ 1
  smallGap : m < η
  bound : 0 < K
  inverseMoment : ∑ i, GPDJoint.Unit.moment (D i) ≤ n * K
  small : 0 < ε
  half : ε ≤ 1/2
  upperError : 2*ε + a*ε^2 ≤ δ/2 * info a
  lowerError : ε*C + 2*ε*C^2 + 2*C*ε + 2*a⁻¹*(2*ε + ε*C) ≤ δ/2 * info a
  sizeError : 2*a⁻¹*(6+4*K)*C ≤ δ/2 * info a * sqrt n
  smooth : ∀ b : ℝ, 1 ≤ b → b < 1 + η →
    let t := sqrt n * (b-1)
    |2 * (objective D a 0 b - objective D a 0 1) - info a * (2*z*t - t^2)| ≤ ε*(t+t^2)
  regular : ∀ b u : ℝ, 1 ≤ b → b < 1 + η → |u| < η → (∀ i, 0 ≤ D i + u) →
    1/2 ≤ moment D a u b ∧ |drift D a u b - 1| ≤ ε/2 ∧
      UnitScale.drift D (a/b) u b ≤ 1 + (b-1)*K


variable {D : Fin n → ℝ} {η : ℝ}

theorem Control.shift (H : Control D a m z K C ε δ η)
    (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η) (h : 0 < m + u) :
    ∃ q k : ℝ, 1/2 ≤ q ∧ q ≤ 2 ∧ -k ≤ (b-1)*(6+4*K) ∧ k ≤ ε ∧
      gain D a m u b = 2 * (objective D a 0 b - objective D a 0 1) +
        2 * (sqrt n * (b-1)) * logShift D m (m+u) -
        2 * (n / a) * (q * (m+u) + k*m) := by
  apply gain_identity D H.size H.scale hb (by linarith [H.localShape]) H.minimum H.lower h hu
    H.smallGap H.half H.bound
  intro x hx hs
  have hd := H.regular b x hb hb' hx hs
  have h1 := H.regular 1 x le_rfl (by linarith [H.radius]) hx hs
  exact ⟨hd.1,h1.1,hd.2.1,h1.2.1,hd.2.2⟩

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
  have hL := GPDJoint.Unit.shift_upper D H.size H.minimum H.lower h H.inverseMoment hr
  obtain ⟨q,k,hq,_,hk,_,he⟩ := H.shift hb hb' hu h
  have hB := (abs_le.mp (H.smooth b hb hb')).2
  have ht : 0 ≤ t := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hb)
  have hε := H.small
  have ha := H.scale
  have hk' := H.bound
  have haux : gain D a m u b - ε*t ≤ info a * (2*z*t-t^2+δ/2*(t+t^2)) := by
    refine UnitScale.upper_separate H.scale ht (mul_nonneg (Nat.cast_nonneg n) h.le)
      (mul_nonneg (Nat.cast_nonneg n) H.minimum.le) H.gap (sub_nonneg.mpr hb)
      (by positivity : 0 < 6 + 4*K) (N := sqrt n) rfl hq hk hL
      (B := 2 * (objective D a 0 b - objective D a 0 1) - ε*t)
      ?_ ?_ H.upperError H.sizeError
    · unfold t
      linarith only [hB,mul_nonneg hε.le (sq_nonneg (sqrt (n : ℝ) * (b-1)))]
    rw [he, div_eq_mul_inv]
    unfold t
    ring
  have hd : ε ≤ δ/2 * info a := by linarith [H.upperError,mul_nonneg ha.le (sq_nonneg ε)]
  linarith only [haux,mul_le_mul_of_nonneg_right hd ht,
    mul_nonneg (hε.le.trans hd) (sq_nonneg t)]

theorem Control.trial (H : Control D a m z K C ε δ η)
    (hz : max z 0 ≤ C) (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η)
    (ht : sqrt n * (b - 1) = max z 0) (hh : m + u = ε / n)
    (hl : -ε ≤ logShift D m (ε / n)) :
    info a * (max z 0)^2 ≤ gain D a m u b + δ * info a := by
  have hn : 0 < (n : ℝ) := by exact_mod_cast H.size
  have h : 0 < m+u := hh.symm ▸ div_pos H.small hn
  obtain ⟨q,k,_,hq,_,hk,he⟩ := H.shift hb hb' hu h
  have hB := (abs_le.mp (H.smooth b hb hb')).1
  rw [← hh] at hl
  let t := sqrt n * (b-1)
  have ht0 : 0 ≤ t := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hb)
  have htC : t ≤ C := ht.trans_le hz
  have hε := H.small
  have haux : info a * (max z 0)^2 ≤ gain D a m u b + ε*t + δ/2 * info a := by
    refine UnitScale.lower_separate H.scale ht htC
      (mul_nonneg (Nat.cast_nonneg n) H.minimum.le) H.gap H.small hq hk hl
      (B := 2 * (objective D a 0 b - objective D a 0 1) + ε*t) ?_ ?_ ?_
    · unfold t
      linarith only [hB,mul_nonneg hε.le (sq_nonneg (sqrt (n : ℝ) * (b-1)))]
    · rw [he, div_eq_mul_inv]
      have hh' : (n : ℝ)*(m+u) = ε := by rw [hh, mul_div_cancel₀ _ hn.ne']
      unfold t
      linear_combination -2*a⁻¹*q*hh'
    linarith only [H.lowerError,mul_nonneg hε.le (ht0.trans htC)]
  have ha := H.scale
  have hC := ht0.trans htC
  linarith only [haux,mul_le_mul_of_nonneg_left htC hε.le,H.lowerError,
    show 0 ≤ 2*ε*C^2 + 2*C*ε + 2*a⁻¹*(2*ε + ε*C) by positivity]

theorem Control.winner (H : Control D a m z K C ε δ η)
    (hz : max z 0 ≤ C) (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η)
    (hs : (m + u = 0 ∧ b = 1) ∨ 0 < m + u)
    (hr : 2 * (m + u) ^ (1 / 4 : ℝ) * K ≤ ε)
    (hsize : C / sqrt n < η) (hscale : (C + ε) / n < η)
    (hl : -ε ≤ logShift D m (ε / n))
    (hm : ∀ x y : ℝ, 1 ≤ y → (∀ i, 0 < D i + x ∨ (D i + x = 0 ∧ y = 1)) →
      0 < moment D a x y → objective D a x y ≤ objective D a u b) :
    let t := sqrt n * (b-1)
    let U := 2*z*t - t^2 + δ*(t + t^2)
    0 ≤ U ∧ (max z 0)^2 ≤ U + δ := by
  intro t U
  have hn : 0 < (n : ℝ) := by exact_mod_cast H.size
  have hp := H.scale
  have hcmp (x y : ℝ) (hy : 1 ≤ y) (hy' : y < 1 + η) (hx : |x| < η)
      (hxy : ∀ i, 0 < D i + x ∨ (D i + x = 0 ∧ y = 1)) :
      objective D a x y ≤ objective D a u b := by
    have hl (i) : 0 ≤ D i + x := (hxy i).elim le_of_lt (fun h ↦ h.1.ge)
    exact hm x y hy hxy (lt_of_lt_of_le (by norm_num) (H.regular y x hy hy' hx hl).1)
  have hcontact : objective D a (-m) 1 ≤ objective D a u b := by
    apply hcmp _ _ le_rfl (by linarith [H.radius])
      (by rw [abs_neg, abs_of_pos H.minimum]; exact H.smallGap)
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
  have hfit := hcmp x y hy hy' hx' (fun i ↦ Or.inl (by linarith [div_pos hε hn,H.lower i]))
  unfold gain at hU hT
  constructor
  · exact nonneg_of_mul_nonneg_right (by linarith only [hU,hcontact] : 0 ≤ info a * U) hJ
  apply le_of_mul_le_mul_left _ hJ
  linarith only [hfit,hT,hU]

end Asymptotics.Endpoint.GEV.UnitFull

end
