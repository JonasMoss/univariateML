module

public import Asymptotics.Families.GEVLocationShift
public import Asymptotics.Families.GEVLocationSmooth
public import Asymptotics.Endpoint.UnitSpacing
import all Asymptotics.Families.GEVHeldChord

set_option linter.style.header false

/-!
# The held-location likelihood at its global maximum

Compare the winner with contact and a positive-clearance trial.
A positive product forces the support alternative, allowing the same
argument to supply the endpoint equation whenever clearance is positive.

## Deviations

These deterministic bounds require local control of the winning
parameters, but no rate of convergence for either one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitLocation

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
  localScale : η ≤ a
  smallGap : m < η
  tolerance : ε ≤ δ
  moment : ∑ i, GPDJoint.Unit.moment (D i) ≤ n * K
  small : 0 < ε
  half : ε ≤ 1/2
  upperError : 2*ε + a*ε^2 ≤ δ * info a
  lowerError : 2*ε*C^2 + 2*C*ε + 2*a⁻¹*(2*ε + ε*C) ≤ δ * info a
  sizeError : 2*a⁻¹*2*C ≤ δ * info a * sqrt n
  smooth : ∀ b : ℝ, 1 ≤ b → b < 1 + η →
    let t := sqrt n * (b-1)
    |2 * (objective D a 0 b - objective D a 0 1) - info a * (2*z*t - t^2)| ≤ 2*ε*t^2
  regular : ∀ b u : ℝ, 1 ≤ b → b < 1 + η → |u| < η → (∀ i, 0 ≤ D i + u) →
    |drift D a u b - 1| ≤ ε/2 ∧ drift D a u b ≤ b * drift D a u 1


variable {D : Fin n → ℝ} {η : ℝ}

theorem Control.shift (H : Control D a m z K C ε δ η)
    (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η) (h : 0 < m + u) :
    ∃ q k : ℝ, 1/2 ≤ q ∧ q ≤ 2 ∧ -k ≤ (b-1)*2 ∧ k ≤ ε ∧
      gain D a m u b = 2 * (objective D a 0 b - objective D a 0 1) +
        2 * (sqrt n * (b-1)) * logShift D m (m+u) -
        2 * (n / a) * (q * (m+u) + k*m) := by
  apply gain_identity D H.size H.scale hb H.minimum H.lower h hu H.smallGap H.localScale H.half
  intro x hx hs
  have hd := H.regular b x hb hb' hx hs
  exact ⟨hd.1, (H.regular 1 x le_rfl (by linarith [H.radius]) hx hs).1, hd.2⟩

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
  obtain ⟨q,k,hq,_,hk,_,he⟩ := H.shift hb hb' hu h
  have hB := (abs_le.mp (H.smooth b hb hb')).2
  have ht : 0 ≤ t := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hb)
  refine UnitScale.upper_separate H.scale ht (mul_nonneg (Nat.cast_nonneg n) h.le)
    (mul_nonneg (Nat.cast_nonneg n) H.minimum.le) H.gap (sub_nonneg.mpr hb)
    (by norm_num : (0 : ℝ) < 2)
    (N := sqrt n) rfl hq hk hL (B := 2 * (objective D a 0 b - objective D a 0 1))
    ?_ ?_ H.upperError H.sizeError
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
  obtain ⟨q,k,_,hq,_,hk,he⟩ := H.shift hb hb' hu h
  have hB := (abs_le.mp (H.smooth b hb hb')).1
  rw [← hh] at hl
  refine UnitScale.lower_separate H.scale ht (ht.trans_le hz)
    (mul_nonneg (Nat.cast_nonneg n) H.minimum.le) H.gap H.small hq hk hl
    (B := 2 * (objective D a 0 b - objective D a 0 1)) ?_ ?_ H.lowerError
  · linarith only [hB]
  rw [he, div_eq_mul_inv]
  have hε : (n : ℝ)*(m+u) = ε := by rw [hh, mul_div_cancel₀ _ hn.ne']
  linear_combination -2*a⁻¹*q*hε

theorem Control.winner (H : Control D a m z K C ε δ η)
    (hz : max z 0 ≤ C) (hb : 1 ≤ b) (hb' : b < 1 + η) (hu : |u| < η)
    (hj : ∃ j, D j = m)
    (hr : 2 * (m + u) ^ (1 / 4 : ℝ) * K ≤ ε)
    (hsize : C / sqrt n < η) (hscale : (C + ε) / n < η)
    (hl : -ε ≤ logShift D m (ε / n))
    (hm : IsMaxOn (fitLikelihood D) (heldLocationDomain a) (candidate a u b)) :
    ScoreComparison (fun i ↦ D i - m) a z 0 0 b (m+u) 0 δ := by
  let t := sqrt n * (b-1)
  let U := 2*z*t - t^2 + δ*(t + t^2)
  have hn : 0 < (n : ℝ) := by exact_mod_cast H.size
  have hp := H.scale
  have ha0 : 0 < a + -m := by linarith [H.smallGap, H.localScale]
  have hau : 0 < a + u := by linarith [(abs_lt.mp hu).1,H.localScale]
  have hpos : 0 < fitLikelihood D (candidate a (-m) 1) := by
    apply (log_product D ha0 le_rfl).mpr
    intro i
    rcases (H.lower i).eq_or_lt with he | he
    · exact Or.inr ⟨by linarith, rfl⟩
    exact Or.inl (by linarith)
  have hw := hpos.trans_le (hm (candidate_mem ha0 le_rfl))
  have hs : (m + u = 0 ∧ b = 1) ∨ 0 < m + u := by
    obtain ⟨j,hj⟩ := hj
    simpa only [hj] using ((log_product D hau hb).mp hw j).symm
  have hcmp (x y : ℝ) (hx : 0 < a + x) (hy : 1 ≤ y)
      (hxy : 0 < fitLikelihood D (candidate a x y)) :
      objective D a x y ≤ objective D a u b := by
    have h := Real.strictMonoOn_log.monotoneOn hxy hw (hm (candidate_mem hx hy))
    rw [log_eq D hx hy hxy, log_eq D hau hb hw] at h
    exact h
  have hcontact := hcmp _ _ ha0 le_rfl hpos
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
  have hax : 0 < a+x := by linarith [(abs_lt.mp hx').1,H.localScale]
  have hfit := hcmp x y hax hy ((log_product D hax hy).mpr
    (fun i ↦ Or.inl (by linarith [div_pos hε hn,H.lower i])))
  unfold gain at hU hT
  refine ⟨hb, ⟨U,?_,?_,le_rfl⟩,?_,?_⟩
  · exact nonneg_of_mul_nonneg_right (by linarith only [hU,hcontact] : 0 ≤ info a * U) hJ
  · apply le_of_mul_le_mul_left _ hJ
    linarith only [hfit,hT,hU]
  · rcases hs with hs | h
    · exact Or.inl hs
    have hs' (i) : 0 < D i + u := by linarith [H.lower i]
    refine Or.inr ⟨h, drift D a u b, ?_, ?_⟩
    · exact (H.regular b u hb hb' hu (fun i ↦ (hs' i).le)).1.trans (by linarith [H.tolerance])
    simpa only [← add_assoc, sub_add_cancel] using interior_score D H.size hp hau hb hs' hm
  simp only [zero_mul,add_zero,sub_zero,abs_zero]
  exact mul_nonneg (hε.le.trans H.tolerance)
    (add_nonneg zero_le_one (mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hb)))

end Asymptotics.Endpoint.GEV.UnitLocation

end
