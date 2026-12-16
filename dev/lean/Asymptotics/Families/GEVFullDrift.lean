module

public import Asymptotics.Families.GEVFullShift
public import Asymptotics.Families.GEVFullMoment
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Uniform control of the profiled GEV endpoint derivative

The unprofiled endpoint derivative controls changes of the empirical
power mean. This keeps the denominator away from zero on every short
feasible path, including at contact.

## Deviations

The bounds apply on sets with bounded normalized mean fluctuation.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a b u δ ε : ℝ}

theorem moment_shift (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b)
    (hb' : b ≤ 2) (hd : ∀ i, 0 < D i) (hs : ∀ i, 0 ≤ D i + u)
    (hD : ∀ x : ℝ, |x| ≤ |u| → (∀ i, 0 ≤ D i + x) →
      |UnitScale.drift D (a / b) x b - 1| ≤ 1) :
    |moment D a u b - moment D a 0 b| ≤ 4 / a * |u| := by
  have h (x : ℝ) := (moment_deriv D hn ha hb (x*u)).comp x
    ((hasDerivAt_id' x).mul_const u)
  obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope
    (f := fun x ↦ moment D a (x*u) b)
    (f' := fun x ↦ b / a * UnitScale.drift D (a/b) (x*u) b * (1*u))
    zero_lt_one (fun x _ ↦ (h x).continuousAt.continuousWithinAt) (fun x _ ↦ h x)
  have hx' : |x*u| ≤ |u| := by
    rw [abs_mul, abs_of_pos hx.1]
    exact mul_le_of_le_one_left (abs_nonneg _) hx.2.le
  have hv (i) : 0 ≤ D i + x*u := by
    linarith only [mul_nonneg hx.1.le (hs i), mul_nonneg (sub_nonneg.mpr hx.2.le) (hd i).le]
  have hd' := abs_le.mp (hD (x*u) hx' hv)
  have h₁ : 0 ≤ UnitScale.drift D (a/b) (x*u) b := by linarith only [hd'.1]
  have h₂ : b / a * UnitScale.drift D (a/b) (x*u) b ≤ 4 / a := by
    rw [div_mul_eq_mul_div]
    exact div_le_div_of_nonneg_right (by nlinarith only [hb', hd'.2, h₁]) ha.le
  have hb₀ := one_pos.trans_le hb
  simp only [one_mul,zero_mul,sub_zero,div_one] at he
  rw [← he, abs_mul, abs_of_nonneg (by positivity :
    0 ≤ b / a * UnitScale.drift D (a/b) (x*u) b)]
  exact mul_le_mul_of_nonneg_right h₂ (abs_nonneg _)

private theorem ratio_bound {r p : ℝ} (hd : δ ≤ 1 / 8) (he : δ ≤ ε / 32)
    (hb : 1 ≤ b) (hb' : b ≤ 1 + δ) (hr : |r - 1| ≤ δ) (hp : |p - 1| ≤ 3 * δ) :
    1 / 2 ≤ p ∧ |b * r / p - 1| ≤ ε / 2 := by
  obtain ⟨hp₁,hp₂⟩ := abs_le.mp hp
  have hδ := (abs_nonneg _).trans hr
  have hε : 0 ≤ ε := by linarith
  have hp₀ : 1 / 2 ≤ p := by linarith
  have h₀ : 0 < p := by linarith
  have h : |b * r - 1| ≤ 3 * δ := by
    have h₁ := mul_le_mul_of_nonneg_left hr (one_pos.trans_le hb).le
    have h₂ := mul_le_mul_of_nonneg_right (show b ≤ 2 by linarith) hδ
    rw [← abs_of_nonneg (one_pos.trans_le hb).le, ← abs_mul] at h₁
    rw [abs_of_nonneg (one_pos.trans_le hb).le] at h₁
    exact abs_le.mpr ⟨by linarith [(abs_le.mp h₁).1], by linarith [(abs_le.mp h₁).2]⟩
  refine ⟨hp₀, ?_⟩
  rw [div_sub_one h₀.ne',abs_div,abs_of_pos h₀,div_le_iff₀ h₀]
  have h'' := mul_le_mul_of_nonneg_left hp₀ (show 0 ≤ ε / 2 by positivity)
  exact abs_le.mpr ⟨by linarith [(abs_le.mp h).1], by linarith [(abs_le.mp h).2]⟩

theorem regular [IsProbabilityMeasure P] (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) :
    ∃ K > (0 : ℝ), ∀ C > (0 : ℝ), ∀ ε > (0 : ℝ), ∃ η > (0 : ℝ),
      ∀ᶠ nw in highProbability P,
        let D := fun i : Fin nw.1 ↦ s.obs i nw.2
        |base s nw.1 nw.2 / a| ≤ C →
          (∀ i, 0 < D i) ∧ (∑ i, GPDJoint.Unit.moment (D i) ≤ nw.1 * K) ∧
          ∀ b u : ℝ, 1 ≤ b → b < 1 + η → |u| < η → (∀ i, 0 ≤ D i + u) →
            1 / 2 ≤ moment D a u b ∧ |drift D a u b - 1| ≤ ε / 2 ∧
            UnitScale.drift D (a / b) u b ≤ 1 + (b - 1) * K ∧
            |moment D a u b - moment D a 0 b| ≤ (4 / a) * |u| := by
  obtain ⟨K,hK,hD⟩ := UnitScale.uniform_drift ha s
  refine ⟨K,hK,?_⟩
  intro C _ ε hε
  let δ := min (1/8) (ε/32)
  have hδ : 0 < δ := by unfold δ; positivity
  have hδ₁ : δ ≤ 1/8 := min_le_left _ _
  have hδ₂ : δ ≤ ε/32 := min_le_right _ _
  obtain ⟨r,hr,hr'⟩ := hD δ hδ
  obtain ⟨R,hR,hR'⟩ := uniform_moment ha s 1 one_pos
  let η := min (min r R) (min δ (min (δ / (4/a)) (δ / (1 + |cross a|))))
  have hη : 0 < η := by unfold η; positivity
  have hηr : η ≤ r := (min_le_left _ _).trans (min_le_left _ _)
  have hηR : η ≤ R := (min_le_left _ _).trans (min_le_right _ _)
  have hηδ : η ≤ δ := (min_le_right _ _).trans (min_le_left _ _)
  have hη' : η ≤ min (δ / (4/a)) (δ / (1 + |cross a|)) :=
    (min_le_right _ _).trans (min_le_right _ _)
  have hN := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  refine ⟨η,hη,?_⟩
  filter_upwards [hr',hR',highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hN.eventually (eventually_ge_atTop (C / δ)))]
    with nw hd hv hn hlarge
  rcases nw with ⟨n,w⟩
  dsimp only [Function.comp_apply] at *
  let D := fun i : Fin n ↦ s.obs i w
  intro hbd
  have h₀ : |moment D a 0 1 - 1| ≤ δ := by
    rw [← base_moment ha s n hn w, abs_mul, abs_of_nonneg (sqrt_nonneg _)] at hbd
    apply le_of_mul_le_mul_left _ (show 0 < sqrt (n : ℝ) by positivity)
    exact hbd.trans ((div_le_iff₀ hδ).mp hlarge)
  refine ⟨hd.1, hd.2.1, ?_⟩
  intro b u hb hb' hu hs
  have hb₀ := one_pos.trans_le hb
  have hb₁ : b ≤ 1 + δ := by linarith
  have hb₂ : b ≤ 2 := by linarith
  have hσ : a / 2 ≤ a / b := div_le_div_of_nonneg_left ha.le hb₀ hb₂
  have hσ' : a / b ≤ 2*a := (div_le_self ha.le hb).trans (by linarith)
  have hD' (x : ℝ) (hx : |x| ≤ |u|) (h : ∀ i, 0 ≤ D i + x) :=
    hd.2.2 (a/b) x b hσ hσ' ((hx.trans_lt hu).trans_le hηr) hb
      (by linarith only [hb',hηr]) h
  obtain ⟨h₁,h₂⟩ := hD' u le_rfl hs
  have hd' := moment_shift D hn ha hb hb₂ hd.1 hs (fun x hx h ↦
    (hD' x hx h).1.trans (by linarith only [hδ₁]))
  have h₃ : |moment D a u b - moment D a 0 b| ≤ δ := by
    apply hd'.trans
    rw [mul_comm]
    exact (le_div_iff₀ (by positivity : 0 < 4 / a)).mp
      (hu.le.trans (hη'.trans (min_le_left _ _)))
  obtain ⟨v,hv',he⟩ := hv b hb (by linarith only [hb', hηR])
  have h₄ : |moment D a 0 b - moment D a 0 1| ≤ δ := by
    have h : |v| ≤ 1 + |cross a| := by
      simpa only [sub_add_cancel] using
        (abs_add_le (v - cross a) (cross a)).trans (add_le_add_left hv' _)
    change moment D a 0 b = moment D a 0 1 + (b-1)*v at he
    rw [he,add_sub_cancel_left,abs_mul,abs_of_nonneg (sub_nonneg.mpr hb)]
    refine (mul_le_mul_of_nonneg_left h (sub_nonneg.mpr hb)).trans ?_
    exact (le_div_iff₀ (by positivity : 0 < 1 + |cross a|)).mp
      ((show b - 1 ≤ η by linarith only [hb']).trans (hη'.trans (min_le_right _ _)))
  have hp : |moment D a u b - 1| ≤ 3 * δ := by
    exact abs_le.mpr ⟨by linarith only [(abs_le.mp h₃).1,(abs_le.mp h₄).1,(abs_le.mp h₀).1],
      by linarith only [(abs_le.mp h₃).2,(abs_le.mp h₄).2,(abs_le.mp h₀).2]⟩
  have h := ratio_bound hδ₁ hδ₂ hb hb₁ h₁ hp
  exact ⟨h.1,h.2,h₂,hd'⟩

end Asymptotics.Endpoint.GEV.UnitFull

end
