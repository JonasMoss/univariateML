module

public import Asymptotics.Families.EMGNormalMomentsLaw
public import Asymptotics.Families.EMGNormalMoments
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # The shape score signs after fitting a normal distribution

At standard normal truth the cubic sign agrees with sample skewness.
The quartic score has the opposite sign to excess kurtosis around either
the sample mean or the known centre. Both agreements hold with
probability tending to one.

## Deviations

The signs use the unnormalized third central moment and fourth cumulant,
so the comparisons remain defined even at zero empirical variance.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.EMGNormalMoments
open LeftEMGHighPolynomial (p3)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1
variable {n : ℕ} {x : Fin n → ℝ} {r : ℝ}

noncomputable def moment (x : Fin n → ℝ) (a : ℝ) (k : ℕ) :=
  (∑ i, (x i - a)^k) / (n:ℝ)

noncomputable def centre (x : Fin n → ℝ) (held : Bool) :=
  if held then 0 else (∑ i, x i) / (n:ℝ)

noncomputable def third (x : Fin n → ℝ) := moment x (centre x false) 3

noncomputable def excess (x : Fin n → ℝ) (held : Bool) :=
  moment x (centre x held) 4 - 3*(moment x (centre x held) 2)^2

private theorem cubic_identity (hn : 0 < n) (x : Fin n → ℝ) :
    let m := centre x false
    third x / 3 - (∑ i, p3 (x i)) / (n:ℝ) =
      -m * (moment x 0 2 - 1) + 2*m^3/3 := by
  have hp (u v : ℝ) : (u-v)^3 = u^3 - 3*u^2*v + 3*u*v^2 - v^3 := by ring
  simp only [third, moment, p3, sub_zero, hp, Finset.sum_sub_distrib,
    Finset.sum_add_distrib, Finset.sum_const, nsmul_eq_mul, Finset.card_univ, Fintype.card_fin,
    ← Finset.sum_div, ← Finset.sum_mul, ← Finset.mul_sum]
  simp only [centre, Bool.false_eq_true, ↓reduceIte]
  field_simp
  ring

private theorem quartic_identity (hn : 0 < n) (x : Fin n → ℝ) (b : Bool) :
    let a := centre x b;
    -excess x b / 180 - (∑ i, Supp3BhattVarianceChart.score (x i)) / (n:ℝ) =
      (4*a*moment x 0 3 - 12*a^2*moment x 0 2 + 6*a^4 + 3*(moment x 0 2-1)^2)/180 := by
  have hp (u v : ℝ) : (u-v)^4 = u^4 - 4*u^3*v + 6*u^2*v^2 - 4*u*v^3 + v^4 := by ring
  simp only [excess, moment, Supp3BhattVarianceChart.score, sub_zero, hp, sub_sq,
    Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_neg_distrib,
    Finset.sum_const, nsmul_eq_mul, Finset.card_univ, Fintype.card_fin,
    ← Finset.sum_div, ← Finset.sum_mul, ← Finset.mul_sum]
  cases b <;> simp only [centre, Bool.false_eq_true, ↓reduceIte] <;> field_simp <;> ring

theorem Controls.third_error (hn : 0 < n) (h : Controls x 13 6 r) (hr : r ≤ 1) :
    |third x / 3 - (∑ i, p3 (x i)) / (n:ℝ)| ≤ 2*r^2 := by
  obtain ⟨h1,h2,_⟩ := h.emg
  change |centre x false| ≤ r at h1
  have hu : |moment x 0 2 - 1| ≤ r := by simpa [moment] using h2
  have hr0 := (abs_nonneg _).trans h1
  rw [cubic_identity hn]
  refine (abs_add_le ..).trans ?_
  rw [abs_mul, abs_neg, abs_div, abs_mul, abs_pow]
  have ha := mul_le_mul h1 hu (abs_nonneg _) hr0
  have hb := pow_le_pow_left₀ (abs_nonneg _) h1 3
  norm_num
  nlinarith only [ha, hb, mul_le_mul_of_nonneg_left hr (sq_nonneg r)]

theorem Controls.excess_error (hn : 0 < n) (h : Controls x 13 6 r) (hr : r ≤ 1)
    (b : Bool) :
    |-excess x b / 180 - (∑ i, Supp3BhattVarianceChart.score (x i)) / (n:ℝ)| ≤ 2*r^2 := by
  obtain ⟨h1,h2,h3,_⟩ := h.emg
  have hr0 := (abs_nonneg _).trans h1
  have ha : |centre x b| ≤ r := by cases b <;> simp [centre, h1, hr0]
  have hu : |moment x 0 2 - 1| ≤ r := by simpa [moment] using h2
  have hv : |moment x 0 3| ≤ r := by simpa [moment] using h3
  have hb : |moment x 0 2| ≤ 2 := by rw [abs_le]; constructor <;> linarith [abs_le.mp hu]
  have hc := mul_le_mul ha hv (abs_nonneg _) hr0
  have hd := mul_le_mul (pow_le_pow_left₀ (abs_nonneg _) ha 2) hb
    (abs_nonneg _) (sq_nonneg _)
  have he := pow_le_pow_left₀ (abs_nonneg _) ha 4
  have hf := pow_le_pow_left₀ (abs_nonneg _) hu 2
  rw [quartic_identity hn x b, abs_div]
  apply (div_le_iff₀ (by positivity)).mpr
  refine (abs_add_le ..).trans ?_
  refine (add_le_add_left (abs_add_le ..) _).trans ?_
  refine (add_le_add_left (add_le_add_left (abs_sub ..) _) _).trans ?_
  simp only [abs_mul, abs_pow]
  norm_num
  rw [sq_abs] at hd hf
  nlinarith only [hc, hd, he, hf, sq_nonneg r,
    mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hr0 hr 2) (sq_nonneg r)]

private theorem sign (s : IIDSample P N) (f : ℝ → ℝ)
    (g : {n : ℕ} → (Fin n → ℝ) → ℝ)
    (herr : ∀ {n} {x : Fin n → ℝ} {r}, 0 < n → Controls x 13 6 r → r ≤ 1 →
      |g x - (∑ i, f (x i)) / (n : ℝ)| ≤ 2 * r ^ 2)
    (hsmall : ∀ {η : ℝ≥0∞}, 0 < η → ∃ γ > (0 : ℝ), ∀ᶠ n in atTop,
      P {ω | |scaled (fun j : Fin n ↦ s.obs j ω) f| ≤ γ} < η) :
    Tendsto (fun n ↦ P {ω | ¬ (g (fun j : Fin n ↦ s.obs j ω) < 0 ↔
      scaled (fun j : Fin n ↦ s.obs j ω) f ≤ 0)}) atTop (𝓝 0) := by
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
  intro η hη
  have hp : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hc⟩ := controls s 13 6 hp
  obtain ⟨γ,hγ,hg⟩ := hsmall hp
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hc, hg, hs.eventually (eventually_ge_atTop R),
    hs.eventually (eventually_ge_atTop (2*R^2/γ))] with n hn hm hr ht
  have hu := ENNReal.add_lt_add hn hm
  rw [ENNReal.add_halves] at hu
  refine ((measure_mono ?_).trans (measure_union_le _ _)).trans_lt hu
  intro w hw
  let x : Fin n → ℝ := fun i ↦ s.obs i w
  by_cases he : Controls x 13 6 (R / sqrt n)
  · right
    change |scaled x f| ≤ γ
    have hs' := hR.trans_le hr
    have hn' : 0 < n := Nat.cast_pos.mp (sqrt_pos.mp hs')
    have hdiff : |sqrt n * g x - scaled x f| ≤ γ := by
      rw [scaled, ← mul_sub, abs_mul, abs_of_pos hs']
      refine (mul_le_mul_of_nonneg_left (herr hn' he ((div_le_one hs').mpr hr)) hs'.le).trans ?_
      rw [show sqrt n * (2 * (R/sqrt n)^2) = 2*R^2/sqrt n by field_simp]
      rw [div_le_iff₀ hs', mul_comm γ]
      exact (div_le_iff₀ hγ).mp ht
    apply le_of_not_gt
    intro hz
    apply hw
    change g x < 0 ↔ scaled x f ≤ 0
    rw [← mul_lt_mul_iff_right₀ hs', mul_zero]
    rcases lt_abs.mp hz with h | h <;> constructor <;> intro <;>
      linarith [abs_le.mp hdiff]
  · exact Or.inl he

/-- Negative third central moment agrees with the EMG normal-face
score decision with probability tending to one. -/
theorem cubic_sign (s : IIDSample P N) :
    Tendsto (fun n ↦ P {ω | ¬ (third (fun j : Fin n ↦ s.obs j ω) < 0 ↔
      scaled (fun j : Fin n ↦ s.obs j ω) p3 ≤ 0)}) atTop (𝓝 0) := by
  simpa only [div_lt_iff₀ (by norm_num : (0:ℝ) < 3), zero_mul] using
    sign s p3 (fun x ↦ third x / 3) (fun hn h hr ↦ h.third_error hn hr) (cubic_strip s)

/-- Positive excess kurtosis agrees with the Bhattacharjee normal-face
score decision, with either the centre known or the centre fitted. -/
theorem quartic_sign (s : IIDSample P N) (held : Bool) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < excess (fun j : Fin n ↦ s.obs j ω) held ↔
      scaled (fun j : Fin n ↦ s.obs j ω) Supp3BhattVarianceChart.score ≤ 0)})
      atTop (𝓝 0) := by
  simpa only [div_lt_iff₀ (by norm_num : (0:ℝ) < 180), zero_mul, neg_neg_iff_pos] using
    sign s Supp3BhattVarianceChart.score (fun x ↦ -excess x held / 180)
      (fun hn h hr ↦ h.excess_error hn hr held) (quartic_strip s)

end Asymptotics.EMGNormalMoments
