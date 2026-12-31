module

public import Asymptotics.Families.FKMLMixedGainSum
public import Asymptotics.Families.FKMLCriticalMulti
import all Asymptotics.Families.FKMLCriticalMulti
import all Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The physical likelihood at a critical shift

The centered inverse-gap expansion controls the nonlinear remainder
even at the closest observation. The remaining score is tight on the
square-root scale, so its contribution vanishes at the critical rate.

## Deviations
Only the shift varies. The opposite shape is below one half, including
minus one. The statement is uniform on bounded critical windows, given
the displayed high-probability conditions and interior representatives.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLGlobal
open Asymptotics.FKMLRegular Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {r R B δ : ℝ} (s : IIDSample P unitLaw)

private theorem combine {x y b z c d η : ℝ}
    (hz : |z| ≤ R) (hη : 0 < η)
    (he : η * (R^2 / 2 + δ/4) = δ/4)
    (hc : c ≤ δ/4) (hd : |d| ≤ δ/4)
    (hx : |x - z*y - d - b| ≤ c - η*b)
    (hb : |z*y + b - (z*y - z^2 / 2)| < δ/4) :
    |x - (z*y - z^2 / 2)| < δ := by
  have hz' : z^2 ≤ R^2 := by simpa using pow_le_pow_left₀ (abs_nonneg z) hz 2
  have hf : -(R^2 / 2 + δ/4) ≤ b := by linarith [(abs_lt.mp hb).1]
  have hg := mul_le_mul_of_nonneg_left hf hη.le
  rw [mul_neg,he] at hg
  rw [abs_lt] at hb ⊢
  rw [abs_le] at hx hd
  constructor <;> linarith

theorem shift_expansion (hr : r ∈ Ico (-1:ℝ) (1/2))
    (hR : 0 < R) (hB : 0 < B) (hδ : 0 < δ) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      |scaledSum s (remainder (1/2) r) (1/2) n w| ≤ B →
      ∀ m : ℝ, |criticalRate n * m| ≤ R →
      let g := leftGaps s (1/2) r
      let z := criticalRate n * m
      |gain g n w z - (z * reference g n w - z^2/2)| < δ/4 →
      ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0:ℝ) 1 ∧
        gap (1/2) r (u i) = gap (1/2) r (s.obs i w) + m) →
      |logChange (1/2) r n (fun i ↦ s.obs i w) u -
        (z * reference g n w - z^2/2)| < δ := by
  let η := δ/4 / (R^2 / 2 + δ/4)
  have hη : 0 < η := by unfold η; positivity
  have ht : (1/2 : ℝ) ∈ Ico (1/2 : ℝ) 1 := ⟨le_rfl, by norm_num⟩
  obtain ⟨C,hC,h⟩ := sample_gap_bound ht hr hη
  obtain ⟨K,hK,hW⟩ := weight_control_closed s hr.2 ht hR hC
  have hsmall := reference_rates (R:=R) hK hδ one_pos
  have hA := factor_limit.eventually (eventually_ge_atTop (R / (δ/4/B)))
  filter_upwards [hW,sample_interior s] with w hw hp
  filter_upwards [hw,hsmall,hA,eventually_gt_atTop 0,
    criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn hk ha hn₀ hrate hD m hm
  dsimp only
  intro hwin u hu
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn₀
  let p := fun i ↦ s.obs i w
  let z := criticalRate n * m
  have hm' : z/criticalRate n = m := mul_div_cancel_left₀ _ hrate.ne'
  have HG (i) (hi : i < n) : m ≤ (1-p i)^r / 2 :=
    hn.2 i hi m ((le_abs_self _).trans (hk m hm).1)
  have H := h n p u (criticalRate n) z (fun i _ ↦ hp i) (fun i hi ↦ (hu i hi).1)
    (fun i hi ↦ by rw [hm']; exact (hu i hi).2)
    (fun i hi ↦ .inr (by rw [hm']; exact HG i hi))
  simp only [show 1/((1:ℝ)/2) = 2 by norm_num, show (2:ℝ)-1 = 1 by norm_num, one_mul,hm'] at H
  have hc : (∑ i ∈ Finset.range n, (C + 300 * FKMLMixed.weight r (p i))) * m^2 / 2 ≤ δ/4 := by
    linarith only [(hk m hm).2.2.2,mul_le_mul_of_nonneg_right hn.1 (sq_nonneg m)]
  have hF : 0 < factor n := lt_of_lt_of_le (by positivity) ha
  have he : criticalRate n = factor n * (n:ℝ)^((1:ℝ)/2) := by
    rw [factor, rate, div_mul_cancel₀ _ (by positivity)]
  have ha' : |(n:ℝ)^((1:ℝ)/2)*m| ≤ δ/4/B := by
    rw [he,mul_assoc,abs_mul,abs_of_pos hF] at hm
    exact (mul_le_mul_iff_right₀ hF).mp (hm.trans ((div_le_iff₀ (by positivity)).mp ha))
  have hd : |m * ∑ i ∈ Finset.range n, remainder (1/2) r (p i)| ≤ δ/4 := by
    have he' : m * (∑ i ∈ Finset.range n, remainder (1/2) r (p i)) =
        (n:ℝ)^((1:ℝ)/2)*m * scaledSum s (remainder (1/2) r) (1/2) n w := by
      unfold p scaledSum
      field_simp
    rw [he',abs_mul]
    exact (mul_le_mul ha' hD (abs_nonneg _) (by positivity)).trans
      (div_mul_cancel₀ _ hB.ne').le
  have hg : (fun i ↦ (leftGaps s (1/2) r).obs i w) = fun i ↦ gap (1/2) r (p i) := by
    funext i
    simp [p,leftGaps,inside,(hp i).1,(hp i).2]
  simp only [gain,contrast,reference,hg] at hwin ⊢
  exact combine hm hη (div_mul_cancel₀ _ (by positivity)) hc hd H hwin

end Asymptotics.FKMLCritical
