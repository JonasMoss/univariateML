module

public import UnivariateML.Family.Gamma
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Moment obstruction at the normal end of held-threshold Feller–Pareto

Use the normalized variables X = T / a and G = g / a². The two shape
residuals and the centered log-odds residual are divided by a⁴ before
taking limits. In particular the proof permits limiting fractions 0 and 1.

## Deviations

The cancellation theorem takes the normalized limits as hypotheses.
-/

@[expose] public section

namespace UnivariateML.FellerParetoMoments

open Filter Real Topology Finset
noncomputable section

/-- Shape residual after removing the common quadratic scale.
b equals 1 - m for the first equation and -m for the second. -/
def shape (a b G P Q R : ℝ) : ℝ :=
  ((P - G) / 2 - a * b * Q / 3) / a ^ 2 + b ^ 2 * R / 4 -
    (1 - (1 - |b|) ^ 2) * G ^ 2 / 12

/-- Centered product of the log-odds identity with the normalized transform. -/
def odds (a m G P Q R : ℝ) : ℝ :=
  (G - P + (1 - 2*m) * a * Q / 2) / a ^ 2 - (1 - 3*m*(1 - m)) * R / 3

private theorem weighted {a m : ℝ} (ha : 0 < a) (hm : m ∈ Set.Ioo (0 : ℝ) 1)
    (G P Q R : ℝ) :
    (3 / 4 - m / 2) * shape a (1 - m) G P Q R + (1 / 4 + m / 2) * shape a (-m) G P Q R +
      odds a m G P Q R / 2 = R / 48 - G ^ 2 / 16 := by
  unfold shape odds
  rw [abs_of_pos (sub_pos.mpr hm.2),abs_neg,abs_of_pos hm.1]
  field_simp
  ring

private theorem difference {a m : ℝ} (ha : 0 < a) (hm : m ∈ Set.Ioo (0 : ℝ) 1)
    (G P Q R : ℝ) :
    (1 - 2*m) * (3*R / 4 - G ^ 2 / 4) -
      3 * (shape a (1 - m) G P Q R - shape a (-m) G P Q R) = Q / a := by
  unfold shape
  rw [abs_of_pos (sub_pos.mpr hm.2),abs_neg,abs_of_pos hm.1]
  field_simp
  ring

variable {n : ℕ}

def moment (X : Fin n → ℝ) (j : ℕ) : ℝ := (∑ i, X i ^ j) / n

private theorem cubic_shift {Y : Fin n → ℝ} {X : ℕ → Fin n → ℝ}
    {a : ℕ → ℝ} {d : ℝ}
    (hX : ∀ i, Tendsto (fun k ↦ X k i) atTop (𝓝 (Y i)))
    (hw : ∀ i, Tendsto (fun k ↦ (X k i - Y i) / a k) atTop
      (𝓝 (d / 2 * (Y i ^ 2 - moment Y 2)))) :
    Tendsto (fun k ↦ (moment (X k) 3 - moment Y 3) / a k) atTop
      (𝓝 (3*d/2 * (moment Y 4 - moment Y 2 ^ 2))) := by
  have hi (i : Fin n) :
      Tendsto (fun k ↦ (X k i ^ 3 - Y i ^ 3) / a k) atTop
        (𝓝 (3*d/2 * (Y i ^ 4 - moment Y 2 * Y i ^ 2))) := by
    have h := (hw i).mul (((hX i).pow 2 |>.add ((hX i).mul_const (Y i))).add_const (Y i ^ 2))
    convert h using 1
    · ext k; ring
    · ring_nf
  have hsum := (tendsto_finsetSum univ fun i _ ↦ hi i).div_const (n : ℝ)
  simp only [← Finset.sum_div,Finset.sum_sub_distrib,← Finset.mul_sum] at hsum
  convert hsum using 1
  · ext k
    unfold moment
    ring
  · unfold moment
    ring_nf

/-- In every convergent shape-fraction subsequence with the displayed
normalized expansions, the third moment vanishes, the fourth is Gaussian
and the fraction converges to one half. -/
theorem obstruction {Y : Fin n → ℝ} {X : ℕ → Fin n → ℝ}
    {a m G : ℕ → ℝ} {u : ℝ} (hV : 0 < moment Y 2)
    (ha : Tendsto a atTop (𝓝 0)) (ha' : ∀ᶠ k in atTop, 0 < a k)
    (hm : Tendsto m atTop (𝓝 u)) (hm' : ∀ᶠ k in atTop, m k ∈ Set.Ioo (0 : ℝ) 1)
    (hX : ∀ i, Tendsto (fun k ↦ X k i) atTop (𝓝 (Y i)))
    (hw : ∀ i, Tendsto (fun k ↦ (X k i - Y i) / a k) atTop
      (𝓝 ((1 - 2 * u) / 2 * (Y i ^ 2 - moment Y 2))))
    (hG : Tendsto G atTop (𝓝 (moment Y 2)))
    (hL : Tendsto (fun k ↦ shape (a k) (1 - m k) (G k)
      (moment (X k) 2) (moment (X k) 3) (moment (X k) 4)) atTop (𝓝 0))
    (hR : Tendsto (fun k ↦ shape (a k) (-m k) (G k)
      (moment (X k) 2) (moment (X k) 3) (moment (X k) 4)) atTop (𝓝 0))
    (hO : Tendsto (fun k ↦ odds (a k) (m k) (G k)
      (moment (X k) 2) (moment (X k) 3) (moment (X k) 4)) atTop (𝓝 0)) :
    moment Y 3 = 0 ∧ moment Y 4 = 3 * moment Y 2 ^ 2 ∧ u = 1 / 2 := by
  have hM (j : ℕ) : Tendsto (fun k ↦ moment (X k) j) atTop (𝓝 (moment Y j)) :=
    (tendsto_finsetSum univ (fun i _ ↦ (hX i).pow j)).div_const _
  have hz : Tendsto (fun k ↦ moment (X k) 4 / 48 - G k ^ 2 / 16) atTop (𝓝 0) := by
    have h := ((((hm.div_const 2).const_sub (3/4)).mul hL).add
      (((hm.div_const 2).const_add (1/4)).mul hR)).add (hO.div_const 2)
    simp only [mul_zero,add_zero,zero_div] at h
    exact h.congr' ((ha'.and hm').mono fun _ h ↦ weighted h.1 h.2 _ _ _ _)
  have h4 : moment Y 4 = 3 * moment Y 2 ^ 2 := by
    linarith only [tendsto_nhds_unique hz (((hM 4).div_const 48).sub ((hG.pow 2).div_const 16))]
  have hQ : Tendsto (fun k ↦ moment (X k) 3 / a k) atTop
      (𝓝 ((1 - 2 * u) * (3 * moment Y 4 / 4 - moment Y 2 ^ 2 / 4))) := by
    have h := (((hm.const_mul 2).const_sub 1).mul
      (((hM 4).const_mul 3 |>.div_const 4).sub ((hG.pow 2).div_const 4))).sub
      ((hL.sub hR).const_mul 3)
    simp only [sub_zero,mul_zero] at h
    exact h.congr' ((ha'.and hm').mono fun _ h ↦ difference h.1 h.2 _ _ _ _)
  have h3 : moment Y 3 = 0 := by
    have h := hQ.mul ha
    rw [mul_zero] at h
    exact tendsto_nhds_unique (hM 3) (h.congr' (ha'.mono fun _ hk ↦ div_mul_cancel₀ _ hk.ne'))
  have hw' := cubic_shift hX hw
  simp only [h3,sub_zero] at hw'
  have he := tendsto_nhds_unique hQ hw'
  rw [h4] at he
  have : (1 - 2*u) * moment Y 2 ^ 2 = 0 := by linarith
  exact ⟨h3,h4,by linarith only [(mul_eq_zero.mp this).resolve_right (pow_ne_zero 2 hV.ne')]⟩

end
end UnivariateML.FellerParetoMoments
