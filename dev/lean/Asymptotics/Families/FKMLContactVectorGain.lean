module

public import Asymptotics.Families.FKMLContactVectorLimit
public import Asymptotics.Families.FKMLContactLocationGain
import all Asymptotics.Families.FKMLContactGapVectorMax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A regular contact likelihood on a translated sample

Subtract the real log total at a pure translation of the truth, using
the same inward displacement as the fitted slice. The shifted sample
then leaves just the three-dimensional quadratic contrast. The separate
translation gain supplies the spacing term.

## Deviations
Left contact in canonical units with opposite shape below one half.
The expansion is conditional on a bounded tangent vector and an interior
representation of the translated observations.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ} {f : Free}

theorem shifted_base (ht : t ∈ Ico (-1 : ℝ) (1/2)) {n : ℕ} {w : Ω}
    {u : ℕ → ℝ} {m : ℝ}
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hu : Regular.ShiftSample (fun j ↦ s.obs j w) u t m n)
    : shiftedSum t n u 0 - realTotal s t n w (trueParam 1 t) = shiftGain s t m n w := by
  have hz : admissible t m ⟨true,true,true,true⟩ 0 := by
    simp [admissible, ht.1, show t < 1 by linarith [ht.2]]
  have h₀ := (shifted_identity s hu hz).2
  rw [show translated m t 0 = FKMLContact.shifted t m by
    simp [translated, FKMLContact.shifted, add_comm]] at h₀
  have hshift : shiftGain s t m n w = realTotal s t n w (FKMLContact.shifted t m) -
      realTotal s t n w (trueParam 1 t) := by
    rw [shiftGain, realTotal, realTotal, ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp [leftGaps, inside, (hp i).1, (hp i).2]
  rw [hshift,h₀]

theorem shifted_total (ht : t ∈ Ico (-1 : ℝ) (1/2)) {n : ℕ} {w : Ω}
    {u : ℕ → ℝ} {m : ℝ} {y : Chart}
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hu : Regular.ShiftSample (fun j ↦ s.obs j w) u t m n)
    (hy : y ∈ holds t f) (he : edge y = m) (hx : admissible t m f (fitCoord t y)) :
    realTotal s t n w y - realTotal s t n w (trueParam 1 t) =
      shiftGain s t m n w + (shiftedSum t n u (fitCoord t y) - shiftedSum t n u 0) := by
  have ha : 0 < y.2.1 := by simpa [fitCoord] using hx.2.1.1
  have hb : y.2.2 < 1 := by simpa [fitCoord] using hx.2.2.1.2
  obtain ⟨_, hrec⟩ := fit_admissible hy ha hb he
  have h₁ := (shifted_identity s hu hx).2
  rw [hrec] at h₁
  rw [← shifted_base s ht hp hu,h₁]
  ring

theorem shifted_expansion_perturbed (ht : t ∈ Ico (-1 : ℝ) (1/2)) (hR : 0 < R) (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R / (n:ℝ)),
      ∀ u, Regular.Perturbed (fun j ↦ s.obs j w) u t m n →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ x : V, ‖√(n:ℝ) • x‖ ≤ R → shifted t x ∈ domain → positive t n u x →
      |shiftedSum t n u x - shiftedSum t n u 0 +
        cost t (normalizedScore s (scores t) n w) (√(n:ℝ) • x)| ≤ ε := by
  let η := ε / (2 * (1 + R^2))
  have hη : 0 < η := by unfold η; positivity
  filter_upwards [expansion_perturbed s ht hR hη, shifted_cost_perturbed s ht hR hη] with w ha hc
  filter_upwards [ha, hc, trial_window hR, eventually_gt_atTop 0]
    with n hn hn' hw hn₀ m hm u hu hmin x hx hd hp
  have hs : (0:ℝ) < √(n:ℝ) := by positivity
  have hxr : ‖x‖ ≤ R / √(n:ℝ) := by
    rwa [le_div_iff₀' hs, ← abs_of_pos hs, ← Real.norm_eq_abs, ← norm_smul]
  have he := hn m hm u hu hmin x (hxr.trans hw) hd
  have hh := hn' m hm u hu hmin x (hxr.trans hw)
  have hsq := pow_le_pow_left₀ (norm_nonneg _) hx 2
  rw [norm_smul, Real.norm_eq_abs, abs_of_pos hs, mul_pow, sq_sqrt (by positivity)] at hsq
  have hbound : 2 * (η * (1 + n * ‖x‖^2)) ≤ ε := by
    rw [mul_left_comm, ← mul_assoc]
    exact (mul_le_mul_of_nonneg_left (add_le_add_right hsq 1) (by positivity)).trans
      (by unfold η; field_simp; exact le_rfl)
  rw [abs_le] at hh ⊢
  constructor <;> linarith only [hh, he.1 hp, he.2 hxr, hbound]

theorem shifted_expansion (ht : t ∈ Ico (-1 : ℝ) (1/2)) (hR : 0 < R) (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R / (n:ℝ)),
      ∀ u, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ x : V, ‖√(n:ℝ) • x‖ ≤ R → shifted t x ∈ domain → positive t n u x →
      |shiftedSum t n u x - shiftedSum t n u 0 +
        cost t (normalizedScore s (scores t) n w) (√(n:ℝ) • x)| ≤ ε := by
  filter_upwards [shifted_expansion_perturbed s ht hR hε] with w hw
  filter_upwards [hw] with n hn m hm u hu
  exact hn m hm u (hu.perturbed hm.1)

end Asymptotics.FKMLContact.Vector
