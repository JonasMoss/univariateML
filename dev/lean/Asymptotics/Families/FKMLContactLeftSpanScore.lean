module

public import Asymptotics.Families.FKMLContactLeftProfileBound
import all Asymptotics.Families.FKMLContactLeftProfileBound
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stability of the FKML span score with a moving contact shape

Issue #142. Combining scale and location cancels the shape velocity.
The only remaining singular term comes from the opposite endpoint.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {a t v : ℝ}

theorem left_span_score_power (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) :
    |(scaleScore a t v + locationScore a t v/a)/(1+t) - anchoredScore t v/(1+t)| ≤
      50*(1-a)*(1+(1-v)^(-t)) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have ht0 : 0 < t := by linarith [ht.1]
  have hh := sub_nonneg.mpr ha.2
  have hy := sub_pos.mpr hv.2
  have hw := rpow_pos_of_pos hy (-t)
  have hY : |v * locationScore 1 t v| ≤ (1-v)^(-t) := by
    rw [abs_mul,abs_of_pos hv.1,locationScore,
      show contribution 1 t v = 0 by simp [contribution],sub_zero]
    apply (mul_le_of_le_one_left (abs_nonneg _) hv.2.le).trans
    apply (contribution_bound ht.2 ⟨hy,sub_lt_self _ hv.1⟩).trans
    exact mul_le_of_le_one_left hw.le (by linarith)
  have h₁ : |(v^a*locationScore a t v-v*locationScore 1 t v)/a| ≤ 26*(1-a) := by
    rw [abs_div,abs_of_pos ha0,div_le_iff₀ ha0]
    apply (Profile.location_change ha ht hv).2.1.trans
    linarith only [mul_le_mul_of_nonneg_left ha.1 hh]
  have h₂ : |(1-a)/a*(v*locationScore 1 t v)| ≤ 2*(1-a)*(1-v)^(-t) := by
    rw [abs_mul,abs_div,abs_of_nonneg hh,abs_of_pos ha0]
    apply mul_le_mul _ hY (abs_nonneg _) (by positivity)
    rw [div_le_iff₀ ha0]
    linarith only [mul_le_mul_of_nonneg_left ha.1 hh]
  rw [← sub_div,abs_div,abs_of_pos (show 0 < 1+t by positivity)]
  apply (div_le_self (abs_nonneg _) (by linarith : 1 ≤ 1+t)).trans
  rw [show scaleScore a t v + locationScore a t v/a - anchoredScore t v =
      tail t (1-v)*(locationScore a t v-locationScore 1 t v) +
      (v^a*locationScore a t v-v*locationScore 1 t v)/a + (1-a)/a*(v*locationScore 1 t v) by
    simp only [anchoredScore,scaleScore,quantile,
      show tail a v = (1-v^a)/a by simp [tail,ha0.ne'],
      show tail 1 v = 1-v by simp [tail]]
    field_simp
    ring]
  apply (abs_add_le _ _).trans
  apply (add_le_add ((abs_add_le _ _).trans (add_le_add (scale_change ha ht hv) h₁)) h₂).trans
  linarith only [hh,mul_nonneg hh hw.le]

theorem left_span_score (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) :
    |(scaleScore a t v + locationScore a t v/a)/(1+t) - anchoredScore t v/(1+t)| ≤
      50*(1-a)*(1+|log v|^2+(1-v)^(-t)) := by
  apply (left_span_score_power ht ha hv).trans
  exact mul_le_mul_of_nonneg_left (add_le_add (le_add_of_nonneg_right (sq_nonneg _)) le_rfl)
    (mul_nonneg (by norm_num) (sub_nonneg.mpr ha.2))

end Asymptotics.FKMLContact
