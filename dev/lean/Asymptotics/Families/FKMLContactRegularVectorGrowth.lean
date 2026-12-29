module

public import Asymptotics.Families.FKMLContactRegularVectorChange
import Mathlib.Tactic

set_option linter.style.header false

/-! # Relative quadratic growth for a perturbed FKML cone, issue #142

The normalized fit and a trial for the projected optimum may miss their
limiting constraints by a small amount. Cost stability transfers
quadratic growth from the cone to these nearby points.
-/

public section
noncomputable section
open Set
namespace Asymptotics.FKMLContact.Vector

theorem relative_growth {t k R B ε : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) (f : Free) (hk : 0 < k)
    (hg : ∀ Z x, x ∈ cone t f → k*‖x-optimum t f Z‖^2 ≤ cost t Z x-cost t Z (optimum t f Z))
    (hR : 0 < R) (hB : 0 < B) (he : 0 < ε) :
    ∃ η ∈ Ioc (0:ℝ) 1, ∀ Z x y v : V, ‖Z‖ ≤ B → ‖optimum t f Z‖ ≤ R →
      y ∈ cone t f → ‖x-y‖ ≤ η → ‖v-optimum t f Z‖ ≤ η →
      cost t Z x ≤ cost t Z v + η*(1+‖x‖^2+‖v‖^2) →
      k/2*‖x-optimum t f Z‖^2 ≤ ε*(1+‖x‖^2) := by
  let δ := ε/(4*(1+(1+R)^2))
  have hδ : 0 < δ := by unfold δ; positivity
  have hδ' : δ*(4*(1+(1+R)^2)) = ε := div_mul_cancel₀ _ (by positivity)
  have hδε : 2*δ ≤ ε := by linarith [mul_nonneg hδ.le (sq_nonneg (1+R))]
  obtain ⟨r,hr,hcost⟩ := cost_change ht hB hδ
  let η := min 1 (min r (min δ (δ/k)))
  refine ⟨η,⟨by unfold η; positivity,min_le_left _ _⟩,?_⟩
  intro Z x y v hZ hu hy hxy hv hc
  have hη : η ≤ 1 ∧ η ≤ r ∧ η ≤ δ ∧ η ≤ δ/k := by
    rw [← le_min_iff,← le_min_iff,← le_min_iff]
  have hxy' := (abs_le.mp (hcost Z x y hZ (hxy.trans hη.2.1))).1
  have hv' := (abs_le.mp (hcost Z v _ hZ (hv.trans hη.2.1))).2
  have hv₂ : ‖v‖^2 ≤ (1+R)^2 := pow_le_pow_left₀ (norm_nonneg _)
    ((norm_le_norm_sub_add v _).trans (add_le_add (hv.trans hη.1) hu)) 2
  have hsmall : k*‖x-y‖^2 ≤ δ := by
    apply (mul_le_mul_of_nonneg_left (pow_le_of_le_one (norm_nonneg _) (hxy.trans hη.1)
      (by norm_num : (2:ℕ) ≠ 0)) hk.le).trans
    exact (le_div_iff₀' hk).mp (hxy.trans hη.2.2.2)
  have hd : ‖x-optimum t f Z‖^2 ≤ 2*‖x-y‖^2+2*‖y-optimum t f Z‖^2 := by
    apply (pow_le_pow_left₀ (norm_nonneg _) (norm_sub_le_norm_sub_add_norm_sub x y _) 2).trans
    nlinarith [sq_nonneg (‖x-y‖-‖y-optimum t f Z‖)]
  have hc' := hc.trans (add_le_add_right (mul_le_mul_of_nonneg_right hη.2.2.1
    (by positivity : 0 ≤ 1+‖x‖^2+‖v‖^2)) _)
  linarith only [mul_le_mul_of_nonneg_left hd hk.le,hsmall,hg Z y hy,hxy',hv',hc',
    mul_le_mul_of_nonneg_left hv₂ hδ.le,hδ',mul_nonneg hδ.le (sq_nonneg (1+R)),
    mul_le_mul_of_nonneg_right hδε (sq_nonneg ‖x‖)]

end Asymptotics.FKMLContact.Vector
