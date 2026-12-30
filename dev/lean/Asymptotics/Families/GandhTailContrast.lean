module

public import Asymptotics.Families.GandhTailProper

/-!
# Separation of the Tukey likelihood at a fixed competitor

A log ratio clipped below at −2 is continuous even for competitors
assigning zero density to a support point of the truth. Its expectation
is strictly negative at any competitor distinct from truth.

## Deviations

Clipping is confined to the proof. The estimator maximizes the product
of densities without clipping.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

theorem entropy (hp : p ∈ D) (g : ℝ) :
    Integrable (fun x ↦ log (pdf g x p)) (μ g p) := by
  have hs := hp.1
  have hm := (cont_x hp g).measurable.log
  rcases hp.2.eq_or_lt with hh|hh
  · change Integrable _ ((gaussianReal 0 1).map (Q g p))
    rw [integrable_map_measure hm.aestronglyMeasurable (Q_cont p g).measurable.aemeasurable]
    have hi : Integrable (fun z : ℝ ↦ z ^ 2) (gaussianReal 0 1) :=
      (memLp_two_iff_integrable_sq (measurable_id.aestronglyMeasurable)).mp
        (memLp_id_gaussianReal' 2 (by norm_num))
    refine ((integrable_const (|log p.1.2| + g^2)).add hi).mono'
      (hm.comp (Q_cont p g).measurable).aestronglyMeasurable ?_
    refine ae_of_all _ fun z ↦ ?_
    change ‖log (pdf g (Q g p z) p)‖ ≤ |log p.1.2| + g^2 + z^2
    rw [pdf_eq hp,log_exp,norm_eq_abs,← hh]
    simp only [score,jac,Gandh.shape,zero_mul,exp_zero,mul_one,add_zero,
      log_mul hs.ne' (exp_pos _).ne',log_exp]
    exact abs_le.mpr ⟨by linarith [sq_nonneg (g-z),sq_nonneg g,le_abs_self (log p.1.2)],
      by linarith [sq_nonneg (g+z),sq_nonneg g,sq_nonneg z,neg_le_abs (log p.1.2)]⟩
  · have ht := GandhConsistency.transport g hh
    have he := ht.entropy (loc_mem hp) (fun z ↦ GandhConsistency.entropy_bound g z hh)
    apply he.congr
    have hh' : ∀ᵐ x ∂μ g p, 0 < pdf g x p := pos_ae hp g
    filter_upwards [hh'] with x hx
    obtain ⟨z,rfl⟩ := (pos_iff _ _ _).mp hx
    rw [pdf_eq hp,log_exp]
    exact ht.score_eq (loc_mem hp) z

def contrast (g : ℝ) (p : Param) (x : ℝ) (q : Param) :=
  log (max (exp (-2)) (ratio g p x q))

private theorem clipped_le {u : ℝ} (hu : 0 ≤ u) :
    log (max (exp (-2)) u) ≤ u - 1 ∧
    (log (max (exp (-2)) u) = u - 1 → u = 1) := by
  rcases le_total u (exp (-2)) with he|he
  · rw [max_eq_left he,log_exp]
    constructor <;> intros <;> linarith
  · have hp := (exp_pos _).trans_le he
    rw [max_eq_right he]
    refine ⟨log_le_sub_one_of_pos hp,fun e ↦ ?_⟩
    by_contra hn
    have ha := add_one_lt_exp (sub_ne_zero.mpr hn)
    rw [← e,exp_log hp] at ha
    linarith

theorem strict_floor (g : ℝ) (hp : p ∈ D) (hq : q ∈ D) (hn : q ≠ p) :
    ∃ f : ℝ → ℝ, Measurable f ∧ Integrable f (μ g p) ∧
      (∀ x, contrast g p x q ≤ f x) ∧ (∫ x, f x ∂μ g p) < 0 := by
  let _ := prob hp g
  let r (x : ℝ) := ratio g p x q
  let b (x : ℝ) := log (max (exp (-2)) (r x))
  let gap (x : ℝ) := min 1 (r x - 1 - b x)
  have hr (x : ℝ) : 0 ≤ r x := ratio_nn _ _ _ _
  have hm : Measurable r := measurable_ratio g hp hq
  have hb : Measurable b := (measurable_const.max hm).log
  have mg : Measurable gap := measurable_const.min ((hm.sub_const 1).sub hb)
  have hn0 (x) : 0 ≤ gap x := le_min zero_le_one (sub_nonneg.mpr (clipped_le (hr x)).1)
  have hi : Integrable gap (μ g p) := by
    refine (integrable_const (μ := μ g p) (1 : ℝ)).mono' mg.aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hn0 x)]; exact min_le_left _ _
  have hpos : 0 < ∫ x, gap x ∂μ g p := by
    rw [integral_pos_iff_support_of_nonneg hn0 hi]
    by_contra! hzero
    apply hn
    apply identifiable (g := g) hp hq
    have he : ∀ᵐ x ∂μ g p, gap x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp hzero)
    filter_upwards [he,pos_ae hp g] with x hx hxp
    have hu : b x = r x - 1 := by
      refine le_antisymm (clipped_le (hr x)).1 (le_of_not_gt ?_)
      intro hl
      exact (lt_min zero_lt_one (sub_pos.mpr hl)).ne hx.symm
    have hz := (clipped_le (hr x)).2 hu
    simpa [r,ratio,hxp,div_eq_one_iff_eq hxp.ne'] using hz
  obtain ⟨hei,he⟩ := mass g hp hq
  have hj : Integrable (fun x ↦ r x - 1) (μ g p) := hei.sub (integrable_const (1 : ℝ))
  refine ⟨fun x ↦ r x - 1 - gap x, (hm.sub_const _).sub mg,
    hj.sub hi, ?_, ?_⟩
  · intro x
    change b x ≤ r x - 1 - gap x
    have hg : gap x ≤ r x - 1 - b x := min_le_right _ _
    linarith
  · rw [integral_sub hj hi, integral_sub hei (integrable_const _),
      integral_const, probReal_univ, one_smul]
    linarith


end
end Asymptotics.GandhTail
end
