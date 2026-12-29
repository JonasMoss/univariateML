module

public import Asymptotics.Families.FKMLTransitionCompare
import all Asymptotics.Families.FKMLTransitionEndpoint
import all Asymptotics.Families.FKMLTransitionControl
import all Asymptotics.Families.FKMLTransitionTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-shape likelihood slopes on the transition line

Issue #142. Retain the change in the reciprocal gap as a relative
error, with an arbitrarily small coefficient.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.Face
namespace Asymptotics.FKMLTransition

variable {t r p h k e : ℝ}

private theorem endpoint_int (ht : t ∈ Range) (hr : r ∈ Range) :
    Integrable (endpoint t r) unitLaw := by
  have hi := core_int ht hr
  have hb : Integrable (fun p ↦ (1-gap t r p/(1+t/r))*core t r p) unitLaw := by
    have hg := measurable_gap t r
    have hc := core_meas t r
    apply hi.abs.mono' (by fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    have hd := gap_inside (pos ht) (pos hr) hp
    have hl := hd.1.trans hd.2
    have ha := sub_nonneg.mpr ((div_le_one hl).mpr hd.2.le)
    rw [norm_eq_abs,abs_mul,abs_of_nonneg ha]
    exact mul_le_of_le_one_left (abs_nonneg _) (sub_le_self _ (div_nonneg hd.1.le hl.le))
  refine ((raw_integrable ht hr).add (hb.sub (integrable_const
    (((1/t-1)+(1/r-1)+1)/(1+t/r))))).congr ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  exact (expand_endpoint ht hr hp).symm

private theorem normalize {a b x ρ d W : ℝ} (he : 0 < e) (he' : e ≤ 1)
    (hρ : 0 < ρ) (hs : |ρ-1| ≤ e/4) (hd : |ρ-1| ≤ d)
    (hw : 0 ≤ W) (ha : |a-(x+b)| ≤ e/4 * |x| + d*W) :
    |a/ρ-(x+b)| ≤ e * |x| + d*(2*W+2*|b|) := by
  have hhalf : 1/2 ≤ ρ := by linarith [(abs_le.mp hs).1]
  have hd0 := (abs_nonneg _).trans hd
  rw [div_sub' hρ.ne',abs_div,abs_of_pos hρ,div_le_iff₀ hρ]
  have hb := mul_le_mul_of_nonneg_right hd (abs_nonneg b)
  have hx := mul_le_mul_of_nonneg_right hs (abs_nonneg x)
  have hu := mul_le_mul_of_nonneg_left (abs_add_le x b) (abs_nonneg (ρ-1))
  rw [show a-ρ*(x+b) = a-(x+b)-(ρ-1)*(x+b) by ring]
  apply (abs_sub _ _).trans
  rw [abs_mul]
  linarith only [ha,hb,hx,hu,mul_le_mul_of_nonneg_left hhalf
    (show 0 ≤ e*|x|+d*(2*W+2*|b|) by positivity)]

theorem slope_bound (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) (he' : e ≤ 1) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ (∀ p, 0 ≤ W p) ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ h k : ℝ, 0 < gap t r p+h → 0 < gap r t (1-p)+k →
      |h|+|k| ≤ e/16 →
      ∃ a, HasDerivAt (Gain.correction t r p k) a h ∧
        |a| ≤ e * |change t r p h| + (|h|+|k|)*W p := by
  obtain ⟨W,hm,hi,hW⟩ := endpoint_change ht hr (show 0 < e/4 by positivity) (by linarith)
  have hi' := endpoint_int ht hr
  have hm' : Measurable (endpoint t r) := by
    have hg := measurable_gap t r
    unfold endpoint endpointScore FKMLFractionalDensity.score
    fun_prop
  refine ⟨fun p ↦ 8*(2*|W p|+2*|endpoint t r p|),by fun_prop,
    ((hi.abs.const_mul _).add (hi'.abs.const_mul _)).const_mul _,fun _ ↦ by positivity,?_⟩
  intro p hp h k hh hk hs
  have ht0 := pos ht
  have hr0 := pos hr
  obtain ⟨u,hu,heq⟩ := Gain.trial ht0 hr0 hh hk
  have hl := hh.trans (Gain.support ht0 hr0 hh hk)
  let ρ := Gain.span t r k h / (1+t/r)
  have hρ : 0 < ρ := by unfold ρ; positivity
  have hd : gap t r p+h = ρ*gap t r u := by
    rw [heq]; unfold ρ; field_simp
  have hb : |ρ-1| ≤ |h|+|k| := by
    rw [show ρ-1 = (h+t/r*k)/(1+t/r) by unfold ρ Gain.span; field_simp; ring,
      abs_div,abs_of_pos (by positivity : 0 < 1+t/r),div_le_iff₀ (by positivity)]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_of_pos (by positivity : 0 < t/r)]
    linarith [mul_nonneg (div_pos ht0 hr0).le (abs_nonneg h),abs_nonneg k]
  have hδ : |ρ-1| ≤ 8*(|h|+|k|) := by linarith [abs_nonneg (ρ-1)]
  have hg := gap_move ht hr hu hd (abs_nonneg k) (by linarith [abs_nonneg h])
  have hx := hW p hp u hu ρ h _ hρ (by linarith) hδ hd hg
  have ha : poleTerm t r p h + smoothTerm t r p = change t r p h + endpoint t r p := by
    unfold smoothTerm change endpoint; ring
  refine ⟨_,Gain.correction_deriv ht0 hr0 hp hh hk hu heq,?_⟩
  rw [ha] at hx ⊢
  rw [show endpointScore t r u / Gain.span t r k h = endpoint t r u / ρ by
    unfold endpoint ρ; field_simp]
  exact (normalize he he' hρ (by linarith) hδ (abs_nonneg (W p))
    (hx.trans (add_le_add le_rfl (mul_le_mul_of_nonneg_left (le_abs_self _) (by positivity))))).trans_eq
      (by ring)

end Asymptotics.FKMLTransition
