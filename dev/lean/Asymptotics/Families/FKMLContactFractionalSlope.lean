module

public import Asymptotics.Families.FKMLContactRegularLocScaleSlope
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fractional pole in the profiled FKML scale derivative

Issue #142. Multiplication by the squared opposite gap removes the
singularity. The resulting slope extends continuously to both endpoints.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLWindows
namespace Asymptotics.FKMLContact

variable {t p : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1)

theorem opposite_contact_gap (t p : ℝ) : gap t 1 p = p^t + t*p := by
  simp [gap,opposite]

theorem contact_gap_complement (ht : 0 < t) (p : ℝ) :
    t * gap 1 t (1-p) + gap t 1 p = 1+t := by
  rw [opposite_contact_gap,contact_gap_eq,sub_sub_cancel,tail,ite_eq_right ht.ne']
  field_simp
  ring

private def weighted (t p : ℝ) :=
  let h := p^(1-t)
  (1-t)*(1+t*h)^2/(1+h)^4 *
    (((1-t)*p+(1+t))*(1+h)+2*(1-t)*gap 1 t (1-p)*h) / (t*(1+t))

include ht in
private theorem weighted_cont : ContinuousOn (weighted t) (Icc 0 1) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht1 := sub_pos.mpr ht.2
  have hc : Continuous (gap 1 t) := by
    simp only [funext (contact_gap_eq t),tail,ite_eq_right ht0.ne']
    fun_prop (disch := first | right; positivity | positivity)
  intro x hx0
  apply ContinuousAt.continuousWithinAt
  have hx1 := hx0.1
  have hx : 0 < 1+x^(1-t) := by
    have : 0 ≤ x^(1-t) := by positivity
    linarith
  unfold weighted
  fun_prop (disch := first | right; positivity | positivity)

include ht in
private theorem weighted_zero : weighted t 0 = 1/t-1 := by
  have h : 0 < t := by linarith [ht.1]
  simp [weighted,zero_rpow (sub_pos.mpr ht.2).ne']
  field_simp

private theorem anchored_weighted (hp : p ∈ Ioo (0:ℝ) 1) (t : ℝ) :
    (gap t 1 p)^2 * anchoredSlope t (1-p) / (t*(1+t)) = weighted t p := by
  have hu : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have hp0 := hp.1
  rw [anchored_slope_eq t hu,opposite_contact_gap]
  simp only [sub_sub_cancel,weighted,show 1-t = -(t-1) by ring,rpow_neg hp0.le,
    rpow_sub_one hp0.ne']
  have h : 0 < p^t := by positivity
  field_simp
  ring

include ht in
theorem fractional_slope_bound {k : ℝ} (hk : 0 < k) :
    ∃ C > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) 1,
      |anchoredSlope t (1-p) / (t*(1+t)) - (1/t-1) / (gap t 1 p)^2| ≤
        C + k*((1/t-1) / (gap t 1 p)^2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hc := weighted_cont ht
  obtain ⟨δ,hδ,hs⟩ := Metric.continuousWithinAt_iff.mp
    (hc 0 (show (0:ℝ) ∈ Icc 0 1 by simp)) _ (mul_pos hk ha)
  obtain ⟨B,hB⟩ := isCompact_Icc.bddAbove_image
    ((hc.sub (continuousOn_const (c:=1/t-1))).abs)
  let C := (|B|+1)/(t*δ)^2
  refine ⟨C,by unfold C; positivity,fun p hp ↦ ?_⟩
  have hp0 := hp.1
  have hgp : t*p ≤ gap t 1 p := by rw [opposite_contact_gap]; simp [rpow_nonneg hp0.le t]
  have hg := (mul_pos ht0 hp0).trans_le hgp
  have hpc := Ioo_subset_Icc_self hp
  apply (mul_le_mul_iff_left₀ (sq_pos_of_pos hg)).mp
  have hw := anchored_weighted hp t
  have he : |anchoredSlope t (1-p) / (t*(1+t)) - (1/t-1) / (gap t 1 p)^2| *
      (gap t 1 p)^2 = |weighted t p - (1/t-1)| := by
    rw [show ∀ x : ℝ, |x| * (gap t 1 p)^2 = |x * (gap t 1 p)^2| from fun x ↦ by rw [abs_mul,abs_of_pos (sq_pos_of_pos hg)],sub_mul,
      div_mul_cancel₀ _ (by positivity),← hw]
    ring_nf
  rw [he,add_mul,mul_assoc,div_mul_cancel₀ _ (by positivity)]
  by_cases h : p < δ
  · have hx := hs hpc (by simpa [Real.dist_eq,abs_of_pos hp0] using h)
    rw [Real.dist_eq,weighted_zero ht] at hx
    exact hx.le.trans (le_add_of_nonneg_left (by unfold C; positivity))
  have hb : |weighted t p - (1/t-1)| ≤ B := hB (mem_image_of_mem _ hpc)
  have hd := (mul_le_mul_of_nonneg_left (le_of_not_gt h) ht0.le).trans hgp
  apply hb.trans
  apply le_add_of_le_of_nonneg _ (by positivity)
  calc
    B ≤ C*(t*δ)^2 := by unfold C; rw [div_mul_cancel₀ _ (by positivity)]; linarith [le_abs_self B]
    _ ≤ _ := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hd 2)
      (by unfold C; positivity)

end Asymptotics.FKMLContact
