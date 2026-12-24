module

public import Asymptotics.Families.FKMLFractionalPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional likelihood increments with both endpoints moving

Take the left increment first and reflect to obtain the second increment.
Each term splits into the compensated logarithmic power gain, a linear
centered score remainder and the change in a pole-corrected function.

## Deviations
Shapes are fixed at truth. All statements require strict sample support.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
namespace Asymptotics.FKMLFractional

variable {t r p h k : ℝ}

/-- One centered logarithmic power increment in unscaled gap units. -/
def centeredGain (t r p h : ℝ) :=
  (1 / t - 1) * (log (1 + h / gap t r p) - h * ∫ x, x⁻¹ ∂gapLaw t r)

/-- Single-observation log gain on the fixed-shape plane. -/
def fixedGain (t r p h k : ℝ) :=
  log (densityAt t r p ((h,k),t,r)) - log (densityAt t r p (truth t r))

namespace Gain

def span (t r k h : ℝ) := 1 + t / r + t / r * k + h

def slice (t r p k : ℝ) := endpointLog t r (1 + t / r + t / r * k) (gap t r p)

/-- Nonlinear correction when moving this endpoint last, with the other
endpoint displaced by k. -/
def correction (t r p k h : ℝ) :=
  slice t r p k h - slice t r p k 0 - centeredGain t r p h - h * smoothTerm t r p

theorem span_eq (ht : 0 < t) (hr : 0 < r) (p k h : ℝ) :
    span t r k h = gap t r p + h + t / r * (gap r t (1-p) + k) := by
  have he := gap_reflect (p := p) (d := gap t r p) ht hr
    (show 0 < 1 + t / r by positivity) (by field_simp)
  rw [he,span]
  field_simp
  ring

theorem support (ht : 0 < t) (hr : 0 < r) (_hh : 0 < gap t r p + h)
    (hk : 0 < gap r t (1 - p) + k) :
    gap t r p + h < span t r k h := by
  rw [span_eq ht hr p]
  exact lt_add_of_pos_right _ (mul_pos (div_pos ht hr) hk)

theorem trial (ht : 0 < t) (hr : 0 < r) (hh : 0 < gap t r p + h)
    (hk : 0 < gap r t (1 - p) + k) :
    ∃ u ∈ Ioo (0 : ℝ) 1, gap t r u = (1 + t / r) * (gap t r p + h) / span t r k h := by
  have hd := support ht hr hh hk
  have hL := hh.trans hd
  apply solve_gap ht hr
  refine ⟨by positivity,(div_lt_iff₀ hL).mpr ?_⟩
  exact mul_lt_mul_of_pos_left hd (by positivity)

theorem log_eq (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hh : 0 < gap t r p + h) (hk : 0 < gap r t (1 - p) + k) :
    log (densityAt t r p ((h,k),t,r)) = slice t r p k h := by
  have hd := support ht hr hh hk
  have he : spanUnits t r ((h,k),t,r) = span t r k h := by
    simp only [spanUnits,span]
    ring
  simp only [densityAt,inside,ite_eq_left hp,he,ite_eq_left (And.intro hh hd),log_exp]
  simp only [slice,endpointLog,span,add_zero]

theorem reflect (ht : 0 < t) (hr : 0 < r) (hh : 0 < gap t r p + h)
    (hk : 0 < gap r t (1 - p) + k) :
    slice t r p k h = slice r t (1-p) h k - log (t/r) := by
  obtain ⟨u,hu,he⟩ := trial ht hr hh hk
  have hL := hh.trans (support ht hr hh hk)
  have hL' : span r t h k = r / t * span t r k h := by
    unfold span
    field_simp
    ring
  have hu' : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,by linarith [hu.1]⟩
  have he' := gap_reflect ht hr hL he
  have hx : span t r k h - (gap t r p + h) = t/r * (gap r t (1-p)+k) := by
    rw [span_eq ht hr p]
    ring
  rw [hx] at he'
  have hc : cdfGap r t ((1+r/t)*(gap r t (1-p)+k)/span r t h k) = 1-u := by
    rw [hL',show (1+r/t)*(gap r t (1-p)+k)/(r/t*span t r k h) =
        (1+r/t)*(t/r*(gap r t (1-p)+k))/span t r k h by field_simp,
        ← he']
    exact gap_cdf_eq hr t hu'
  have hc' : cdfGap t r ((1+t/r)*(gap t r p+h)/span t r k h) = u := by
    rw [← he]
    exact gap_cdf_eq ht r hu
  have hw : 0 < span r t h k := hL'.symm ▸ mul_pos (div_pos hr ht) hL
  have hl : span t r k h / (1/t+1/r) = span r t h k / (1/r+1/t) * (t/r) := by
    rw [hL',add_comm (1/r)]
    field_simp
  unfold slice endpointLog
  rw [← span,← span,hc,hc',hl, log_mul (by positivity) (by positivity)]
  unfold FKMLFractionalDensity.logDensity
  rw [sub_sub_cancel,add_comm ((1-u) ^ (r-1))]
  ring

end Gain

theorem gain_decomposition (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hh : 0 < gap t r p + h) (hk : 0 < gap r t (1 - p) + k) :
    fixedGain t r p h k =
      centeredGain t r p h + centeredGain r t (1-p) k +
      (h * smoothTerm t r p + k * smoothTerm r t (1-p)) +
      (Gain.correction t r p 0 h + Gain.correction r t (1-p) h k) := by
  have hp' : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩
  have hy : 0 < gap t r p + 0 := by simpa using (gap_inside ht hr hp).1
  have hz : 0 < gap r t (1-p) + 0 := by simpa using (gap_inside hr ht hp').1
  unfold fixedGain truth Gain.correction
  rw [Gain.log_eq ht hr hp hh hk,Gain.log_eq ht hr hp hy hz,
    Gain.reflect ht hr hh hk,Gain.reflect ht hr hh hz]
  ring

theorem centeredGain_deriv (hy : 0 < gap t r p) (hh : 0 < gap t r p + h) :
    HasDerivAt (centeredGain t r p) (poleTerm t r p h) h := by
  have hx : 0 < 1 + h / gap t r p := by
    rw [one_add_div hy.ne']
    exact div_pos hh hy
  have hi := hasDerivAt_id' h
  have hd := ((((hi.div_const (gap t r p)).const_add 1).log hx.ne').sub
    (hi.mul_const (∫ x, x⁻¹ ∂gapLaw t r))).const_mul (1/t-1)
  convert hd using 1
  · rfl
  unfold poleTerm
  rw [one_add_div hy.ne']
  field_simp

namespace Gain

theorem slice_deriv {u : ℝ} (ht : 0 < t) (hr : 0 < r)
    (hL : 0 < span t r k h) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : gap t r u = (1 + t / r) * (gap t r p + h) / span t r k h) :
    HasDerivAt (slice t r p k) (endpointScore t r u / span t r k h) h := by
  have hd := endpointLog_deriv ht hr hL hu he
  have hi := (hasDerivAt_id' h).sub_const h
  rw [← sub_self h] at hd
  have hf := hd.comp (h := fun x ↦ x-h) h hi
  rw [mul_one] at hf
  apply hf.congr_of_eventuallyEq
  filter_upwards with x
  simp only [Function.comp_apply,slice,endpointLog,span,
    show ∀ a : ℝ, a+h+(x-h)=a+x by intro a; ring]

theorem correction_deriv {u : ℝ} (ht : 0 < t) (hr : 0 < r)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hh : 0 < gap t r p + h)
    (hk : 0 < gap r t (1 - p) + k) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : gap t r u = (1 + t / r) * (gap t r p + h) / span t r k h) :
    HasDerivAt (correction t r p k) (endpointScore t r u / span t r k h -
      (poleTerm t r p h + smoothTerm t r p)) h := by
  rw [← sub_sub]
  exact (((slice_deriv ht hr (hh.trans (support ht hr hh hk)) hu he).sub_const _).sub
    (centeredGain_deriv (gap_inside ht hr hp).1 hh)).sub
      (by simpa using (hasDerivAt_id' h).mul_const (smoothTerm t r p))

end Gain
end Asymptotics.FKMLFractional
