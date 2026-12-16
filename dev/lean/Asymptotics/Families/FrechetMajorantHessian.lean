module

public import Asymptotics.Families.FrechetMajorantDerivatives

set_option linter.style.header false

/-!
# Directional derivatives of the smooth Fréchet extension

## Deviations

The derivatives concern the extension for data above the true threshold.
-/

public section

open Set Filter Topology

namespace Asymptotics.Frechet

/-- Explicit log-gap and its first two directional derivatives in the
physical shape, threshold, scale chart. -/
@[expose] noncomputable def majorantGap (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  smoothGap (cutoff truth x) (x-p.2.1)

@[expose] noncomputable def majorantLogGap (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  Real.log (majorantGap truth x p)-Real.log p.2.2

@[expose] noncomputable def majorantGapD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  -h.2.1*deriv (smoothGap (cutoff truth x)) (x-p.2.1)

@[expose] noncomputable def majorantGapDD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  h.2.1^2*deriv (deriv (smoothGap (cutoff truth x))) (x-p.2.1)

@[expose] noncomputable def majorantLogGapD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  majorantGapD truth x p h/majorantGap truth x p-h.2.2/p.2.2

@[expose] noncomputable def majorantLogGapDD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  majorantGapDD truth x p h/majorantGap truth x p-
    (majorantGapD truth x p h/majorantGap truth x p)^2+(h.2.2/p.2.2)^2

@[expose] noncomputable def majorantExponent (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  -p.1*majorantLogGap truth x p

@[expose] noncomputable def majorantExponentD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  -h.1*majorantLogGap truth x p-p.1*majorantLogGapD truth x p h

@[expose] noncomputable def majorantExponentDD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  -2*h.1*majorantLogGapD truth x p h-p.1*majorantLogGapDD truth x p h

@[expose] noncomputable def majorantScoreD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  h.1/p.1-h.2.2/p.2.2-h.1*majorantLogGap truth x p-
    (1+p.1)*majorantLogGapD truth x p h-
    Real.exp (majorantExponent truth x p)*majorantExponentD truth x p h

@[expose] noncomputable def majorantHessianD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  -(h.1/p.1)^2+(h.2.2/p.2.2)^2-
    2*h.1*majorantLogGapD truth x p h-(1+p.1)*majorantLogGapDD truth x p h-
    Real.exp (majorantExponent truth x p)*
      (majorantExponentDD truth x p h+(majorantExponentD truth x p h)^2)

theorem majorantGap_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) :
    HasDerivAt (fun u : ℝ ↦ majorantGap truth x (p+u • h))
      (majorantGapD truth x (p+t • h) h) t := by
  have hd : HasDerivAt (fun u : ℝ ↦ x-(p+u • h).2.1) (-h.2.1) t := by
    convert (((hasDerivAt_id t).mul_const h.2.1).const_add p.2.1).const_sub x using 1
    · rfl
    · simp
  have he := (smoothGap_hasDerivAt (cutoff_pos ht hx) (x-(p+t • h).2.1)).comp t hd
  convert he using 1
  · rfl
  · rw [majorantGapD,(smoothGap_hasDerivAt (cutoff_pos ht hx) _).deriv]
    ring

theorem majorantGapD_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) :
    HasDerivAt (fun u : ℝ ↦ majorantGapD truth x (p+u • h) h)
      (majorantGapDD truth x (p+t • h) h) t := by
  have hd : HasDerivAt (fun u : ℝ ↦ x-(p+u • h).2.1) (-h.2.1) t := by
    convert (((hasDerivAt_id t).mul_const h.2.1).const_add p.2.1).const_sub x using 1
    · rfl
    · simp
  have he := ((smoothGap_deriv_hasDerivAt (cutoff_pos ht hx) (x-(p+t • h).2.1)).comp t hd).const_mul (-h.2.1)
  convert he using 1
  · rfl
  · rw [majorantGapDD,(smoothGap_deriv_hasDerivAt (cutoff_pos ht hx) _).deriv]
    ring

theorem majorantLogGap_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantLogGap truth x (p+u • h))
      (majorantLogGapD truth x (p+t • h) h) t := by
  have hg : 0<majorantGap truth x (p+t • h) := smoothGap_pos (cutoff_pos ht hx) _
  have hsD : HasDerivAt (fun u : ℝ ↦ (p+u • h).2.2) h.2.2 t := by
    convert ((hasDerivAt_id t).mul_const h.2.2).const_add p.2.2 using 1
    · rfl
    · simp
  exact ((majorantGap_line_deriv ht hx p h t).log hg.ne').sub (hsD.log hs.ne')

theorem majorantLogGapD_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantLogGapD truth x (p+u • h) h)
      (majorantLogGapDD truth x (p+t • h) h) t := by
  have hg : 0<majorantGap truth x (p+t • h) := smoothGap_pos (cutoff_pos ht hx) _
  have hsD : HasDerivAt (fun u : ℝ ↦ (p+u • h).2.2) h.2.2 t := by
    convert ((hasDerivAt_id t).mul_const h.2.2).const_add p.2.2 using 1
    · rfl
    · simp
  have H := ((majorantGapD_line_deriv ht hx p h t).div
    (majorantGap_line_deriv ht hx p h t) hg.ne').sub ((hasDerivAt_const t h.2.2).div hsD hs.ne')
  convert H using 1
  · rfl
  · unfold majorantLogGapDD
    field_simp [hg.ne',hs.ne']
    ring

theorem majorantExponent_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantExponent truth x (p+u • h))
      (majorantExponentD truth x (p+t • h) h) t := by
  have hkD : HasDerivAt (fun u : ℝ ↦ (p+u • h).1) h.1 t := by
    convert ((hasDerivAt_id t).mul_const h.1).const_add p.1 using 1
    · rfl
    · simp
  convert hkD.neg.mul (majorantLogGap_line_deriv ht hx p h t hs) using 1
  · rfl
  · unfold majorantExponentD
    simp only [Pi.neg_apply]
    ring

theorem majorantExponentD_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantExponentD truth x (p+u • h) h)
      (majorantExponentDD truth x (p+t • h) h) t := by
  have hkD : HasDerivAt (fun u : ℝ ↦ (p+u • h).1) h.1 t := by
    convert ((hasDerivAt_id t).mul_const h.1).const_add p.1 using 1
    · rfl
    · simp
  have H := ((majorantLogGap_line_deriv ht hx p h t hs).const_mul (-h.1)).sub
    (hkD.mul (majorantLogGapD_line_deriv ht hx p h t hs))
  convert H using 1
  · rfl
  · unfold majorantExponentDD
    ring

/-- Actual first derivative of the smooth upper log likelihood. -/
theorem upperLog_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ)
    (hk : 0<(p+t • h).1) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ upperLog truth x (p+u • h))
      (majorantScoreD truth x (p+t • h) h) t := by
  have hkD : HasDerivAt (fun u : ℝ ↦ (p+u • h).1) h.1 t := by
    convert ((hasDerivAt_id t).mul_const h.1).const_add p.1 using 1
    · rfl
    · simp
  have hsD : HasDerivAt (fun u : ℝ ↦ (p+u • h).2.2) h.2.2 t := by
    convert ((hasDerivAt_id t).mul_const h.2.2).const_add p.2.2 using 1
    · rfl
    · simp
  have H := (((hkD.log hk.ne').sub (hsD.log hs.ne')).sub
    ((hkD.const_add 1).mul (majorantLogGap_line_deriv ht hx p h t hs))).sub
    ((majorantExponent_line_deriv ht hx p h t hs).exp)
  have he : (fun u : ℝ ↦ upperLog truth x (p+u • h)) =ᶠ[𝓝 t]
      fun u ↦ Real.log (p+u • h).1-Real.log (p+u • h).2.2-
        (1+(p+u • h).1)*majorantLogGap truth x (p+u • h)-
          Real.exp (majorantExponent truth x (p+u • h)) := by
    have hc : Continuous (fun u : ℝ ↦ (p+u • h).2.2) := by fun_prop
    filter_upwards [hc.continuousAt (Ioi_mem_nhds hs)] with u hu
    have hg : 0<majorantGap truth x (p+u • h) := smoothGap_pos (cutoff_pos ht hx) _
    unfold upperLog UnivariateML.Frechet.logDensity majorantExponent majorantLogGap
    change _ = _
    rw [← show smoothGap (cutoff truth x) (x-(p+u • h).2.1)=majorantGap truth x (p+u • h) from rfl,
      Real.rpow_def_of_pos (show 0<smoothGap (cutoff truth x) (x-(p+u • h).2.1)/(p+u • h).2.2 from div_pos hg hu),Real.log_div (show smoothGap (cutoff truth x) (x-(p+u • h).2.1)≠0 from hg.ne') (show (p+u • h).2.2≠0 from hu.ne')]
    ring
  apply (H.congr_deriv (by unfold majorantScoreD; ring)).congr_of_eventuallyEq he

/-- Actual second derivative of the smooth upper log likelihood along
every physical parameter direction. -/
theorem majorantScoreD_line_deriv {truth : Param} (ht : truth∈positiveDomain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ)
    (hk : 0<(p+t • h).1) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantScoreD truth x (p+u • h) h)
      (majorantHessianD truth x (p+t • h) h) t := by
  have hkD : HasDerivAt (fun u : ℝ ↦ (p+u • h).1) h.1 t := by
    convert ((hasDerivAt_id t).mul_const h.1).const_add p.1 using 1
    · rfl
    · simp
  have hsD : HasDerivAt (fun u : ℝ ↦ (p+u • h).2.2) h.2.2 t := by
    convert ((hasDerivAt_id t).mul_const h.2.2).const_add p.2.2 using 1
    · rfl
    · simp
  have H := (((((hasDerivAt_const t h.1).div hkD hk.ne').sub
    ((hasDerivAt_const t h.2.2).div hsD hs.ne')).sub
    ((majorantLogGap_line_deriv ht hx p h t hs).const_mul h.1)).sub
    ((hkD.const_add 1).mul (majorantLogGapD_line_deriv ht hx p h t hs))).sub
    (((majorantExponent_line_deriv ht hx p h t hs).exp).mul
      (majorantExponentD_line_deriv ht hx p h t hs))
  convert H using 1
  · rfl
  · unfold majorantHessianD
    field_simp [hk.ne',hs.ne']
    ring

end Asymptotics.Frechet

end
