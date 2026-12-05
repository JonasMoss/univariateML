module

public import Asymptotics.Families.GEVBoundedGap

set_option linter.style.header false

public section

open Set Filter Topology

namespace Asymptotics.GEVRegular.Negative

/-- Signed Weibull chart: shape k=-alpha, reflected threshold, scale.
The regular truth and local competitors have k<-2. -/
@[expose] def domain : Set Param := {p | p.1< -2 ∧ 0<p.2.2}

@[expose] noncomputable def cutoff := Frechet.cutoff

theorem cutoff_pos {p : Param} (hp : p∈domain) {x : ℝ} (hx : p.2.1<x) :
    0<cutoff p x := lt_min (by linarith) (by have := hp.2; positivity)

theorem gap_pos {c : ℝ} (hc : 0<c) (y : ℝ) : 0<boundedGap c y :=
  (by linarith : 0<c/2).trans_le (boundedGap_bounds hc y).1

/-- Explicit log-gap and its first two directional derivatives in the
physical shape, threshold, scale chart. -/
@[expose] noncomputable def majorantGap (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  boundedGap (cutoff truth x) (x-p.2.1)

@[expose] noncomputable def majorantLogGap (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  Real.log (majorantGap truth x p)-Real.log p.2.2

@[expose] noncomputable def majorantGapD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  -h.2.1*boundedGapD (cutoff truth x) (x-p.2.1)

@[expose] noncomputable def majorantGapDD (truth : Param) (x : ℝ) (p h : Param) : ℝ :=
  h.2.1^2*boundedGapDD (cutoff truth x) (x-p.2.1)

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

theorem majorantGap_line_deriv {truth : Param} (ht : truth∈domain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) :
    HasDerivAt (fun u : ℝ ↦ majorantGap truth x (p+u • h))
      (majorantGapD truth x (p+t • h) h) t := by
  have hd : HasDerivAt (fun u : ℝ ↦ x-(p+u • h).2.1) (-h.2.1) t := by
    convert (((hasDerivAt_id t).mul_const h.2.1).const_add p.2.1).const_sub x using 1
    · rfl
    · simp
  have he := (boundedGap_hasDerivAt (cutoff_pos ht hx) (x-(p+t • h).2.1)).comp t hd
  convert he using 1
  · rfl
  · unfold majorantGapD
    ring

theorem majorantGapD_line_deriv {truth : Param} (ht : truth∈domain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) :
    HasDerivAt (fun u : ℝ ↦ majorantGapD truth x (p+u • h) h)
      (majorantGapDD truth x (p+t • h) h) t := by
  have hd : HasDerivAt (fun u : ℝ ↦ x-(p+u • h).2.1) (-h.2.1) t := by
    convert (((hasDerivAt_id t).mul_const h.2.1).const_add p.2.1).const_sub x using 1
    · rfl
    · simp
  have he := ((boundedGapD_hasDerivAt (cutoff_pos ht hx) (x-(p+t • h).2.1)).comp t hd).const_mul (-h.2.1)
  convert he using 1
  · rfl
  · unfold majorantGapDD
    ring

theorem majorantLogGap_line_deriv {truth : Param} (ht : truth∈domain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantLogGap truth x (p+u • h))
      (majorantLogGapD truth x (p+t • h) h) t := by
  have hg : 0<majorantGap truth x (p+t • h) := gap_pos (cutoff_pos ht hx) _
  have hsD : HasDerivAt (fun u : ℝ ↦ (p+u • h).2.2) h.2.2 t := by
    convert ((hasDerivAt_id t).mul_const h.2.2).const_add p.2.2 using 1
    · rfl
    · simp
  exact ((majorantGap_line_deriv ht hx p h t).log hg.ne').sub (hsD.log hs.ne')

theorem majorantLogGapD_line_deriv {truth : Param} (ht : truth∈domain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.2) :
    HasDerivAt (fun u : ℝ ↦ majorantLogGapD truth x (p+u • h) h)
      (majorantLogGapDD truth x (p+t • h) h) t := by
  have hg : 0<majorantGap truth x (p+t • h) := gap_pos (cutoff_pos ht hx) _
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

theorem majorantExponent_line_deriv {truth : Param} (ht : truth∈domain)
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

theorem majorantExponentD_line_deriv {truth : Param} (ht : truth∈domain)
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

/-- Direct closed formula for the bounded-gap majorant. -/
@[expose] noncomputable def upperLog (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  Real.log p.1-Real.log p.2.2-(1+p.1)*majorantLogGap truth x p-
    Real.exp (majorantExponent truth x p)

theorem upperLog_eq_weibull {truth p : Param} (ht : truth∈domain) (hp : p∈domain)
    {x : ℝ} (hx : truth.2.1<x) :
    upperLog truth x p=UnivariateML.Weibull.logDensity (-p.1) p.2.2 (majorantGap truth x p) := by
  have hg : 0<majorantGap truth x p := gap_pos (cutoff_pos ht hx) (x-p.2.1)
  unfold upperLog UnivariateML.Weibull.logDensity majorantExponent majorantLogGap
  rw [Real.log_neg_eq_log,Real.rpow_def_of_pos (div_pos hg hp.2),
    Real.log_div hg.ne' hp.2.ne']
  ring

theorem feasible_log_le_upperLog {truth p : Param} (ht : truth∈domain) (hp : p∈domain)
    {x : ℝ} (hx : truth.2.1<x) (hf : p.2.1<x) (hs : truth.2.2/2≤p.2.2) :
    UnivariateML.Weibull.logDensity (-p.1) p.2.2 (x-p.2.1)≤upperLog truth x p := by
  rw [upperLog_eq_weibull ht hp hx]
  let c := cutoff truth x
  have hc := cutoff_pos ht hx
  by_cases hh : c≤x-p.2.1
  · rw [majorantGap,boundedGap_eq hc hh]
  · have hcut : c≤p.2.2/2 := by
      have H := min_le_right ((x-truth.2.1)/2) (truth.2.2/4)
      change c≤_ at H
      linarith
    obtain ⟨h₁,h₂,h₃⟩ := boundedGap_bounds hc (x-p.2.1)
    rw [max_eq_left (le_of_not_ge hh)] at h₂
    exact weibull_monotone_small_gap (by linarith [hp.1]) hp.2
      ⟨sub_pos.mpr hf,(le_of_not_ge hh).trans hcut⟩
      ⟨gap_pos hc _,h₂.trans hcut⟩ h₃

/-- Actual first derivative of the smooth upper log likelihood. -/
theorem upperLog_line_deriv {truth : Param} (ht : truth∈domain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ)
    (hk : (p+t • h).1<0) (hs : 0<(p+t • h).2.2) :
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
  have H := (((hkD.log hk.ne).sub (hsD.log hs.ne')).sub
    ((hkD.const_add 1).mul (majorantLogGap_line_deriv ht hx p h t hs))).sub
    ((majorantExponent_line_deriv ht hx p h t hs).exp)
  exact H.congr_deriv (by unfold majorantScoreD; ring)

/-- Actual second derivative of the smooth upper log likelihood along
every physical parameter direction. -/
theorem majorantScoreD_line_deriv {truth : Param} (ht : truth∈domain)
    {x : ℝ} (hx : truth.2.1<x) (p h : Param) (t : ℝ)
    (hk : (p+t • h).1<0) (hs : 0<(p+t • h).2.2) :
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
  have H := (((((hasDerivAt_const t h.1).div hkD hk.ne).sub
    ((hasDerivAt_const t h.2.2).div hsD hs.ne')).sub
    ((majorantLogGap_line_deriv ht hx p h t hs).const_mul h.1)).sub
    ((hkD.const_add 1).mul (majorantLogGapD_line_deriv ht hx p h t hs))).sub
    (((majorantExponent_line_deriv ht hx p h t hs).exp).mul
      (majorantExponentD_line_deriv ht hx p h t hs))
  convert H using 1
  · rfl
  · unfold majorantHessianD
    field_simp [hk.ne,hs.ne']
    ring

end Asymptotics.GEVRegular.Negative

end
