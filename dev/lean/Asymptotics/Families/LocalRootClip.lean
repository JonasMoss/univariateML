module

public import Asymptotics.Families.LocalRootExtended
public import Asymptotics.Families.FrechetMajorantDerivatives
public import UnivariateML.Family.GBTFellerPareto
public import UnivariateML.Family.ShapeFacesParetoIV
public import UnivariateML.Family.LogLogistic
public import UnivariateML.Family.Fatigue
public import UnivariateML.Family.Endpoint2GeneralizedBeta
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.LocalRootClip

/-- Clip a competitor gap from below at half the observed truth gap.
For competitors uniformly increasing in their own gap near zero this is
a genuine upper majorant, including competitors with lost support. -/
theorem clip_majorizes {L : ℝ → ℝ} {d d₀ r : ℝ} (h₀ : 0 < d₀)
    (hshift : |d-d₀| ≤ r) (hmono : MonotoneOn L (Ioc 0 (2*r))) :
    (if 0 < d then (L d:EReal) else ⊥) ≤
      (L (max d (d₀/2)):EReal) := by
  split_ifs with hd
  · apply EReal.coe_le_coe_iff.mpr
    by_cases h : d₀/2 ≤ d
    · rw [max_eq_left h]
    · have h' : d < d₀/2 := lt_of_not_ge h
      have hb := (abs_le.mp hshift).1
      rw [max_eq_right h'.le]
      exact hmono ⟨hd,by linarith⟩ ⟨by positivity,by linarith⟩ h'.le
  · exact bot_le

/-- On a neighbourhood half the size of the truth gap the majorant
equals the genuine likelihood; there is no derivative of the clip at truth. -/
theorem clip_eq {L : ℝ → ℝ} {d d₀ : ℝ} (h₀ : 0 < d₀)
    (hshift : |d-d₀| < d₀/2) :
    (if 0 < d then (L d:EReal) else ⊥) =
      (L (max d (d₀/2)):EReal) := by
  have h := (abs_lt.mp hshift).1
  have hd : 0 < d := by linarith
  rw [ite_eq_left hd,max_eq_left (by linarith)]

/-- On any truth-gap half-window, every intermediate point along the
segment from truth to a clipped competitor has positive gap at least
half the truth gap. This is the interval on which inverse-gap envelopes
can be used for Taylor expansion. -/
theorem segment_gap {d d₀ t : ℝ} (h₀ : 0 < d₀)
    (ht : t ∈ Icc (0:ℝ) 1) :
    d₀/2 ≤ (1-t)*d₀+t*max d (d₀/2) := by
  have h1 := mul_le_mul_of_nonneg_left (show d₀/2 ≤ d₀ by linarith) (sub_nonneg.mpr ht.2)
  have h2 := mul_le_mul_of_nonneg_left (le_max_right d (d₀/2)) ht.1
  nlinarith


/-- Common small-gap log kernel of Feller--Pareto and Pareto III/IV.
Here (m) is the lower edge exponent minus one, (c) is inverse
scale to the power gamma, and (A) contains the normalizer. -/
noncomputable def paretoKernel (A m b c γ d : ℝ) :=
  A + m*Real.log d - b*Real.log (1+c*d^γ)

theorem paretoKernel_deriv {A m b c γ d : ℝ} (hc : 0 ≤ c) (hd : 0 < d) :
    HasDerivAt (paretoKernel A m b c γ)
      ((m-b*c*γ*d^γ/(1+c*d^γ))/d) d := by
  have hp := (hasDerivAt_id d).rpow_const (p:=γ) (Or.inl hd.ne')
  have hq := (hp.const_mul c).const_add 1
  have hden : 0 < 1+c*d^γ := by positivity
  have H := ((((hasDerivAt_id d).log hd.ne').const_mul m).const_add A).sub
      ((hq.log hden.ne').const_mul b)
  convert H using 1
  · ext y
    simp [paretoKernel,add_comm]
  · simp only [id_eq,one_mul]
    rw [Real.rpow_sub_one hd.ne']
    field_simp [hd.ne',hden.ne']

/-- A quantitative monotonicity condition sufficient for the common
Pareto-clan clipping majorant. -/
theorem paretoKernel_monotone {A m b c γ R : ℝ}
    (hb : 0 ≤ b) (hc : 0 ≤ c) (hγ : 0 ≤ γ)
    (hR : b*c*γ*R^γ ≤ m) :
    MonotoneOn (paretoKernel A m b c γ) (Ioc 0 R) := by
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro y hy
    exact (paretoKernel_deriv hc hy.1).continuousAt.continuousWithinAt
  · intro y hy
    exact (paretoKernel_deriv hc (interior_subset hy).1).differentiableAt.differentiableWithinAt
  · intro y hy
    have hy' : y ∈ Ioc 0 R := interior_subset hy
    rw [(paretoKernel_deriv hc hy'.1).deriv]
    apply div_nonneg _ hy'.1.le
    have hp := Real.rpow_nonneg hy'.1.le γ
    have hh : b*c*γ*y^γ ≤ m :=
      (mul_le_mul_of_nonneg_left (Real.rpow_le_rpow hy'.1.le hy'.2 hγ)
        (by positivity)).trans hR
    have hdiv : b*c*γ*y^γ/(1+c*y^γ) ≤ b*c*γ*y^γ :=
      div_le_self (by positivity) (by linarith [mul_nonneg hc hp])
    linarith

/-- Smooth version of the gap majorant, reusing the C² extension from
the Fréchet development. Unlike max-clipping this can be differentiated
on a fixed neighbourhood even across the cutoff. -/
theorem smooth_majorizes {L : ℝ → ℝ} {d h R : ℝ} (hh : 0 < h) (hR : h ≤ R)
    (hmono : MonotoneOn L (Ioc 0 R)) :
    (if 0 < d then (L d:EReal) else ⊥) ≤
      (L (Frechet.smoothGap h d):EReal) := by
  split_ifs with hd
  · apply EReal.coe_le_coe_iff.mpr
    by_cases hhd : h ≤ d
    · rw [Frechet.smoothGap_eq hh hhd]
    · have hdh := (le_of_not_ge hhd)
      exact hmono ⟨hd,hdh.trans hR⟩
        ⟨Frechet.smoothGap_pos hh _,(Frechet.smoothGap_le_cutoff hh hd.le hdh).trans hR⟩
        (Frechet.smoothGap_ge hh d)
  · exact bot_le

theorem paretoKernel_smooth_majorizes {A m b c γ R h d : ℝ}
    (hb : 0 ≤ b) (hc : 0 ≤ c) (hγ : 0 ≤ γ)
    (hR : b*c*γ*R^γ ≤ m) (hh : 0 < h) (hcut : h ≤ R) :
    (if 0 < d then (paretoKernel A m b c γ d:EReal) else ⊥) ≤
      (paretoKernel A m b c γ (Frechet.smoothGap h d):EReal) :=
  smooth_majorizes hh hcut (paretoKernel_monotone hb hc hγ hR)


/-- The Pareto III dossier kernel, in excess coordinates. -/
theorem paretoIII_identity {γ s d : ℝ} (hs : 0 < s) (hd : 0 < d) :
    UnivariateML.LogLogistic.logDensity γ s d =
      paretoKernel (Real.log γ-γ*Real.log s) (γ-1) 2 (s^(-γ)) γ d := by
  unfold UnivariateML.LogLogistic.logDensity paretoKernel
  rw [Real.log_div hd.ne' hs.ne',Real.div_rpow hd.le hs.le,Real.rpow_neg hs.le]
  rw [div_eq_mul_inv,mul_comm (d^γ)]
  ring

/-- The Pareto IV dossier objective for a single observation. -/
theorem paretoIV_identity {μ k γ s x : ℝ} (hs : 0 < s) (hx : μ < x) :
    UnivariateML.ShapeFacesParetoIV.logLik (fun _ : Fin 1 ↦ x) μ k γ s =
      paretoKernel (Real.log k+Real.log γ-γ*Real.log s) (γ-1) (k+1)
        (s^(-γ)) γ (x-μ) := by
  have hd := sub_pos.mpr hx
  simp only [UnivariateML.ShapeFacesParetoIV.logLik,Fin.sum_univ_one]
  unfold paretoKernel
  rw [Real.log_div hs.ne' hd.ne',Real.div_rpow hd.le hs.le,Real.rpow_neg hs.le]
  rw [div_eq_mul_inv,mul_comm ((x-μ)^γ)]
  ring

/-- The Feller--Pareto dossier objective for a single observation.
The beta pair is (lower, upper) as in the existence library. -/
theorem feller_identity {μ γ s x : ℝ} (p : ℝ × ℝ) (hs : 0 < s) (hx : μ < x) :
    UnivariateML.ShapeFacesFellerPareto.logLikelihood (fun _ : Fin 1 ↦ x) μ γ s p =
      paretoKernel (Real.log γ-UnivariateML.Beta.logBeta p-p.1*γ*Real.log s)
        (p.1*γ-1) (p.1+p.2) (s^(-γ)) γ (x-μ) := by
  have hd := sub_pos.mpr hx
  simp only [UnivariateML.ShapeFacesFellerPareto.logLikelihood,Fin.sum_univ_one]
  unfold paretoKernel
  rw [Real.log_div hd.ne' hs.ne',Real.div_rpow hd.le hs.le,Real.rpow_neg hs.le]
  rw [div_eq_mul_inv,mul_comm ((x-μ)^γ)]
  ring

/-- A common positive cutoff exists over bounded parameter rectangles
whose edge exponent and power are bounded away from zero. -/
theorem uniform_cutoff {m₀ γ₀ B : ℝ} (hm₀ : 0 < m₀) (hγ₀ : 0 < γ₀)
    (_hB : 0 ≤ B) :
    ∃ R : ℝ, 0 < R ∧ R ≤ 1 ∧ ∀ m b c γ : ℝ,
      m₀ ≤ m → γ₀ ≤ γ → 0 ≤ b*c*γ → b*c*γ ≤ B →
      b*c*γ*R^γ ≤ m := by
  have hc : ContinuousAt (fun r : ℝ ↦ B*r^γ₀) 0 :=
    continuousAt_const.mul (Real.continuousAt_rpow_const _ _ (Or.inr hγ₀.le))
  have hnear : ∀ᶠ r : ℝ in 𝓝 0, B*r^γ₀ < m₀ := by
    apply hc (Iio_mem_nhds ?_)
    simp [Real.zero_rpow hγ₀.ne',hm₀]
  obtain ⟨ε,hε,hεsub⟩ := Metric.mem_nhds_iff.mp hnear
  let R := min (ε/2) 1
  have hR : 0 < R := lt_min (by positivity) one_pos
  have hR1 : R ≤ 1 := min_le_right _ _
  refine ⟨R,hR,hR1,?_⟩
  intro m b c γ hm hγ hb hbound
  have hRε : R ∈ Metric.ball (0:ℝ) ε := by
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos hR]
    exact (min_le_left (ε/2) 1).trans_lt (by linarith)
  have hpow := Real.rpow_le_rpow_of_exponent_ge hR hR1 hγ
  calc
    _ ≤ b*c*γ*R^γ₀ := mul_le_mul_of_nonneg_left hpow hb
    _ ≤ B*R^γ₀ := mul_le_mul_of_nonneg_right hbound (Real.rpow_nonneg hR.le _)
    _ ≤ m₀ := (hεsub hRε).le
    _ ≤ m := hm


/-- The fatigue kernel increases on a uniformly small positive gap
when its positive inverse-gap term dominates the other derivatives. -/
theorem fatigue_deriv {a b d : ℝ} (ha : 0 < a) (hb : 0 < b) (hd : 0 < d) :
    HasDerivAt (UnivariateML.Fatigue.logDensity a b)
      ((d+b)⁻¹-3/(2*d)-(1/b-b/d^2)/(2*a^2)) d := by
  have h := hasDerivAt_id d
  have hlog := (h.add_const b).log (add_pos hd hb).ne'
  have hdlog := ((h.log hd.ne').const_mul 3).div_const 2
  have hrat := ((h.div_const b).add ((h.inv hd.ne').const_mul b)).sub_const 2
  have hD := (((((hlog.sub hdlog).sub_const (Real.log b/2)).sub_const
    (Real.log (2*a))).sub_const (Real.log (2*Real.pi)/2)).sub
    (hrat.div_const (2*a^2)))
  convert hD using 1
  · ext y
    unfold UnivariateML.Fatigue.logDensity
    simp [div_eq_mul_inv]
  · simp only [id_eq,one_div]
    field_simp [ha.ne',hb.ne',hd.ne', (add_pos hd hb).ne']
    ring

theorem fatigue_monotone {a b R : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hR : 3*a^2*R+R^2/b ≤ b) :
    MonotoneOn (UnivariateML.Fatigue.logDensity a b) (Ioc 0 R) := by
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro d hd
    exact (fatigue_deriv ha hb hd.1).continuousAt.continuousWithinAt
  · intro d hd
    exact (fatigue_deriv ha hb (interior_subset hd).1).differentiableAt.differentiableWithinAt
  · intro d hd
    have hd' : d ∈ Ioc 0 R := interior_subset hd
    rw [(fatigue_deriv ha hb hd'.1).deriv]
    have h1 := mul_le_mul_of_nonneg_left hd'.2 (show 0≤3*a^2 by positivity)
    have h2 := div_le_div_of_nonneg_right
      (pow_le_pow_left₀ hd'.1.le hd'.2 2) hb.le
    have h3 : 0 ≤ b-3*a^2*d-d^2/b := by linarith
    have h4 : 0 ≤ (b-3*a^2*d-d^2/b)/(2*a^2*d^2) := by positivity
    have he : (b-3*a^2*d-d^2/b)/(2*a^2*d^2)
        = -3/(2*d)-(1/b-b/d^2)/(2*a^2) := by
      field_simp [ha.ne',hb.ne',hd'.1.ne']
      <;> ring
    rw [he] at h4
    have hinv := inv_nonneg.mpr (add_nonneg hd'.1.le hb.le)
    rw [show (d+b)⁻¹-3/(2*d)-(1/b-b/d^2)/(2*a^2) =
      (d+b)⁻¹+(-3/(2*d)-(1/b-b/d^2)/(2*a^2)) by ring]
    exact add_nonneg hinv h4

theorem fatigue_smooth_majorizes {a b R h d : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hR : 3*a^2*R+R^2/b ≤ b) (hh : 0 < h) (hcut : h ≤ R) :
    (if 0 < d then (UnivariateML.Fatigue.logDensity a b d:EReal) else ⊥) ≤
      (UnivariateML.Fatigue.logDensity a b (Frechet.smoothGap h d):EReal) :=
  smooth_majorizes hh hcut (fatigue_monotone ha hb hR)

/-- Nonstandard beta in distance-to-edge coordinates, with width w.
The same kernel handles either endpoint by reversing its two shapes. -/
noncomputable def betaKernel (A m n w d : ℝ) :=
  A+m*Real.log d+n*Real.log (w-d)

theorem betaKernel_deriv {A m n w d : ℝ} (hd : 0 < d) (hw : d < w) :
    HasDerivAt (betaKernel A m n w) (m/d-n/(w-d)) d := by
  have h := hasDerivAt_id d
  have H := (((h.log hd.ne').const_mul m).const_add A).add
    (((h.const_sub w).log (sub_pos.mpr hw).ne').const_mul n)
  convert H using 1
  · ext y
    simp [betaKernel]
  · simp only [id_eq,one_mul,div_eq_mul_inv]
    ring

theorem betaKernel_monotone {A m n w R : ℝ} (hm : 0 ≤ m)
    (hRw : R < w) (hR : max n 0*R ≤ m*(w-R)) :
    MonotoneOn (betaKernel A m n w) (Ioc 0 R) := by
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro d hd
    exact (betaKernel_deriv hd.1 (hd.2.trans_lt hRw)).continuousAt.continuousWithinAt
  · intro d hd
    have hd' : d ∈ Ioc 0 R := interior_subset hd
    exact (betaKernel_deriv hd'.1 (hd'.2.trans_lt hRw)).differentiableAt.differentiableWithinAt
  · intro d hd
    have hd' : d ∈ Ioc 0 R := interior_subset hd
    have hw := hd'.2.trans_lt hRw
    rw [(betaKernel_deriv hd'.1 hw).deriv,sub_nonneg]
    apply (div_le_div_iff₀ (sub_pos.mpr hw) hd'.1).mpr
    calc
      n*d ≤ max n 0*d := mul_le_mul_of_nonneg_right (le_max_left _ _) hd'.1.le
      _ ≤ max n 0*R := mul_le_mul_of_nonneg_left hd'.2 (le_max_right _ _)
      _ ≤ m*(w-R) := hR
      _ ≤ m*(w-d) := mul_le_mul_of_nonneg_left (sub_le_sub_left hd'.2 w) hm

/-- The single-edge beta majorant for a feasible opposite gap. When
both endpoints move, apply it only on the half of the truth support
nearest the relevant endpoint. -/
theorem betaKernel_smooth_majorizes {A m n w R h d : ℝ}
    (hm : 0 ≤ m) (hRw : R < w) (hR : max n 0*R ≤ m*(w-R))
    (hh : 0 < h) (hcut : h ≤ R) :
    (if 0 < d then (betaKernel A m n w d:EReal) else ⊥) ≤
      (betaKernel A m n w (Frechet.smoothGap h d):EReal) :=
  smooth_majorizes hh hcut (betaKernel_monotone hm hRw hR)


/-- A logarithmic derivative bound for the smooth gap extension.
The relative bound is crucial for polynomial edges: crude absolute
derivative bounds would require unnecessarily high inverse moments. -/
theorem smoothGap_relative_bounds {h : ℝ} (hh : 0<h) (y : ℝ) :
    |deriv (Frechet.smoothGap h) y| ≤ (88/h)*Frechet.smoothGap h y ∧
    |deriv (deriv (Frechet.smoothGap h)) y| ≤ (64/h^2)*Frechet.smoothGap h y := by
  have hG := Frechet.smoothGap_lower hh y
  have h8 : 0≤h/8 := by positivity
  by_cases hy : -h≤y
  · have h1 := Frechet.smoothGap_deriv_bound hh hh.le hy
    have h2 := Frechet.smoothGap_second_bound hh hh.le hy
    rw [div_self hh.ne'] at h1 h2
    norm_num at h1 h2
    refine ⟨h1.trans ?_,h2.trans ?_⟩
    · have H := mul_le_mul_of_nonneg_left hG (show 0≤88/h by positivity)
      have he : 88/h*(h/8)=11 := by field_simp; ring
      rw [he] at H
      exact H
    · have H := mul_le_mul_of_nonneg_left hG (show 0≤64/h^2 by positivity)
      have he : 64/h^2*(h/8)=8/h := by field_simp; ring
      rw [he] at H
      have hh' := (div_le_div_of_nonneg_right (by norm_num : (15:ℝ)/2≤8) hh.le).trans H
      convert hh' using 1
      ring
  · let z := 1-y/h
    have hz : 2<z := by
      unfold z
      have h := (div_lt_iff₀ hh).mpr (show y<(-1:ℝ)*h by linarith)
      linarith
    have hz1 : 1≤z := by linarith
    have hz0 : 0≤z := by linarith
    have hzp : z≤z^(3/2:ℝ) := Real.self_le_rpow_of_one_le hz1 (by norm_num)
    have hhalf : z≤z^(5/2:ℝ)/2 := by
      have he : z^(5/2:ℝ)=z*z^(3/2:ℝ) := by
        rw [show (5/2:ℝ)=1+3/2 by norm_num,Real.rpow_add (by positivity),Real.rpow_one]
      rw [he]
      have ht := mul_le_mul_of_nonneg_left (show 2≤z^(3/2:ℝ) by linarith) hz0
      linarith
    have hG' : h*z^(5/2:ℝ)/2≤Frechet.smoothGap h y := by
      have he : y=h*(1-z) := by unfold z; field_simp; ring
      have hh' := mul_le_mul_of_nonneg_left (show z^(5/2:ℝ)/2≤1-z+z^(5/2:ℝ) by linarith) hh.le
      unfold Frechet.smoothGap
      change h*z^(5/2:ℝ)/2≤y+h*z^(5/2:ℝ)
      rw [he]
      linarith
    have hpow₁ : z^(3/2:ℝ)≤z^(5/2:ℝ) :=
      Real.rpow_le_rpow_of_exponent_le hz1 (by norm_num)
    have hpow₂ : z^(1/2:ℝ)≤z^(5/2:ℝ) :=
      Real.rpow_le_rpow_of_exponent_le hz1 (by norm_num)
    have hp1 : 1≤z^(5/2:ℝ) := Real.one_le_rpow hz1 (by norm_num)
    constructor
    · rw [(Frechet.smoothGap_hasDerivAt hh y).deriv]
      change |1-(5/2)*z^(3/2:ℝ)|≤_
      calc
        _ ≤ |(1:ℝ)|+|(5/2)*z^(3/2:ℝ)| := abs_sub _ _
        _ ≤ 4*z^(5/2:ℝ) := by
          rw [abs_one,abs_of_nonneg (by positivity : 0≤(5/2)*z^(3/2:ℝ))]
          linarith
        _ ≤ _ := by
          have H := mul_le_mul_of_nonneg_left hG' (show 0≤88/h by positivity)
          have he : 88/h*(h*z^(5/2:ℝ)/2)=44*z^(5/2:ℝ) := by field_simp; ring
          rw [he] at H
          linarith [Real.rpow_nonneg hz0 (5/2:ℝ)]
    · rw [(Frechet.smoothGap_deriv_hasDerivAt hh y).deriv]
      change |(15/4)/h*z^(1/2:ℝ)|≤_
      rw [abs_of_nonneg (by positivity)]
      calc
        _ ≤ (4/h)*z^(5/2:ℝ) := by
          apply le_trans (mul_le_mul_of_nonneg_left hpow₂ (by positivity))
          apply mul_le_mul_of_nonneg_right _ (Real.rpow_nonneg hz0 _)
          exact div_le_div_of_nonneg_right (by norm_num) hh.le
        _ ≤ _ := by
          have H := mul_le_mul_of_nonneg_left hG' (show 0≤64/h^2 by positivity)
          have he : 64/h^2*(h*z^(5/2:ℝ)/2)=32/h*z^(5/2:ℝ) := by field_simp; ring
          rw [he] at H
          exact (mul_le_mul_of_nonneg_right
            (div_le_div_of_nonneg_right (by norm_num) hh.le) (Real.rpow_nonneg hz0 _)).trans H

end Asymptotics.LocalRootClip
end
