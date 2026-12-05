module

public import Asymptotics.Families.GenBetaConditionalHeldLower
public import Asymptotics.Families.TrGamma

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory Real ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenBetaConditionalHeldUpperBounds
open GenBetaPowerLocal GenBetaConditionalHeldLowerBounds

/-- The ratio of gaps is bounded by the distance ratio, uniformly in
the candidate power. -/
theorem gap_ratio_bound {a : ℝ} (ha : 0<a) (z : ℝ) :
    |log (Kumar.base a z)-log (Kumar.base a 0)|≤|z| := by
  let f (x : ℝ) := log (Kumar.base a x)
  have hD (x : ℝ) : HasDerivAt f (a*Kumar.r a x) x := by
    have H := (((hasDerivAt_exp x).const_mul a).neg.exp.const_sub 1).log
      (Kumar.base_pos ha x).ne'
    convert H using 1
    · rfl
    · unfold Kumar.r Kumar.base
      simp
      ring
  have hB (x : ℝ) : ‖deriv f x‖≤1 := by
    rw [(hD x).deriv,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg ha.le (Kumar.r_nonneg ha x))]
    have H := mul_le_mul_of_nonneg_left (Kumar.r_le ha x) ha.le
    rwa [mul_inv_cancel₀ ha.ne'] at H
  have H := Convex.norm_image_sub_le_of_norm_deriv_le
    (f:=f) (s:=univ) (fun x _ ↦ (hD x).differentiableAt) (fun x _ ↦ hB x)
    (convex_univ : Convex ℝ (univ : Set ℝ)) (mem_univ 0) (mem_univ z)
  simpa [f,Real.norm_eq_abs] using H

theorem log_power_gap_bound {a : ℝ} (ha : 0<a) :
    log a-log (Kumar.base a 0)≤log (1+a) := by
  have h := (Kumar.base_comparison ha 0).1
  rw [exp_zero,mul_one] at h
  have H := log_le_log (div_pos ha (by positivity : 0<1+a)) h
  rw [log_div ha.ne' (by positivity : 1+a≠0)] at H
  linarith

theorem base_mono {a b : ℝ} (hab : a≤b) (z : ℝ) : Kumar.base a z≤Kumar.base b z := by
  unfold Kumar.base
  exact sub_le_sub_left (exp_le_exp.mpr (by nlinarith [mul_le_mul_of_nonneg_right hab (exp_pos z).le])) _

theorem logBeta_comm (a b : ℝ) : UnivariateML.Beta.logBeta (a,b)=UnivariateML.Beta.logBeta (b,a) := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
  dsimp
  rw [mul_comm (Gamma a),add_comm a b]

/-- A uniform log-normalizer bound for every power and lower shape
at a fixed subunit upper shape. It excludes both vanishing and
diverging tail rates on samples with stable log-distance moments. -/
theorem rate_majorant {c : ℝ} (hc : 0<c) (hc1 : c<1) :
    ∃ C : ℝ, ∀ p : V, p∈positiveDomain → p 2=c → ∀ z : ℝ,
      logDensity z p≤C+c*log (tailRate p)+(1-c)*log (1+tailRate p)-
        tailRate p*exp z+(1-c)*|z|+z := by
  obtain ⟨C,hsmall,hlarge⟩ := logBeta_bounds hc
  refine ⟨C,?_⟩
  intro p hp hpc z
  let a := p 0
  let b := p 1
  let r := a*b
  have ha : 0<a := hp.1
  have hb : 0<b := hp.2.1
  have hr : 0<r := mul_pos ha hb
  have hgap := gap_ratio_bound ha z
  have hgap' := (abs_le.mp hgap).1
  have hmul := mul_le_mul_of_nonpos_left hgap' (show c-1≤0 by linarith)
  have hB : log a-UnivariateML.Beta.logBeta (b,c)+(c-1)*log (Kumar.base a 0)≤
      C+c*log r+(1-c)*log (1+r) := by
    by_cases h : b≤1
    · have hβ := hsmall b ⟨hb,h⟩
      rw [logBeta_comm] at hβ
      have har : r≤a := by dsimp [r]; nlinarith
      have hb := log_le_log (Kumar.base_pos hr 0) (base_mono har 0)
      have hm := mul_le_mul_of_nonpos_left hb (show c-1≤0 by linarith)
      have H := log_power_gap_bound hr
      have hl : log r=log a+log b := log_mul ha.ne' (show b≠0 from hp.2.1.ne')
      nlinarith [mul_le_mul_of_nonneg_left H (show 0≤1-c by linarith)]
    · have hβ := hlarge b (le_of_not_ge h)
      rw [logBeta_comm] at hβ
      have har : a≤r := by dsimp [r]; nlinarith
      have H := (log_power_gap_bound ha).trans (log_le_log (by positivity : 0<1+a) (show 1+a≤1+r by linarith))
      have hl : log r=log a+log b := log_mul ha.ne' hb.ne'
      nlinarith [mul_le_mul_of_nonneg_left H (show 0≤1-c by linarith)]
  unfold logDensity tailRate
  rw [hpc]
  change _≤C+c*log r+(1-c)*log (1+r)-r*exp z+(1-c)*|z|+z
  change log a-UnivariateML.Beta.logBeta (b,c)-r*exp z+(c-1)*log (Kumar.base a z)+z≤_
  linarith

/-- Gamma limit on the log-distance chart, with shape held. -/
noncomputable def gammaFace (c r z : ℝ) := c*log r-log (Gamma c)-r*exp z+c*z
noncomputable def exponentialFace (r z : ℝ) := log r-r*exp z+z

theorem gamma_error {c : ℝ} (hc : 0<c) (hc1 : c<1) {p : V}
    (hp : p∈positiveDomain) (hpc : p 2=c) (z : ℝ) :
    |logDensity z p-gammaFace c (tailRate p) z|≤
      |log (Gamma (p 1+c))-log (Gamma (p 1))-c*log (p 1)|+(1-c)*p 0*exp z := by
  have ha := hp.1
  have hB := (Kumar.base_comparison hp.1 z)
  have hl := log_le_log (div_pos (mul_pos hp.1 (exp_pos z)) (by positivity : 0<1+p 0*exp z)) hB.1
  have hu := log_le_log (Kumar.base_pos hp.1 z) hB.2
  rw [log_div (mul_pos hp.1 (exp_pos z)).ne' (by positivity : 1+p 0*exp z≠0),
    log_mul hp.1.ne' (exp_ne_zero _),log_exp] at hl
  rw [log_mul hp.1.ne' (exp_ne_zero _),log_exp] at hu
  have hE : |log (Kumar.base (p 0) z)-(log (p 0)+z)|≤p 0*exp z := by
    rw [abs_of_nonpos (sub_nonpos.mpr hu)]
    linarith [log_le_sub_one_of_pos (show 0<1+p 0*exp z by positivity)]
  unfold logDensity gammaFace tailRate
  rw [hpc,log_mul hp.1.ne' hp.2.1.ne',BetaPrime.logBeta_eq hp.2.1 hc]
  have he : log (p 0)-(log (Gamma (p 1))+log (Gamma c)-log (Gamma (p 1+c)))-
      p 0*p 1*exp z+(c-1)*log (Kumar.base (p 0) z)+z-
      (c*(log (p 0)+log (p 1))-log (Gamma c)-p 0*p 1*exp z+c*z) =
      (log (Gamma (p 1+c))-log (Gamma (p 1))-c*log (p 1))+
      (c-1)*(log (Kumar.base (p 0) z)-(log (p 0)+z)) := by ring
  rw [he]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_of_neg (sub_neg.mpr hc1)]
  simpa [neg_sub,mul_assoc] using add_le_add_left
    (mul_le_mul_of_nonneg_left hE (show 0≤1-c by linarith))
    (|log (Gamma (p 1+c))-log (Gamma (p 1))-c*log (p 1)|)

theorem exponential_error {c : ℝ} (hc : 0<c) (hc1 : c<1) {p : V}
    (hp : p∈positiveDomain) (hpc : p 2=c) (z : ℝ) :
    |logDensity z p-exponentialFace (tailRate p) z|≤
      |log (Gamma (c+p 1))-log (Gamma (p 1))-log (p 1)-log (Gamma c)|+
      (1-c)*(-log (Kumar.base (p 0) z)) := by
  unfold logDensity exponentialFace tailRate
  rw [hpc,log_mul hp.1.ne' hp.2.1.ne',BetaPrime.logBeta_eq hp.2.1 hc,add_comm (p 1) c]
  have he : log (p 0)-(log (Gamma (p 1))+log (Gamma c)-log (Gamma (c+p 1)))-
      p 0*p 1*exp z+(c-1)*log (Kumar.base (p 0) z)+z-
      (log (p 0)+log (p 1)-p 0*p 1*exp z+z) =
      (log (Gamma (c+p 1))-log (Gamma (p 1))-log (p 1)-log (Gamma c))+
      (c-1)*log (Kumar.base (p 0) z) := by ring
  rw [he]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_of_neg (sub_neg.mpr hc1),abs_of_nonpos (log_nonpos
    (Kumar.base_pos hp.1 z).le (Kumar.base_lt_one (p 0) z).le),neg_sub]

end Asymptotics.GenBetaConditionalHeldUpperBounds
