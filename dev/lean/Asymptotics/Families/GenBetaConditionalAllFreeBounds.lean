module

public import Asymptotics.Families.GenBetaConditionalAllFreeShape
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory Real ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenBetaConditionalAllFreeBounds
open GenBetaPowerLocal GenBetaConditionalHeldUpperBounds

/-- Wendel's upper gamma-ratio bound, uniform in the second shape
all the way down to zero. Only log convexity and recurrence are used. -/
theorem logGamma_ratio {b c : ℝ} (hb : 0<b) (hc : 0<c) (hc1 : c≤1) :
    log (Gamma (b+c))-log (Gamma b)≤c*log b := by
  have H := Real.convexOn_log_Gamma.2 (show b∈Ioi 0 from hb)
    (show b+1∈Ioi 0 by change 0<b+1; linarith) (sub_nonneg.mpr hc1) hc.le
    (show 1-c+c=1 by ring)
  simp only [smul_eq_mul,Function.comp_apply] at H
  rw [show (1-c)*b+c*(b+1)=b+c by ring,Real.Gamma_add_one hb.ne',
    log_mul hb.ne' (Gamma_pos_of_pos hb).ne'] at H
  linarith

theorem gamma_unit_lower : ∃ C : ℝ, ∀ c : ℝ,0<c → c≤1 →
    -log (Gamma c)≤log c+C := by
  let f := fun x : ℝ ↦ -log (Gamma x)
  have hcont : ContinuousOn f (Icc (1:ℝ) 2) := by
    intro x hx
    exact ((Beta.analyticAt_logGamma (show 0<x from zero_lt_one.trans_le hx.1)).continuousAt.neg).continuousWithinAt
  obtain ⟨x,hx,hmax⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr (by norm_num)) hcont
  refine ⟨f x,fun c hc hc1 ↦ ?_⟩
  have H := hmax (show c+1∈Icc (1:ℝ) 2 from ⟨by linarith,by linarith⟩)
  change -log (Gamma (c+1))≤f x at H
  rw [Gamma_add_one hc.ne',log_mul hc.ne' (Gamma_pos_of_pos hc).ne'] at H
  linarith

/-- Unlike the held-upper estimate, the constant in this envelope does
not depend on the candidate upper shape. This permits simultaneous
power/lower/upper escapes to be separated. -/
theorem logDensity_uniform_subunit :
    ∃ C : ℝ,∀ p : V,p∈positiveDomain → p 2≤1 → ∀ z : ℝ,
      logDensity z p≤C+log (p 2)+p 2*log (tailRate p)+
        (1-p 2)*log (1+p 0)-tailRate p*exp z+(1-p 2)*|z|+z := by
  obtain ⟨C,hC⟩ := gamma_unit_lower
  refine ⟨C,?_⟩
  intro p hp hc z
  let a := p 0
  let b := p 1
  let c := p 2
  have ha : 0<a := hp.1
  have hb : 0<b := hp.2.1
  have hc0 : 0<c := hp.2.2
  have hr : 0<a*b := mul_pos ha hb
  have hratio := logGamma_ratio hb hc0 hc
  have hG := hC c hc0 hc
  have hB : -UnivariateML.Beta.logBeta (b,c)≤c*log b+log c+C := by
    rw [BetaPrime.logBeta_eq hb hc0]
    linarith
  have hgap := (abs_le.mp (gap_ratio_bound ha z)).1
  have hm := mul_le_mul_of_nonpos_left hgap (show c-1≤0 by linarith)
  have hpower := mul_le_mul_of_nonneg_left (log_power_gap_bound ha) (show 0≤1-c by linarith)
  have hlog := log_mul ha.ne' hb.ne'
  unfold logDensity tailRate
  change log a-UnivariateML.Beta.logBeta (b,c)-a*b*exp z+(c-1)*log (Kumar.base a z)+z≤
    C+log c+c*log (a*b)+(1-c)*log (1+a)-a*b*exp z+(1-c)*|z|+z
  rw [hlog]
  linarith

/-- When the lower beta shape is at least one, the same uniform envelope
depends only on the tail rate and upper shape, not on the power. -/
theorem logDensity_uniform_large_lower :
    ∃ C : ℝ,∀ p : V,p∈positiveDomain → p 2≤1 → 1≤p 1 → ∀ z : ℝ,
      logDensity z p≤C+log (p 2)+p 2*log (tailRate p)+
        (1-p 2)*log (1+tailRate p)-tailRate p*exp z+(1-p 2)*|z|+z := by
  obtain ⟨C,H⟩ := logDensity_uniform_subunit
  refine ⟨C,fun p hp hc hb z ↦ (H p hp hc z).trans ?_⟩
  have ha : p 0≤tailRate p := by unfold tailRate; nlinarith [hp.1]
  have H := log_le_log (show 0<1+p 0 by positivity [hp.1]) (add_le_add_right ha 1)
  linarith [mul_le_mul_of_nonneg_left H (sub_nonneg.mpr hc)]

/-- A positive lower bound on the empirical average log likelihood
confines both the tail rate and the upper shape on the large-lower
subunit region, uniformly in the previously unheld shape. -/
theorem rate_shape_box {m G : ℝ} (hm : 0<m) (hG : 0≤G) (L C : ℝ) :
    ∃ l>0,∃ u≥l,∃ δ>0,∀ r c : ℝ,0<r → 0<c → c≤1 →
      L≤C+log c+c*log r+(1-c)*log (1+r)-r*m+2*G →
      r∈Icc l u ∧ δ≤c := by
  let K := C+log 2+2*G
  have hlarge := (GenBetaConditionalHeldLowerBounds.log_minus_linear hm K).eventually_lt_atBot L
  obtain ⟨u,hu⟩ := eventually_atTop.mp (hlarge.and (eventually_ge_atTop (1:ℝ)))
  let U := max 1 u
  have hU : 0<U := zero_lt_one.trans_le (le_max_left _ _)
  let d := min (1/2) (exp (L-C-log (1+U)-2*G-1))
  have hd : 0<d := lt_min (by norm_num) (exp_pos _)
  have hd1 : d≤1/2 := min_le_left _ _
  let l := min 1 (exp ((L-K-1)/d))
  have hl : 0<l := lt_min one_pos (exp_pos _)
  refine ⟨l,hl,U,(min_le_left _ _).trans (le_max_left _ _),d,hd,fun r c hr hc hc1 H ↦ ?_⟩
  have hlogc : log c≤0 := log_nonpos hc.le hc1
  have hU' : r≤U := by
    by_contra! hbad
    obtain ⟨HH,h1⟩ := hu r ((le_max_right _ _).trans hbad.le)
    have Hlog := log_le_log (show 0<1+r by positivity) (show 1+r≤2*r by linarith)
    rw [log_mul (by norm_num : (2:ℝ)≠0) hr.ne'] at Hlog
    dsimp [K] at HH
    nlinarith [mul_le_mul_of_nonneg_left Hlog (sub_nonneg.mpr hc1),mul_nonneg hc.le (log_nonneg (by norm_num : (1:ℝ)≤2))]
  have hC' : d≤c := by
    by_contra! hbad
    have hcD := hbad.trans_le (min_le_right _ _)
    have hcLog := log_lt_log hc hcD
    rw [log_exp] at hcLog
    have hR := log_le_log hr (show r≤1+U by linarith)
    have hR' := log_le_log (show 0<1+r by positivity) (add_le_add_right hU' 1)
    have hmul := mul_le_mul_of_nonneg_left hR hc.le
    have hmul' := mul_le_mul_of_nonneg_left hR' (sub_nonneg.mpr hc1)
    nlinarith [mul_nonneg hr.le hm.le]
  refine ⟨⟨?_,hU'⟩,hC'⟩
  by_contra! hbad
  have hlt1 : r<1 := hbad.trans_le (min_le_left _ _)
  have hlt2 : r<exp ((L-K-1)/d) := hbad.trans_le (min_le_right _ _)
  have hlog := log_lt_log hr hlt2
  rw [log_exp] at hlog
  have H1 := (lt_div_iff₀ hd).mp hlog
  have hlogr := log_nonpos hr.le hlt1.le
  have hR := log_le_log (show 0<1+r by positivity) (show 1+r≤2 by linarith)
  dsimp [K] at H1
  nlinarith [mul_le_mul_of_nonpos_right hC' hlogr,
    mul_le_mul_of_nonneg_left hR (sub_nonneg.mpr hc1),mul_nonneg hc.le (log_nonneg (by norm_num : (1:ℝ)≤2)),
    mul_nonneg hr.le hm.le]


theorem beta_antitone_right {b c d : ℝ} (hb : 0<b) (hc : 0<c) (hcd : c≤d) :
    beta b d≤beta b c := by
  have hd : 0<d := hc.trans_le hcd
  have hM (t : ℝ) : Measurable (betaPDF b t) := (measurable_betaPDFReal b t).ennreal_ofReal
  have H : ∫⁻ x,ENNReal.ofReal (beta b d)*betaPDF b d x ≤
      ∫⁻ x,ENNReal.ofReal (beta b c)*betaPDF b c x := by
    apply lintegral_mono
    intro x
    change ENNReal.ofReal (beta b d)*betaPDF b d x≤ENNReal.ofReal (beta b c)*betaPDF b c x
    by_cases hx : 0<x ∧ x<1
    · rw [betaPDF_of_pos_lt_one hx.1 hx.2,betaPDF_of_pos_lt_one hx.1 hx.2,
        ← ENNReal.ofReal_mul (beta_pos hb hd).le,← ENNReal.ofReal_mul (beta_pos hb hc).le]
      apply ENNReal.ofReal_le_ofReal
      rw [show beta b d*(1/beta b d*x^(b-1)*(1-x)^(d-1))=x^(b-1)*(1-x)^(d-1) by
        field_simp [(beta_pos hb hd).ne'],
        show beta b c*(1/beta b c*x^(b-1)*(1-x)^(c-1))=x^(b-1)*(1-x)^(c-1) by
        field_simp [(beta_pos hb hc).ne']]
      exact mul_le_mul_of_nonneg_left (Real.rpow_le_rpow_of_exponent_ge
        (by linarith : 0<1-x) (by linarith : 1-x≤1) (by linarith))
        (Real.rpow_nonneg hx.1.le _)
    · rw [betaPDF_eq,ite_eq_right hx,betaPDF_eq,ite_eq_right hx,ENNReal.ofReal_zero,mul_zero,mul_zero]
  rw [lintegral_const_mul _ (hM d),lintegral_const_mul _ (hM c),
    lintegral_betaPDF_eq_one hb hd,lintegral_betaPDF_eq_one hb hc,mul_one,mul_one] at H
  exact (ENNReal.ofReal_le_ofReal_iff (beta_pos hb hc).le).mp H

theorem beta_one_right {b : ℝ} (hb : 0<b) : beta b 1=b⁻¹ := by
  unfold beta
  rw [Gamma_one,mul_one,Gamma_add_one hb.ne']
  field_simp [(Gamma_pos_of_pos hb).ne',hb.ne']

theorem logBeta_lower_one {b c : ℝ} (hb : 0<b) (hc : 0<c) (hc1 : c≤1) :
    -log b≤UnivariateML.Beta.logBeta (b,c) := by
  have H := beta_antitone_right hb hc hc1
  rw [beta_one_right hb] at H
  have HH := log_le_log (inv_pos.mpr hb) H
  rw [log_inv] at HH
  have he : log (beta b c)=UnivariateML.Beta.logBeta (b,c) := by
    rw [BetaPrime.logBeta_eq hb hc]
    unfold beta
    rw [log_div (mul_pos (Gamma_pos_of_pos hb) (Gamma_pos_of_pos hc)).ne'
      (Gamma_pos_of_pos (add_pos hb hc)).ne',log_mul (Gamma_pos_of_pos hb).ne' (Gamma_pos_of_pos hc).ne']
  exact HH.trans_eq he

/-- All subunit upper shapes share the same exponential-face majorant
as power tends to infinity. The lower shape may tend to zero arbitrarily
fast and no lower bound on the upper shape is assumed. -/
theorem exponential_majorant {p : V} (hp : p∈positiveDomain) (hc : p 2≤1) (z : ℝ) :
    logDensity z p≤exponentialFace (tailRate p) z-log (Kumar.base (p 0) z) := by
  have HB := logBeta_lower_one hp.2.1 hp.2.2 hc
  have hbase := log_nonpos (Kumar.base_pos hp.1 z).le (Kumar.base_lt_one _ _).le
  unfold logDensity exponentialFace tailRate
  rw [log_mul hp.1.ne' hp.2.1.ne']
  nlinarith [mul_nonpos_of_nonneg_of_nonpos hp.2.2.le hbase]


/-- One-sided gamma-face approximation, uniform in the subunit upper
shape. The gamma ratio remainder has the correct sign, so no uniform
Stirling remainder is needed for exclusion of the face. -/
theorem gamma_majorant {p : V} (hp : p∈positiveDomain) (hc : p 2≤1) (z : ℝ) :
    logDensity z p≤gammaFace (p 2) (tailRate p) z+(1-p 2)*p 0*exp z := by
  have H := logGamma_ratio hp.2.1 hp.2.2 hc
  have hB := (Kumar.base_comparison hp.1 z).1
  have hl := log_le_log (div_pos (mul_pos hp.1 (exp_pos z)) (by positivity [hp.1] : 0<1+p 0*exp z)) hB
  rw [log_div (mul_pos hp.1 (exp_pos z)).ne' (by positivity [hp.1] : 1+p 0*exp z≠0),
    log_mul hp.1.ne' (exp_ne_zero _),log_exp] at hl
  have hlog := log_le_sub_one_of_pos (show 0<1+p 0*exp z by positivity [hp.1])
  have hE : log (p 0)+z-log (Kumar.base (p 0) z)≤p 0*exp z := by linarith
  unfold logDensity gammaFace tailRate
  rw [log_mul hp.1.ne' hp.2.1.ne',BetaPrime.logBeta_eq hp.2.1 hp.2.2]
  nlinarith [mul_le_mul_of_nonneg_left hE (sub_nonneg.mpr hc)]

end Asymptotics.GenBetaConditionalAllFreeBounds
