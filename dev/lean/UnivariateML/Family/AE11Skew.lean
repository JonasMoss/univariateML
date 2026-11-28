module

public import UnivariateML.Family.Student2Skew
public import UnivariateML.Family.Student2SkewWitness
public import UnivariateML.Family.StudentSkew
public import UnivariateML.Generic.AE11CompactIntegral
public import UnivariateML.Generic.AE5Weighted
public import UnivariateML.Generic.AE4Gaussian
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE11Cross
public import UnivariateML.Generic.AE11MovingPower
public import UnivariateML.Generic.AE11MovingKernel
public import UnivariateML.Family.Student2Normal
public import UnivariateML.Family.StudentGeodesic
public import UnivariateML.Family.AE5Lomax

import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! Joint analyticity of the finite skew-Student log density, including
the shape coordinate and every observation contact. -/

@[expose] public section

open Set Filter Real MeasureTheory
open scoped Topology Interval

namespace UnivariateML.AE11Skew

open UnivariateML.StudentSkew UnivariateML.Student2Skew

noncomputable section

private theorem analytic_gamma {q : ℝ} (hq : 0 < q) : AnalyticAt ℝ Gamma q := by
  have h : AnalyticAt ℂ Complex.Gamma (q : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    have hN : {z : ℂ | 0 < z.re} ∈ 𝓝 (q : ℂ) :=
      Complex.continuous_re.continuousAt (Ioi_mem_nhds (by simpa using hq))
    filter_upwards [hN] with z hz
    apply Complex.differentiableAt_Gamma
    intro k he
    simp [he] at hz
    linarith
  simpa [Complex.Gamma_ofReal] using h.re_ofReal

private theorem analytic_normalizer {q : ℝ} (hq : 0 < q) :
    AnalyticAt ℝ TDist.logNormalizer q := by
  have h1 : AnalyticAt ℝ (fun v : ℝ ↦ Gamma ((v+1)/2)) q :=
    (analytic_gamma (by positivity : 0 < (q+1)/2)).comp
      (f := fun v : ℝ ↦ (v+1)/2) (by fun_prop)
  have h2 : AnalyticAt ℝ (fun v : ℝ ↦ Gamma (v/2)) q :=
    (analytic_gamma (by positivity : 0 < q/2)).comp
      (f := fun v : ℝ ↦ v/2) (by fun_prop)
  have h3 : AnalyticAt ℝ (fun v : ℝ ↦ log (v * π)) q :=
    (by fun_prop : AnalyticAt ℝ (fun v : ℝ ↦ v * π) q).log (by positivity)
  exact ((h1.log (Gamma_pos_of_pos (by positivity))).sub
    (h2.log (Gamma_pos_of_pos (by positivity)))).sub (h3.div_const)

private theorem cdf_compact_formula {q : ℝ} (hq : 1 ≤ q) (z : ℝ) :
    studentCDF q z = 1/2 + z * exp (TDist.logNormalizer q) *
      (∫ t in (0:ℝ)..1, exp (-((q+1)/2) * log (1 + (z^2/q)*t^2))) := by
  have hm := fitted_student_density_mass hq
  have hi : Integrable (TDist.density 0 q 1) := by
    by_contra h
    rw [integral_undef h] at hm
    norm_num at hm
  have hcomp := integral_add_compl (s := Iic (0:ℝ)) measurableSet_Iic hi
  have hrefl := integral_comp_neg_Iic (0:ℝ) (TDist.density 0 q 1)
  simp only [neg_zero] at hrefl
  have heven (u : ℝ) : TDist.density 0 q 1 (-u) = TDist.density 0 q 1 u := by
    simp [TDist.density]
  simp_rw [heven] at hrefl
  rw [compl_Iic, ← hrefl, hm] at hcomp
  have hhalf : (∫ t in Iic (0:ℝ), TDist.density 0 q 1 t) = 1/2 := by linarith
  unfold studentCDF
  rw [hm, div_one]
  have hsub := intervalIntegral.integral_Iic_sub_Iic
    (a := 0) (b := z) hi.integrableOn hi.integrableOn
  rw [show (∫ y in Iic z, TDist.density 0 q 1 y) =
      (∫ y in (0:ℝ)..z, TDist.density 0 q 1 y) + 1/2 from by linarith]
  have hscale := intervalIntegral.smul_integral_comp_mul_left
    (TDist.density 0 q 1) z (a := 0) (b := 1)
  simp only [mul_zero, mul_one] at hscale
  rw [← hscale]
  simp only [mul_one, smul_eq_mul, TDist.density, sub_zero, log_one, one_pow]
  have hfun : (fun t : ℝ ↦ exp (TDist.logNormalizer q -
      (q+1)/2 * log (1 + (z*t)^2/(q*1)))) =
      fun t : ℝ ↦ exp (TDist.logNormalizer q) *
      exp (-((q+1)/2) * log (1 + (z^2/q)*t^2)) := by
    funext t
    rw [← exp_add]
    congr 1
    rw [mul_one, mul_pow, mul_div_right_comm, neg_mul]
    ring
  simp_rw [mul_one] at hfun
  rw [hfun, intervalIntegral.integral_const_mul]
  linarith only [hhalf, show z * (exp (TDist.logNormalizer q) *
      (∫ t in (0:ℝ)..1, exp (-((q+1)/2) * log (1 + z^2/q*t^2)))) =
      z * exp (TDist.logNormalizer q) *
      (∫ t in (0:ℝ)..1, exp (-((q+1)/2) * log (1 + z^2/q*t^2))) by ring]

private theorem analytic_cdf {q z : ℝ} (hq : 1 < q) :
    AnalyticAt ℝ (fun p : ℝ × ℝ ↦ studentCDF p.1 p.2) (q,z) := by
  let mapArg := fun p : ℝ × ℝ ↦ (-((p.1+1)/2),p.2^2/p.1)
  have ha : AnalyticAt ℝ mapArg (q,z) := by
    unfold mapArg
    have hq0 : q ≠ 0 := by linarith
    exact ((analyticAt_fst.add analyticAt_const).div_const).neg.prod
      ((analyticAt_snd.pow 2).div analyticAt_fst hq0)
  have hI := (AE11CompactIntegral.analytic_compact_kernel (mapArg (q,z)).1 (mapArg (q,z)).2
    (by dsimp [mapArg]; positivity)).comp (f := mapArg) ha
  have hN := ((analytic_normalizer (by linarith : 0 < q)).comp (f := Prod.fst)
    (analyticAt_fst : AnalyticAt ℝ Prod.fst (q,z))).rexp
  have h : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ 1/2 + p.2 * exp (TDist.logNormalizer p.1) *
      (∫ t in (0:ℝ)..1, exp ((mapArg p).1 * log (1 + (mapArg p).2*t^2)))) (q,z) :=
    analyticAt_const.add ((analyticAt_snd.mul hN).mul hI)
  apply h.congr
  have hnear : ∀ᶠ p : ℝ × ℝ in 𝓝 (q,z), 1 < p.1 :=
    continuous_fst.continuousAt (Ioi_mem_nhds hq)
  filter_upwards [hnear] with p hp
  exact (cdf_compact_formula hp.le p.2).symm

/-- The finite skew-Student log density is jointly real analytic in
location, shape, slant, scale and observation. -/
private theorem analytic_log_density {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {m q α s y : E → ℝ} {z : E} (hm : AnalyticAt ℝ m z) (hq : AnalyticAt ℝ q z)
    (hα : AnalyticAt ℝ α z) (hs : AnalyticAt ℝ s z) (hy : AnalyticAt ℝ y z)
    (hq0 : 0 < q z) (hs0 : 0 < s z) :
    AnalyticAt ℝ (fun u ↦ spatialLogDensity (m u) (q u) (α u) (s u) (y u)) z := by
  let r (u : E) := y u - m u
  let w (u : E) := (q u+1)/(q u*(s u)^2+(r u)^2)
  have hr : AnalyticAt ℝ r z := hy.sub hm
  have hw : AnalyticAt ℝ w z :=
    (hq.add analyticAt_const).div ((hq.mul (hs.pow 2)).add (hr.pow 2)) (by dsimp [r]; positivity)
  have hw0 : 0 < w z := by dsimp [w]; positivity
  have hroot : AnalyticAt ℝ (fun u ↦ sqrt (w u)) z := by
    have hpow := (((analyticAt_log hw0).comp (f := w) hw).mul
      (analyticAt_const (v := (1/2 : ℝ)))).rexp
    apply hpow.congr
    filter_upwards [hw.continuousAt.eventually (Ioi_mem_nhds hw0)] with u hu
    change exp (log (w u)*(1/2)) = sqrt (w u)
    rw [sqrt_eq_rpow, rpow_def_of_pos (show 0 < w u from hu)]
  let a (u : E) := α u * r u * sqrt (w u)
  have ha : AnalyticAt ℝ a z := (hα.mul hr).mul hroot
  have hC := (analytic_cdf (z := a z) (q := q z + 1) (by linarith)).comp
    (f := fun u ↦ (q u+1,a u)) ((hq.add analyticAt_const).prod ha)
  let c (u : E) := 2 * studentCDF (q u+1) (a u)
  have hc : AnalyticAt ℝ c z := analyticAt_const.mul hC
  have hc0 : 0 < c z := mul_pos two_pos (cdf_pos (by positivity) _)
  let b (u : E) := 1 + (r u)^2/(q u*(s u)^2)
  have hb : AnalyticAt ℝ b z :=
    analyticAt_const.add ((hr.pow 2).div (hq.mul (hs.pow 2)) (by positivity))
  have hb0 : 0 < b z := by dsimp [b]; positivity
  have hk := ((analytic_normalizer hq0).comp (f := q) hq).sub
    ((analyticAt_log hs0).comp (f := s) hs)
  have H : AnalyticAt ℝ (fun u ↦ TDist.logNormalizer (q u) - log (s u) -
      (q u+1)/2 * log (b u) + log (c u)) z :=
    (hk.sub (((hq.add analyticAt_const).div_const).mul
      ((analyticAt_log hb0).comp (f := b) hb))).add
        ((analyticAt_log hc0).comp (f := c) hc)
  simpa only [spatialLogDensity, TDist.density, log_exp, b, c, a, w, r] using H

/-- Location, scale, degrees of freedom, and slant in the atlas order. -/
abbrev Coefficients := ℝ × ℝ × ℝ × ℝ

/-- Expand the counts at the free levels and append the fixed observations. -/
def physical {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (k : ℕ) (b : ℝ) :
    Fin (Fintype.card (Σ i, Fin (w i)) + k) → ℝ :=
  Fin.append (AE5Lomax.expanded w x) (fun _ : Fin k ↦ b)

/-- Physical likelihood evaluated at the four coefficients. -/
def fitValue {N : ℕ} (x : Fin N → ℝ) (p : Coefficients) : ℝ :=
  likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1

/-- The coefficients are admissible and maximize the physical likelihood. -/
def Maximizer {N : ℕ} (x : Fin N → ℝ) (D : Set Coefficients) (p : Coefficients) : Prop :=
  p ∈ D ∧ IsMaxOn (fitValue x) D p

private def logKernel (p : Coefficients) (t : ℝ) : ℝ :=
  spatialLogDensity p.1 p.2.2.1 p.2.2.2 p.2.1 t

private theorem log_physical {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (k : ℕ) (b : ℝ)
    (p : Coefficients) (hp : 0 < p.2.2.1) :
    log (fitValue (physical w x k b) p) =
      (∑ i, (w i : ℝ) * logKernel p (x i)) + (k : ℝ) * logKernel p b := by
  classical
  unfold fitValue
  rw [skew_likelihood_spatial_product _ _ _ hp, ← exp_sum, log_exp]
  unfold physical
  rw [Fin.sum_univ_add]
  simp only [Fin.append_left, Fin.append_right, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, logKernel]
  exact congrArg (fun z : ℝ ↦ z + (k : ℝ) * logKernel p b)
    (AE6Counts.sum_expanded w x (logKernel p))

private theorem ae_chart {d n : ℕ} (hn : d + d < n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (k : ℕ) (b : ℝ) {D : Set Coefficients}
    {m s q α : (Fin d → ℝ) → ℝ}
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hq : ∀ p, AnalyticAt ℝ q p) (hα : ∀ p, AnalyticAt ℝ α p)
    (hD : D = (fun p ↦ (m p,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x k b) D u → Maximizer (physical w x k b) D v → u = v := by
  let P := Fin d → ℝ
  let A : Set P := {p | 0 < s p ∧ 0 < q p}
  let U := A ×ˢ (univ : Set ℝ)
  let cls (p : P) : Coefficients := (m p,s p,q p,α p)
  let f (z : P × ℝ) := logKernel (cls z.1) z.2
  let W : ℝ := ∑ i, (w i : ℝ)
  let c (p : P) := (k : ℝ) / W * logKernel (cls p) b
  have hA : IsOpen A := (isOpen_lt continuous_const
    (continuous_iff_continuousAt.mpr fun p ↦ (hs p).continuousAt)).inter
    (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (hq p).continuousAt))
  have hU : IsOpen U := hA.prod isOpen_univ
  have hf : AnalyticOnNhd ℝ f U := fun z hz ↦
    analytic_log_density ((hm z.1).comp analyticAt_fst) ((hq z.1).comp analyticAt_fst)
      ((hα z.1).comp analyticAt_fst) ((hs z.1).comp analyticAt_fst)
      analyticAt_snd hz.1.2 hz.1.1
  have hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U := by
    have H (p : P) (hp : p ∈ A) : AnalyticAt ℝ c p :=
      analyticAt_const.mul (analytic_log_density (hm p) (hq p) (hα p) (hs p)
        analyticAt_const hp.2 hp.1)
    exact fun z hz ↦ ((H z.1 hz.1).continuousAt.comp continuous_fst.continuousAt).continuousWithinAt
  let g (z : P × ℝ) := AE5Weighted.score f z.1 z.2
  have hg : AnalyticOnNhd ℝ g U := fun z hz ↦
    ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : P × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hU z hz)
  have hder (p t) (h : (p,t) ∈ U) : HasDerivAt (fun y ↦ f (p,y)) (g (p,t)) t :=
    (hf (p,t) h).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  have hconn (p r : P) : IsPreconnected {t : ℝ | (p,t) ∈ U ∧ (r,t) ∈ U} := by
    by_cases h : p ∈ A ∧ r ∈ A
    · convert isPreconnected_univ (α := ℝ) using 1
      ext t
      simp [U, h.1, h.2]
    · convert isPreconnected_empty (α := ℝ) using 1
      ext t
      simp [U, h]
  have hident (p r : P) (hne : cls p ≠ cls r) (h : ∃ t, (p,t) ∈ U ∧ (r,t) ∈ U) :
      ∃ t, (p,t) ∈ U ∧ (r,t) ∈ U ∧ g (p,t) ≠ g (r,t) := by
    obtain ⟨t,hp,hr⟩ := h
    by_contra! he
    apply hne
    have heq (y : ℝ) : spatialScore (m p) (q p) (α p) (s p) y =
        spatialScore (m r) (q r) (α r) (s r) y := by
      rw [show spatialScore (m p) (q p) (α p) (s p) y = g (p,y) from
        (hder p y ⟨hp.1,mem_univ _⟩).deriv,
        show spatialScore (m r) (q r) (α r) (s r) y = g (r,y) from
        (hder r y ⟨hr.1,mem_univ _⟩).deriv]
      exact he y ⟨hp.1,mem_univ _⟩ ⟨hr.1,mem_univ _⟩
    obtain ⟨h1,h2,h3,h4⟩ := skew_scores_identified_on_neighborhood
      hp.1.2 hr.1.2 hp.1.1 hr.1.1 (z := t) (Eventually.of_forall heq)
    simp [cls, h1,h2,h3,h4]
  have hn0 : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
  have hW : 0 < W := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i) Finset.univ_nonempty
  have hlog (x : Fin n → ℝ) (p : P) (hp : p ∈ A) :
      AE3WeightedChart.likelihood f c w p x = log (fitValue (physical w x k b) (cls p)) := by
    rw [log_physical _ _ _ _ _ hp.2]
    unfold AE3WeightedChart.likelihood
    simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    change W * ((k : ℝ) / W * logKernel (cls p) b) + _ = _
    rw [← mul_assoc, mul_div_cancel₀ _ hW.ne', add_comm]
  have lift (x : Fin n → ℝ) (p : P) (hp : p ∈ A)
      (hm : Maximizer (physical w x k b) D (cls p)) :
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p := by
    refine ⟨fun _ ↦ ⟨hp, mem_univ _⟩, fun r hr ↦ ?_⟩
    have hrA : r ∈ A := (hr (Classical.choice hn0)).1
    rw [hlog x p hp, hlog x r hrA]
    have hrD : cls r ∈ D := by rw [hD]; exact ⟨r,hrA,rfl⟩
    apply Real.log_le_log _ (hm.2 hrD)
    rw [fitValue, skew_likelihood_spatial_product _ _ _ hrA.2]
    exact Finset.prod_pos (fun _ _ ↦ exp_pos _)
  filter_upwards [AE3WeightedChart.ae_unique_class_of_analytic_score hn hU hf.continuousOn
    hg hc hder hconn cls hident w hw] with x hx u v hu hv
  obtain ⟨p,hp,rfl⟩ := show u ∈ cls '' A by rw [← hD]; exact hu.1
  obtain ⟨r,hr,rfl⟩ := show v ∈ cls '' A by rw [← hD]; exact hv.1
  exact hx p r (lift x p hp hu) (lift x r hr hv)

private theorem analytic_coordinate {d : ℕ} (i : Fin d) (p : Fin d → ℝ) :
    AnalyticAt ℝ (fun r : Fin d → ℝ ↦ r i) p :=
  (ContinuousLinearMap.proj i : (Fin d → ℝ) →L[ℝ] ℝ).analyticAt p

private theorem floor_code {q : ℝ} (hq : 1 ≤ q) : 1 + (sqrt (q-1))^2 = q := by
  rw [sq_sqrt (sub_nonneg.mpr hq)]
  ring

/-- Almost-everywhere finite uniqueness for the all free skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem all_free_finite {n : ℕ} (hn : 9 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1} u →
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1} v → u = v := by
  apply ae_chart (d := 4) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun p ↦ 1 + (p 2)^2)) (α := (fun p ↦ p 3))
    (analytic_coordinate 0) (analytic_coordinate 1)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (analytic_coordinate 3)
  ext p
  constructor
  · rintro ⟨hscale,hshape⟩
    refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
    · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
    · simp [floor_code hshape]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, by linarith [sq_nonneg (r 2)]⟩

/-- Almost-everywhere finite uniqueness for the alpha skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_alpha_finite {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.2.2 = α} u →
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.2.2 = α} v → u = v := by
  apply ae_chart (d := 3) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun p ↦ 1 + (p 2)^2)) (α := (fun _ ↦ α))
    (analytic_coordinate 0) (analytic_coordinate 1)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (fun _ ↦ analyticAt_const)
  ext p
  constructor
  · rintro ⟨hscale,hshape,h_3⟩
    refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1)], ?_, ?_⟩
    · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
    · simp [← h_3, floor_code hshape]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, by linarith [sq_nonneg (r 2)], rfl⟩

/-- Almost-everywhere finite uniqueness for the alpha+nu skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_alpha_nu_finite {n : ℕ} (hn : 5 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) (q : ℝ) (hq : 0 < q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q ∧ p.2.2.2 = α} u →
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q ∧ p.2.2.2 = α} v → u = v := by
  apply ae_chart (d := 2) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun _ ↦ q)) (α := (fun _ ↦ α))
    (analytic_coordinate 0) (analytic_coordinate 1)
    (fun _ ↦ analyticAt_const) (fun _ ↦ analyticAt_const)
  ext p
  constructor
  · rintro ⟨hscale,h_2,h_3⟩
    refine ⟨![p.1,p.2.1], ?_, ?_⟩
    · simp [hscale, hq]
    · simp [← h_2, ← h_3]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, rfl, rfl⟩

/-- Almost-everywhere finite uniqueness for the alpha+nu+xi skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_alpha_nu_xi_finite {n : ℕ} (hn : 3 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) (q : ℝ) (m : ℝ) (hq : 0 < q) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ p.1 = m ∧ p.2.2.1 = q ∧ p.2.2.2 = α} u →
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ p.1 = m ∧ p.2.2.1 = q ∧ p.2.2.2 = α} v → u = v := by
  apply ae_chart (d := 1) (by omega) w hw k m
    (m := (fun _ ↦ m)) (s := (fun p ↦ p 0)) (q := (fun _ ↦ q)) (α := (fun _ ↦ α))
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0)
    (fun _ ↦ analyticAt_const) (fun _ ↦ analyticAt_const)
  ext p
  constructor
  · rintro ⟨hscale,h_0,h_2,h_3⟩
    refine ⟨![p.2.1], ?_, ?_⟩
    · simp [hscale, hq]
    · simp [← h_0, ← h_2, ← h_3]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, rfl, rfl, rfl⟩

/-- Almost-everywhere finite uniqueness for the alpha+xi skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_alpha_xi_finite {n : ℕ} (hn : 5 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) (m : ℝ) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m ∧ p.2.2.2 = α} u →
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m ∧ p.2.2.2 = α} v → u = v := by
  apply ae_chart (d := 2) (by omega) w hw k m
    (m := (fun _ ↦ m)) (s := (fun p ↦ p 0)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun _ ↦ α))
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (fun _ ↦ analyticAt_const)
  ext p
  constructor
  · rintro ⟨hscale,hshape,h_0,h_3⟩
    refine ⟨![p.2.1,sqrt (p.2.2.1-1)], ?_, ?_⟩
    · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
    · simp [← h_0, ← h_3, floor_code hshape]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl, rfl⟩

/-- Almost-everywhere finite uniqueness for the nu skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_nu_finite {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (q : ℝ) (hq : 0 < q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q} u →
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q} v → u = v := by
  apply ae_chart (d := 3) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun _ ↦ q)) (α := (fun p ↦ p 2))
    (analytic_coordinate 0) (analytic_coordinate 1)
    (fun _ ↦ analyticAt_const) (analytic_coordinate 2)
  ext p
  constructor
  · rintro ⟨hscale,h_2⟩
    refine ⟨![p.1,p.2.1,p.2.2.2], ?_, ?_⟩
    · simp [hscale, hq]
    · simp [← h_2]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, rfl⟩

/-- Almost-everywhere finite uniqueness for the nu+xi skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_nu_xi_finite {n : ℕ} (hn : 5 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (q : ℝ) (m : ℝ) (hq : 0 < q) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ p.1 = m ∧ p.2.2.1 = q} u →
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ p.1 = m ∧ p.2.2.1 = q} v → u = v := by
  apply ae_chart (d := 2) (by omega) w hw k m
    (m := (fun _ ↦ m)) (s := (fun p ↦ p 0)) (q := (fun _ ↦ q)) (α := (fun p ↦ p 1))
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0)
    (fun _ ↦ analyticAt_const) (analytic_coordinate 1)
  ext p
  constructor
  · rintro ⟨hscale,h_0,h_2⟩
    refine ⟨![p.2.1,p.2.2.2], ?_, ?_⟩
    · simp [hscale, hq]
    · simp [← h_0, ← h_2]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, rfl, rfl⟩

/-- Almost-everywhere finite uniqueness for the omega skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_omega_finite {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (s : ℝ) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s} u →
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s} v → u = v := by
  apply ae_chart (d := 3) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun _ ↦ s)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun p ↦ p 2))
    (analytic_coordinate 0) (fun _ ↦ analyticAt_const)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (analytic_coordinate 2)
  ext p
  constructor
  · rintro ⟨hscale,hshape,h_1⟩
    refine ⟨![p.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
    · simp [hs, floor_code hshape, show 0 < p.2.2.1 from by linarith]
    · simp [← h_1, floor_code hshape]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩

/-- Almost-everywhere finite uniqueness for the xi skew-Student
mask on its fixed-count observation chart. The included fitted floor
is covered when df moves. -/
private theorem held_xi_finite {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ u v,
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m} u →
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m} v → u = v := by
  apply ae_chart (d := 3) (by omega) w hw k m
    (m := (fun _ ↦ m)) (s := (fun p ↦ p 0)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun p ↦ p 2))
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (analytic_coordinate 2)
  ext p
  constructor
  · rintro ⟨hscale,hshape,h_0⟩
    refine ⟨![p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
    · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
    · simp [← h_0, floor_code hshape]
  · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
    exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩

private theorem analytic_normal_kernel {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {m s α y : E → ℝ} {z : E} (hm : AnalyticAt ℝ m z) (hs : AnalyticAt ℝ s z)
    (hα : AnalyticAt ℝ α z) (hy : AnalyticAt ℝ y z) (hs0 : 0 < s z) :
    AnalyticAt ℝ (fun u ↦ skewNormalSpatialLogDensity (m u) (s u) (α u) (y u)) z := by
  let arg (u : E) := α u * ((y u - m u) / s u)
  have ha : AnalyticAt ℝ arg z := hα.mul ((hy.sub hm).div hs hs0.ne')
  have hC := (AE4Gaussian.analyticAt_Phi (arg z)).comp (f := arg) ha
  have hZ : AnalyticAt ℝ (fun u ↦ 2 * SkewLSGaussian.Φ (arg u)) z :=
    analyticAt_const.mul hC
  have hL := (analyticAt_log (mul_pos two_pos (SkewLSGaussian.cdf_pos (arg z)))).comp
    (f := fun u ↦ 2 * SkewLSGaussian.Φ (arg u)) hZ
  have hsL := (analyticAt_log hs0).comp (f := s) hs
  have hb := (((hy.sub hm).pow 2).div (hs.pow 2) (pow_ne_zero 2 hs0.ne')).div_const
    (c := (2 : ℝ))
  have h : AnalyticAt ℝ (fun u ↦ -(log (2*π)/2) - log (s u) -
      ((y u - m u)^2 / (s u)^2)/2 + log (2 * SkewLSGaussian.Φ (arg u))) z :=
    ((analyticAt_const.sub hsL).sub hb).add hL
  simpa only [skewNormalSpatialLogDensity, TDist.normalDensity, log_exp, arg] using h

private theorem normal_log_physical {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (k : ℕ) (b m s α : ℝ) :
    log (skewNormalHeight (physical w x k b) m s α) =
      (∑ i, (w i : ℝ) * skewNormalSpatialLogDensity m s α (x i)) +
        (k : ℝ) * skewNormalSpatialLogDensity m s α b := by
  let X := physical w x k b
  let f := skewNormalSpatialLogDensity m s α
  have h : skewNormalHeight X m s α = exp (∑ i, f (X i)) := by
    unfold skewNormalHeight
    rw [exp_sum, ← Finset.prod_mul_distrib]
    apply Finset.prod_congr rfl
    intro i _
    unfold f skewNormalSpatialLogDensity
    have hpos : 0 < TDist.normalDensity m s (X i) := exp_pos _
    rw [exp_add, exp_log hpos, exp_log (mul_pos two_pos (SkewLSGaussian.cdf_pos _))]
  change log (skewNormalHeight X m s α) = _
  rw [h, log_exp]
  change (∑ i, f (physical w x k b i)) = _
  unfold physical
  rw [Fin.sum_univ_add]
  simp only [Fin.append_left, Fin.append_right, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  rw [AE6Counts.sum_expanded]

set_option maxHeartbeats 700000 in
private theorem ae_normal_chart {d e n : ℕ} (hn : d + e < n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) (b : ℝ)
    {D : Set Coefficients} {T : Set (ℝ × ℝ × ℝ)}
    {m s q α : (Fin d → ℝ) → ℝ} {u a β : (Fin e → ℝ) → ℝ}
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hq : ∀ p, AnalyticAt ℝ q p) (hα : ∀ p, AnalyticAt ℝ α p)
    (hu : ∀ r, AnalyticAt ℝ u r) (ha : ∀ r, AnalyticAt ℝ a r)
    (hβ : ∀ r, AnalyticAt ℝ β r)
    (hD : D = (fun p ↦ (m p,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p})
    (hT : T = (fun r ↦ (u r,a r,β r)) '' {r | 0 < a r})
    (hreach : ∀ r ∈ T, ∀ v ≥ 1, (r.1,r.2.1,v,r.2.2) ∈ D) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p,
      Maximizer (physical w x k b) D p → ∀ r ∈ T,
        skewNormalHeight (physical w x k b) r.1 r.2.1 r.2.2 <
          fitValue (physical w x k b) p := by
  let P := Fin d → ℝ
  let Q := Fin e → ℝ
  let F : Set P := {p | 0 < s p ∧ 0 < q p}
  let G : Set Q := {r | 0 < a r}
  let U := F ×ˢ (univ : Set ℝ)
  let V := G ×ˢ (univ : Set ℝ)
  let C (p : P) : Coefficients := (m p,s p,q p,α p)
  let E (r : Q) : ℝ × ℝ × ℝ := (u r,a r,β r)
  let f (z : P × ℝ) := logKernel (C z.1) z.2
  let g (z : Q × ℝ) := skewNormalSpatialLogDensity (u z.1) (a z.1) (β z.1) z.2
  let W : ℝ := ∑ i, (w i : ℝ)
  let J (h : ℝ → ℝ) := (k : ℝ) / W * h b
  let c (p : P) := J (fun y ↦ f (p,y))
  let j (r : Q) := J (fun y ↦ g (r,y))
  have hn0 : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
  have hW : 0 < W := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i) Finset.univ_nonempty
  have cW (A : ℝ) : W * ((k : ℝ) / W * A) = (k : ℝ) * A := by
    rw [← mul_assoc, mul_div_cancel₀ _ hW.ne']
  have open_pos {l : ℕ} {a : (Fin l → ℝ) → ℝ} (ha : ∀ p, AnalyticAt ℝ a p) :
      IsOpen {p | 0 < a p} :=
    isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (ha p).continuousAt)
  have hU : IsOpen U := ((open_pos hs).inter (open_pos hq)).prod isOpen_univ
  have hV : IsOpen V := (open_pos ha).prod isOpen_univ
  have hf : AnalyticOnNhd ℝ f U := fun z hz ↦
    analytic_log_density ((hm z.1).comp analyticAt_fst) ((hq z.1).comp analyticAt_fst)
      ((hα z.1).comp analyticAt_fst) ((hs z.1).comp analyticAt_fst)
      analyticAt_snd hz.1.2 hz.1.1
  have hg : AnalyticOnNhd ℝ g V := fun z hz ↦
    analytic_normal_kernel ((hu z.1).comp analyticAt_fst) ((ha z.1).comp analyticAt_fst)
      ((hβ z.1).comp analyticAt_fst) analyticAt_snd hz.1
  have hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U := by
    intro z hz
    have hm : Continuous (fun z : P × ℝ ↦ (z.1,b)) :=
      continuous_fst.prodMk continuous_const
    have h := (hf (z.1,b) ⟨hz.1,mem_univ _⟩).continuousAt.comp
      (x := z) (f := fun z : P × ℝ ↦ (z.1,b)) hm.continuousAt
    exact (h.const_mul ((k : ℝ)/W)).continuousWithinAt
  have hj : ContinuousOn (fun z : Q × ℝ ↦ j z.1) V := by
    intro z hz
    have hm : Continuous (fun z : Q × ℝ ↦ (z.1,b)) :=
      continuous_fst.prodMk continuous_const
    have h := (hg (z.1,b) ⟨hz.1,mem_univ _⟩).continuousAt.comp
      (x := z) (f := fun z : Q × ℝ ↦ (z.1,b)) hm.continuousAt
    exact (h.const_mul ((k : ℝ)/W)).continuousWithinAt
  have hsep (p : P) (r : Q) (t : ℝ) (hp : (p,t) ∈ U) (hr : (r,t) ∈ V) :
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = AE5Weighted.score g r y := by
    intro h
    apply skew_normal_score_separated hp.1.2 hp.1.1 hr.1
    filter_upwards [h] with y hy
    have d1 : HasDerivAt (spatialLogDensity (m p) (q p) (α p) (s p))
        (AE5Weighted.score f p y) y :=
      (hf (p,y) ⟨hp.1,mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt y
        ((hasDerivAt_const y p).prodMk (hasDerivAt_id y))
    have d2 : HasDerivAt (skewNormalSpatialLogDensity (u r) (a r) (β r))
        (AE5Weighted.score g r y) y :=
      (hg (r,y) ⟨hr.1,mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt y
        ((hasDerivAt_const y r).prodMk (hasDerivAt_id y))
    exact d1.deriv.trans (hy.trans d2.deriv.symm)
  have logF (x : Fin n → ℝ) (p : P) (hp : p ∈ F) :
      AE3WeightedChart.likelihood f c w p x = log (fitValue (physical w x k b) (C p)) := by
    rw [log_physical _ _ _ _ _ hp.2]
    unfold AE3WeightedChart.likelihood
    simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    change W * ((k : ℝ) / W * logKernel (C p) b) + _ = _
    rw [cW, add_comm]
  have logG (x : Fin n → ℝ) (r : Q) :
      AE3WeightedChart.likelihood g j w r x =
        log (skewNormalHeight (physical w x k b) (u r) (a r) (β r)) := by
    rw [normal_log_physical]
    unfold AE3WeightedChart.likelihood
    simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    change W * ((k : ℝ) / W * skewNormalSpatialLogDensity (u r) (a r) (β r) b) + _ = _
    rw [cW, add_comm]
  filter_upwards [AE11Cross.ae_height_ne hn hU hV hf hg hc hj hsep w hw] with x hx p hp r hr
  obtain ⟨p',hp',rfl⟩ := show p ∈ C '' F by rw [← hD]; exact hp.1
  obtain ⟨r',hr',rfl⟩ := show r ∈ E '' G by rw [← hT]; exact hr
  let X := physical w x k b
  have hbound (r : Q) (hr : r ∈ G) :
      skewNormalHeight X (u r) (a r) (β r) ≤ fitValue X (C p') := by
    have hlim : Tendsto (fun v : ℝ ↦ fitValue X (u r,a r,v,β r)) atTop
        (𝓝 (skewNormalHeight X (u r) (a r) (β r))) :=
      moving_skew_normal_face X (show 0 < a r from hr)
        (v := id) (m := fun _ : ℝ ↦ u r) (a := fun _ ↦ a r) (α := fun _ ↦ β r)
        tendsto_const_nhds tendsto_const_nhds tendsto_id tendsto_const_nhds
    have hEr : E r ∈ T := by rw [hT]; exact ⟨r,hr,rfl⟩
    apply le_of_tendsto hlim
    filter_upwards [eventually_ge_atTop (1 : ℝ)] with v hv
    exact @hp.2 (u r,a r,v,β r) (hreach (E r) hEr v hv)
  refine lt_of_le_of_ne (hbound r' hr') ?_
  intro he
  have fp : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood f c w) x p' := by
    refine ⟨fun _ ↦ ⟨hp', mem_univ _⟩, fun r hr ↦ ?_⟩
    have hF : r ∈ F := (hr (Classical.choice hn0)).1
    rw [logF x p' hp', logF x r hF]
    have hm : fitValue X (C r) ≤ fitValue X (C p') := hp.2
      (show C r ∈ D by rw [hD]; exact ⟨r,hF,rfl⟩)
    have hpos : 0 < fitValue X (C r) := by
      rw [fitValue, skew_likelihood_spatial_product _ _ _ hF.2]
      exact Finset.prod_pos (fun _ _ ↦ exp_pos _)
    exact Real.log_le_log hpos hm
  have gp : UniqueAE.Winner (AE3WeightedChart.domain V)
      (AE3WeightedChart.likelihood g j w) x r' := by
    refine ⟨fun _ ↦ ⟨hr', mem_univ _⟩, fun r hr ↦ ?_⟩
    rw [logG x r, logG x r']
    have he' : skewNormalHeight X (u r') (a r') (β r') = fitValue X (C p') := he
    rw [show physical w x k b = X from rfl, he']
    have hpos : 0 < skewNormalHeight X (u r) (a r) (β r) := by
      unfold skewNormalHeight
      have hpoint (i) : 0 < TDist.normalDensity (u r) (a r) (X i) := exp_pos _
      exact mul_pos (Finset.prod_pos fun i _ ↦ hpoint i)
        (Finset.prod_pos fun _ _ ↦ mul_pos two_pos (SkewLSGaussian.cdf_pos _))
    exact Real.log_le_log hpos (hbound r (hr (Classical.choice hn0)).1)
  apply hx p' r' fp gp
  rw [logF x p' hp', logG x r']
  exact congrArg log he.symm

private theorem all_free_normal {n : ℕ} (hn : 9 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1} p →
      ∀ r : ℝ × ℝ × ℝ, 0 < r.2.1 →
        skewNormalHeight (physical w x 0 0) r.1 r.2.1 r.2.2 < fitValue (physical w x 0 0) p := by
  apply ae_normal_chart (d := 4) (e := 3)
    (T := {r : ℝ × ℝ × ℝ | 0 < r.2.1}) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun p ↦ 1 + (p 2)^2)) (α := (fun p ↦ p 3))
    (u := (fun r ↦ r 0)) (a := (fun r ↦ r 1)) (β := (fun r ↦ r 2))
    (analytic_coordinate 0) (analytic_coordinate 1)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (analytic_coordinate 3)
    (analytic_coordinate 0) (analytic_coordinate 1) (analytic_coordinate 2)
  · ext p
    constructor
    · rintro ⟨hscale,hshape⟩
      refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
      · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [floor_code hshape]
    · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 2)]⟩
  · ext r
    constructor
    · intro hs1
      refine ⟨![r.1,r.2.1,r.2.2], ?_, ?_⟩
      · simpa using hs1
      · simp
    · rintro ⟨r,hsA,rfl⟩
      exact hsA
  · intro r hs1 v hv
    exact ⟨hs1,hv⟩

private theorem held_alpha_normal {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.2.2 = α} p →
      ∀ r : ℝ × ℝ × ℝ, 0 < r.2.1 ∧ r.2.2 = α →
        skewNormalHeight (physical w x 0 0) r.1 r.2.1 r.2.2 < fitValue (physical w x 0 0) p := by
  apply ae_normal_chart (d := 3) (e := 2)
    (T := {r : ℝ × ℝ × ℝ | 0 < r.2.1 ∧ r.2.2 = α}) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun p ↦ 1 + (p 2)^2)) (α := (fun _ ↦ α))
    (u := (fun r ↦ r 0)) (a := (fun r ↦ r 1)) (β := (fun _ ↦ α))
    (analytic_coordinate 0) (analytic_coordinate 1)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (fun _ ↦ analyticAt_const)
    (analytic_coordinate 0) (analytic_coordinate 1) (fun _ ↦ analyticAt_const)
  · ext p
    constructor
    · rintro ⟨hscale,hshape,h_3⟩
      refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1)], ?_, ?_⟩
      · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [← h_3, floor_code hshape]
    · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 2)], rfl⟩
  · ext r
    constructor
    · intro ⟨hs1,hα⟩
      refine ⟨![r.1,r.2.1], ?_, ?_⟩
      · simpa using hs1
      · simp [← hα]
    · rintro ⟨r,hsA,rfl⟩
      exact ⟨hsA,rfl⟩
  · intro r ⟨hs1,hα⟩ v hv
    exact ⟨hs1,hv,hα⟩

private theorem held_alpha_xi_normal {n : ℕ} (hn : 5 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) (m : ℝ) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p,
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m ∧ p.2.2.2 = α} p →
      ∀ r : ℝ × ℝ × ℝ, 0 < r.2.1 ∧ r.1 = m ∧ r.2.2 = α →
        skewNormalHeight (physical w x k m) r.1 r.2.1 r.2.2 < fitValue (physical w x k m) p := by
  apply ae_normal_chart (d := 2) (e := 1)
    (T := {r : ℝ × ℝ × ℝ | 0 < r.2.1 ∧ r.1 = m ∧ r.2.2 = α}) (by omega) w hw k m
    (m := (fun _ ↦ m)) (s := (fun p ↦ p 0)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun _ ↦ α))
    (u := (fun _ ↦ m)) (a := (fun r ↦ r 0)) (β := (fun _ ↦ α))
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (fun _ ↦ analyticAt_const)
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0) (fun _ ↦ analyticAt_const)
  · ext p
    constructor
    · rintro ⟨hscale,hshape,h_0,h_3⟩
      refine ⟨![p.2.1,sqrt (p.2.2.1-1)], ?_, ?_⟩
      · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [← h_0, ← h_3, floor_code hshape]
    · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl, rfl⟩
  · ext r
    constructor
    · intro ⟨hs1,hm,hα⟩
      refine ⟨![r.2.1], ?_, ?_⟩
      · simpa using hs1
      · simp [← hm, ← hα]
    · rintro ⟨r,hsA,rfl⟩
      exact ⟨hsA,rfl,rfl⟩
  · intro r ⟨hs1,hm,hα⟩ v hv
    exact ⟨hs1,hv,hm,hα⟩

private theorem held_omega_normal {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (s : ℝ) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p,
      Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s} p →
      ∀ r : ℝ × ℝ × ℝ, 0 < r.2.1 ∧ r.2.1 = s →
        skewNormalHeight (physical w x 0 0) r.1 r.2.1 r.2.2 < fitValue (physical w x 0 0) p := by
  apply ae_normal_chart (d := 3) (e := 2)
    (T := {r : ℝ × ℝ × ℝ | 0 < r.2.1 ∧ r.2.1 = s}) (by omega) w hw 0 0
    (m := (fun p ↦ p 0)) (s := (fun _ ↦ s)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun p ↦ p 2))
    (u := (fun r ↦ r 0)) (a := (fun _ ↦ s)) (β := (fun r ↦ r 1))
    (analytic_coordinate 0) (fun _ ↦ analyticAt_const)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (analytic_coordinate 2)
    (analytic_coordinate 0) (fun _ ↦ analyticAt_const) (analytic_coordinate 1)
  · ext p
    constructor
    · rintro ⟨hscale,hshape,h_1⟩
      refine ⟨![p.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
      · simp [hs, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [← h_1, floor_code hshape]
    · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩
  · ext r
    constructor
    · intro ⟨hs1,hscale_eq⟩
      refine ⟨![r.1,r.2.2], ?_, ?_⟩
      · simpa using hs
      · simp [← hscale_eq]
    · rintro ⟨r,hsA,rfl⟩
      exact ⟨hsA,rfl⟩
  · intro r ⟨hs1,hscale_eq⟩ v hv
    exact ⟨hs1,hv,hscale_eq⟩

private theorem held_xi_normal {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p,
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m} p →
      ∀ r : ℝ × ℝ × ℝ, 0 < r.2.1 ∧ r.1 = m →
        skewNormalHeight (physical w x k m) r.1 r.2.1 r.2.2 < fitValue (physical w x k m) p := by
  apply ae_normal_chart (d := 3) (e := 2)
    (T := {r : ℝ × ℝ × ℝ | 0 < r.2.1 ∧ r.1 = m}) (by omega) w hw k m
    (m := (fun _ ↦ m)) (s := (fun p ↦ p 0)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun p ↦ p 2))
    (u := (fun _ ↦ m)) (a := (fun r ↦ r 0)) (β := (fun r ↦ r 1))
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0)
    (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (analytic_coordinate 2)
    (fun _ ↦ analyticAt_const) (analytic_coordinate 0) (analytic_coordinate 1)
  · ext p
    constructor
    · rintro ⟨hscale,hshape,h_0⟩
      refine ⟨![p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
      · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [← h_0, floor_code hshape]
    · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩
  · ext r
    constructor
    · intro ⟨hs1,hm⟩
      refine ⟨![r.2.1,r.2.2], ?_, ?_⟩
      · simpa using hs1
      · simp [← hm]
    · rintro ⟨r,hsA,rfl⟩
      exact ⟨hsA,rfl⟩
  · intro r ⟨hs1,hm⟩ v hv
    exact ⟨hs1,hv,hm⟩

private def traceTerm (m β y : ℝ) : ℝ :=
  log (2 * studentCDF 2 (β * ((y-m) * sqrt (2/(y-m)^2)))) - log ((y-m)^2)

private theorem eventually_direction {m y : ℝ} (h : y ≠ m) :
    ∀ᶠ t in 𝓝 y, (t-m) * sqrt (2/(t-m)^2) = (y-m) * sqrt (2/(y-m)^2) := by
  rcases lt_or_gt_of_ne h with hlt | hgt
  · have hform {t : ℝ} (ht : t < m) : (t-m) * sqrt (2/(t-m)^2) = -sqrt 2 := by
      rw [sqrt_div (by norm_num), sqrt_sq_eq_abs, abs_of_neg (sub_neg.mpr ht)]
      field_simp [sub_ne_zero.mpr ht.ne]
    filter_upwards [Iio_mem_nhds hlt] with t ht
    rw [hform ht, hform hlt]
  · have hform {t : ℝ} (ht : m < t) : (t-m) * sqrt (2/(t-m)^2) = sqrt 2 := by
      rw [sqrt_div (by norm_num), sqrt_sq_eq_abs, abs_of_pos (sub_pos.mpr ht)]
      field_simp [sub_ne_zero.mpr ht.ne']
    filter_upwards [Ioi_mem_nhds hgt] with t ht
    rw [hform ht, hform hgt]

private theorem analytic_trace_term {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {β t : E → ℝ} {z : E} (hb : AnalyticAt ℝ β z)
    (ht : AnalyticAt ℝ t z) (m : ℝ) (hz : t z ≠ m) :
    AnalyticAt ℝ (fun u ↦ traceTerm m (β u) (t u)) z := by
  let C := (t z-m) * sqrt (2/(t z-m)^2)
  let Z := fun u ↦ 2 * studentCDF 2 (β u * C)
  have hA : AnalyticAt ℝ Z z :=
    analyticAt_const.mul ((analytic_cdf (q := 2) (z := β z*C) (by norm_num)).comp
      (f := fun u ↦ (2, β u*C)) (analyticAt_const.prod (hb.mul analyticAt_const)))
  have hZ : 0 < Z z := mul_pos two_pos (cdf_pos (by norm_num) _)
  have hL := (analyticAt_log hZ).comp (f := Z) hA
  have hsq : 0 < (t z-m)^2 := sq_pos_of_ne_zero (sub_ne_zero.mpr hz)
  have hB := (analyticAt_log hsq).comp (f := fun u ↦ (t u-m)^2)
    ((ht.sub analyticAt_const).pow 2)
  apply (hL.sub hB).congr
  filter_upwards [(ht.continuousAt.tendsto).eventually (eventually_direction hz)] with u hu
  change log (Z u) - log ((t u-m)^2) = traceTerm m (β u) (t u)
  rw [traceTerm, hu]

private theorem trace_term_derivative {m β y : ℝ} (hy : y ≠ m) :
    HasDerivAt (traceTerm m β) (-2/(y-m)) y := by
  have h := ((hasDerivAt_id y).sub_const m).pow 2
  have h' := (h.log (pow_ne_zero 2 (sub_ne_zero.mpr hy))).const_sub
    (log (2 * studentCDF 2 (β * ((y-m) * sqrt (2/(y-m)^2)))))
  have hd : HasDerivAt (fun t : ℝ ↦ log (2 * studentCDF 2 (β * ((y-m) * sqrt (2/(y-m)^2)))) -
      log ((t-m)^2)) (-2/(y-m)) y := by
    convert h' using 1
    · rfl
    · simp only [Nat.reduceSub, pow_one, id_eq, mul_one, Pi.pow_apply, Nat.cast_ofNat]
      field_simp [sub_ne_zero.mpr hy]
  apply hd.congr_of_eventuallyEq
  filter_upwards [eventually_direction hy] with t ht
  unfold traceTerm
  rw [ht]

private theorem trace_phys_log {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (k : ℕ) (m β : ℝ) (hx : ∀ i, x i ≠ m) :
    log (collapseTrace (physical w x k m) m 1 β) =
      ((Fintype.card (Σ i, Fin (w i)) + k : ℕ) : ℝ) * TDist.logNormalizer 1 +
        ∑ i, (w i : ℝ) * traceTerm m β (x i) := by
  classical
  let y := AE5Lomax.expanded w x
  let X := physical w x k m
  let P (t : ℝ) := 2 * studentCDF 2 (β * ((t-m) * sqrt (2/(t-m)^2)))
  have hP (t : ℝ) : 0 < P t := mul_pos two_pos (cdf_pos (by norm_num) _)
  have hPm : P m = 1 := by
    unfold P
    simp [student_cdf_two]
  have hy (i) : y i ≠ m := hx _
  have ho : (∑ i ∈ Finset.univ.filter (fun i ↦ X i ≠ m), log ((X i-m)^2)) =
      ∑ i, (w i : ℝ) * log ((x i-m)^2) := by
    rw [Finset.sum_filter, Fin.sum_univ_add]
    simp only [X, physical, Fin.append_left, Fin.append_right]
    simp only [ite_eq_right (fun h : m ≠ m ↦ h rfl), Finset.sum_const_zero, add_zero]
    calc
      _ = ∑ i, log ((y i-m)^2) :=
        Finset.sum_congr rfl (fun i _ ↦ ite_eq_left (hy i))
      _ = _ := AE6Counts.sum_expanded w x (fun t ↦ log ((t-m)^2))
  have hg : (∑ i, log (P (X i))) =
      ∑ i, (w i : ℝ) * log (P (x i)) := by
    rw [Fin.sum_univ_add]
    simp only [X, physical, Fin.append_left, Fin.append_right, hPm, log_one,
      Finset.sum_const_zero, add_zero]
    exact AE6Counts.sum_expanded w x (fun t ↦ log (P t))
  have h12 : (1:ℝ) + 1 = 2 := by norm_num
  have he : collapseTrace X m 1 β = exp (TDist.collapseLogValue X m 1) * ∏ i, P (X i) := by
    unfold collapseTrace
    simp only [P, h12, mul_assoc]
  rw [show physical w x k m = X from rfl, he,
    log_mul (exp_pos _).ne' (Finset.prod_pos (fun _ _ ↦ hP _)).ne',
    log_exp, Real.log_prod (fun _ _ ↦ (hP _).ne'), hg]
  unfold TDist.collapseLogValue
  rw [ho]
  norm_num only [h12, show (2:ℝ)/2=1 by norm_num, log_one, mul_zero, zero_sub, one_mul]
  simp only [traceTerm, P, mul_sub, Finset.sum_sub_distrib]
  ring

private theorem ae_trace_chart {d e n : ℕ} (hn : d + e < n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) (m : ℝ)
    {D : Set Coefficients}
    {s q α : (Fin d → ℝ) → ℝ} (β : (Fin e → ℝ) → ℝ)
    (hs : ∀ p, AnalyticAt ℝ s p) (hq : ∀ p, AnalyticAt ℝ q p)
    (hα : ∀ p, AnalyticAt ℝ α p) (hβ : ∀ r, AnalyticAt ℝ β r)
    (hD : D = (fun p ↦ (m,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p})
    (hreach : ∀ r a, 0 < a → (m,a,1,β r) ∈ D) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ≠ m) →
      TDist.exponent (physical w x k m) m 1 = 0 →
      ∀ p, Maximizer (physical w x k m) D p → ∀ r,
        collapseTrace (physical w x k m) m 1 (β r) < fitValue (physical w x k m) p := by
  let P := Fin d → ℝ
  let Q := Fin e → ℝ
  let A : Set P := {p | 0 < s p ∧ 0 < q p}
  let U := A ×ˢ (univ : Set ℝ)
  let V := (univ : Set Q) ×ˢ ({m}ᶜ : Set ℝ)
  let C (p : P) : Coefficients := (m,s p,q p,α p)
  let f (z : P × ℝ) := logKernel (C z.1) z.2
  let g (z : Q × ℝ) := traceTerm m (β z.1) z.2
  let W : ℝ := ∑ i, (w i : ℝ)
  let N : ℝ := (Fintype.card (Σ i, Fin (w i)) + k : ℕ)
  let c (p : P) := (k : ℝ) / W * f (p,m)
  let j (_ : Q) := (N * TDist.logNormalizer 1) / W
  have hn0 : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
  have hW : 0 < W := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i) Finset.univ_nonempty
  have hOpen {a : P → ℝ} (ha : ∀ p, AnalyticAt ℝ a p) : IsOpen {p | 0 < a p} :=
    isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (ha p).continuousAt)
  have hU : IsOpen U := ((hOpen hs).inter (hOpen hq)).prod isOpen_univ
  have hV : IsOpen V := isOpen_univ.prod isOpen_compl_singleton
  have hf : AnalyticOnNhd ℝ f U := fun z hz ↦
    analytic_log_density analyticAt_const ((hq z.1).comp analyticAt_fst)
      ((hα z.1).comp analyticAt_fst) ((hs z.1).comp analyticAt_fst)
      analyticAt_snd hz.1.2 hz.1.1
  have hg : AnalyticOnNhd ℝ g V := fun z hz ↦
    analytic_trace_term ((hβ z.1).comp analyticAt_fst) analyticAt_snd m hz.2
  have hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U := by
    intro z hz
    have hm : Continuous (fun z : P × ℝ ↦ (z.1,m)) :=
      continuous_fst.prodMk continuous_const
    have h := (hf (z.1,m) ⟨hz.1,mem_univ _⟩).continuousAt.comp
      (x := z) (f := fun z : P × ℝ ↦ (z.1,m)) hm.continuousAt
    exact (h.const_mul ((k : ℝ)/W)).continuousWithinAt
  have hsep (p : P) (r : Q) (t : ℝ) (hp : (p,t) ∈ U) (hr : (r,t) ∈ V) :
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = AE5Weighted.score g r y := by
    intro h
    apply skew_collapse_score_separated hp.1.2 hp.1.1 (by norm_num : 0 < (2:ℝ)) hr.2
    filter_upwards [h, isOpen_compl_singleton.mem_nhds hr.2] with y hy hyn
    have d1 : HasDerivAt (spatialLogDensity m (q p) (α p) (s p))
        (AE5Weighted.score f p y) y :=
      (hf (p,y) ⟨hp.1,mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt y
        ((hasDerivAt_const y p).prodMk (hasDerivAt_id y))
    have d2 : HasDerivAt (traceTerm m (β r)) (AE5Weighted.score g r y) y :=
      (hg (r,y) ⟨mem_univ _,hyn⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt y
        ((hasDerivAt_const y r).prodMk (hasDerivAt_id y))
    exact d1.deriv.trans (hy.trans (d2.deriv.symm.trans (trace_term_derivative hyn).deriv))
  have logF (x : Fin n → ℝ) (p : P) (hp : p ∈ A) :
      AE3WeightedChart.likelihood f c w p x = log (fitValue (physical w x k m) (C p)) := by
    rw [log_physical _ _ _ _ _ hp.2]
    unfold AE3WeightedChart.likelihood
    simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    change W * ((k : ℝ) / W * logKernel (C p) m) + _ = _
    rw [← mul_assoc, mul_div_cancel₀ _ hW.ne', add_comm]
  have logG (x : Fin n → ℝ) (hx : ∀ i, x i ≠ m) (r : Q) :
      AE3WeightedChart.likelihood g j w r x =
        log (collapseTrace (physical w x k m) m 1 (β r)) := by
    rw [trace_phys_log _ _ _ _ _ hx]
    unfold AE3WeightedChart.likelihood
    simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    change W * ((N * TDist.logNormalizer 1) / W) + _ = _
    rw [mul_div_cancel₀ _ hW.ne']
  filter_upwards [AE11Cross.ae_height_ne hn hU hV hf hg hc
    (a := j) continuousOn_const hsep w hw] with x hx hxn he p hp r
  obtain ⟨p',hp',rfl⟩ := show p ∈ C '' A by rw [← hD]; exact hp.1
  let X := physical w x k m
  have hbound (r : Q) : collapseTrace X m 1 (β r) ≤ fitValue X (C p') := by
    have hlim : Tendsto (fun a : ℝ ↦ fitValue X (m,a,1,β r)) (𝓝[>] 0)
        (𝓝 (collapseTrace X m 1 (β r))) :=
      (skew_critical_path X m (β r) zero_lt_one he).1
    apply le_of_tendsto hlim
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with a ha
    exact @hp.2 (m,a,1,β r) (hreach r a ha)
  refine lt_of_le_of_ne (hbound r) ?_
  intro heq
  have fp : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood f c w) x p' := by
    refine ⟨fun _ ↦ ⟨hp', mem_univ _⟩, fun a ha ↦ ?_⟩
    have hF : a ∈ A := (ha (Classical.choice hn0)).1
    rw [logF x p' hp', logF x a hF]
    have hm : fitValue X (C a) ≤ fitValue X (C p') := hp.2
      (show C a ∈ D by rw [hD]; exact ⟨a,hF,rfl⟩)
    have hpos : 0 < fitValue X (C a) := by
      rw [fitValue, skew_likelihood_spatial_product _ _ _ hF.2]
      exact Finset.prod_pos (fun _ _ ↦ exp_pos _)
    exact Real.log_le_log hpos hm
  have gp : UniqueAE.Winner (AE3WeightedChart.domain V)
      (AE3WeightedChart.likelihood g j w) x r := by
    refine ⟨fun i ↦ ⟨mem_univ _, hxn i⟩, fun a _ ↦ ?_⟩
    rw [logG x hxn a, logG x hxn r]
    have he' : collapseTrace X m 1 (β r) = fitValue X (C p') := heq
    rw [show physical w x k m = X from rfl, he']
    exact Real.log_le_log (skew_critical_path X m (β a) zero_lt_one he).2 (hbound a)
  apply hx p' r fp gp
  rw [logF x p' hp', logG x hxn r]
  exact congrArg log heq.symm

private theorem critical_zero_displacement {N : ℕ} (x : Fin N → ℝ) (m β : ℝ) :
    criticalBase x m 1 0 0 * atomSlantFactor x m 1 β 0 = collapseTrace x m 1 β := by
  unfold criticalBase atomSlantFactor collapseTrace
  simp only [mul_zero, zero_add, zero_pow (by decide : 2 ≠ 0), zero_div, add_zero,
    log_one, sub_zero, neg_zero]
  congr 1
  apply Finset.prod_congr rfl
  intro i _
  by_cases h : x i = m
  · simp [h]
  · rw [ite_eq_right h, ← mul_assoc]

private theorem held_alpha_xi_trace {n : ℕ} (hn : 5 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α m : ℝ) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ≠ m) →
      TDist.exponent (physical w x k m) m 1 = 0 →
      ∀ p, Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m ∧ p.2.2.2 = α} p →
        collapseTrace (physical w x k m) m 1 α < fitValue (physical w x k m) p := by
  have H := ae_trace_chart (d := 2) (e := 0) (by omega : 2+0<n) w hw k m
    (D := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m ∧ p.2.2.2 = α})
    (s := fun p ↦ p 0) (q := fun p ↦ 1 + (p 1)^2)
    (α := fun _ ↦ α) (fun _ ↦ α)
    (analytic_coordinate 0) (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2))
    (fun _ ↦ analyticAt_const)
    (fun _ ↦ analyticAt_const) ?_ ?_
  · filter_upwards [H] with x hX hx he p hp
    exact hX hx he p hp (fun _ ↦ 0)
  · ext p
    constructor
    · rintro ⟨hscale,hshape,h_0,h_3⟩
      refine ⟨![p.2.1,sqrt (p.2.2.1-1)], ?_, ?_⟩
      · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [← h_0, ← h_3, floor_code hshape]
    · rintro ⟨r,⟨hsA,_⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl, rfl⟩
  · intro r a ha
    exact ⟨ha, le_rfl, rfl, rfl⟩

private theorem held_xi_trace {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) (k : ℕ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ≠ m) →
      TDist.exponent (physical w x k m) m 1 = 0 →
      ∀ p, Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m} p →
        ∀ β, collapseTrace (physical w x k m) m 1 β < fitValue (physical w x k m) p := by
  have H := ae_trace_chart (d := 3) (e := 1) (by omega : 3+1<n) w hw k m
    (D := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m})
    (s := fun p ↦ p 0) (q := fun p ↦ 1 + (p 1)^2)
    (α := fun p ↦ p 2) (fun r ↦ r 0)
    (analytic_coordinate 0) (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2))
    (analytic_coordinate 2)
    (analytic_coordinate 0) ?_ ?_
  · filter_upwards [H] with x hX hx he p hp β
    exact hX hx he p hp (fun _ ↦ β)
  · ext p
    constructor
    · rintro ⟨hscale,hshape,h_0⟩
      refine ⟨![p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
      · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
      · simp [← h_0, floor_code hshape]
    · rintro ⟨r,⟨hsA,_⟩,rfl⟩
      exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩
  · intro r a ha
    exact ⟨ha, le_rfl, rfl⟩

private theorem fit_pos {N : ℕ} {x : Fin N → ℝ} {p : Coefficients}
    (hq : 0 < p.2.2.1) : 0 < fitValue x p := by
  rw [fitValue, skew_likelihood_spatial_product _ _ _ hq]
  exact Finset.prod_pos fun _ _ ↦ exp_pos _

private theorem physical_no_pins {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) :
    physical w x 0 0 = AE5Lomax.expanded w x := by
  funext i
  exact Fin.append_left (AE5Lomax.expanded w x) (fun _ : Fin 0 ↦ (0:ℝ)) i

private def referenceLevels {n : ℕ} (j : Fin n) (sgn : Fin n → Bool) (i : Fin n) : ℝ :=
  if i = j then 0 else if sgn i then 1 else -1

private theorem reference_zero {n : ℕ} (j : Fin n) (sgn : Fin n → Bool) :
    referenceLevels j sgn j = 0 := by simp [referenceLevels]

private theorem reference_ne {n : ℕ} {i j : Fin n} (hi : i ≠ j) (sgn : Fin n → Bool) :
    referenceLevels j sgn i ≠ 0 := by
  unfold referenceLevels
  rw [ite_eq_right hi]
  split <;> norm_num

private theorem expanded_multiplicity {n : ℕ} (w : Fin n → ℕ) {x : Fin n → ℝ}
    {j : Fin n} (hx : x ∈ AE11MovingPower.separated j) :
    (TDist.multiplicity (AE5Lomax.expanded w x) (x j) : ℝ) = w j := by
  classical
  let P (t : ℝ) := if t = x j then (1 : ℝ) else 0
  have he : (TDist.multiplicity (AE5Lomax.expanded w x) (x j) : ℝ) =
      ∑ i, P (AE5Lomax.expanded w x i) := by
    simp [TDist.multiplicity, P]
  rw [he, AE6Counts.sum_expanded]
  rw [Finset.sum_eq_single j]
  · simp [P]
  · intro i _ hi
    simp [P, hx i hi]
  · simp

private theorem expanded_distance_sum {n : ℕ} (w : Fin n → ℕ) {x : Fin n → ℝ}
    {j : Fin n} (hx : x ∈ AE11MovingPower.separated j) :
    (∑ i ∈ Finset.univ.filter (fun i ↦ AE5Lomax.expanded w x i ≠ x j),
      log ((AE5Lomax.expanded w x i-x j)^2)) =
      ∑ i ∈ Finset.univ.erase j, (w i : ℝ) * log ((x i-x j)^2) := by
  classical
  let P (t : ℝ) := if t ≠ x j then log ((t-x j)^2) else 0
  rw [Finset.sum_filter]
  change (∑ i, P (AE5Lomax.expanded w x i)) = _
  rw [AE6Counts.sum_expanded w x P, ← Finset.add_sum_erase _ _ (Finset.mem_univ j)]
  simp only [P, ne_eq, not_true_eq_false, ite_false, mul_zero, zero_add]
  apply Finset.sum_congr rfl
  intro i hi
  rw [ite_eq_left (hx i (Finset.ne_of_mem_erase hi))]

private theorem normalize_positive_direction {q r : ℝ} (hq : 0 < q) (hr : 0 < r) :
    r * sqrt ((q+1)/r^2) = sqrt (q+1) := by
  rw [sqrt_div (by positivity), sqrt_sq_eq_abs, abs_of_pos hr]
  field_simp [hr.ne']

private theorem normalize_negative_direction {q r : ℝ} (hq : 0 < q) (hr : r < 0) :
    r * sqrt ((q+1)/r^2) = -sqrt (q+1) := by
  rw [sqrt_div (by positivity), sqrt_sq_eq_abs, abs_of_neg hr]
  field_simp [hr.ne]

private theorem atom_factor_reference {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (j : Fin n) (hx : x ∈ AE11MovingPower.separated j)
    (sgn : Fin n → Bool) (hsgn : ∀ i, (sgn i = true ↔ x j < x i))
    {q : ℝ} (hq : 0 < q) (β d : ℝ) :
    atomSlantFactor (AE5Lomax.expanded w x) (x j) q β d =
      atomSlantFactor (AE5Lomax.expanded w (referenceLevels j sgn)) 0 q β d := by
  unfold atomSlantFactor
  apply Finset.prod_congr rfl
  intro l _
  let i := ((Fintype.equivFin (Σ i, Fin (w i))).symm l).1
  change 2 * studentCDF (q+1)
    (β * (if x i = x j then -d * sqrt ((q+1)/(q+d^2)) else
      (x i-x j) * sqrt ((q+1)/(x i-x j)^2))) = _
  have hr : AE5Lomax.expanded w (referenceLevels j sgn) l = referenceLevels j sgn i := rfl
  rw [hr]
  by_cases hi : i = j
  · rw [hi, reference_zero, ite_eq_left rfl, ite_eq_left rfl]
  · rw [ite_eq_right (hx i hi), ite_eq_right (reference_ne hi sgn), sub_zero]
    by_cases hp : x j < x i
    · rw [normalize_positive_direction hq (sub_pos.mpr hp)]
      simp only [referenceLevels, ite_eq_right hi, (hsgn i).2 hp, ite_true]
      rw [normalize_positive_direction hq (by norm_num : (0:ℝ) < 1)]
    · have hn : x i < x j := lt_of_le_of_ne (le_of_not_gt hp) (hx i hi)
      rw [normalize_negative_direction hq (sub_neg.mpr hn)]
      have hf : sgn i = false := by
        cases h : sgn i
        · rfl
        · exact False.elim (hn.not_gt ((hsgn i).1 h))
      simp only [referenceLevels, ite_eq_right hi, hf, Bool.false_eq_true, ite_false]
      rw [normalize_negative_direction hq (by norm_num : (-1:ℝ) < 0)]

private def finiteCollapse {N : ℕ} (x : Fin N → ℝ) (b q β d : ℝ) : ℝ :=
  criticalBase x b q d 0 * atomSlantFactor x b q β d

private theorem finiteCollapse_pos {N : ℕ} (x : Fin N → ℝ) (b : ℝ)
    {q : ℝ} (hq : 0 < q) (β d : ℝ) : 0 < finiteCollapse x b q β d := by
  unfold finiteCollapse criticalBase atomSlantFactor
  exact mul_pos (exp_pos _) (Finset.prod_pos fun _ _ ↦
    mul_pos two_pos (cdf_pos (by positivity) _))

private theorem collapse_log_reference {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (j : Fin n) (hx : x ∈ AE11MovingPower.separated j)
    (sgn : Fin n → Bool) (hsgn : ∀ i, (sgn i = true ↔ x j < x i))
    {q : ℝ} (hq : 0 < q) (β d : ℝ) :
    log (finiteCollapse (AE5Lomax.expanded w x) (x j) q β d) =
      AE11MovingPower.height w j (q+1)
        (log (finiteCollapse (AE5Lomax.expanded w (referenceLevels j sgn)) 0 q β d)) x := by
  let z := referenceLevels j sgn
  have hz0 : z j = 0 := reference_zero j sgn
  have hz : z ∈ AE11MovingPower.separated j := by
    intro i hi
    rw [hz0]
    exact reference_ne hi sgn
  have hdist : (∑ i ∈ Finset.univ.erase j, (w i : ℝ) * log ((z i- z j)^2)) = 0 := by
    apply Finset.sum_eq_zero
    intro i hi
    have hne := Finset.ne_of_mem_erase hi
    rw [hz0, sub_zero]
    change (w i : ℝ) * log ((referenceLevels j sgn i)^2) = 0
    unfold referenceLevels
    rw [ite_eq_right hne]
    split <;> norm_num
  unfold AE11MovingPower.height finiteCollapse
  rw [atom_factor_reference w x j hx sgn hsgn hq]
  have hfactor : 0 < atomSlantFactor (AE5Lomax.expanded w z) 0 q β d := by
    unfold atomSlantFactor
    exact Finset.prod_pos fun _ _ ↦ mul_pos two_pos (cdf_pos (by positivity) _)
  have b1 : 0 < criticalBase (AE5Lomax.expanded w x) (x j) q d 0 := exp_pos _
  have b2 : 0 < criticalBase (AE5Lomax.expanded w z) 0 q d 0 := exp_pos _
  rw [log_mul b1.ne' hfactor.ne', log_mul b2.ne' hfactor.ne']
  unfold criticalBase TDist.collapseLogValue
  rw [← hz0, expanded_multiplicity w hx, expanded_multiplicity w hz,
    expanded_distance_sum w hx, expanded_distance_sum w hz, hdist]
  simp only [log_exp, sub_zero]
  have heq : (∑ i ∈ Finset.univ.erase j,
      (w i : ℝ) * (-(q+1)/2 * log ((x i-x j)^2))) =
      -(q+1)/2 * ∑ i ∈ Finset.univ.erase j, (w i : ℝ) * log ((x i-x j)^2) := by
    rw [Finset.mul_sum]
    exact Finset.sum_congr rfl (fun _ _ ↦ by ring)
  rw [heq]
  ring

private theorem finite_collapse_le_max {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N)
    {D : Set Coefficients} {p : Coefficients} (hp : Maximizer x D p)
    {q : ℝ} (hq : 0 < q) (b β d : ℝ) (he : TDist.exponent x b q = 0)
    (hpath : ∀ a > 0, (b+a*d,a,q,β) ∈ D) :
    finiteCollapse x b q β d ≤ fitValue x p := by
  have hid : Tendsto (id : ℝ → ℝ) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hm : Tendsto (fun a : ℝ ↦ b+a*d) (𝓝[>] 0) (𝓝 b) := by
    simpa only [id_eq, zero_mul, add_zero] using tendsto_const_nhds.add (hid.mul_const d)
  have hd : Tendsto (fun a : ℝ ↦ (b+a*d-b)/a) (𝓝[>] 0) (𝓝 d) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with a ha
    have ha' : 0 < a := ha
    field_simp [ha'.ne']
    ring
  have hr : Tendsto (fun a : ℝ ↦ (q-q)*log a) (𝓝[>] 0) (𝓝 0) := by
    simpa only [sub_self, zero_mul] using (tendsto_const_nhds (x := (0:ℝ)))
  have hlim : Tendsto (fun a : ℝ ↦ fitValue x (b+a*d,a,q,β)) (𝓝[>] 0)
      (𝓝 (finiteCollapse x b q β d)) :=
    (moving_critical_skew_faces x hN hq he hm tendsto_id tendsto_const_nhds hd hr).1
      β tendsto_const_nhds
  apply le_of_tendsto hlim
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with a ha
  exact @hp.2 (b+a*d,a,q,β) (hpath a ha)

private theorem ae_moving_finite_collapse_chart {d n : ℕ} (hn : d + 1 < n)
    (w : Fin (n+1) → ℕ) (hw : ∀ i, 0 < w i) {D : Set Coefficients}
    (v : ℝ) (hv : 0 < v) (B : Set ℝ) (hB : B.Nonempty)
    {m s q α : (Fin d → ℝ) → ℝ}
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hq : ∀ p, AnalyticAt ℝ q p) (hα : ∀ p, AnalyticAt ℝ α p)
    (hD : D = (fun p ↦ (m p,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p})
    (hpath : ∀ b (a : ℝ) (β : ℝ), 0 < a → β ∈ B → (b,a,v,β) ∈ D) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) D p →
      ∀ b, TDist.exponent (physical w x 0 0) b v = 0 →
        ∃ u < fitValue (physical w x 0 0) p, ∀ β t, β ∈ B →
          finiteCollapse (physical w x 0 0) b v β t ≤ u := by
  classical
  let P := Fin d → ℝ
  let A : Set P := {p | 0 < s p ∧ 0 < q p}
  let C (p : P) : Coefficients := (m p,s p,q p,α p)
  let f (z : P × ℝ) := logKernel (C z.1) z.2
  let U := A ×ˢ (univ : Set ℝ)
  let H (j : Fin (n+1)) (sgn : Fin (n+1) → Bool) : Set ℝ :=
    {z | ∃ β ∈ B, ∃ t,
      z = log (finiteCollapse (AE5Lomax.expanded w (referenceLevels j sgn)) 0 v β t)}
  have hne (j sgn) : (H j sgn).Nonempty := by
    obtain ⟨β,hβ⟩ := hB
    exact ⟨_,β,hβ,0,rfl⟩
  have hA : IsOpen A := (isOpen_lt continuous_const
    (continuous_iff_continuousAt.mpr fun p ↦ (hs p).continuousAt)).inter
    (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (hq p).continuousAt))
  have hf : AnalyticOnNhd ℝ f U := fun z hz ↦
    analytic_log_density ((hm z.1).comp analyticAt_fst) ((hq z.1).comp analyticAt_fst)
      ((hα z.1).comp analyticAt_fst) ((hs z.1).comp analyticAt_fst)
      analyticAt_snd hz.1.2 hz.1.1
  have hsep (p : P) (hp : p ∈ A) (b t : ℝ) (ht : t ≠ b) :
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = -(v+1)/(y-b) := by
    intro he
    apply skew_collapse_score_separated hp.2 hp.1 (by positivity : 0 < v+1) ht
    filter_upwards [he] with y hy
    have d1 : HasDerivAt (spatialLogDensity (m p) (q p) (α p) (s p))
        (AE5Weighted.score f p y) y :=
      (hf (p,y) ⟨hp,mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt y
        ((hasDerivAt_const y p).prodMk (hasDerivAt_id y))
    exact d1.deriv.trans hy
  have hab (j : Fin (n+1)) (sgn : Fin (n+1) → Bool) :=
    AE11MovingPower.ae_height_ne hn w hw j (v+1) (sSup (H j sgn)) hA hf hsep
  have hAll := ae_all_iff.mpr (fun j ↦ ae_all_iff.mpr (hab j))
  have hN := AE6Counts.expanded_card_pos hw (by omega : 0 < n+1)
  have hlog (x : Fin (n+1) → ℝ) (p : P) (hp : p ∈ A) :
      AE3WeightedChart.likelihood f (fun _ ↦ 0) w p x =
        log (fitValue (physical w x 0 0) (C p)) := by
    rw [log_physical _ _ _ _ _ hp.2]
    simp [AE3WeightedChart.likelihood, f]
  filter_upwards [hAll] with x hx hxI p hp b he
  let X := AE5Lomax.expanded w x
  have he' : TDist.exponent X b v = 0 := by simpa only [physical_no_pins] using he
  have hatom : ∃ j, x j = b := by
    have hex : ∃ i, X i = b := by
      by_contra! hh
      have hzero : TDist.multiplicity X b = 0 := by simp [TDist.multiplicity,hh]
      have hpos : 0 < (Fintype.card (Σ i, Fin (w i)) : ℝ) := by exact_mod_cast hN
      rw [TDist.exponent,hzero,Nat.cast_zero,sub_zero,sub_zero] at he'
      exact (mul_pos hv hpos).ne' he'
    obtain ⟨i,hi⟩ := hex
    exact ⟨_,hi⟩
  obtain ⟨j,rfl⟩ := hatom
  let sgn (i : Fin (n+1)) := decide (x j < x i)
  have hs' (i : Fin (n+1)) : sgn i = true ↔ x j < x i := by simp [sgn]
  have hxS : x ∈ AE11MovingPower.separated j :=
    fun i hi heq ↦ hi (hxI heq)
  let R := ∑ i ∈ Finset.univ.erase j, (w i : ℝ) * (-(v+1)/2 * log ((x i-x j)^2))
  have hfac (γ d : ℝ) : log (finiteCollapse X (x j) v γ d) =
      log (finiteCollapse (AE5Lomax.expanded w (referenceLevels j sgn)) 0 v γ d) + R :=
    collapse_log_reference w x j hxS sgn hs' hv γ d
  obtain ⟨p',hp',rfl⟩ := show p ∈ C '' A by rw [← hD]; exact hp.1
  have hpX : Maximizer X D (C p') := by simpa only [physical_no_pins] using hp
  have upper (z : ℝ) (hz : z ∈ H j sgn) : z ≤ log (fitValue X (C p')) - R := by
    obtain ⟨γ,hγ,u,rfl⟩ := hz
    have hle := finite_collapse_le_max X hN hpX hv (x j) γ u he'
      (fun a ha ↦ hpath (x j+a*u) a γ ha hγ)
    have hlog := Real.log_le_log (finiteCollapse_pos X (x j) hv γ u) hle
    rw [hfac] at hlog
    linarith
  have hsSup := csSup_le (hne j sgn) upper
  have hWin : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x p' := by
    refine ⟨fun _ ↦ ⟨hp',mem_univ _⟩, fun a ha ↦ ?_⟩
    have hA : a ∈ A := (ha j).1
    rw [hlog x p' hp', hlog x a hA]
    exact Real.log_le_log (fit_pos hA.2) (hp.2 (show C a ∈ D by rw [hD]; exact ⟨a,hA,rfl⟩))
  have hneq := hx j sgn hxS p' hWin
  rw [hlog x p' hp', physical_no_pins] at hneq
  change log (fitValue X (C p')) ≠ sSup (H j sgn) + R at hneq
  have hlt : sSup (H j sgn) + R < log (fitValue X (C p')) := by
    exact lt_of_le_of_ne (by linarith) hneq.symm
  have hub : BddAbove (H j sgn) := ⟨_,upper⟩
  refine ⟨exp (sSup (H j sgn) + R), ?_, fun β t hβ ↦ ?_⟩
  · rw [physical_no_pins, ← exp_log (fit_pos hp'.2 : 0 < fitValue X (C p'))]
    exact exp_lt_exp.mpr hlt
  · have hz : log (finiteCollapse (AE5Lomax.expanded w (referenceLevels j sgn)) 0 v β t) ∈
        H j sgn := ⟨β,hβ,t,rfl⟩
    rw [physical_no_pins, ← exp_log (finiteCollapse_pos X (x j) hv β t)]
    apply exp_le_exp.mpr
    rw [hfac]
    linarith [le_csSup hub hz]

private theorem all_free_moving_collapse {n : ℕ} (hn : 9 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)  :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1} p →
      ∀ b, TDist.exponent (physical w x 0 0) b 1 = 0 →
        ∃ u < fitValue (physical w x 0 0) p, ∀ β t, β ∈ (univ : Set ℝ) →
          finiteCollapse (physical w x 0 0) b 1 β t ≤ u := by
  cases n with
  | zero => omega
  | succ n =>
      apply ae_moving_finite_collapse_chart (d := 4) (by omega) w hw
        1 zero_lt_one univ (univ_nonempty)
        (m := fun p ↦ p 0) (s := fun p ↦ p 1) (q := fun p ↦ 1 + (p 2)^2) (α := fun p ↦ p 3)
        (analytic_coordinate 0) (analytic_coordinate 1) (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (analytic_coordinate 3)
      · ext p
        constructor
        · rintro ⟨hscale,hshape⟩
          refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
          · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
          · simp [floor_code hshape]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, by linarith [sq_nonneg (r 2)]⟩
      ·
        intro b a β ha hβ
        exact ⟨ha,le_rfl⟩

private theorem held_alpha_moving_collapse {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.2.2 = α} p →
      ∀ b, TDist.exponent (physical w x 0 0) b 1 = 0 →
        ∃ u < fitValue (physical w x 0 0) p, ∀ β t, β = α →
          finiteCollapse (physical w x 0 0) b 1 β t ≤ u := by
  cases n with
  | zero => omega
  | succ n =>
      apply ae_moving_finite_collapse_chart (d := 3) (by omega) w hw
        1 zero_lt_one ({α} : Set ℝ) (singleton_nonempty α)
        (m := fun p ↦ p 0) (s := fun p ↦ p 1) (q := fun p ↦ 1 + (p 2)^2) (α := fun _ ↦ α)
        (analytic_coordinate 0) (analytic_coordinate 1) (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (fun _ ↦ analyticAt_const)
      · ext p
        constructor
        · rintro ⟨hscale,hshape,h_3⟩
          refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1)], ?_, ?_⟩
          · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
          · simp [← h_3, floor_code hshape]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, by linarith [sq_nonneg (r 2)], rfl⟩
      ·
        intro b a β ha hβ
        exact ⟨ha,le_rfl, hβ⟩

private theorem held_alpha_nu_moving_collapse {n : ℕ} (hn : 5 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α q : ℝ) (hq : 0 < q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q ∧ p.2.2.2 = α} p →
      ∀ b, TDist.exponent (physical w x 0 0) b q = 0 →
        ∃ u < fitValue (physical w x 0 0) p, ∀ β t, β = α →
          finiteCollapse (physical w x 0 0) b q β t ≤ u := by
  cases n with
  | zero => omega
  | succ n =>
      apply ae_moving_finite_collapse_chart (d := 2) (by omega) w hw
        q hq ({α} : Set ℝ) (singleton_nonempty α)
        (m := fun p ↦ p 0) (s := fun p ↦ p 1) (q := fun _ ↦ q) (α := fun _ ↦ α)
        (analytic_coordinate 0) (analytic_coordinate 1) (fun _ ↦ analyticAt_const) (fun _ ↦ analyticAt_const)
      · ext p
        constructor
        · rintro ⟨hscale,h_2,h_3⟩
          refine ⟨![p.1,p.2.1], ?_, ?_⟩
          · simp [hscale, hq]
          · simp [← h_2, ← h_3]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, rfl, rfl⟩
      ·
        intro b a β ha hβ
        exact ⟨ha,rfl, hβ⟩

private theorem held_nu_moving_collapse {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (q : ℝ) (hq : 0 < q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q} p →
      ∀ b, TDist.exponent (physical w x 0 0) b q = 0 →
        ∃ u < fitValue (physical w x 0 0) p, ∀ β t, β ∈ (univ : Set ℝ) →
          finiteCollapse (physical w x 0 0) b q β t ≤ u := by
  cases n with
  | zero => omega
  | succ n =>
      apply ae_moving_finite_collapse_chart (d := 3) (by omega) w hw
        q hq univ (univ_nonempty)
        (m := fun p ↦ p 0) (s := fun p ↦ p 1) (q := fun _ ↦ q) (α := fun p ↦ p 2)
        (analytic_coordinate 0) (analytic_coordinate 1) (fun _ ↦ analyticAt_const) (analytic_coordinate 2)
      · ext p
        constructor
        · rintro ⟨hscale,h_2⟩
          refine ⟨![p.1,p.2.1,p.2.2.2], ?_, ?_⟩
          · simp [hscale, hq]
          · simp [← h_2]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, rfl⟩
      ·
        intro b a β ha hβ
        exact ⟨ha,rfl⟩

private theorem cdf_reflection_fitted {q : ℝ} (hq : 1 ≤ q) (x : ℝ) :
    studentCDF q x = 1 - studentCDF q (-x) := by
  have hm := fitted_student_density_mass hq
  have hi : Integrable (TDist.density 0 q 1) := by
    by_contra h
    rw [integral_undef h] at hm
    norm_num at hm
  have h := integral_comp_neg_Iic (-x) (TDist.density 0 q 1)
  have he (y : ℝ) : TDist.density 0 q 1 (-y) = TDist.density 0 q 1 y := by
    simp [TDist.density]
  simp_rw [he,neg_neg] at h
  have hh := integral_add_compl (s := Iic x) measurableSet_Iic hi
  rw [compl_Iic,← h,hm] at hh
  simp only [studentCDF,hm,div_one]
  linarith

private theorem cdf_tends_to_one {q : ℝ} (hq : 1 ≤ q) :
    Tendsto (studentCDF q) atTop (𝓝 1) := by
  have hm := fitted_student_density_mass hq
  have h0 : Tendsto (studentCDF q) atBot (𝓝 0) := by
    change Tendsto (fun u ↦ studentCDF q u) atBot (𝓝 0)
    simpa [studentCDF,hm] using
      tendsto_integral_Iic_zero (f := TDist.density 0 q 1) (μ := volume) (a := id) tendsto_id
  have hu := (h0.comp tendsto_neg_atTop_atBot).const_sub 1
  simpa only [Function.comp_def, sub_zero] using hu.congr (fun x ↦ (cdf_reflection_fitted hq x).symm)

private theorem oriented_collapse_le {N : ℕ} (x : Fin N → ℝ) (b : ℝ)
    {q : ℝ} (hq : 0 < q) {ε u : ℝ} (hε : ε^2 = 1)
    (hu : ∀ β d, finiteCollapse x b q β d ≤ u) :
    exp (TDist.collapseLogValue x b q) * orientedWeight x b ε 2 ≤ u := by
  by_cases hs : ∀ i, x i = b ∨ 0 < ε*(x i-b)
  · let D (t : ℝ) := -ε * t⁻¹
    let B (t : ℝ) := ε*t^2
    let R (t : ℝ) := sqrt ((q+1)/(q+(D t)^2))
    have hD : Tendsto D atTop (𝓝 0) := by
      simpa [D] using tendsto_inv_atTop_zero.const_mul (-ε)
    have hroot : Tendsto R atTop (𝓝 (sqrt ((q+1)/q))) := by
      have hd := ((hD.pow 2).const_add q)
      simp only [zero_pow (by decide : 2 ≠ 0), add_zero] at hd
      exact (tendsto_const_nhds.div hd hq.ne').sqrt
    have hAst : Tendsto (fun t ↦ B t * (-D t * R t)) atTop atTop := by
      have h := tendsto_id.atTop_mul_pos (sqrt_pos.mpr (by positivity : 0 < (q+1)/q)) hroot
      apply h.congr'
      filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
      change t * R t = B t * (-D t * R t)
      calc
        _ = ε^2 * (t * R t) := by rw [hε, one_mul]
        _ = _ := by
          unfold B D
          field_simp [ht.ne']
    have hB : Tendsto (fun t ↦ criticalBase x b q (D t) 0) atTop
        (𝓝 (exp (TDist.collapseLogValue x b q))) := by
      have h := ((((hD.pow 2).div_const q).const_add 1).log (by norm_num))
      have hsub := h.const_mul ((q+1)/2 * TDist.multiplicity x b)
      have hj : Tendsto (fun t ↦ TDist.collapseLogValue x b q -
        (q+1)/2 * TDist.multiplicity x b * log (1+(D t)^2/q)) atTop
        (𝓝 (TDist.collapseLogValue x b q)) := by
        simpa using hsub.const_sub (TDist.collapseLogValue x b q)
      simpa [criticalBase, Function.comp_def] using continuous_exp.continuousAt.tendsto.comp hj
    have hFactor (i : Fin N) :
        Tendsto (fun t ↦ 2 * studentCDF (q+1)
          (B t * (if x i = b then -D t * sqrt ((q+1)/(q+(D t)^2)) else
          (x i-b)*sqrt ((q+1)/(x i-b)^2)))) atTop (𝓝 2) := by
      have hCDF := cdf_tends_to_one (show 1 ≤ q+1 by linarith)
      rcases hs i with hi | hi
      · simpa only [hi, ite_true, R, Function.comp_def, mul_one] using (hCDF.comp hAst).const_mul (2 : ℝ)
      · have hn : x i ≠ b := by
          intro he
          simp [he] at hi
        have hk : 0 < ε*(x i-b)*sqrt ((q+1)/(x i-b)^2) :=
          mul_pos hi (sqrt_pos.mpr (div_pos (by positivity)
            (sq_pos_of_ne_zero (sub_ne_zero.mpr hn))))
        have h := (tendsto_pow_atTop (by decide : 2 ≠ 0)).atTop_mul_const hk
        have hg : Tendsto (fun t : ℝ ↦ B t * ((x i-b)*sqrt ((q+1)/(x i-b)^2)))
            atTop atTop := by
          convert h using 1
          ext t
          unfold B
          ring
        simpa only [ite_eq_right hn, Function.comp_def, mul_one] using (hCDF.comp hg).const_mul 2
    have hOrient (i : Fin N) : (if 0 < ε*(x i-b) then (2:ℝ) else if x i = b then 2 else 0) = 2 := by
      rcases hs i with hi | hi <;> simp [hi]
    have hlim : Tendsto (fun t ↦ finiteCollapse x b q (B t) (D t)) atTop
        (𝓝 (exp (TDist.collapseLogValue x b q) * orientedWeight x b ε 2)) := by
      unfold finiteCollapse atomSlantFactor orientedWeight
      simp only [hOrient]
      exact hB.mul (tendsto_finsetProd Finset.univ fun i _ ↦ hFactor i)
    exact le_of_tendsto hlim (Eventually.of_forall fun t ↦ hu (B t) (D t))
  · push Not at hs
    obtain ⟨i,hi,hs⟩ := hs
    have hz : orientedWeight x b ε 2 = 0 := by
      unfold orientedWeight
      exact Finset.prod_eq_zero (Finset.mem_univ i) (by simp [hi,hs.not_gt])
    rw [hz,mul_zero]
    exact (finiteCollapse_pos x b hq 0 0).le.trans (hu 0 0)

private def Compatible {N : ℕ} (x : Fin N → ℝ) (b ε : ℝ) : Prop :=
  ∀ i, x i = b ∨ 0 < ε*(x i-b)

private theorem oriented_of_compatible {N : ℕ} {x : Fin N → ℝ} {b ε : ℝ}
    (h : Compatible x b ε) : orientedWeight x b ε 2 = (2:ℝ)^N := by
  unfold orientedWeight
  have he (i : Fin N) : (if 0 < ε*(x i-b) then (2:ℝ) else if x i = b then 2 else 0) = 2 := by
    rcases h i with hh | hh <;> simp [hh]
  simp [he]

private theorem oriented_of_incompatible {N : ℕ} {x : Fin N → ℝ} {b ε : ℝ}
    (h : ¬ Compatible x b ε) : orientedWeight x b ε 2 = 0 := by
  unfold Compatible at h
  push Not at h
  obtain ⟨i,hi,h⟩ := h
  unfold orientedWeight
  exact Finset.prod_eq_zero (Finset.mem_univ i) (by simp [hi,h.not_gt])

private theorem student_likelihood_product {N : ℕ} (x : Fin N → ℝ) (b q a : ℝ) :
    TDist.likelihood x b q a = ∏ i, TDist.density b q a (x i) := by
  rw [TDist.likelihood, TDist.logLik, exp_sum]
  rfl

private theorem student_monotone_distance {b z a q y : ℝ} (hq : 0 < q) (ha : 0 < a)
    (h : (y-b)^2 ≤ (y-z)^2) : TDist.density z q a y ≤ TDist.density b q a y := by
  unfold TDist.density
  apply exp_le_exp.mpr
  have he := div_le_div_of_nonneg_right h (show 0 ≤ q*a^2 by positivity)
  have hl := log_le_log (by positivity : 0 < 1+(y-b)^2/(q*a^2)) (add_le_add_right he 1)
  linarith [mul_le_mul_of_nonneg_left hl (show 0 ≤ (q+1)/2 by positivity)]

private theorem normal_monotone_distance {b z a y : ℝ} (h : (y-b)^2 ≤ (y-z)^2) :
    TDist.normalDensity z a y ≤ TDist.normalDensity b a y := by
  unfold TDist.normalDensity
  apply exp_le_exp.mpr
  linarith [div_le_div_of_nonneg_right (div_le_div_of_nonneg_right h (sq_nonneg a))
    (by norm_num : (0:ℝ) ≤ 2)]

private theorem compatible_anchor {n : ℕ} (hn : 0 < n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (x : Fin n → ℝ)
    (b ε : ℝ) (hε : ε^2 = 1) (hc : Compatible (physical w x 0 0) b ε) :
    ∃ j, Compatible (physical w x 0 0) (x j) ε ∧
      ∀ i, (physical w x 0 0 i-x j)^2 ≤ (physical w x 0 0 i-b)^2 := by
  simp only [physical_no_pins] at hc ⊢
  obtain ⟨j,_,hmin⟩ := Finset.exists_min_image Finset.univ (fun i ↦ ε*x i)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hb (i : Fin n) : 0 ≤ ε*(x i-b) := by
    obtain ⟨l,hl⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).2 ⟨i,rfl⟩
    rcases hc l with h | h
    · rw [← hl,h,sub_self,mul_zero]
    · rw [← hl]; exact h.le
  have hj (i : Fin n) : 0 ≤ ε*(x i-x j) := by
    linarith [hmin i (Finset.mem_univ i)]
  have eq0 (i : Fin n) (hi : ε*(x i-x j)=0) : x i=x j := by
    have hn : ε ≠ 0 := by rintro rfl; norm_num at hε
    exact sub_eq_zero.mp ((mul_eq_zero.mp hi).resolve_left hn)
  refine ⟨j, ?_,?_⟩
  · intro i
    let l := ((Fintype.equivFin (Σ i, Fin (w i))).symm i).1
    change x l = x j ∨ 0 < ε*(x l-x j)
    rcases (hj l).eq_or_lt with h | h
    · exact Or.inl (eq0 l h.symm)
    · exact Or.inr h
  · intro i
    let l := ((Fintype.equivFin (Σ i, Fin (w i))).symm i).1
    change (x l-x j)^2 ≤ (x l-b)^2
    have h := pow_le_pow_left₀ (hj l)
      (show ε*(x l-x j) ≤ ε*(x l-b) by linarith [hb j]) 2
    simpa only [mul_pow,hε,one_mul] using h

private theorem reached_half_student_le {N : ℕ} (x : Fin N → ℝ)
    {D : Set Coefficients} {p : Coefficients} (hp : Maximizer x D p)
    (b ε : ℝ) (hε : ε^2 = 1) {a q : ℝ} (ha : 0 < a) (hq : 0 < q)
    (hpath : ∀ m β, (m,a,q,β) ∈ D) :
    TDist.likelihood x b q a * orientedWeight x b ε 2 ≤ fitValue x p := by
  let m (t : ℝ) := b-ε*t⁻¹
  let α (t : ℝ) := ε*t^2
  let R (t : ℝ) := sqrt ((q+1)/(q*a^2+(ε*t⁻¹)^2))
  have hi := tendsto_inv_atTop_zero.const_mul ε
  have hm : Tendsto m atTop (𝓝 b) := by
    simpa [m] using hi.const_sub b
  have hα : Tendsto (fun t ↦ ε * α t) atTop atTop := by
    have he : ε*ε = 1 := by simpa only [pow_two] using hε
    simpa only [α, ← mul_assoc, he, one_mul] using
      (tendsto_pow_atTop (by decide : 2 ≠ 0) : Tendsto (fun t : ℝ ↦ t^2) atTop atTop)
  have hR : Tendsto R atTop (𝓝 (sqrt ((q+1)/(q*a^2)))) := by
    have hd := (hi.pow 2).const_add (q*a^2)
    simp only [mul_zero, zero_pow (by decide : 2 ≠ 0), add_zero] at hd
    exact (tendsto_const_nhds.div hd (by positivity)).sqrt
  have hlim : Tendsto (fun t ↦ α t*(b-m t) *
      sqrt ((q+1)/(q*a^2+(b-m t)^2))) atTop atTop := by
    have hp := tendsto_id.atTop_mul_pos (sqrt_pos.mpr (by positivity : 0 < (q+1)/(q*a^2))) hR
    apply hp.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have he : b-m t = ε*t⁻¹ := by dsimp [m]; ring
    rw [he]
    change t * R t = (α t * (ε * t⁻¹)) * R t
    have heq : α t * (ε*t⁻¹) = t := by
      unfold α
      calc
        _ = ε^2*t^2*t⁻¹ := by ring
        _ = t := by rw [hε,one_mul]; field_simp [ht.ne']
    rw [heq]
  have H := (moving_oriented_faces x ha hm (tendsto_const_nhds (x := a))
    (v := fun _ : ℝ ↦ q) hε hα (EReal.tendsto_coe_nhds_top_iff.mpr hlim)).1
      q hq tendsto_const_nhds
  have H' : Tendsto (fun t : ℝ ↦ fitValue x (m t,a,q,α t)) atTop
      (𝓝 (TDist.likelihood x b q a * orientedWeight x b ε 2)) := H
  exact le_of_tendsto' H' (fun t ↦ @hp.2 (m t,a,q,α t) (hpath _ _))

private theorem reached_half_normal_le {N : ℕ} (x : Fin N → ℝ)
    {D : Set Coefficients} {p : Coefficients} (hp : Maximizer x D p)
    (b ε : ℝ) (hε : ε^2 = 1) {a : ℝ} (ha : 0 < a)
    (hpath : ∀ m v β, 1 ≤ v → (m,a,v,β) ∈ D) :
    (∏ i, TDist.normalDensity b a (x i)) * orientedWeight x b ε 2 ≤ fitValue x p := by
  have h := Student2Normal.moving_normal_face x ha
    (m := fun _ : ℝ ↦ b) (a := fun _ ↦ a) (v := id)
    tendsto_const_nhds tendsto_const_nhds tendsto_id
  apply le_of_tendsto (h.mul_const (orientedWeight x b ε 2))
  filter_upwards [eventually_ge_atTop (1:ℝ)] with v hv
  exact reached_half_student_le x hp b ε hε ha (zero_lt_one.trans_le hv)
    (fun m β ↦ hpath m v β hv)

private def halfHeight {N : ℕ} (x : Fin N → ℝ) (K : ℝ → ℝ → ℝ) (b ε : ℝ) : ℝ :=
  (∏ i, K b (x i)) * orientedWeight x b ε 2

private theorem halfHeight_compatible {N : ℕ} (x : Fin N → ℝ)
    (K : ℝ → ℝ → ℝ) (b ε : ℝ) (hc : Compatible x b ε) :
    halfHeight x K b ε = ∏ i, (2 * K b (x i)) := by
  rw [halfHeight, oriented_of_compatible hc, Finset.prod_mul_distrib]
  simp [mul_comm]

private theorem halfHeight_le_anchor {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (x : Fin n → ℝ) (K : ℝ → ℝ → ℝ)
    (hK : ∀ b y, 0 < K b y)
    (hm : ∀ b z y, (y-b)^2 ≤ (y-z)^2 → K z y ≤ K b y)
    (b ε : ℝ) (hε : ε^2 = 1) (hc : Compatible (physical w x 0 0) b ε) :
    ∃ j, Compatible (physical w x 0 0) (x j) ε ∧
      halfHeight (physical w x 0 0) K b ε ≤ halfHeight (physical w x 0 0) K (x j) ε := by
  obtain ⟨j,hj,hm'⟩ := compatible_anchor hn w hw x b ε hε hc
  refine ⟨j,hj,?_⟩
  rw [halfHeight_compatible _ _ _ _ hc, halfHeight_compatible _ _ _ _ hj]
  exact Finset.prod_le_prod₀ (fun i _ ↦ (mul_pos two_pos (hK _ _)).le)
    (fun i _ ↦ mul_le_mul_of_nonneg_left (hm _ _ _ (hm' i)) zero_le_two)

private theorem ae_half_chart {d e n : ℕ} (hn : d + (e+1) < n)
    (w : Fin (n+1) → ℕ) (hw : ∀ i, 0 < w i) {D : Set Coefficients}
    {m s q α : (Fin d → ℝ) → ℝ}
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hq : ∀ p, AnalyticAt ℝ q p) (hα : ∀ p, AnalyticAt ℝ α p)
    (hD : D = (fun p ↦ (m p,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p})
    {B : Set (Fin e → ℝ)} (hB : IsOpen B)
    (K : (Fin e → ℝ) → ℝ → ℝ → ℝ)
    (hK : ∀ r ∈ B, ∀ b y, 0 < K r b y)
    (hMono : ∀ r ∈ B, ∀ b z y, (y-b)^2 ≤ (y-z)^2 → K r z y ≤ K r b y)
    (hg : AnalyticOnNhd ℝ (fun z : (Fin e → ℝ) × (ℝ × ℝ) ↦ log (2*K z.1 z.2.1 z.2.2))
      (B ×ˢ (univ : Set (ℝ × ℝ))))
    (hreach : ∀ x : Fin (n+1) → ℝ, ∀ p, Maximizer (physical w x 0 0) D p →
      ∀ r ∈ B, ∀ b ε, ε^2 = 1 →
        halfHeight (physical w x 0 0) (K r) b ε ≤ fitValue (physical w x 0 0) p)
    (hgerm : ∀ x : Fin (n+1) → ℝ, ∀ p, 0 < q p → 0 < s p →
      ∀ r ∈ B, ∀ b ε z,
        Compatible (physical w x 0 0) b ε →
        (∃ i, 0 < ε*(physical w x 0 0 i-b)) →
        (∀ᶠ y in 𝓝 z, spatialScore (m p) (q p) (α p) (s p) y =
          deriv (fun t ↦ log (K r b t)) y) →
        fitValue (physical w x 0 0) (m p,s p,q p,α p) <
          halfHeight (physical w x 0 0) (K r) b ε) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) D p →
      ∀ r ∈ B, ∀ b ε, ε^2 = 1 →
        halfHeight (physical w x 0 0) (K r) b ε < fitValue (physical w x 0 0) p := by
  let P := Fin d → ℝ
  let Q := Fin e → ℝ
  let A : Set P := {p | 0 < s p ∧ 0 < q p}
  let C (p : P) : Coefficients := (m p,s p,q p,α p)
  let f (z : P × ℝ) := logKernel (C z.1) z.2
  let g (z : Q × (ℝ × ℝ)) := log (2*K z.1 z.2.1 z.2.2)
  have hA : IsOpen A := (isOpen_lt continuous_const
    (continuous_iff_continuousAt.mpr fun p ↦ (hs p).continuousAt)).inter
    (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (hq p).continuousAt))
  have hf : AnalyticOnNhd ℝ f (A ×ˢ (univ : Set ℝ)) := fun z hz ↦
    analytic_log_density ((hm z.1).comp analyticAt_fst) ((hq z.1).comp analyticAt_fst)
      ((hα z.1).comp analyticAt_fst) ((hs z.1).comp analyticAt_fst)
      analyticAt_snd hz.1.2 hz.1.1
  have h := ae_all_iff.mpr fun j ↦ AE11MovingKernel.ae_tie_has_germ hn w hw j hA hB hf hg
  filter_upwards [h] with x hx hdx p hp r hr b ε hε
  let X := physical w x 0 0
  obtain ⟨p',hp',rfl⟩ := show p ∈ C '' A by rw [← hD]; exact hp.1
  by_cases hc : Compatible X b ε
  · obtain ⟨j,hj,hj'⟩ := halfHeight_le_anchor (by omega) w hw x (K r)
        (hK r hr) (hMono r hr) b ε hε hc
    apply hj'.trans_lt
    refine lt_of_le_of_ne (hreach x (C p') hp r hr (x j) ε hε) ?_
    intro he
    let L (p : P) := ∑ i, (w i : ℝ) * f (p,x i)
    let G (r : Q) := ∑ i, (w i : ℝ) * g (r,(x j,x i))
    have logL (p : P) (hp : p ∈ A) : L p = log (fitValue X (C p)) := by
      rw [show X = physical w x 0 0 from rfl, log_physical _ _ _ _ _ hp.2]
      simp [L,f]
    have logG (r : Q) (hr : r ∈ B) : G r = log (halfHeight X (K r) (x j) ε) := by
      rw [halfHeight_compatible _ _ _ _ hj,
        log_prod (fun i _ ↦ (mul_pos two_pos (hK r hr (x j) (X i))).ne')]
      rw [show X = AE5Lomax.expanded w x from physical_no_pins w x]
      exact (AE6Counts.sum_expanded w x (fun t ↦ log (2 * K r (x j) t))).symm
    have winL : UniqueAE.Winner (A ×ˢ (univ : Set (Fin (n+1) → ℝ)))
        (fun p x ↦ ∑ i, (w i : ℝ) * f (p,x i)) x p' := by
      refine ⟨⟨hp',mem_univ _⟩,fun z hz ↦ ?_⟩
      change L z ≤ L p'
      rw [logL z hz.1, logL p' hp']
      exact Real.log_le_log (fit_pos hz.1.2)
        (hp.2 (show C z ∈ D by rw [hD]; exact ⟨z,hz.1,rfl⟩))
    have winG : UniqueAE.Winner (B ×ˢ (univ : Set (Fin (n+1) → ℝ)))
        (fun r x ↦ ∑ i, (w i : ℝ) * g (r,(x j,x i))) x r := by
      refine ⟨⟨hr,mem_univ _⟩,fun z hz ↦ ?_⟩
      change G z ≤ G r
      rw [logG z hz.1, logG r hr, he]
      apply Real.log_le_log _ (hreach x (C p') hp z hz.1 (x j) ε hε)
      rw [halfHeight_compatible _ _ _ _ hj]
      exact Finset.prod_pos fun i _ ↦ mul_pos two_pos (hK z hz.1 _ _)
    obtain ⟨i,hi,hgerm'⟩ := hx j p' r winL winG (by
      change L p' = G r
      rw [logL p' hp', logG r hr, he])
    have hSome : ∃ l, 0 < ε*(X l-x j) := by
      have hii : x i ≠ x j := fun heq ↦ hi (hdx heq)
      obtain ⟨l,hl⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).2 ⟨i,rfl⟩
      have hl' : X l = x i := by simpa only [X, physical_no_pins] using hl
      exact ⟨l, (hj l).resolve_left (by change X l ≠ x j; rwa [hl'])⟩
    have hsp : ∀ᶠ y in 𝓝 (x i), spatialScore (m p') (q p') (α p') (s p') y =
        deriv (fun t ↦ log (K r (x j) t)) y := by
      filter_upwards [hgerm'] with y hy
      have Hf : HasDerivAt (spatialLogDensity (m p') (q p') (α p') (s p'))
          (AE5Weighted.score f p' y) y :=
        (hf (p',y) ⟨hp',mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt y
          ((hasDerivAt_const y p').prodMk (hasDerivAt_id y))
      have HIn : HasDerivAt (fun t : ℝ ↦ (r,(x j,t))) (0,(0,1)) y :=
        (hasDerivAt_const y r).prodMk
          ((hasDerivAt_const y (x j)).prodMk (hasDerivAt_id y))
      have HAg : AnalyticAt ℝ g (r,(x j,y)) := hg (r,(x j,y)) ⟨hr,mem_univ _⟩
      have Hg : HasDerivAt (fun t ↦ log (2 * K r (x j) t))
          (AE11MovingKernel.score g r (x j) y) y := by
        have R := HAg.differentiableAt.hasFDerivAt.comp_hasDerivAt y HIn
        simpa only [AE11MovingKernel.score, Function.comp_def, g] using R
      have H : HasDerivAt (fun t ↦ log (K r (x j) t)) (AE11MovingKernel.score g r (x j) y) y := by
        have hh := Hg.sub_const (log 2)
        apply hh.congr_of_eventuallyEq
        filter_upwards with t
        rw [log_mul (by norm_num : (2:ℝ) ≠ 0) (hK r hr _ _).ne']
        ring
      exact Hf.deriv.trans (hy.trans H.deriv.symm)
    exact (hgerm x p' hp'.2 hp'.1 r hr (x j) ε (x i) hj hSome hsp).ne' he
  · rw [halfHeight, oriented_of_incompatible hc, mul_zero]
    exact fit_pos hp'.2

private theorem analytic_log_two_student {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {m s q y : E → ℝ} {z : E} (hm : AnalyticAt ℝ m z) (hs : AnalyticAt ℝ s z)
    (hq : AnalyticAt ℝ q z) (hy : AnalyticAt ℝ y z)
    (hs0 : 0 < s z) (hq0 : 0 < q z) :
    AnalyticAt ℝ (fun u ↦ log (2 * TDist.density (m u) (q u) (s u) (y u))) z := by
  let A := fun u ↦ 1 + (y u-m u)^2/(q u*(s u)^2)
  have ha : AnalyticAt ℝ A z :=
    analyticAt_const.add (((hy.sub hm).pow 2).div (hq.mul (hs.pow 2)) (by positivity))
  have h0 : 0 < A z := by dsimp [A]; positivity
  have hl := (analyticAt_log h0).comp (f := A) ha
  have hN := (analytic_normalizer hq0).comp (f := q) hq
  have hS := (analyticAt_log hs0).comp (f := s) hs
  have H : AnalyticAt ℝ (fun u ↦ log 2 + (TDist.logNormalizer (q u) - log (s u) -
      (q u+1)/2 * log (A u))) z :=
    analyticAt_const.add ((hN.sub hS).sub (((hq.add analyticAt_const).div_const).mul hl))
  simpa only [TDist.density, Real.log_mul (by norm_num : (2:ℝ) ≠ 0) (exp_ne_zero _),
    log_exp, A] using H

private theorem analytic_log_two_normal {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {m s y : E → ℝ} {z : E} (hm : AnalyticAt ℝ m z) (hs : AnalyticAt ℝ s z)
    (hy : AnalyticAt ℝ y z) (hs0 : 0 < s z) :
    AnalyticAt ℝ (fun u ↦ log (2 * TDist.normalDensity (m u) (s u) (y u))) z := by
  have hq := (((hy.sub hm).pow 2).div (hs.pow 2) (pow_ne_zero 2 hs0.ne')).div_const (c := (2:ℝ))
  have hS := (analyticAt_log hs0).comp (f := s) hs
  have H : AnalyticAt ℝ (fun u ↦ log 2 + (-(log (2*π)/2) - log (s u) -
      ((y u-m u)^2/(s u)^2)/2)) z :=
    analyticAt_const.add ((analyticAt_const.sub hS).sub hq)
  simpa only [TDist.normalDensity, Real.log_mul (by norm_num : (2:ℝ) ≠ 0) (exp_ne_zero _),
    log_exp] using H

private theorem ae_half_student_chart {d e n : ℕ} (hn : d + (e+1) < n)
    (w : Fin (n+1) → ℕ) (hw : ∀ i, 0 < w i) {D : Set Coefficients}
    {m s q α : (Fin d → ℝ) → ℝ} (a v : (Fin e → ℝ) → ℝ)
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hq : ∀ p, AnalyticAt ℝ q p) (hα : ∀ p, AnalyticAt ℝ α p)
    (ha : ∀ r, AnalyticAt ℝ a r) (hv : ∀ r, AnalyticAt ℝ v r)
    (hD : D = (fun p ↦ (m p,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p})
    (hpath : ∀ r, 0 < a r → 0 < v r → ∀ b β, (b,a r,v r,β) ∈ D) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) D p →
      ∀ r, 0 < a r → 0 < v r → ∀ b ε, ε^2 = 1 →
        TDist.likelihood (physical w x 0 0) b (v r) (a r) *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  let B : Set (Fin e → ℝ) := {r | 0 < a r ∧ 0 < v r}
  let K (r : Fin e → ℝ) (b y : ℝ) := TDist.density b (v r) (a r) y
  have hB : IsOpen B :=
    (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (ha p).continuousAt)).inter
    (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (hv p).continuousAt))
  have hg : AnalyticOnNhd ℝ (fun z : (Fin e → ℝ) × (ℝ × ℝ) ↦ log (2*K z.1 z.2.1 z.2.2))
      (B ×ˢ (univ : Set (ℝ × ℝ))) := fun z hz ↦
    analytic_log_two_student (analyticAt_fst.comp analyticAt_snd)
      ((ha z.1).comp analyticAt_fst) ((hv z.1).comp analyticAt_fst)
      (analyticAt_snd.comp analyticAt_snd) hz.1.1 hz.1.2
  have H := ae_half_chart hn w hw hm hs hq hα hD hB K
    (fun _ _ _ _ ↦ exp_pos _)
    (fun r hr _ _ _ hh ↦ student_monotone_distance hr.2 hr.1 hh) hg
    (fun x p hp r hr b ε hε ↦ by
      rw [halfHeight, ← student_likelihood_product]
      exact reached_half_student_le _ hp b ε hε hr.1 hr.2 (hpath r hr.1 hr.2))
    (fun x p hpq hps r hr b ε z hcomp hsome hs' ↦ by
      rw [halfHeight, ← student_likelihood_product]
      exact skew_half_student_equal_score_strict_height _ hpq hr.2 hps hr.1
        (by norm_num) hcomp hsome hs')
  filter_upwards [H] with x hx hdx p hp r hr hv b ε hε
  rw [student_likelihood_product]
  exact hx hdx p hp r ⟨hr,hv⟩ b ε hε

private theorem ae_half_normal_chart {d e n : ℕ} (hn : d + (e+1) < n)
    (w : Fin (n+1) → ℕ) (hw : ∀ i, 0 < w i) {D : Set Coefficients}
    {m s q α : (Fin d → ℝ) → ℝ} (a : (Fin e → ℝ) → ℝ)
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hq : ∀ p, AnalyticAt ℝ q p) (hα : ∀ p, AnalyticAt ℝ α p)
    (ha : ∀ r, AnalyticAt ℝ a r)
    (hD : D = (fun p ↦ (m p,s p,q p,α p)) '' {p | 0 < s p ∧ 0 < q p})
    (hpath : ∀ r, 0 < a r → ∀ b v β, 1 ≤ v → (b,a r,v,β) ∈ D) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) D p →
      ∀ r, 0 < a r → ∀ b ε, ε^2 = 1 →
        (∏ i, TDist.normalDensity b (a r) (physical w x 0 0 i)) *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  let B : Set (Fin e → ℝ) := {r | 0 < a r}
  let K (r : Fin e → ℝ) (b y : ℝ) := TDist.normalDensity b (a r) y
  have hB : IsOpen B :=
    isOpen_lt continuous_const (continuous_iff_continuousAt.mpr fun p ↦ (ha p).continuousAt)
  have hg : AnalyticOnNhd ℝ (fun z : (Fin e → ℝ) × (ℝ × ℝ) ↦ log (2*K z.1 z.2.1 z.2.2))
      (B ×ˢ (univ : Set (ℝ × ℝ))) := fun z hz ↦
    analytic_log_two_normal (analyticAt_fst.comp analyticAt_snd)
      ((ha z.1).comp analyticAt_fst) (analyticAt_snd.comp analyticAt_snd) hz.1
  exact ae_half_chart hn w hw hm hs hq hα hD hB K
    (fun _ _ _ _ ↦ exp_pos _)
    (fun _ _ _ _ _ hh ↦ normal_monotone_distance hh) hg
    (fun x p hp r hr b ε hε ↦ reached_half_normal_le _ hp b ε hε hr (hpath r hr))
    (fun x p hpq hps r hr b ε z hcomp hsome hs' ↦ by
      exfalso
      apply skew_normal_score_separated hpq hps (m := m p) (α := α p)
        (b := b) (β := 0) (ha := hr) (z := z)
      filter_upwards [hs'] with y hy
      have H : skewNormalSpatialLogDensity b (a r) 0 =
          (fun t ↦ log (TDist.normalDensity b (a r) t) + log (2 * SkewLSGaussian.Φ 0)) :=
        by funext t; simp only [skewNormalSpatialLogDensity, zero_mul]
      rw [H, deriv_add_const]
      exact hy)

private theorem all_free_half_student {n : ℕ} (hn : 9 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1} p →
      ∀ b a v, 0 < a → 1 ≤ v → ∀ ε, ε^2 = 1 →
        TDist.likelihood (physical w x 0 0) b v a *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  cases n with
  | zero => omega
  | succ n =>
      have H := ae_half_student_chart (d := 4) (e := 2) (by omega : 4+(2+1)<n)
        w hw (D := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1}) (a := fun r ↦ r 0) (v := fun r ↦ 1 + (r 1)^2)
        (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun p ↦ 1 + (p 2)^2)) (α := (fun p ↦ p 3))
        (analytic_coordinate 0) (analytic_coordinate 1)
        (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (analytic_coordinate 3)
        (analytic_coordinate 0) (fun r ↦ analyticAt_const.add ((analytic_coordinate 1 r).pow 2)) ?_ ?_
      · filter_upwards [H] with x hx hd p hp b a v ha hv ε he
        have hwq : 1 + (sqrt (v-1))^2 = v := floor_code hv
        simpa [hwq] using hx hd p hp ![a,sqrt (v-1)] ha
          (by change 0 < 1+(sqrt (v-1))^2; rw [hwq]; linarith) b ε he
      · ext p
        constructor
        · rintro ⟨hscale,hshape⟩
          refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
          · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
          · simp [floor_code hshape]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, by linarith [sq_nonneg (r 2)]⟩
      · intro r ha hv b β
        exact ⟨ha,by linarith [sq_nonneg (r 1)]⟩

private theorem held_nu_half_student {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (q : ℝ) (hq : 0 < q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ p.2.2.1 = q} p →
      ∀ b a, 0 < a → ∀ ε, ε^2 = 1 →
        TDist.likelihood (physical w x 0 0) b q a *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  cases n with
  | zero => omega
  | succ n =>
      have H := ae_half_student_chart (d := 3) (e := 1) (by omega : 3+(1+1)<n)
        w hw (D := {p | 0 < p.2.1 ∧ p.2.2.1 = q}) (a := fun r ↦ r 0) (v := fun _ ↦ q)
        (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun _ ↦ q)) (α := (fun p ↦ p 2))
        (analytic_coordinate 0) (analytic_coordinate 1)
        (fun _ ↦ analyticAt_const) (analytic_coordinate 2)
        (analytic_coordinate 0) (fun _ ↦ analyticAt_const) ?_ ?_
      · filter_upwards [H] with x hx hd p hp b a ha ε he
        exact hx hd p hp (fun _ ↦ a) ha hq b ε he
      · ext p
        constructor
        · rintro ⟨hscale,h_2⟩
          refine ⟨![p.1,p.2.1,p.2.2.2], ?_, ?_⟩
          · simp [hscale, hq]
          · simp [← h_2]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, rfl⟩
      · intro r ha hv b β
        exact ⟨ha,rfl⟩

private theorem held_omega_half_student {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (s : ℝ) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s} p →
      ∀ b v, 1 ≤ v → ∀ ε, ε^2 = 1 →
        TDist.likelihood (physical w x 0 0) b v s *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  cases n with
  | zero => omega
  | succ n =>
      have H := ae_half_student_chart (d := 3) (e := 1) (by omega : 3+(1+1)<n)
        w hw (D := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s}) (a := fun _ ↦ s) (v := fun r ↦ 1 + (r 0)^2)
        (m := (fun p ↦ p 0)) (s := (fun _ ↦ s)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun p ↦ p 2))
        (analytic_coordinate 0) (fun _ ↦ analyticAt_const)
        (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (analytic_coordinate 2)
        (fun _ ↦ analyticAt_const) (fun r ↦ analyticAt_const.add ((analytic_coordinate 0 r).pow 2)) ?_ ?_
      · filter_upwards [H] with x hx hd p hp b v hv ε he
        have hwq : 1 + (sqrt (v-1))^2 = v := floor_code hv
        simpa [hwq] using hx hd p hp (fun _ ↦ sqrt (v-1)) hs
          (by rw [hwq]; linarith) b ε he
      · ext p
        constructor
        · rintro ⟨hscale,hshape,h_1⟩
          refine ⟨![p.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
          · simp [hs, floor_code hshape, show 0 < p.2.2.1 from by linarith]
          · simp [← h_1, floor_code hshape]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩
      · intro r ha hv b β
        exact ⟨ha,by linarith [sq_nonneg (r 0)],rfl⟩

private theorem all_free_half_normal {n : ℕ} (hn : 9 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1} p →
      ∀ b a, 0 < a → ∀ ε, ε^2 = 1 →
        (∏ i, TDist.normalDensity b a (physical w x 0 0 i)) *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  cases n with
  | zero => omega
  | succ n =>
      have H := ae_half_normal_chart (d := 4) (e := 1) (by omega : 4+(1+1)<n)
        w hw (D := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1}) (a := fun r ↦ r 0)
        (m := (fun p ↦ p 0)) (s := (fun p ↦ p 1)) (q := (fun p ↦ 1 + (p 2)^2)) (α := (fun p ↦ p 3))
        (analytic_coordinate 0) (analytic_coordinate 1)
        (fun p ↦ analyticAt_const.add ((analytic_coordinate 2 p).pow 2)) (analytic_coordinate 3)
        (analytic_coordinate 0) ?_ ?_
      · filter_upwards [H] with x hx hd p hp b a ha ε he
        exact hx hd p hp (fun _ ↦ a) ha b ε he
      · ext p
        constructor
        · rintro ⟨hscale,hshape⟩
          refine ⟨![p.1,p.2.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
          · simp [hscale, floor_code hshape, show 0 < p.2.2.1 from by linarith]
          · simp [floor_code hshape]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, by linarith [sq_nonneg (r 2)]⟩
      · intro r ha b v β hv
        exact ⟨ha,hv⟩

private theorem held_omega_half_normal {n : ℕ} (hn : 7 ≤ n)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (s : ℝ) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, Maximizer (physical w x 0 0) {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s} p →
      ∀ b, ∀ ε, ε^2 = 1 →
        (∏ i, TDist.normalDensity b s (physical w x 0 0 i)) *
          orientedWeight (physical w x 0 0) b ε 2 < fitValue (physical w x 0 0) p := by
  cases n with
  | zero => omega
  | succ n =>
      have H := ae_half_normal_chart (d := 3) (e := 0) (by omega : 3+(0+1)<n)
        w hw (D := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.1 = s}) (a := fun _ ↦ s)
        (m := (fun p ↦ p 0)) (s := (fun _ ↦ s)) (q := (fun p ↦ 1 + (p 1)^2)) (α := (fun p ↦ p 2))
        (analytic_coordinate 0) (fun _ ↦ analyticAt_const)
        (fun p ↦ analyticAt_const.add ((analytic_coordinate 1 p).pow 2)) (analytic_coordinate 2)
        (fun _ ↦ analyticAt_const) ?_ ?_
      · filter_upwards [H] with x hx hd p hp b ε he
        exact hx hd p hp (fun _ ↦ 0) hs b ε he
      · ext p
        constructor
        · rintro ⟨hscale,hshape,h_1⟩
          refine ⟨![p.1,sqrt (p.2.2.1-1),p.2.2.2], ?_, ?_⟩
          · simp [hs, floor_code hshape, show 0 < p.2.2.1 from by linarith]
          · simp [← h_1, floor_code hshape]
        · rintro ⟨r,⟨hsA,hqA⟩,rfl⟩
          exact ⟨hsA, by linarith [sq_nonneg (r 1)], rfl⟩
      · intro r ha b v β hv
        exact ⟨ha,hv,rfl⟩

private theorem zero_slant_fixed_df_nuisance {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N)
    (ν : ℝ) (hν : 1 ≤ ν) (hMass : ∀ b, 2 * TDist.multiplicity x b < N) :
    ∃! p : ℝ × ℝ, 0 < p.2 ∧
      IsMaxOn (fun r : ℝ × ℝ ↦ likelihood x r.1 ν 0 r.2) (univ ×ˢ Ioi 0) p := by
  have hv : 0 < ν := zero_lt_one.trans_le hν
  let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
  let L (p : ℝ × ℝ) := TDist.logLik x p.1 ν p.2
  have heq (p : ℝ × ℝ) : likelihood x p.1 ν 0 p.2 = exp (L p) :=
    zero_slant_likelihood_eq x _ _ hv
  have hm (p : ℝ × ℝ) : IsMaxOn (fun p : ℝ × ℝ ↦ likelihood x p.1 ν 0 p.2) D p ↔
      IsMaxOn L D p := by
    refine ⟨fun h r hr ↦ Real.exp_le_exp.mp ?_, fun h r hr ↦ ?_⟩
    · rw [← heq, ← heq]
      exact h hr
    · change likelihood x r.1 ν 0 r.2 ≤ likelihood x p.1 ν 0 p.2
      rw [heq,heq]
      exact Real.exp_le_exp.mpr (h hr)
  change ∃! p : ℝ × ℝ, 0 < p.2 ∧
    IsMaxOn (fun r : ℝ × ℝ ↦ likelihood x r.1 ν 0 r.2) D p
  simp only [hm]
  rcases hν.eq_or_lt with h | h
  · subst ν
    obtain ⟨p,⟨hp,hmax⟩,hu⟩ := (StudentCauchy.lst_df_one_unique_iff x hN).2 hMass
    exact ⟨p,⟨hp.2,hmax⟩,fun r hr ↦ hu r ⟨⟨mem_univ _,hr.1⟩,hr.2⟩⟩
  · have hE (b : ℝ) : 0 < TDist.exponent x b ν := by
      have hh : (2 : ℝ) * TDist.multiplicity x b < (N : ℝ) := by exact_mod_cast hMass b
      unfold TDist.exponent
      have he := mul_le_mul_of_nonneg_right hν (show 0 ≤ (N : ℝ) - TDist.multiplicity x b by linarith)
      linarith
    obtain ⟨p,hp,hmax⟩ := (Student2LocationScaleHeldDf.lst_held_df_decision x hN hv).2 (Or.inl hE)
    have hmax' : IsMaxOn L D p := fun r hr ↦ Real.exp_le_exp.mp (hmax hr)
    exact ⟨p,⟨hp.2,hmax'⟩,fun r hr ↦
      StudentGeodesic.lst_held_df_unique x hN h hr.1 hp.2 hr.2 hmax'⟩

private theorem paired_held_location_argmax {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N) (m : ℝ)
    (e : Equiv.Perm (Fin N)) (he : ∀ i, x (e i) - m = -(x i - m))
    (a q α : ℝ) (ha : 0 < a) (hq : 1 ≤ q) :
    Maximizer x (freeSlantDomain (some m) none none) (m,a,q,α) ↔
      α = 0 ∧ IsMaxOn (fun r : ℝ × ℝ ↦ TDist.likelihood x m r.2 r.1)
        (Ioi 0 ×ˢ Ici 1) (a,q) := by
  have hq0 := zero_lt_one.trans_le hq
  constructor
  · intro hp
    have hpq : (m,a,q,α) ∈ freeSlantDomain (some m) (some q) none := by
      simp [freeSlantDomain, locations, shapes, scales, ha]
    have hmax : IsMaxOn (fitValue x) (freeSlantDomain (some m) (some q) none) (m,a,q,α) := by
      intro r hr
      have hq' : r.2.2.1 = q := by simpa [shapes] using hr.2.2.2
      exact hp.2 ⟨hr.1,hr.2.1,hr.2.2.1,by change 1 ≤ r.2.2.1; rwa [hq']⟩
    have hExp := ((held_df_location_decision x hN m hq0).1.mp ⟨_,hpq,hmax⟩).1
    obtain ⟨s,hs,honly⟩ := paired_held_df_location_unique x hN m e he hq0 hExp
    have hp2 : IsMaxOn (fun r : ℝ × ℝ ↦ likelihood x m q r.1 r.2)
        (univ ×ˢ Ioi 0) (α,a) := by
      intro z hz
      exact @hmax (m,z.2,q,z.1) ⟨by simp [locations],hz.2,by simp [scales],by simp [shapes]⟩
    have hzero : α = 0 := congrArg Prod.fst ((honly (α,a)).1 ⟨⟨mem_univ _,ha⟩,hp2⟩)
    refine ⟨hzero,?_⟩
    intro r hr
    have H := @hp.2 (m,r.1,r.2,0) ⟨by simp [locations],hr.1,by simp [scales],hr.2⟩
    change likelihood x m r.2 0 r.1 ≤ likelihood x m q α a at H
    rwa [hzero, zero_slant_likelihood_eq _ _ _ (zero_lt_one.trans_le hr.2),
      zero_slant_likelihood_eq _ _ _ hq0] at H
  · rintro ⟨rfl,hm⟩
    refine ⟨by simp [freeSlantDomain, locations, scales, shapes, ha,hq], ?_⟩
    rintro ⟨b,s,v,β⟩ hb
    have hb0 : b = m := by simpa [freeSlantDomain, locations, scales, shapes] using hb.1
    subst b
    have hv : 1 ≤ v := hb.2.2.2
    change likelihood x m v β s ≤ likelihood x m q 0 a
    rw [zero_slant_likelihood_eq _ _ _ hq0]
    exact (paired_likelihood_le_student x m e he (zero_lt_one.trans_le hv) β).trans
      (@hm (s,v) ⟨hb.2.1,hv⟩)

private theorem cdf_lt_one_fitted {q : ℝ} (hq : 1 ≤ q) (x : ℝ) : studentCDF q x < 1 := by
  rw [cdf_reflection_fitted hq]
  linarith [cdf_pos (zero_lt_one.trans_le hq) (-x)]

private theorem student_peak_le_normal {q : ℝ} (hq : 0 < q) :
    TDist.logNormalizer q ≤ -(log (2*π) / 2) := by
  let t := q/2
  have ht : 0 < t := by dsimp [t]; positivity
  have hG := convexOn_log_Gamma.2 (show t ∈ Ioi 0 from ht)
    (show t+1 ∈ Ioi 0 from add_pos ht one_pos)
    (show 0 ≤ (1:ℝ)/2 by norm_num) (show 0 ≤ (1:ℝ)/2 by norm_num)
    (show (1:ℝ)/2+(1:ℝ)/2 = 1 by norm_num)
  simp only [Function.comp_apply, smul_eq_mul] at hG
  rw [show 1/2*t + 1/2*(t+1) = t+1/2 by ring, Gamma_add_one ht.ne',
    log_mul ht.ne' (Gamma_pos_of_pos ht).ne'] at hG
  unfold TDist.logNormalizer
  rw [show (q+1)/2 = t+1/2 by dsimp [t]; ring, log_mul hq.ne' pi_pos.ne',
    log_mul (by norm_num : (2:ℝ) ≠ 0) pi_pos.ne']
  have hl : log t = log q - log 2 := log_div hq.ne' (by norm_num)
  linarith

private theorem no_constant_held_scale {N : ℕ} (x : Fin N → ℝ) (hn : 0 < N)
    (b s : ℝ) (hs : 0 < s) (hc : ∀ i, x i = b) :
    ¬ ∃ p, Maximizer x (freeSlantDomain none none (some s)) p := by
  rintro ⟨⟨m,a,q,α⟩,hp⟩
  have ha : a = s := by simpa [scales] using hp.1.2.2.1
  subst a
  have hq : 1 ≤ q := hp.1.2.2.2
  have hq0 := zero_lt_one.trans_le hq
  have hbound := reached_half_normal_le x hp b 1 (by norm_num) hs
    (fun m v β hv ↦ by simp [freeSlantDomain, locations, scales, shapes, hs,hv])
  have hC : Compatible x b 1 := fun i ↦ Or.inl (hc i)
  have hhalf := halfHeight_compatible x (TDist.normalDensity · s) b 1 hC
  unfold halfHeight at hhalf
  rw [hhalf] at hbound
  apply hbound.not_gt
  rw [fitValue, skew_likelihood_spatial_product _ _ _ hq0]
  apply Finset.prod_lt_prod_of_nonempty₀
  · exact fun i _ ↦ exp_pos _
  · intro i _
    rw [hc i]
    let z := α*(b-m)*sqrt ((q+1)/(q*s^2+(b-m)^2))
    have hF : 0 < 2*studentCDF (q+1) z := mul_pos two_pos (cdf_pos (by positivity) _)
    have hF' : 2*studentCDF (q+1) z < 2 := by
      have hh := cdf_lt_one_fitted (show 1 ≤ q+1 by linarith) z
      linarith
    have hD : TDist.density m q s b ≤ TDist.normalDensity b s b := by
      unfold TDist.density TDist.normalDensity
      apply exp_le_exp.mpr
      have h1 : 0 ≤ log (1+(b-m)^2/(q*s^2)) := log_nonneg (le_add_of_nonneg_right (by positivity))
      have h2 := mul_nonneg (show 0 ≤ (q+1)/2 by positivity) h1
      simp only [sub_self, zero_pow (by decide : 2 ≠ 0), zero_div, sub_zero]
      linarith [student_peak_le_normal hq0]
    unfold spatialLogDensity
    change exp (log (TDist.density m q s b) + log (2 * studentCDF (q+1) z)) < _
    have hpos : 0 < TDist.density m q s b := exp_pos _
    rw [exp_add, exp_log hpos, exp_log hF]
    calc
      _ < TDist.density m q s b * 2 := mul_lt_mul_of_pos_left hF' hpos
      _ ≤ _ := by simpa [mul_comm] using mul_le_mul_of_nonneg_right hD zero_le_two
  · exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩

private theorem balanced_zero_slant {N : ℕ} (x : Fin N → ℝ) (hn : 0 < N)
    {a b : ℝ} (hab : a < b) (ha : 2 * TDist.multiplicity x a = N)
    (hx : ∀ i, x i = a ∨ x i = b) (p : ℝ × ℝ) :
    (p ∈ Cauchy.domain ∧ IsMaxOn (fun q : ℝ × ℝ ↦ likelihood x q.1 1 0 q.2)
      Cauchy.domain p) ↔
      a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧ p.2^2 = (p.1-a)*(b-p.1) := by
  have heq (r : ℝ × ℝ) : likelihood x r.1 1 0 r.2 = exp (TDist.logLik x r.1 1 r.2) :=
    zero_slant_likelihood_eq x _ _ zero_lt_one
  have hM : IsMaxOn (fun q : ℝ × ℝ ↦ likelihood x q.1 1 0 q.2) Cauchy.domain p ↔
      IsMaxOn (fun q : ℝ × ℝ ↦ TDist.logLik x q.1 1 q.2) Cauchy.domain p := by
    refine ⟨fun h r hr ↦ exp_le_exp.mp ?_, fun h r hr ↦ ?_⟩
    · rw [← heq,← heq]
      exact h hr
    · change likelihood x r.1 1 0 r.2 ≤ likelihood x p.1 1 0 p.2
      rw [heq,heq]
      exact exp_le_exp.mpr (h hr)
  rw [hM]
  exact StudentCauchy.lst_df_one_balanced_argmax x hn hab ha hx p

private theorem attained_unique_of_pairwise {a : Type*} {M : a → Prop}
    (h : ∀ p q, M p → M q → p = q) (hex : ∃ p, M p) : ∃! p, M p := by
  obtain ⟨p,hp⟩ := hex
  exact ⟨p,hp,fun q hq ↦ h q p hq hp⟩

private theorem strict_exponent_iff {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N)
    (m α : ℝ) {q : ℝ} (hq : 0 < q) :
    (∃ a ∈ Ioi 0, IsMaxOn (likelihood x m q α) (Ioi 0) a) ↔ 0 < TDist.exponent x m q := by
  constructor
  · rintro ⟨a,ha,hmax⟩
    rcases (held_slant_df_location_criterion x hN m α hq).1 ⟨a,ha,hmax⟩ with h | ⟨he,_⟩
    · exact h
    · have hs := held_location_critical_strict_scale x hN m α hq he
      have ha' : 0 < a := ha
      have hh : a/2 ∈ Ioi (0 : ℝ) := by change 0 < a/2; positivity
      exact False.elim ((hs hh ha (by linarith)).not_ge (hmax hh))
  · exact fun h ↦ (held_slant_df_location_criterion x hN m α hq).2 (Or.inl h)

private theorem critical_strict_height {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N)
    (m α : ℝ) {q : ℝ} (hq : 0 < q) (he : TDist.exponent x m q = 0) {s : ℝ} (hs : 0 < s) :
    likelihood x m q α s < collapseTrace x m q α := by
  let t := s/2
  have ht : 0 < t := by dsimp [t]; positivity
  have hlt : t < s := by dsimp [t]; linarith
  have B := held_location_critical_strict_scale x hN m α hq he
  have hbt : likelihood x m q α s < likelihood x m q α t := B ht hs hlt
  apply hbt.trans_le
  apply ge_of_tendsto (skew_critical_path x m α hq he).1
  have hI : ∀ᶠ u : ℝ in 𝓝[>] 0, u < t :=
    (show ∀ᶠ u in 𝓝 (0 : ℝ), u < t from Iio_mem_nhds ht).filter_mono nhdsWithin_le_nhds
  filter_upwards [hI, self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with u hu hu0
  exact (B hu0 ht hu).le

/-- The held-location, held-slant, held-df finite maximizer exists exactly
at positive exponent. Every attaining chart with at least three free
levels has almost everywhere one maximizing scale. -/
theorem held_alpha_nu_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m α q : ℝ) (hq : 0 < q) (k : ℕ) :
    let X := fun x ↦ physical w x k m
    let M := fun x a ↦ 0 < a ∧ IsMaxOn (likelihood (X x) m q α) (Ioi 0) a
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x,
      (∃ a, M x a) ↔ 0 < TDist.exponent (X x) m q) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∃ a, M x a) → ∃! a, M x a) ∧
    (let A : ℝ := 2^20
    let R : ℝ := 2^50000
    ∃ D ∈ Ioo (1024*A) ((2:ℝ)^150*A), ∃ u v : ℝ,
      0 < u ∧ u < 8*A ∧ 8*A < v ∧
      IsMaxOn (StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 1 A) (Ioi 0) u ∧
      IsMaxOn (StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 1 A) (Ioi 0) v) ∧
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x,
      TDist.exponent (X x) m q = 0 →
      ∀ a > 0, likelihood (X x) m q α a < collapseTrace (X x) m q α) := by
  dsimp only
  refine ⟨fun hN x ↦ strict_exponent_iff _ hN m α hq, (fun hn ↦ ?_), Student2SkewWitness.skew_cauchy_large_slant_scale_crossing,
    (fun hN x he _ ha ↦ critical_strict_height _ hN m α hq he ha)⟩
  filter_upwards [held_alpha_nu_xi_finite hn w hw α q m hq k] with x hx he
  apply attained_unique_of_pairwise _ he
  intro a b ha hb
  have lift (s : ℝ) (hs : 0 < s ∧
      IsMaxOn (likelihood (physical w x k m) m q α) (Ioi 0) s) :
      Maximizer (physical w x k m) {p | 0 < p.2.1 ∧ p.1 = m ∧ p.2.2.1 = q ∧ p.2.2.2 = α}
        (m,s,q,α) := by
    refine ⟨⟨hs.1,rfl,rfl,rfl⟩, ?_⟩
    rintro ⟨b,t,v,β⟩ ⟨ht,rfl,rfl,rfl⟩
    exact hs.2 ht
  exact congrArg (fun p : Coefficients ↦ p.2.1) (hx _ _ (lift a ha) (lift b hb))

private theorem mixed_oriented_zero {N : ℕ} {x : Fin N → ℝ} {m ε c : ℝ}
    (hε : ε^2 = 1) (hpos : ∃ i, m < x i) (hneg : ∃ i, x i < m) :
    orientedWeight x m ε c = 0 := by
  have he : ε = 1 ∨ ε = -1 := by
    have h : (ε-1)*(ε+1) = 0 := by nlinarith
    rcases mul_eq_zero.mp h with h | h
    · left; linarith
    · right; linarith
  unfold orientedWeight
  rcases he with rfl | rfl
  · obtain ⟨i,hi⟩ := hneg
    apply Finset.prod_eq_zero (Finset.mem_univ i)
    simp [hi.ne, hi.le]
  · obtain ⟨i,hi⟩ := hpos
    apply Finset.prod_eq_zero (Finset.mem_univ i)
    simp [hi.ne', hi.le]

private theorem held_df_location_faces_strict {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N)
    (m : ℝ) {q : ℝ} (hq : 0 < q) {p : Coefficients}
    (hp : Maximizer x (freeSlantDomain (some m) (some q) none) p) :
    ∀ z ∈ freeSlantFaces x (some m) (some q) none, z < fitValue x p := by
  have ⟨hE,hpos,hneg⟩ := (held_df_location_decision x hN m hq).1.mp ⟨p,hp.1,hp.2⟩
  have hpq : p.2.2.1 = q := by simpa [freeSlantDomain, locations, scales, shapes] using hp.1.2.2.2
  have hL : 0 < fitValue x p := by
    rw [fitValue, skew_likelihood_spatial_product _ _ _ (by rw [hpq]; exact hq)]
    exact Finset.prod_pos fun _ _ ↦ exp_pos _
  intro z hz
  have hz0 : z = 0 := by
    unfold freeSlantFaces at hz
    rcases hz with h | h | h | h | h | h
    · exact h
    · simp at h
    · obtain ⟨b,hb,a,_,v,_,ε,_,hε,rfl⟩ := h
      have hb' : b = m := by simpa [locations] using hb
      subst b
      rw [mixed_oriented_zero hε hpos hneg, mul_zero]
    · simp at h
    · obtain ⟨_,b,hb,β,d,hd,heq,_⟩ := h
      have hb' : b = m := by simpa [locations] using hb
      subst b
      exact False.elim (hE.ne' (by simpa using heq))
    · obtain ⟨_,b,hb,ε,heq,hε,_⟩ := h
      have hb' : b = m := by simpa [locations] using hb
      subst b
      exact False.elim (hE.ne' (by simpa using heq))
  simpa [hz0] using hL

/-- The held-df and held-location decision and the almost-everywhere
uniqueness of the attaining fit on charts with five free levels. -/
theorem held_nu_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m q : ℝ) (hq : 0 < q) (k : ℕ) :
    let X := fun x ↦ physical w x k m
    let D := freeSlantDomain (some m) (some q) none
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x,
      (∃ p, Maximizer (X x) D p) ↔ 0 < TDist.exponent (X x) m q ∧
        (∃ i, m < X x i) ∧ (∃ i, X x i < m)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
    (∀ {N : ℕ} (x : Fin N → ℝ) (_hn : 0 < N) (μ : ℝ)
    (σ : Equiv.Perm (Fin N)) (_hpair : ∀ i, x (σ i) - μ = -(x i-μ))
    {ν : ℝ} (_hν : 0 < ν) (_he : 0 < TDist.exponent x μ ν),
    ∃ s > 0, ∀ p : ℝ × ℝ,
      (p ∈ univ ×ˢ Ioi 0 ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ likelihood x μ ν q.1 q.2) (univ ×ˢ Ioi 0) p) ↔
      p = (0,s)) ∧
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x p,
      Maximizer (X x) D p →
      ∀ z ∈ freeSlantFaces (X x) (some m) (some q) none, z < fitValue (X x) p) := by
  dsimp only
  refine ⟨fun hN x ↦ (held_df_location_decision (physical w x k m) hN m hq).1, (fun hn ↦ ?_), (fun {N} x hn μ σ hpair {ν} hν he ↦
      StudentSkew.paired_held_df_location_unique x hn μ σ hpair hν he),
    (fun hN x _ hp ↦ held_df_location_faces_strict (physical w x k m) hN m hq hp)⟩
  filter_upwards [held_nu_xi_finite hn w hw q m hq k] with x hx he
  apply attained_unique_of_pairwise _ he
  simpa [freeSlantDomain, locations, scales, shapes, and_comm, and_left_comm, and_assoc] using hx

/-- The exact attainment criterion and almost-everywhere uniqueness
of an attaining skew-Student fit on the all free chart. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := {p : Coefficients | 0 < p.2.1 ∧ 1 ≤ p.2.2.1}
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      (∀ b, 2 * TDist.multiplicity (X x) b ≤ N) ∧ ∃ p ∈ D,
        ((1 < p.2.2.1 ∧ fderiv ℝ (fun q ↦ log (fitValue (X x) q)) p = 0) ∨
          (p.2.2.1 = 1 ∧ ∀ b a β, 0 < a → likelihood (X x) b 1 β a ≤ fitValue (X x) p)) ∧ sSup (fittedFaces (X x)) ≤ fitValue (X x) p) ∧
    (9 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → Function.Injective x →
        ∀ z ∈ fittedFaces (X x), z < fitValue (X x) p) ∧
    (let D := Student2Skew.freeSlantDomain none none none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.reflectedSample ((2:ℝ)^128))
      p.1 p.2.2.1 p.2.2.2 p.2.1
    ∃ m s q α : ℝ, (m,s,q,α) ∈ D ∧ (m ≠ 0 ∨ α ≠ 0) ∧
      IsMaxOn L D (m,s,q,α) ∧ IsMaxOn L D (-m,s,q,-α)) ∧
    (0 < N → ∀ x, ¬ BddAbove
      ((fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood (X x) p.1 p.2.1 p.2.2.1 p.2.2.2) ''
        {p | 0 < p.2.1 ∧ 0 < p.2.2.2})) := by
  dsimp only
  refine ⟨(fun hN x ↦ (fitted_all_free_decision (physical w x 0 0) hN).2.1), (fun hn ↦ ?_), Student2SkewWitness.skew_fitted_reflected_maxima le_rfl none (Or.inl rfl),
    (fun hn x ↦ unrestricted_unbounded (physical w x 0 0) hn)⟩
  filter_upwards [all_free_finite hn w hw, all_free_normal hn w hw,
    all_free_moving_collapse hn w hw, all_free_half_student hn w hw,
    all_free_half_normal hn w hw] with x hx hnrm hcrit ht hg
  refine ⟨attained_unique_of_pairwise hx, ?_⟩
  intro p hp hd z hz
  unfold fittedFaces at hz
  rcases hz with h | h | h | h | h
  · obtain ⟨b,s,β,hs,rfl⟩ := h
    exact hnrm p hp (b,s,β) hs
  · obtain ⟨b,s,q,ε,hs,hq,hε,rfl⟩ := h
    exact ht hd p hp b s q hs hq ε hε
  · obtain ⟨b,s,ε,hs,hε,rfl⟩ := h
    exact hg hd p hp b s hs ε hε
  · obtain ⟨b,β,t,he,rfl⟩ := h
    obtain ⟨u,hu,h⟩ := hcrit hd p hp b he
    exact (h β t (mem_univ _)).trans_lt hu
  · obtain ⟨b,ε,he,hε,rfl⟩ := h
    obtain ⟨u,hu,h⟩ := hcrit hd p hp b he
    exact (oriented_collapse_le _ b zero_lt_one hε (fun β t ↦ h β t (mem_univ _))).trans_lt hu

/-- The exact attainment criterion and almost-everywhere uniqueness
of an attaining skew-Student fit on the nu chart. -/
theorem held_nu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (q : ℝ) (hq : 0 < q) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := freeSlantDomain none (some q) none
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      (∀ b, 0 ≤ TDist.exponent (X x) b q) ∧ ∃ p ∈ D,
        freeSlantCandidate (X x) none (some q) none p ∧ sSup (freeSlantFaces (X x) none (some q) none) ≤ fitValue (X x) p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → Function.Injective x →
        ∀ z ∈ freeSlantFaces (X x) none (some q) none, z < fitValue (X x) p) ∧
    (let D := Student2Skew.freeSlantDomain none (some 1) none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.reflectedSample ((2:ℝ)^128))
      p.1 p.2.2.1 p.2.2.2 p.2.1
    ∃ m s α : ℝ, 0 < s ∧ (m ≠ 0 ∨ α ≠ 0) ∧
      IsMaxOn L D (m,s,1,α) ∧ IsMaxOn L D (-m,s,1,-α)) := by
  dsimp only
  refine ⟨(fun hN x ↦ ?_), (fun hn ↦ ?_),
    Student2SkewWitness.skew_held_df_one_reflected_maxima (by norm_num)⟩
  · have H := (held_df_decision (physical w x 0 0) hN hq).2.1
    change (∃ p, Maximizer (physical w x 0 0) (freeSlantDomain none (some q) none) p) ↔ _ at H
    simpa [locations, fitValue] using H
  · filter_upwards [held_nu_finite hn w hw q hq, held_nu_moving_collapse hn w hw q hq,
      held_nu_half_student hn w hw q hq] with x hx hcrit ht
    constructor
    · intro he
      apply attained_unique_of_pairwise _ he
      simpa [freeSlantDomain, locations, shapes, scales, and_comm, and_left_comm] using hx
    · intro p hp hd z hz
      let X := physical w x 0 0
      have hp' : Maximizer X {r | 0 < r.2.1 ∧ r.2.2.1 = q} p := by
        simpa [freeSlantDomain, locations, shapes, scales, and_comm, and_left_comm] using hp
      unfold freeSlantFaces at hz
      rcases hz with h | h | h | h | h | h
      · rw [h]
        exact fit_pos (p := p) (by rw [hp'.1.2]; exact hq)
      · simp at h
      · obtain ⟨b,_,a,_,v,hv,ε,ha,hε,rfl⟩ := h
        have he : v = q := by simpa [shapes] using hv
        subst v
        exact ht hd p hp' b a ha ε hε
      · simp at h
      · obtain ⟨_,b,_,β,t,_,he,rfl⟩ := h
        obtain ⟨u,hu,h⟩ := hcrit hd p hp' b he
        exact (h β t (mem_univ _)).trans_lt hu
      · obtain ⟨_,b,_,ε,he,hε,rfl⟩ := h
        obtain ⟨u,hu,h⟩ := hcrit hd p hp' b he
        exact (oriented_collapse_le X b hq hε (fun β t ↦ h β t (mem_univ _))).trans_lt hu

/-- The exact attainment criterion and almost-everywhere uniqueness
of an attaining skew-Student fit on the omega chart. -/
theorem held_omega {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (s : ℝ) (hs : 0 < s) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := freeSlantDomain none none (some s)
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      ∃ p ∈ D, freeSlantCandidate (X x) none none (some s) p ∧ sSup (freeSlantFaces (X x) none none (some s)) ≤ fitValue (X x) p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → Function.Injective x →
        ∀ z ∈ freeSlantFaces (X x) none none (some s), z < fitValue (X x) p) ∧
    (let D := Student2Skew.freeSlantDomain none none (some (sqrt 5/2))
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.reflectedSample ((2:ℝ)^128))
      p.1 p.2.2.1 p.2.2.2 p.2.1
    ∃ m s q α : ℝ, (m,s,q,α) ∈ D ∧ (m ≠ 0 ∨ α ≠ 0) ∧
      IsMaxOn L D (m,s,q,α) ∧ IsMaxOn L D (-m,s,q,-α)) ∧
    (0 < N → ∀ x b, (∀ i, X x i = b) → ¬ ∃ p, Maximizer (X x) D p) := by
  dsimp only
  refine ⟨(fun hN x ↦ (held_scale_decision (physical w x 0 0) hN hs).2.1), (fun hn ↦ ?_), Student2SkewWitness.skew_fitted_reflected_maxima le_rfl _ (Or.inr rfl),
    (fun hn x b hc ↦ no_constant_held_scale (physical w x 0 0) hn b s hs hc)⟩
  filter_upwards [held_omega_finite hn w hw s hs, held_omega_normal hn w hw s hs,
    held_omega_half_student hn w hw s hs, held_omega_half_normal hn w hw s hs]
    with x hx hnrm ht hg
  constructor
  · intro he
    apply attained_unique_of_pairwise _ he
    simpa [freeSlantDomain, locations, shapes, scales, and_comm, and_left_comm] using hx
  · intro p hp hd z hz
    let X := physical w x 0 0
    have hp' : Maximizer X {r | 0 < r.2.1 ∧ 1 ≤ r.2.2.1 ∧ r.2.1 = s} p := by
      simpa [freeSlantDomain, locations, shapes, scales, and_comm, and_left_comm] using hp
    unfold freeSlantFaces at hz
    rcases hz with h | h | h | h | h | h
    · rw [h]
      exact fit_pos (zero_lt_one.trans_le hp'.1.2.1)
    · obtain ⟨_,b,_,a,ha,β,hap,rfl⟩ := h
      exact hnrm p hp' (b,a,β) ⟨hap,by simpa [scales] using ha⟩
    · obtain ⟨b,_,a,ha,v,hv,ε,_,hε,rfl⟩ := h
      have he : a = s := by simpa [scales] using ha
      subst a
      exact ht hd p hp' b v hv ε hε
    · obtain ⟨_,b,_,a,ha,ε,_,hε,rfl⟩ := h
      have he : a = s := by simpa [scales] using ha
      subst a
      exact hg hd p hp' b ε hε
    · simp at h
    · simp at h

private theorem free_shape_held_location_mixed {N : ℕ} (x : Fin N → ℝ)
    (hN : 0 < N) (m : ℝ) {p : Coefficients}
    (hp : Maximizer x (freeSlantDomain (some m) none none) p) :
    (∃ i, m < x i) ∧ (∃ i, x i < m) := by
  let q := p.2.2.1
  have hq : 1 ≤ q := hp.1.2.2.2
  have hp' : p ∈ freeSlantDomain (some m) (some q) none :=
    ⟨hp.1.1,hp.1.2.1,hp.1.2.2.1,by simp [q, shapes]⟩
  have hm : IsMaxOn (fitValue x) (freeSlantDomain (some m) (some q) none) p := by
    intro r hr
    have he : r.2.2.1 = q := by simpa [shapes] using hr.2.2.2
    apply hp.2
    exact ⟨hr.1,hr.2.1,hr.2.2.1,by change 1 ≤ r.2.2.1; rwa [he]⟩
  exact ((held_df_location_decision x hN m (zero_lt_one.trans_le hq)).1.mp
    ⟨p,hp',hm⟩).2

/-- The exact attainment criterion and almost-everywhere uniqueness
of an attaining skew-Student fit on the xi chart. -/
theorem held_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) (k : ℕ) :
    let N := Fintype.card (Σ i, Fin (w i)) + k
    let X := fun x ↦ physical w x k m
    let D := freeSlantDomain (some m) none none
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      (0 ≤ TDist.exponent (X x) m 1) ∧ ∃ p ∈ D,
        freeSlantCandidate (X x) (some m) none none p ∧ sSup (freeSlantFaces (X x) (some m) none none) ≤ fitValue (X x) p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → (∀ i, x i ≠ m) →
        ∀ z ∈ freeSlantFaces (X x) (some m) none none, z < fitValue (X x) p) ∧
    (0 < N → ∀ x p, Maximizer (X x) D p →
      ((∃ i, m < X x i) ∧ (∃ i, X x i < m)) ∧
      ∀ ε c : ℝ, ε^2 = 1 → orientedWeight (X x) m ε c = 0) ∧
    (0 < N → ∀ x (e : Equiv.Perm (Fin N)), (∀ i, X x (e i)-m = -(X x i-m)) →
      ∀ a q α, 0 < a → 1 ≤ q →
      (Maximizer (X x) D (m,a,q,α) ↔
        α = 0 ∧ IsMaxOn (fun r : ℝ × ℝ ↦ TDist.likelihood (X x) m r.2 r.1)
          (Ioi 0 ×ˢ Ici 1) (a,q))) := by
  dsimp only
  refine ⟨(fun hN x ↦ (held_location_decision (physical w x k m) hN m).2.1), (fun hn ↦ ?_), ?_,
    (fun hN x e he a q α ha hq ↦ paired_held_location_argmax
      (physical w x k m) hN m e he a q α ha hq)⟩
  · filter_upwards [held_xi_finite hn w hw m k, held_xi_normal hn w hw m k,
      held_xi_trace hn w hw m k] with x hx hnrm hcrit
    constructor
    · intro he
      apply attained_unique_of_pairwise _ he
      simpa [freeSlantDomain, locations, shapes, scales, and_comm, and_left_comm] using hx
    · intro p hp hnon v hv
      let X := physical w x k m
      have hp' : Maximizer X {r | 0 < r.2.1 ∧ 1 ≤ r.2.2.1 ∧ r.1 = m} p := by
        simpa [freeSlantDomain, locations, shapes, scales, and_comm, and_left_comm, and_assoc]
          using hp
      have hpos : 0 < fitValue X p := fit_pos (zero_lt_one.trans_le hp'.1.2.1)
      have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k :=
        Nat.add_pos_left (AE6Counts.expanded_card_pos hw (by omega)) _
      have hmix := free_shape_held_location_mixed X hN m hp
      unfold freeSlantFaces at hv
      rcases hv with h | h | h | h | h | h
      · simpa [h] using hpos
      · obtain ⟨_,b,hb,a,_,β,ha,rfl⟩ := h
        exact hnrm p hp' (b,a,β) ⟨ha,by simpa [locations] using hb⟩
      · obtain ⟨b,hb,a,_,q,_,ε,_,hε,rfl⟩ := h
        have hb' : b = m := by simpa [locations] using hb
        subst b
        rw [mixed_oriented_zero hε hmix.1 hmix.2, mul_zero]
        exact hpos
      · obtain ⟨_,b,hb,a,_,ε,_,hε,rfl⟩ := h
        have hb' : b = m := by simpa [locations] using hb
        subst b
        rw [mixed_oriented_zero hε hmix.1 hmix.2, mul_zero]
        exact hpos
      · obtain ⟨_,b,hb,β,d,hd,he,rfl⟩ := h
        have hb' : b = m := by simpa [locations] using hb
        have hd' : d = 0 := by simpa using hd
        subst b d
        rw [show (none : Option ℝ).getD 1 = 1 from rfl, critical_zero_displacement]
        exact hcrit hnon he p hp' β
      · obtain ⟨_,b,hb,ε,_,hε,rfl⟩ := h
        have hb' : b = m := by simpa [locations] using hb
        subst b
        rw [mixed_oriented_zero hε hmix.1 hmix.2, mul_zero]
        exact hpos
  · intro hN x p hp
    have hm := free_shape_held_location_mixed (physical w x k m) hN m hp
    exact ⟨hm, fun _ _ he ↦ mixed_oriented_zero he hm.1 hm.2⟩

private def tripleEmbed (α : ℝ) (p : ℝ × ℝ × ℝ) : Coefficients :=
  (p.1,p.2.1,p.2.2,α)

private theorem embed_max {N : ℕ} (x : Fin N → ℝ) (α : ℝ)
    (D : Set (ℝ × ℝ × ℝ)) {p : ℝ × ℝ × ℝ}
    (hp : p ∈ D ∧ IsMaxOn (fun r : ℝ × ℝ × ℝ ↦ likelihood x r.1 r.2.2 α r.2.1) D p) :
    Maximizer x (tripleEmbed α '' D) (tripleEmbed α p) := by
  refine ⟨⟨p,hp.1,rfl⟩, ?_⟩
  rintro _ ⟨r,hr,rfl⟩
  exact hp.2 hr

private theorem tripleEmbed_injective (α : ℝ) : Function.Injective (tripleEmbed α) := by
  intro p r h
  exact Prod.ext (congrArg (fun p : Coefficients ↦ p.1) h)
    (Prod.ext (congrArg (fun p : Coefficients ↦ p.2.1) h)
      (congrArg (fun p : Coefficients ↦ p.2.2.1) h))

/-- This held-slant chart has the exact face criterion and an almost
everywhere unique finite fit whenever the criterion succeeds. -/
theorem held_alpha {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := fixedSlantDomain none none
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ likelihood (X x) p.1 p.2.2 α p.2.1
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    (0 < N → ∀ x, (∃ p, M x p) ↔
      (∀ b, 0 ≤ TDist.exponent (X x) b 1) ∧ ∃ p ∈ D, fixedSlantCandidate (X x) α none none p ∧
        sSup (fixedSlantFaces (X x) α none none) ≤ L x p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, M x p) → ∃! p, M x p) ∧
      ∀ p, M x p → Function.Injective x →
        ∀ z ∈ fixedSlantFaces (X x) α none none, z < L x p) ∧
    (0 < N → ∀ x ν, 1 ≤ ν → (∀ b, 2 * TDist.multiplicity (X x) b < N) →
      ∃! p : ℝ × ℝ, 0 < p.2 ∧
        IsMaxOn (fun r : ℝ × ℝ ↦ likelihood (X x) r.1 ν 0 r.2) (univ ×ˢ Ioi 0) p) := by
  dsimp only
  refine ⟨(fun hN x ↦ by simpa [locations] using (held_alpha_decision (physical w x 0 0) hN α).2.1), (fun hn ↦ ?_),
    (fun hN x ν hν hm ↦ zero_slant_fixed_df_nuisance (physical w x 0 0) hN ν hν hm)⟩
  have hD : tripleEmbed α '' fixedSlantDomain none none =
      {p : Coefficients | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.2.2.2 = α} := by
    ext p
    constructor
    · rintro ⟨r, hr, rfl⟩
      simpa [fixedSlantDomain, locations, shapes, tripleEmbed, and_comm, and_left_comm] using hr
    · rintro ⟨hs,hq',hα⟩
      refine ⟨(p.1,p.2.1,p.2.2.1), ?_, ?_⟩
      · simp [fixedSlantDomain, locations, shapes, hs, hq']
      · change (p.1,p.2.1,p.2.2.1,α) = p
        rw [← hα]
  filter_upwards [held_alpha_finite hn w hw α, held_alpha_normal hn w hw α,
    held_alpha_moving_collapse hn w hw α] with x hx hnrm hcrit
  constructor
  · intro he
    apply attained_unique_of_pairwise _ he
    intro p r hp hr
    apply tripleEmbed_injective α
    rw [← hD] at hx
    exact hx _ _ (embed_max _ _ _ hp) (embed_max _ _ _ hr)
  · intro p hp hd v hv
    let X := physical w x 0 0
    have hp' := embed_max X α _ hp
    rw [hD] at hp'
    change v < fitValue X (tripleEmbed α p)
    unfold fixedSlantFaces at hv
    rcases hv with h | h | h
    · rw [h]
      exact fit_pos (zero_lt_one.trans_le hp'.1.2.1)
    · obtain ⟨_,b,hb,a,ha,rfl⟩ := h
      exact hnrm (tripleEmbed α p) hp' (b,a,α) ⟨ha,rfl⟩
    · obtain ⟨b,_,t,_,he,rfl⟩ := h
      obtain ⟨u,hu,ht⟩ := hcrit hd (tripleEmbed α p) hp' b he
      exact (ht α t rfl).trans_lt hu

/-- This held-slant chart has the exact face criterion and an almost
everywhere unique finite fit whenever the criterion succeeds. -/
theorem held_alpha_nu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α q : ℝ) (hq : 0 < q) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := fixedSlantDomain none (some q)
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ likelihood (X x) p.1 p.2.2 α p.2.1
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    (0 < N → ∀ x, (∃ p, M x p) ↔
      (∀ b, 0 ≤ TDist.exponent (X x) b q) ∧ ∃ p ∈ D, fixedSlantCandidate (X x) α none (some q) p ∧
        sSup (fixedSlantFaces (X x) α none (some q)) ≤ L x p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, M x p) → ∃! p, M x p) ∧
      ∀ p, M x p → Function.Injective x →
        ∀ z ∈ fixedSlantFaces (X x) α none (some q), z < L x p) ∧
    (∀ p : ℝ × ℝ,
        (p ∈ Cauchy.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ likelihood ![-1,1] q.1 1 0 q.2) Cauchy.domain p) ↔
      0 < p.2 ∧ p.1^2+p.2^2 = 1) ∧
    (0 < N → ∀ x a b, a < b → 2 * TDist.multiplicity (X x) a = N →
      (∀ i, X x i = a ∨ X x i = b) → ∀ p : ℝ × ℝ,
      (p ∈ Cauchy.domain ∧ IsMaxOn (fun q : ℝ × ℝ ↦ likelihood (X x) q.1 1 0 q.2)
        Cauchy.domain p) ↔
        a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧ p.2^2 = (p.1-a)*(b-p.1)) := by
  dsimp only
  refine ⟨(fun hN x ↦ by simpa [locations] using (held_alpha_df_decision (physical w x 0 0) hN α hq).2.1), (fun hn ↦ ?_), StudentSkew.skew_cauchy_arc,
    (fun hN x _ _ hab ha hx p ↦ balanced_zero_slant (physical w x 0 0) hN hab ha hx p)⟩
  have hD : tripleEmbed α '' fixedSlantDomain none (some q) =
      {p : Coefficients | 0 < p.2.1 ∧ p.2.2.1 = q ∧ p.2.2.2 = α} := by
    ext p
    constructor
    · rintro ⟨r, hr, rfl⟩
      simpa [fixedSlantDomain, locations, shapes, tripleEmbed, and_comm, and_left_comm] using hr
    · rintro ⟨hs,hq',hα⟩
      refine ⟨(p.1,p.2.1,p.2.2.1), ?_, ?_⟩
      · simp [fixedSlantDomain, locations, shapes, hs, hq']
      · change (p.1,p.2.1,p.2.2.1,α) = p
        rw [← hα]
  filter_upwards [held_alpha_nu_finite hn w hw α q hq,
    held_alpha_nu_moving_collapse hn w hw α q hq] with x hx hcrit
  constructor
  · intro he
    apply attained_unique_of_pairwise _ he
    intro p r hp hr
    apply tripleEmbed_injective α
    rw [← hD] at hx
    exact hx _ _ (embed_max _ _ _ hp) (embed_max _ _ _ hr)
  · intro p hp hd v hv
    let X := physical w x 0 0
    have hp' := embed_max X α _ hp
    rw [hD] at hp'
    change v < fitValue X (tripleEmbed α p)
    unfold fixedSlantFaces at hv
    rcases hv with h | h | h
    · rw [h]
      exact fit_pos (p := tripleEmbed α p) (by rw [hp'.1.2.1]; exact hq)
    · simp at h
    · obtain ⟨b,_,t,_,he,rfl⟩ := h
      obtain ⟨u,hu,ht⟩ := hcrit hd (tripleEmbed α p) hp' b he
      exact (ht α t rfl).trans_lt hu

/-- This held-slant chart has the exact face criterion and an almost
everywhere unique finite fit whenever the criterion succeeds. -/
theorem held_alpha_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α m : ℝ) (k : ℕ) :
    let N := Fintype.card (Σ i, Fin (w i)) + k
    let X := fun x ↦ physical w x k m
    let D := fixedSlantDomain (some m) none
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ likelihood (X x) p.1 p.2.2 α p.2.1
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    (0 < N → ∀ x, (∃ p, M x p) ↔
      (0 ≤ TDist.exponent (X x) m 1) ∧ ∃ p ∈ D, fixedSlantCandidate (X x) α (some m) none p ∧
        sSup (fixedSlantFaces (X x) α (some m) none) ≤ L x p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, M x p) → ∃! p, M x p) ∧
      ∀ p, M x p → (∀ i, x i ≠ m) →
        ∀ z ∈ fixedSlantFaces (X x) α (some m) none, z < L x p) ∧
    (let A : ℝ := 2^20
    let R : ℝ := 2^50000
    ∃ D ∈ Ioo (1024*A) ((2:ℝ)^150*A), ∃ u v : ℝ,
      0 < u ∧ u < 8*A ∧ 8*A < v ∧
      IsMaxOn (fun p : ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 p.2 A p.1)
        (Ioi 0 ×ˢ Ici 1) (u,1) ∧
      IsMaxOn (fun p : ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 p.2 A p.1)
        (Ioi 0 ×ˢ Ici 1) (v,1)) := by
  dsimp only
  refine ⟨(fun hN x ↦ by simpa [locations] using (held_alpha_location_decision (physical w x k m) hN α m).2.1), (fun hn ↦ ?_), Student2SkewWitness.skew_large_slant_scale_shape_crossing⟩
  have hD : tripleEmbed α '' fixedSlantDomain (some m) none =
      {p : Coefficients | 0 < p.2.1 ∧ 1 ≤ p.2.2.1 ∧ p.1 = m ∧ p.2.2.2 = α} := by
    ext p
    constructor
    · rintro ⟨r, hr, rfl⟩
      simpa [fixedSlantDomain, locations, shapes, tripleEmbed, and_comm, and_left_comm] using hr
    · rintro ⟨hs,hq',hm,hα⟩
      refine ⟨(p.1,p.2.1,p.2.2.1), ?_, ?_⟩
      · simp [fixedSlantDomain, locations, shapes, hs, hq', hm]
      · change (p.1,p.2.1,p.2.2.1,α) = p
        rw [← hα]
  filter_upwards [held_alpha_xi_finite hn w hw α m k, held_alpha_xi_normal hn w hw α m k,
    held_alpha_xi_trace hn w hw α m k] with x hx hnrm hcrit
  constructor
  · intro he
    apply attained_unique_of_pairwise _ he
    intro p r hp hr
    apply tripleEmbed_injective α
    rw [← hD] at hx
    exact hx _ _ (embed_max _ _ _ hp) (embed_max _ _ _ hr)
  · intro p hp hnon v hv
    let X := physical w x k m
    have hp' := embed_max X α _ hp
    rw [hD] at hp'
    unfold fixedSlantFaces at hv
    rcases hv with h | h | h
    · rw [h]
      change 0 < fitValue X (tripleEmbed α p)
      exact fit_pos (zero_lt_one.trans_le hp'.1.2.1)
    · obtain ⟨_,b,hb,a,ha,rfl⟩ := h
      exact hnrm (tripleEmbed α p) hp' (b,a,α) ⟨ha,by simpa [locations] using hb,rfl⟩
    · obtain ⟨b,hb,d,hd,he,rfl⟩ := h
      have hb' : b = m := by simpa [locations] using hb
      have hd' : d = 0 := by simpa using hd
      subst b d
      rw [show (none : Option ℝ).getD 1 = 1 from rfl, critical_zero_displacement]
      exact hcrit hnon he (tripleEmbed α p) hp'

end

end UnivariateML.AE11Skew

end
