module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete
public import UnivariateML.Family.AE3PGW
public import UnivariateML.Family.PGWHeldShape
public import UnivariateML.Family.Base9PGW
public import UnivariateML.Family.Shape3PGW
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! Fixed-count uniqueness and the stationary comparison for PGW.

Both held regimes retain exact ties in the pointwise comparisons. In the
held-shape chart, mixed analytic incidence separates the optimized
Gompertz height from attained finite heights almost everywhere.
-/


@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE6PGW

noncomputable section

variable {n : ℕ}

private theorem physical_eq {w : Fin n → ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (param : (Fin 2 → ℝ) → AE3PGW.Parameters) (p : Fin 2 → ℝ) (ha : 0 < (param p).2.1) :
    AE3WeightedChart.likelihood (AE3PGW.density param) (fun _ ↦ 0) w p x =
      ShapeFacesPGW.logLik (expanded w x) (param p).1 (param p).2.1 (param p).2.2 := by
  have he := AE6Counts.sum_expanded w x (fun t ↦ AE3PGW.density param (p, t))
  simp only [AE3WeightedChart.likelihood, zero_add]
  rw [← he]
  apply Finset.sum_congr rfl
  intro j _
  have hj : 0 < expanded w x j := hx _
  simp only [AE3PGW.density, ShapeFacesPGW.logDensity]
  rw [rpow_def_of_pos (div_pos hj ha), mul_comm (log _) (param p).1,
    rpow_def_of_pos (by positivity : 0 < 1 + exp ((param p).1 *
      log (expanded w x j / (param p).2.1))), mul_comm (log _) (param p).2.2]

private theorem winner {w : Fin n → ℕ} {x : Fin n → ℝ} (hn : 0 < n)
    (hx : ∀ i, 0 < x i) (b a c : (ℝ × ℝ) → ℝ)
    (hD : ∀ p, p ∈ Weibull.domain ↔ 0 < b p ∧ 0 < a p ∧ 0 < c p) (p : ℝ × ℝ) :
    let e := finTwoArrowEquiv ℝ
    let param := fun q ↦ (b (e q), a (e q), c (e q))
    UniqueAE.Winner (AE3WeightedChart.domain (AE3PGW.support param))
      (AE3WeightedChart.likelihood (AE3PGW.density param) (fun _ ↦ 0) w) x (e.symm p) ↔
    p ∈ Weibull.domain ∧ IsMaxOn
      (fun q ↦ ShapeFacesPGW.logLik (expanded w x) (b q) (a q) (c q)) Weibull.domain p := by
  intro e param
  apply AE6Counts.winner_equiv e id strictMono_id _ _ p
  · intro q
    change (∀ i, (e.symm q, x i) ∈ AE3PGW.support param) ↔ q ∈ Weibull.domain
    simp only [AE3PGW.support, param, mem_ofPred_eq, Equiv.apply_symm_apply]
    constructor
    · intro h
      obtain ⟨hb, ha, hc, _⟩ := h ⟨0, hn⟩
      exact (hD q).mpr ⟨hb, ha, hc⟩
    · intro h i
      obtain ⟨hb, ha, hc⟩ := (hD q).mp h
      exact ⟨hb, ha, hc, hx i⟩
  · intro q hq
    have he : param (e.symm q) = (b q, a q, c q) := by simp [param]
    simpa only [he, id_eq] using physical_eq (w := w) hx param (e.symm q)
      (by rw [he]; exact ((hD q).mp hq).2.1)

private def ratePower (b t : ℝ) : ℝ := exp (b * log t)

private def pgwCore (A c u : ℝ) : ℝ :=
  log c + log (A * u) + (c-1) * log (1+A*u) - (exp (c*log (1+A*u))-1)

private def gompertzCore (r u : ℝ) : ℝ :=
  log (r*u) + r*u + 1 - exp (r*u)

private def finiteKernel (b : ℝ) (z : (ℝ × ℝ) × ℝ) : ℝ :=
  log b - log z.2 + pgwCore (ratePower (-b) z.1.1) z.1.2 (ratePower b z.2)

private def faceKernel (b : ℝ) (z : ℝ × ℝ) : ℝ :=
  log b - log z.2 + gompertzCore z.1 (ratePower b z.2)

private def finiteSupport : Set ((ℝ × ℝ) × ℝ) := Weibull.domain ×ˢ Ioi 0
private def faceSupport : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0

private theorem finiteSupport_open : IsOpen finiteSupport :=
  (isOpen_Ioi.prod isOpen_Ioi).prod isOpen_Ioi

private theorem faceSupport_open : IsOpen faceSupport := isOpen_Ioi.prod isOpen_Ioi

private theorem power_at {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {f : E → ℝ} {z : E} (h : AnalyticAt ℝ f z) (hp : 0 < f z) (b : ℝ) :
    AnalyticAt ℝ (fun q ↦ ratePower b (f q)) z :=
  ((analyticAt_const (v := b)).fun_mul ((analyticAt_log hp).comp (g := log) (x := z) h)).rexp'

private theorem finite_analytic (b : ℝ) : AnalyticOnNhd ℝ (finiteKernel b) finiteSupport := by
  intro z hz
  have ha : 0 < z.1.1 := hz.1.1
  have hc : 0 < z.1.2 := hz.1.2
  have ht : 0 < z.2 := hz.2
  have hA := power_at (analyticAt_fst.comp analyticAt_fst) ha (-b)
  have hU := power_at analyticAt_snd ht b
  have hC := (analyticAt_snd.comp analyticAt_fst :
    AnalyticAt ℝ (fun q : (ℝ × ℝ) × ℝ ↦ q.1.2) z)
  have hAU := hA.fun_mul hU
  have hOne := (analyticAt_const (v := (1 : ℝ))).fun_add hAU
  have hLog := (analyticAt_log (show 0 < 1 + ratePower (-b) z.1.1 * ratePower b z.2 by
    unfold ratePower; positivity)).comp (g := log) (x := z) hOne
  have hLogAU := (analyticAt_log (show 0 < ratePower (-b) z.1.1 * ratePower b z.2 by
    unfold ratePower; positivity)).comp (g := log) (x := z) hAU
  have hLogC := (analyticAt_log hc).comp (g := log) (x := z) hC
  have hLogT := (analyticAt_log ht).comp (g := log) (x := z) analyticAt_snd
  exact ((analyticAt_const (v := log b)).fun_sub hLogT).fun_add
    (((hLogC.fun_add hLogAU).fun_add
      ((hC.fun_sub (analyticAt_const (v := (1 : ℝ)))).fun_mul hLog)).fun_sub
      ((hC.fun_mul hLog).rexp'.fun_sub (analyticAt_const (v := (1 : ℝ)))))

private theorem face_analytic (b : ℝ) : AnalyticOnNhd ℝ (faceKernel b) faceSupport := by
  intro z hz
  have hr : 0 < z.1 := hz.1
  have ht : 0 < z.2 := hz.2
  have hU := power_at analyticAt_snd ht b
  have hR := (analyticAt_fst : AnalyticAt ℝ (Prod.fst : ℝ × ℝ → ℝ) z)
  have hRU := hR.fun_mul hU
  have hLogRU := (analyticAt_log (show 0 < z.1 * ratePower b z.2 by
    unfold ratePower; positivity)).comp (g := log) (x := z) hRU
  have hLogT := (analyticAt_log ht).comp (g := log) (x := z) analyticAt_snd
  exact ((analyticAt_const (v := log b)).fun_sub hLogT).fun_add
    (((hLogRU.fun_add hRU).fun_add (analyticAt_const (v := (1 : ℝ)))).fun_sub hRU.rexp')

private theorem finiteKernel_eq {b a c t : ℝ} (ha : 0 < a) (ht : 0 < t) :
    finiteKernel b ((a,c),t) = ShapeFacesPGW.logDensity b a c t := by
  have hpow : (t/a)^b = ratePower (-b) a * ratePower b t := by
    unfold ratePower
    rw [rpow_def_of_pos (div_pos ht ha), log_div ht.ne' ha.ne', ← exp_add]
    congr 1
    ring
  unfold finiteKernel pgwCore ShapeFacesPGW.logDensity
  simp only [hpow]
  have hpos : 0 < 1 + ratePower (-b) a * ratePower b t := by unfold ratePower; positivity
  rw [rpow_def_of_pos hpos, mul_comm (log _) c]
  have hlog : log (ratePower (-b) a * ratePower b t) = b * log (t/a) := by
    unfold ratePower
    rw [← exp_add, log_exp, log_div ht.ne' ha.ne']
    ring
  rw [hlog]
  ring

private theorem faceKernel_eq {b r t : ℝ} (ht : 0 < t) :
    faceKernel b (r,t) =
      log b - log t + log (r * t^b) + r * t^b + 1 - exp (r * t^b) := by
  unfold faceKernel gompertzCore ratePower
  rw [rpow_def_of_pos ht, mul_comm (log t)]
  ring

private def finiteResidual (A c u : ℝ) : ℝ :=
  A / (1+A*u) * ((c-1)-c*exp (c*log (1+A*u)))

private def faceResidual (r u : ℝ) : ℝ := r * (1-exp (r*u))

private theorem finiteCore_deriv {A c u : ℝ} (hA : 0 < A) (hu : 0 < u) :
    HasDerivAt (pgwCore A c) (1/u + finiteResidual A c u) u := by
  have h := (hasDerivAt_id u).const_mul A
  have hy := h.log (mul_pos hA hu).ne'
  have hL := (h.const_add 1).log (by positivity : 1 + A*u ≠ 0)
  convert (((hy.const_add (log c)).add (hL.const_mul (c-1))).sub
    (((hL.const_mul c).exp).sub_const 1)) using 1
  · rfl
  · simp only [finiteResidual, id_eq]
    field_simp [hA.ne', hu.ne', show 1 + A*u ≠ 0 by positivity]
    ring

private theorem faceCore_deriv {r u : ℝ} (hr : 0 < r) (hu : 0 < u) :
    HasDerivAt (gompertzCore r) (1/u + faceResidual r u) u := by
  have h := (hasDerivAt_id u).const_mul r
  convert (((h.log (mul_pos hr hu).ne').add h).add_const 1).sub h.exp using 1
  · rfl
  · simp only [faceResidual, id_eq]
    field_simp [hr.ne', hu.ne']
    ring

private theorem score_separation {b a c r : ℝ} (hb : 0 < b) (ha : 0 < a)
    (hc : 0 < c) (hr : 0 < r) :
    ∃ t > 0, AE5Weighted.score (finiteKernel b) (a,c) t ≠
      AE5Weighted.score (faceKernel b) r t := by
  let A := ratePower (-b) a
  have hA : 0 < A := exp_pos _
  by_contra! hn
  have hres (u : ℝ) (hu : 0 < u) : finiteResidual A c u = faceResidual r u := by
    let t := exp (log u / b)
    have ht : 0 < t := exp_pos _
    have he : ratePower b t = u := by
      unfold ratePower t
      rw [log_exp, show b * (log u / b) = log u by field_simp, exp_log hu]
    have hpow : HasDerivAt (ratePower b) (b / t * u) t := by
      have h := (((hasDerivAt_log ht.ne').const_mul b).exp)
      convert h using 1
      · rfl
      · change b / t * u = exp (b * log t) * (b * t⁻¹)
        rw [show exp (b * log t) = u from he]
        ring
    have hfd : HasDerivAt (fun v ↦ finiteKernel b ((a,c),v))
        (-t⁻¹ + (1/u + finiteResidual A c u) * (b/t*u)) t := by
      have h := finiteCore_deriv (c := c) hA hu
      rw [← he] at h
      have hd := ((hasDerivAt_log ht.ne').const_sub (log b)).add (h.comp t hpow)
      rw [he] at hd
      exact hd
    have hgd : HasDerivAt (fun v ↦ faceKernel b (r,v))
        (-t⁻¹ + (1/u + faceResidual r u) * (b/t*u)) t := by
      have h := faceCore_deriv hr hu
      rw [← he] at h
      have hd := ((hasDerivAt_log ht.ne').const_sub (log b)).add (h.comp t hpow)
      rw [he] at hd
      exact hd
    have hscore {P : Type} [NormedAddCommGroup P] [NormedSpace ℝ P]
        {f : P × ℝ → ℝ} {p : P} {d : ℝ}
        (han : AnalyticAt ℝ f (p,t)) (h : HasDerivAt (fun v ↦ f (p,v)) d t) :
        AE5Weighted.score f p t = d := by
      have hh := han.differentiableAt.hasFDerivAt.comp_hasDerivAt t
        ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
      exact hh.deriv.symm.trans h.deriv
    have h := hn t ht
    rw [hscore (f := finiteKernel b) (p := (a,c)) (finite_analytic b ((a,c),t) ⟨⟨ha,hc⟩,ht⟩) hfd,
      hscore (f := faceKernel b) (p := r) (face_analytic b (r,t) ⟨hr,ht⟩) hgd] at h
    exact add_left_cancel (mul_right_cancel₀ (show b/t*u ≠ 0 by positivity) (add_left_cancel h))
  have hfc : ContinuousAt (finiteResidual A c) 0 := by
    unfold finiteResidual
    have hh : Continuous (fun u : ℝ ↦ 1 + A*u) := by fun_prop
    have hd := hh.continuousAt.log (show 1 + A*0 ≠ 0 by simp)
    have h₁ : ContinuousAt (fun u : ℝ ↦ A / (1 + A * u)) 0 :=
      continuousAt_const.div hh.continuousAt (by simp : 1 + A*0 ≠ 0)
    have hc' : ContinuousAt (fun u : ℝ ↦ c * log (1 + A*u)) 0 := continuousAt_const.mul hd
    have he : ContinuousAt (fun u : ℝ ↦ exp (c * log (1 + A*u))) 0 :=
      Real.continuous_exp.continuousAt.comp hc'
    exact h₁.mul (continuousAt_const.sub (continuousAt_const.mul he))
  have hgc : ContinuousAt (faceResidual r) 0 := by unfold faceResidual; fun_prop
  have he : finiteResidual A c 0 = faceResidual r 0 :=
    tendsto_nhds_unique_of_eventuallyEq (hfc.tendsto.mono_left nhdsWithin_le_nhds)
      (hgc.tendsto.mono_left nhdsWithin_le_nhds)
      ((show ∀ᶠ u : ℝ in 𝓝[>] 0, 0 < u from self_mem_nhdsWithin).mono hres)
  simp [finiteResidual, faceResidual] at he
  linarith



private theorem ae_face_strict (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 5 ≤ n)
    {b : ℝ} (hb : 0 < b) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let L := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      ∀ p ∈ Weibull.domain, IsMaxOn L Weibull.domain p →
        ∀ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r → G r ≠ L p := by
  let P := Fin 3 → ℝ
  let S : Set P := {q | 0 < q 0 ∧ 0 < q 1 ∧ 0 < q 2}
  let f : P × ℝ → ℝ := fun z ↦ AE5Weighted.score (finiteKernel b) (z.1 0,z.1 1) z.2 -
    AE5Weighted.score (faceKernel b) (z.1 2) z.2
  have ha : ∀ q ∈ S, ∀ t ∈ Ioi (0 : ℝ), AnalyticAt ℝ f (q,t) := by
    intro q hq t ht
    have hf := (finite_analytic b).fderiv_of_isOpen finiteSupport_open
      ((q 0,q 1),t) (show ((q 0,q 1),t) ∈ finiteSupport from ⟨⟨hq.1,hq.2.1⟩,ht⟩)
    have hg := (face_analytic b).fderiv_of_isOpen faceSupport_open
      (q 2,t) (show (q 2,t) ∈ faceSupport from ⟨hq.2.2,ht⟩)
    have hproj (i : Fin 3) : AnalyticAt ℝ (fun z : P × ℝ ↦ z.1 i) (q,t) :=
      ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 3 ↦ ℝ) i).comp
        (ContinuousLinearMap.fst ℝ P ℝ)).analyticAt _
    have hf' := ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : (ℝ × ℝ) × ℝ)).analyticAt _).comp hf
    have hg' := ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : ℝ × ℝ)).analyticAt _).comp hg
    exact (hf'.comp (g := fun z ↦ AE5Weighted.score (finiteKernel b) z.1 z.2)
      (x := (q,t)) ((hproj 0).prod (hproj 1) |>.prod analyticAt_snd)).fun_sub
      (hg'.comp (g := fun z ↦ AE5Weighted.score (faceKernel b) z.1 z.2)
        (x := (q,t)) ((hproj 2).prod analyticAt_snd))
  have hu := AE3AnalyticIncidence.ae_no_identified_score_ties
    (show 3 < n by omega) f S (fun _ ↦ Ioi 0)
    (fun _ _ ↦ (convex_Ioi (0 : ℝ)).isPreconnected) ha (by
      intro q hq
      obtain ⟨t, ht, hne⟩ := score_separation hb hq.1 hq.2.1 hq.2.2
      exact ⟨t, ht, sub_ne_zero.mpr hne⟩)
  have he := AE6Compete.ae_weighted_cross_scores finiteSupport_open (finite_analytic b)
    faceSupport_open (face_analytic b) w hw
  filter_upwards [hu, he] with x hnull ht hx y L G p hp hpm r hr hrm htie
  have hf (q : ℝ × ℝ) (hq : q ∈ Weibull.domain) :
      AE3WeightedChart.likelihood (finiteKernel b) (fun _ ↦ 0) w q x = L q := by
    simp only [AE3WeightedChart.likelihood, zero_add]
    rw [← AE6Counts.sum_expanded w x (fun t ↦ finiteKernel b (q,t))]
    apply Finset.sum_congr rfl
    intro i _
    exact finiteKernel_eq (show 0 < q.1 from hq.1) (hx _)
  have hg (u : ℝ) :
      AE3WeightedChart.likelihood (faceKernel b) (fun _ ↦ 0) w u x = G u := by
    simp only [AE3WeightedChart.likelihood, zero_add]
    rw [← AE6Counts.sum_expanded w x (fun t ↦ faceKernel b (u,t))]
    apply Finset.sum_congr rfl
    intro i _
    exact faceKernel_eq (hx _)
  let j : Fin n := ⟨0, by omega⟩
  have hwf : UniqueAE.Winner (AE3WeightedChart.domain finiteSupport)
      (AE3WeightedChart.likelihood (finiteKernel b) (fun _ ↦ 0) w) x p := by
    refine ⟨fun i ↦ ⟨hp,hx i⟩, fun q hq ↦ ?_⟩
    have hq' : q ∈ Weibull.domain := (hq j).1
    rw [hf q hq', hf p hp]
    exact hpm hq'
  have hwg : UniqueAE.Winner (AE3WeightedChart.domain faceSupport)
      (AE3WeightedChart.likelihood (faceKernel b) (fun _ ↦ 0) w) x r := by
    refine ⟨fun i ↦ ⟨hr,hx i⟩, fun u hu ↦ ?_⟩
    rw [hg, hg]
    exact hrm (show u ∈ Ioi 0 from (hu j).1)
  have hEq := ht p r hwf hwg ((hf p hp).trans (htie.symm.trans (hg r).symm))
  let q : P := ![p.1,p.2,r]
  apply hnull q (show q ∈ S from ⟨hp.1,hp.2,hr⟩) hx
  intro i
  exact sub_eq_zero.mpr (hEq i)

/-- At fixed shape, the stationary profile at inverse exponent zero is the
optimized transformed Gompertz benchmark. The finite stationary comparison
retains equality, and on charts with five free levels a finite fit is unique
almost everywhere whenever the comparison succeeds. -/
theorem held_shape (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {b : ℝ} (hb : 0 < b) :
    (∀ x : Fin n → ℝ, ∀ hx : ∀ i, 0 < x i,
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      let hN := AE6Counts.expanded_card_pos hw hn
      let hy : ∀ i, 0 < y i := fun _i ↦ hx _
      ∃ (F : ℝ → ℝ) (ε H : ℝ) (R : Set ℝ),
        AnalyticOnNhd ℝ F (Ici 0) ∧ EqOn F (PGWHeldShape.profile hN hy hb) (Ici 0) ∧
        0 < ε ∧ ε ≤ H ∧ (∀ h ∈ Ioo 0 ε, deriv F h ≠ 0) ∧
        (StrictMonoOn F (Ioo 0 ε) ∨ StrictAntiOn F (Ioo 0 ε)) ∧
        (∀ h > H, F h < F 0) ∧
        R = Icc ε H ∩ {h | deriv F h = 0} ∧ R.Finite ∧
        ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
          (∃ i j, x i ≠ x j) ∧ ∃ h ∈ R, F 0 ≤ F h) ∧
        ∃ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r ∧
          ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
            (∃ i j, x i ≠ x j) ∧ ∃ a > 0, ∃ c > 0,
              deriv (fun s ↦ ell (s, c)) a = 0 ∧ deriv (fun s ↦ ell (a, s)) c = 0 ∧
              G r ≤ ell (a, c))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      ((∃! p, p ∈ Weibull.domain ∧ IsMaxOn ell Weibull.domain p) ↔
        ∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ∧
      (∀ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p →
        ∀ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r → G r < ell p)) := by
  constructor
  · intro x hx y ell G hN hy
    obtain ⟨F, ε, H, R, ha, he, hε, hH, hne, hmono, ht, hR, hfin, hc⟩ :=
      PGWHeldShape.held_shape_criterion hN hy hb
    obtain ⟨r, hr, hm, hf⟩ := Base9PGW.held_shape_criterion hN hy hb
    rw [AE6Counts.nonconstant_expanded_iff hw] at hc hf
    exact ⟨F, ε, H, R, ha, he, hε, hH, hne, hmono, ht, hR, hfin, hc, r, hr, hm, hf⟩
  intro hfive
  filter_upwards [AE3PGW.held_shape_ae_unique b hfive w hw, ae_face_strict w hw hfive hb]
    with x hu hf hx y ell G
  have he := winner (w := w) hn hx (fun _ ↦ b) Prod.fst Prod.snd (fun q ↦ by
    change (0 < q.1 ∧ 0 < q.2) ↔ _
    simp [hb])
  refine ⟨AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    (finTwoArrowEquiv ℝ).symm.injective (hu _ _ ((he p).mpr hp) ((he q).mpr hq))), ?_⟩
  intro p hp hm r hr hmr
  have hN := AE6Counts.expanded_card_pos hw hn
  have hy (_i) : 0 < y _i := hx _
  obtain ⟨a, ha, c, hc, _, _, hwit⟩ :=
    (AllFreePGW.held_shape_attains_iff_stationary hN hy hb).mp ⟨p,hp,hm⟩
  exact lt_of_le_of_ne ((hwit r hr).trans (hm (show (a,c) ∈ Weibull.domain from ⟨ha,hc⟩)))
    (hf hx p hp hm r hr hmr)

private def logPower (d b : ℝ) : ℝ := log (1 + exp (b * d))

private def exponentScore (d : Fin n → ℝ) (p : ℝ × ℝ) : ℝ :=
  (n : ℝ) / p.2 + ∑ i, logPower (d i) p.1 * (1 - exp (p.2 * logPower (d i) p.1))

private theorem power_analytic (d b : ℝ) : AnalyticAt ℝ (logPower d) b := by
  have h : AnalyticAt ℝ (fun t : ℝ ↦ t*d) b := analyticAt_id.fun_mul analyticAt_const
  exact (analyticAt_log (show 0 < 1 + exp (b*d) by positivity)).comp (g := log) (x := b)
    ((analyticAt_const (v := (1 : ℝ))).fun_add h.rexp')

private theorem score_analytic (d : Fin n → ℝ) {p : ℝ × ℝ} (hc : 0 < p.2) :
    AnalyticAt ℝ (exponentScore d) p := by
  unfold exponentScore
  refine (analyticAt_const.div analyticAt_snd hc.ne').add ?_
  apply Finset.analyticAt_fun_sum
  intro i _
  have h := (power_analytic (d i) p.1).comp analyticAt_fst
  have he := (analyticAt_snd.fun_mul h).rexp'
  exact h.fun_mul ((analyticAt_const (v := (1 : ℝ))).fun_sub he)

private theorem objective_analytic {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) {a : ℝ} (ha : 0 < a)
    {p : ℝ × ℝ} (hb : 0 < p.1) (hc : 0 < p.2) :
    AnalyticAt ℝ (fun q : ℝ × ℝ ↦ ShapeFacesPGW.logLik x q.1 a q.2) p := by
  unfold ShapeFacesPGW.logLik
  apply Finset.analyticAt_fun_sum
  intro i _
  have he (q : ℝ × ℝ) :
      ShapeFacesPGW.logDensity q.1 a q.2 (x i) =
        log q.1 + log q.2 - log (x i) + q.1 * log (x i / a) +
          (q.2 - 1) * logPower (log (x i / a)) q.1 -
            (exp (q.2 * logPower (log (x i / a)) q.1) - 1) := by
    unfold ShapeFacesPGW.logDensity logPower
    rw [rpow_def_of_pos (div_pos (hx i) ha), mul_comm (log (x i / a)),
      rpow_def_of_pos (by positivity : 0 < 1 + exp (q.1 * log (x i / a))),
      mul_comm (log (1 + exp (q.1 * log (x i / a)))) q.2]
  simp only [funext he]
  have h := (power_analytic (log (x i / a)) p.1).comp analyticAt_fst
  have hfst : AnalyticAt ℝ (Prod.fst : ℝ × ℝ → ℝ) p := analyticAt_fst
  have hsnd : AnalyticAt ℝ (Prod.snd : ℝ × ℝ → ℝ) p := analyticAt_snd
  have hlogb := (analyticAt_log hb).comp hfst
  have hlogc := (analyticAt_log hc).comp hsnd
  have he := (analyticAt_snd.fun_mul h).rexp'
  exact ((((hlogb.fun_add hlogc).fun_sub analyticAt_const).fun_add
    (analyticAt_fst.fun_mul analyticAt_const)).fun_add
    ((analyticAt_snd.fun_sub analyticAt_const).fun_mul h)).fun_sub
      (he.fun_sub analyticAt_const)

private theorem objective_exponent_deriv {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {a : ℝ} (ha : 0 < a) (b : ℝ) {c : ℝ} (hc : 0 < c) :
    HasDerivAt (ShapeFacesPGW.logLik x b a) (exponentScore (fun i ↦ log (x i / a)) (b,c)) c := by
  let J (i : Fin n) := logPower (log (x i / a)) b
  have he (t : ℝ) : ShapeFacesPGW.logLik x b a t = (n : ℝ) * log t +
      ∑ i, (log b - log (x i) + b * log (x i / a) + (t - 1) * J i -
        (exp (t * J i) - 1)) := by
    unfold ShapeFacesPGW.logLik
    have h : (∑ _ : Fin n, log t) = (n : ℝ) * log t := by simp [nsmul_eq_mul]
    rw [← h, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    unfold ShapeFacesPGW.logDensity J logPower
    rw [rpow_def_of_pos (div_pos (hx i) ha), mul_comm (log (x i / a)),
      rpow_def_of_pos (by positivity : 0 < 1 + exp (b * log (x i / a))),
      mul_comm (log (1 + exp (b * log (x i / a)))) t]
    ring
  rw [funext he, exponentScore]
  have hd (i : Fin n) :
      HasDerivAt (fun t ↦ log b - log (x i) + b * log (x i / a) + (t - 1) * J i -
        (exp (t * J i) - 1)) (J i * (1 - exp (c * J i))) c := by
    convert ((hasDerivAt_const c (log b - log (x i) + b * log (x i / a))).add
      (((hasDerivAt_id c).sub_const 1).mul_const (J i))).sub
        ((((hasDerivAt_id c).mul_const (J i)).exp).sub_const 1) using 1
    · funext t
      simp only [Pi.sub_apply, Pi.add_apply, id_eq]
    · simp only [id_eq, one_mul, zero_add]
      ring
  convert ((hasDerivAt_log hc.ne').const_mul (n : ℝ)).add
    (HasDerivAt.fun_sum (fun i _ ↦ hd i)) using 1
  simp [J, div_eq_mul_inv]

private theorem score_deriv (d : Fin n → ℝ) (b : ℝ) {c : ℝ} (hc : 0 < c) :
    HasDerivAt (fun t ↦ exponentScore d (b,t))
      (-(n : ℝ) / c^2 - ∑ i, logPower (d i) b ^ 2 * exp (c * logPower (d i) b)) c := by
  unfold exponentScore
  have hd (i : Fin n) :
      HasDerivAt (fun t ↦ logPower (d i) b * (1 - exp (t * logPower (d i) b)))
        (-(logPower (d i) b ^ 2 * exp (c * logPower (d i) b))) c := by
    convert (((hasDerivAt_id c).mul_const (logPower (d i) b)).exp.const_sub 1).const_mul
      (logPower (d i) b) using 1
    · rfl
    · simp only [id_eq, one_mul]
      ring
  have hsum : (-(n : ℝ) / c^2 - ∑ i, logPower (d i) b ^ 2 * exp (c * logPower (d i) b)) =
      -(n : ℝ) / c^2 + ∑ i, -(logPower (d i) b ^ 2 * exp (c * logPower (d i) b)) := by
    rw [Finset.sum_neg_distrib, sub_eq_add_neg]
  rw [hsum]
  convert ((hasDerivAt_inv hc.ne').const_mul (n : ℝ)).add
    (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hd i)) using 1
  · funext t
    simp only [Pi.add_apply, div_eq_mul_inv]
  · simp [div_eq_mul_inv]

private theorem score_invertible (hn : 0 < n) (d : Fin n → ℝ) {p : ℝ × ℝ} (hc : 0 < p.2) :
    (fderiv ℝ (exponentScore d) p ∘L ContinuousLinearMap.inr ℝ ℝ ℝ).IsInvertible := by
  let A := fderiv ℝ (exponentScore d) p ∘L ContinuousLinearMap.inr ℝ ℝ ℝ
  have hA : A 1 < 0 := by
    have hd : HasDerivAt (fun v : ℝ ↦ (p.1, v)) (0, 1) p.2 := by
      simpa using (hasDerivAt_const p.2 p.1).prodMk (hasDerivAt_id p.2)
    have hS := (score_analytic d hc).differentiableAt.hasFDerivAt
    have h := (HasFDerivAt.comp_hasDerivAt_of_eq p.2 hS hd (by cases p; rfl)).deriv
    change deriv (fun v ↦ exponentScore d (p.1, v)) p.2 = A 1 at h
    rw [← h, (score_deriv d p.1 hc).deriv]
    apply sub_neg_of_lt
    exact (div_neg_of_neg_of_pos (neg_neg_of_pos (Nat.cast_pos.mpr hn)) (sq_pos_of_pos hc)).trans_le
      (Finset.sum_nonneg fun _ _ ↦ by positivity)
  have he (t : ℝ) : A t = t * A 1 := by
    conv_lhs => rw [← mul_one t]
    exact A.map_smul t 1
  let B : ℝ →L[ℝ] ℝ := (A 1)⁻¹ • ContinuousLinearMap.id ℝ ℝ
  have hB (t : ℝ) : B t = (A 1)⁻¹ * t := rfl
  refine ContinuousLinearMap.IsInvertible.of_inverse (g := B) ?_ ?_
  · apply ContinuousLinearMap.ext
    intro t
    change A (B t) = t
    rw [he, hB]
    field_simp [hA.ne]
  · apply ContinuousLinearMap.ext
    intro t
    change B (A t) = t
    rw [hB, he t]
    field_simp [hA.ne]

private theorem exponent_profile_analytic (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {a : ℝ} (ha : 0 < a) :
    ∃ c : ℝ → ℝ, AnalyticOnNhd ℝ c (Ioi 0) ∧
      ∀ b > 0, 0 < c b ∧ IsMaxOn (ShapeFacesPGW.logLik x b a) (Ioi 0) (c b) ∧
        ∀ t > 0, IsMaxOn (ShapeFacesPGW.logLik x b a) (Ioi 0) t → t = c b := by
  let c (b : ℝ) := if hb : 0 < b then
    (ShapeFacesPGW.held_scale_shape_unique hn hx hb ha).exists.choose else 1
  have hc (b : ℝ) (hb : 0 < b) :
      0 < c b ∧ IsMaxOn (ShapeFacesPGW.logLik x b a) (Ioi 0) (c b) ∧
        ∀ t > 0, IsMaxOn (ShapeFacesPGW.logLik x b a) (Ioi 0) t → t = c b := by
    unfold c
    rw [dite_eq_left hb]
    let h := ShapeFacesPGW.held_scale_shape_unique hn hx hb ha
    exact ⟨h.exists.choose_spec.1, h.exists.choose_spec.2, fun t ht hm ↦
      h.unique ⟨ht, hm⟩ h.exists.choose_spec⟩
  refine ⟨c, ?_, hc⟩
  let d := fun i ↦ log (x i / a)
  have hzero (b : ℝ) (hb : 0 < b) : exponentScore d (b, c b) = 0 :=
    ((hc b hb).2.1.isLocalMax (Ioi_mem_nhds (hc b hb).1)).hasDerivAt_eq_zero
      (objective_exponent_deriv hx ha b (hc b hb).1)
  have hanti (b : ℝ) : StrictAntiOn (fun t ↦ exponentScore d (b,t)) (Ioi 0) := by
    apply strictAntiOn_of_deriv_neg (convex_Ioi 0)
    · exact fun t ht ↦ (score_deriv d b ht).continuousAt.continuousWithinAt
    · intro t ht
      have ht' : 0 < t := interior_subset ht
      rw [(score_deriv d b ht').deriv]
      exact sub_neg_of_lt ((div_neg_of_neg_of_pos (neg_neg_of_pos (Nat.cast_pos.mpr hn))
        (sq_pos_of_pos ht')).trans_le (Finset.sum_nonneg fun _ _ ↦ by positivity))
  intro b hb
  obtain ⟨ψ, hψ, hval, hcon, _⟩ := PGWProfile.analytic_nuisance_branch
    (score_analytic (p := (b,c b)) d (hc b hb).1) (score_invertible hn d (hc b hb).1)
  have hpos : ∀ᶠ t in 𝓝 b, 0 < ψ t := hψ.continuousAt.eventually (Ioi_mem_nhds
    (show 0 < ψ b by rw [hval]; exact (hc b hb).1))
  apply (analyticAt_congr ?_).mp hψ
  filter_upwards [hcon, hpos, Ioi_mem_nhds hb] with t ht hpt hbt
  apply (hanti t).injOn hpt (hc t hbt).1
  exact ht.trans ((hzero b hb).trans (hzero t hbt).symm)


private theorem shape_bounds {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {a : ℝ} (ha : 0 < a) {i j : Fin n} (hia : x i < a) (hij : x i < x j) (v : ℝ) :
    ∃ lo hi : ℝ, 0 < lo ∧
      ∀ {b c : ℝ}, 0 < b → 0 < c → v ≤ ShapeFacesPGW.logLik x b a c → b ∈ Icc lo hi := by
  let y := fun j ↦ log (x j)
  let d := y i - log a
  let M := v + ∑ t, y t
  have hn : (0 : ℝ) < n := Nat.cast_pos.mpr i.isLt.pos
  have hd : d < 0 := sub_neg.mpr (log_lt_log (hx i) hia)
  obtain ⟨B, K, U, _, _, _, hbig⟩ := PGWEnvelope.large_shape_envelope
    (y := y) (i := i) (j := j) (log_lt_log (hx i) hij) M
  refine ⟨exp (M / n), max B (((n : ℝ) * log K - M) / (-d)), exp_pos _, ?_⟩
  intro b c hb hc hval
  have hp := PGWEnvelope.physical_eq hx hb hc ha
  have hM : M ≤ PGWEnvelope.logProduct y b c (log a) := by
    rw [hp]
    exact add_le_add_left hval _
  refine ⟨?_, ?_⟩
  · rw [← exp_log hb, exp_le_exp]
    apply (div_le_iff₀ hn).mpr
    rw [mul_comm]
    exact hM.trans (PGWEnvelope.logProduct_le hb hc).1
  · by_cases hB : b ≤ B
    · exact hB.trans (le_max_left _ _)
    · apply (le_max_right _ _).trans'
      apply (le_div_iff₀ (neg_pos.mpr hd)).mpr
      have hh := (hbig (lt_of_not_ge hB) hc hM).2.2.1
      change M - (n : ℝ) * log K ≤ log (PGWEnvelope.logistic (b * d)) at hh
      have hlog : log (PGWEnvelope.logistic (b * d)) ≤ b * d := by
        unfold PGWEnvelope.logistic
        rw [log_div (exp_pos _).ne' (by positivity), log_exp]
        exact sub_le_self _ (log_nonneg (by linarith [exp_pos (b*d)]))
      linarith only [hh, hlog]

private theorem scale_stationary {x : Fin n → ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i)
    {a : ℝ} (ha : 0 < a) (hne : ∃ i j, x i ≠ x j) (hbelow : ∃ i, x i < a) :
    let L := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik x p.1 a p.2
    ∃ (c : ℝ → ℝ) (F : ℝ → ℝ) (W S : Set ℝ),
      AnalyticOnNhd ℝ c (Ioi 0) ∧ AnalyticOnNhd ℝ F (Ioi 0) ∧
      (∀ b > 0, 0 < c b ∧ IsMaxOn (ShapeFacesPGW.logLik x b a) (Ioi 0) (c b) ∧
        F b = L (b, c b)) ∧
      W = {b ∈ Ioi 0 | F 1 ≤ F b} ∧ S = {b ∈ W | deriv F b = 0} ∧
      IsCompact W ∧ S.Finite ∧ S.Nonempty ∧
      ∀ p ∈ Weibull.domain, IsMaxOn L Weibull.domain p ↔
        p.1 ∈ S ∧ p.2 = c p.1 ∧ IsMaxOn F S p.1 := by
  intro L
  obtain ⟨c, hac, hc⟩ := exponent_profile_analytic hn hx ha
  let F (b : ℝ) := L (b, c b)
  let W : Set ℝ := {b ∈ Ioi 0 | F 1 ≤ F b}
  let S : Set ℝ := {b ∈ W | deriv F b = 0}
  have hF : AnalyticOnNhd ℝ F (Ioi 0) := fun b hb ↦
    (objective_analytic hx ha (p := (b,c b)) hb (hc b hb).1).comp
      (g := fun q : ℝ × ℝ ↦ L q) (x := b)
      ((analyticAt_id (z := b)).prod (hac b hb))
  obtain ⟨i, _, hxi⟩ := Finset.exists_min_image Finset.univ x
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hmin (k : Fin n) : x i ≤ x k := hxi k (Finset.mem_univ _)
  obtain ⟨j, hj⟩ : ∃ j, x i < x j := by
    by_contra! h
    obtain ⟨p, q, hpq⟩ := hne
    exact hpq ((le_antisymm (h p) (hmin p)).trans (le_antisymm (h q) (hmin q)).symm)
  have hi : x i < a := by obtain ⟨k, hk⟩ := hbelow; exact (hmin k).trans_lt hk
  obtain ⟨lo, hi', hlo, hbounds⟩ := shape_bounds hx ha hi hj (F 1)
  let K := Icc lo hi'
  have hsub : K ⊆ Ioi 0 := fun _ hb ↦ hlo.trans_le hb.1
  have hW : IsCompact W := by
    have hEq : W = K ∩ F ⁻¹' Ici (F 1) :=
      le_antisymm (fun b hb ↦ ⟨hbounds hb.1 (hc b hb.1).1 hb.2, hb.2⟩)
        (fun _ hb ↦ ⟨hsub hb.1, hb.2⟩)
    rw [hEq]
    exact ((hF.continuousOn.mono hsub).upperSemicontinuousOn).isCompact_inter_preimage_Ici
      isCompact_Icc _
  have hder : AnalyticOnNhd ℝ (deriv F) (Ioi 0) := fun b hb ↦ (hF b hb).deriv
  have hpre := (convex_Ioi (0 : ℝ)).isPreconnected
  have hneDer : ¬ EqOn (deriv F) 0 (Ioi 0) := by
    intro hzero
    have he : EqOn F (fun _ ↦ F 1) (Ioi 0) :=
      isOpen_Ioi.eqOn_of_deriv_eq hpre
        (fun b hb ↦ (hF b hb).differentiableAt.differentiableWithinAt)
        (differentiableOn_const (F 1))
        (fun b hb ↦ by simpa only [deriv_const, Pi.zero_apply] using hzero hb) one_pos rfl
    have hb : 0 < lo/2 := by positivity
    have hr : F 1 ≤ F (lo/2) := (he hb).ge
    have hh := hbounds hb (hc _ hb).1 hr
    linarith only [hh.1, hlo]
  have hfinite : S.Finite := by
    obtain he | he := hder.eqOn_zero_or_eventually_ne_zero_of_preconnected hpre
    · exact (hneDer he).elim
    · have hf := hW.finite_sdiff_of_mem_codiscreteWithin
        (codiscreteWithin_mono (show W ⊆ Ioi 0 from fun _ h ↦ h.1) he)
      convert hf using 1
      ext b
      simp [S]
  have hwin (p : ℝ × ℝ) (hp : p ∈ Weibull.domain) (hm : IsMaxOn L Weibull.domain p) :
      p.1 ∈ S ∧ p.2 = c p.1 ∧ IsMaxOn F S p.1 := by
    have hp2 : p.2 = c p.1 := (hc p.1 hp.1).2.2 _ hp.2
      (fun v hv ↦ hm (show (p.1,v) ∈ Weibull.domain from ⟨hp.1,hv⟩))
    have hpm : IsMaxOn F (Ioi 0) p.1 := by
      intro b hb
      have hh := isMaxOn_iff.mp hm (b, c b) ⟨hb, (hc b hb).1⟩
      change L (b, c b) ≤ L (p.1, c p.1)
      exact hh.trans_eq (congrArg L (Prod.ext rfl hp2))
    exact ⟨⟨⟨hp.1, hpm (show (1 : ℝ) ∈ Ioi 0 from one_pos)⟩,
      (hpm.isLocalMax (Ioi_mem_nhds hp.1)).deriv_eq_zero⟩, hp2, fun _ ht ↦ hpm ht.1.1⟩
  obtain ⟨q, hq, hqm⟩ := (AllFreePGW.held_scale_exists_iff hn ha hx).mpr ⟨hne,hbelow⟩
  have hqw := hwin q hq hqm
  refine ⟨c, F, W, S, hac, hF, fun b hb ↦ ⟨(hc b hb).1, (hc b hb).2.1, rfl⟩,
    rfl, rfl, hW, hfinite, ⟨q.1, hqw.1⟩, fun p hp ↦ ⟨hwin p hp, ?_⟩⟩
  rintro ⟨hpS, hpc, hpm⟩ r hr
  have hle := isMaxOn_iff.mp hqm r hr
  have hqle := isMaxOn_iff.mp hpm q.1 hqw.1
  change L r ≤ L p
  exact hle.trans (by simpa only [F, ← hqw.2.1, ← hpc] using hqle)

/-- At fixed scale the exact strict-below-scale and nonconstant conditions
characterize finite attainment, including the threshold and collapse branches. -/
theorem held_scale (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {a : ℝ} (ha : 0 < a) :
    (∀ x : Fin n → ℝ, (∀ i, 0 < x i) →
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y p.1 a p.2
      ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ i, x i < a) ∧
      (∀ v ≤ a, (∀ i, x i = v) →
        ∃ c : ℝ → ℝ, (∀ b, 0 < c b) ∧ Tendsto (fun b ↦ ell (b, c b)) atTop atTop) ∧
      ((∀ i, a ≤ x i) → (∃ i, a < x i) →
        ∃ k > 0, IsLUB (ell '' Weibull.domain) (AllFreePGW.thresholdLogLik y a k) ∧
          ∀ p ∈ Weibull.domain, ell p < AllFreePGW.thresholdLogLik y a k) ∧
      (∀ b > 0, ∃! c, c ∈ Ioi 0 ∧
        IsMaxOn (ShapeFacesPGW.logLik y b a) (Ioi 0) c) ∧
      ((∃ i j, x i ≠ x j) → (∃ i, x i < a) →
        ∃ (c F : ℝ → ℝ) (W S : Set ℝ),
          AnalyticOnNhd ℝ c (Ioi 0) ∧ AnalyticOnNhd ℝ F (Ioi 0) ∧
          (∀ b > 0, 0 < c b ∧ IsMaxOn (ShapeFacesPGW.logLik y b a) (Ioi 0) (c b) ∧
            F b = ell (b, c b)) ∧
          W = {b ∈ Ioi 0 | F 1 ≤ F b} ∧ S = {b ∈ W | deriv F b = 0} ∧
          IsCompact W ∧ S.Finite ∧ S.Nonempty ∧
          ∀ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p ↔
            p.1 ∈ S ∧ p.2 = c p.1 ∧ IsMaxOn F S p.1)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik (expanded w x) p.1 a p.2
      (∃! p, p ∈ Weibull.domain ∧ IsMaxOn ell Weibull.domain p) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ i, x i < a) := by
  constructor
  · intro x hx y ell
    have hN := AE6Counts.expanded_card_pos hw hn
    have hy (_i) : 0 < y _i := hx _
    obtain ⟨hc, hd, ht⟩ := Shape3PGW.held_scale_classification hN hy ha
    rw [AE6Counts.nonconstant_expanded_iff hw, (AE6Counts.exists_expanded_iff hw x (· < a))] at hc
    refine ⟨hc, fun v hv he ↦ hd v hv (fun i ↦ he _), ?_,
      fun _ hb ↦ ShapeFacesPGW.held_scale_shape_unique hN hy hb ha, ?_⟩
    · intro hge hgt
      exact ht (fun i ↦ hge _) ((AE6Counts.exists_expanded_iff hw x (a < ·)).mpr hgt)
    · intro hne hlt
      exact scale_stationary hN hy ha ((AE6Counts.nonconstant_expanded_iff hw x).mpr hne)
        ((AE6Counts.exists_expanded_iff hw x (· < a)).mpr hlt)
  intro hfive
  filter_upwards [AE3PGW.held_scale_ae_unique a hfive w hw] with x hu hx ell
  have he := winner (w := w) hn hx Prod.fst (fun _ ↦ a) Prod.snd (fun q ↦ by
    change (0 < q.1 ∧ 0 < q.2) ↔ _
    simp [ha])
  have hc := AllFreePGW.held_scale_exists_iff (AE6Counts.expanded_card_pos hw hn)
    (x := expanded w x) ha (fun i ↦ hx _)
  rw [AE6Counts.nonconstant_expanded_iff hw, (AE6Counts.exists_expanded_iff hw x (· < a))] at hc
  exact (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    (finTwoArrowEquiv ℝ).symm.injective (hu _ _ ((he p).mpr hp) ((he q).mpr hq)))).trans hc

end

end UnivariateML.AE6PGW

end
