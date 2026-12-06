module
public import Asymptotics.Families.LeftGB2SmoothLimit
import all UnivariateML.Family.AE14TrGammaScale
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.NumberTheory.Harmonic.GammaDeriv

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2LimitFaces
open LeftGB2SmoothLimit Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftLayerRace LeftLayerKernel GB2LayerCommon
open UnivariateML.AE14TrGammaScale

theorem digamma_eq {q : ℝ} (hq : 0<q) :
    UnivariateML.Gamma.digamma q=deriv Gamma q/Gamma q := by
  unfold UnivariateML.Gamma.digamma
  exact (((hasDerivAt_Gamma_of_pos hq).differentiableAt.hasDerivAt).log (Gamma_pos_of_pos hq).ne').deriv

theorem psi_small :
    Tendsto (fun q : ℝ ↦ q*psiGap q) (𝓝[>] 0) (𝓝 (-1)) := by
  have h := (digamma_analytic one_pos).continuousAt.tendsto
  have hq : Tendsto (fun q : ℝ ↦ q) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hq1 : Tendsto (fun q : ℝ ↦ q+1) (𝓝[>] 0) (𝓝 1) := by simpa using hq.add_const 1
  have h1 := h.comp hq1
  have h2 := hq.mul (h1.sub_const (UnivariateML.Gamma.digamma 1))
  rw [sub_self,mul_zero] at h2
  have H := h2.sub_const 1
  rw [zero_sub] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with q hq'
  have hq0 : 0<q := hq'
  have he := digamma_step hq0
  unfold psiGap
  rw [← digamma_eq hq0,← (show UnivariateML.Gamma.digamma 1=deriv Gamma 1 by simpa using digamma_eq one_pos)]
  change q*(UnivariateML.Gamma.digamma (q+1)-UnivariateML.Gamma.digamma 1)-1=_
  rw [he]
  field_simp [hq0.ne']
  ring

theorem psi_large :
    Tendsto (fun q : ℝ ↦ psiGap q-log q) atTop (𝓝 eulerMascheroniConstant) := by
  have H : Tendsto (fun q : ℝ ↦ UnivariateML.Gamma.digamma q-log q) atTop (𝓝 0) := by
    have ht : Tendsto (fun q : ℝ ↦ 1-q⁻¹) atTop (𝓝 1) := by
      simpa using (tendsto_inv_atTop_zero (𝕜:=ℝ)).const_sub 1
    have hh := ht.log one_ne_zero
    rw [log_one] at hh
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hh tendsto_const_nhds
    · filter_upwards [eventually_gt_atTop (1:ℝ)] with q hq
      have hq0 : 0<q := zero_lt_one.trans hq
      have he : 1-q⁻¹=(q-1)/q := by field_simp [hq0.ne']
      rw [he,log_div (sub_pos.mpr hq).ne' hq0.ne']
      exact sub_le_sub_right (digamma_lower hq) _
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with q hq
      exact sub_nonpos.mpr (digamma_upper hq)
  have h1 : UnivariateML.Gamma.digamma 1= -eulerMascheroniConstant := by
    rw [digamma_eq one_pos,Gamma_one,div_one,hasDerivAt_Gamma_one.deriv]
  have h := H.const_add eulerMascheroniConstant
  rw [add_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with q hq
  unfold psiGap
  rw [← digamma_eq hq,← (show UnivariateML.Gamma.digamma 1=deriv Gamma 1 by simpa using digamma_eq one_pos),h1]
  ring

theorem scaled_log_limit {u : ℝ} (hu : 0≤u) :
    Tendsto (fun q : ℝ ↦ q*Burr.L (u/q)) atTop (𝓝 u) := by
  rcases eq_or_lt_of_le hu with h|h
  · subst u; simp [Burr.L]
  have h0 : Tendsto (fun q : ℝ ↦ u/q) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero (𝕜:=ℝ)).const_mul u
  have H := ((Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp h0).const_mul u
  rw [Binet.logQuot_zero,mul_one] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with q hq
  change u*Binet.logQuot (u/q)=_
  rw [Binet.logQuot_formula (div_pos h hq).ne',Burr.L,max_eq_left (div_nonneg h.le hq.le)]
  field_simp [h.ne',hq.ne']

noncomputable def gammaFace (x : ℕ→ℝ) (ell z : ℝ) :=
  ell*(z+eulerMascheroniConstant)-exp z-
    ∑' i,exp z*heat (gap x i) ell

theorem gamma_face {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell : ℝ} (hell : 0<ell) (z : ℝ) :
    Tendsto (fun q : ℝ ↦ smooth x ell (z-log q) q) atTop (𝓝 (gammaFace x ell z)) := by
  let u (i : ℕ) := exp z*heat (gap x i) ell
  have hu (i : ℕ) : 0≤u i := mul_nonneg (exp_pos _).le (heat_nonneg _ _)
  have hs : Summable u := by
    unfold u heat
    simp only [if_neg hell.ne']
    exact (gap_summable x hx hg hell).mul_left _
  have hT := tendsto_tsum_of_dominated_convergence hs (fun i ↦ scaled_log_limit (hu i)) (by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with q hq i
    rw [norm_mul,Real.norm_of_nonneg hq.le]
    apply (mul_le_mul_of_nonneg_left (Burr.L_norm _ (div_nonneg (hu i) hq.le)) hq.le).trans_eq
    field_simp [hq.ne'])
  have hc := (psi_large.const_add z).const_mul ell
  have h := (hc.sub (scaled_log_limit (exp_pos z).le)).sub hT
  change Tendsto _ _ (𝓝 (gammaFace x ell z)) at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with q hq
  unfold smooth transformedLimit
  rw [exp_sub,exp_log hq,tsum_mul_left]
  simp only [Function.comp_apply]
  have he (i : ℕ) : exp z/q*heat (gap x i) ell=u i/q := by unfold u; ring
  simp_rw [he]
  ring

open LeftGB2KinkLimit

theorem soft_hinge {β q : ℝ} (hβ : 0<β) (hq : 0<q) (t g : ℝ) :
    let r := log (1+exp (-|(t-g)/(q/β)|))
    q*softplus ((t-g)/(q/β))=β*hinge t g+q*r := by
  dsimp only
  rw [softplus_split]
  have h : max ((t-g)/(q/β)) 0=hinge t g*(q/β)⁻¹ := by
    unfold hinge
    simpa only [zero_mul,div_eq_mul_inv] using
      (max_mul_of_nonneg (t-g) 0 (inv_nonneg.mpr (div_nonneg hq.le hβ.le))).symm
  rw [h]
  field_simp [hβ.ne',hq.ne']

theorem soft_hinge_limit {β : ℝ} (hβ : 0<β) (t g : ℝ) :
    Tendsto (fun q : ℝ ↦ q*softplus ((t-g)/(q/β))) (𝓝[>] 0) (𝓝 (β*hinge t g)) := by
  have hq : Tendsto (fun q : ℝ ↦ q) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hq.const_add (β*hinge t g))
  · filter_upwards [self_mem_nhdsWithin] with q hq'
    have hq0 : 0<q := hq'
    rw [soft_hinge hβ hq0]
    exact le_add_of_nonneg_right (mul_nonneg hq0.le (residual_bounds _).1)
  · filter_upwards [self_mem_nhdsWithin] with q hq'
    have hq0 : 0<q := hq'
    rw [soft_hinge hβ hq0]
    exact add_le_add_right (mul_le_of_le_one_right hq0.le
      ((residual_bounds _).2.trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))))) _

theorem soft_hinge_bound {β q : ℝ} (hβ : 0<β) (hq : 0<q) (hqβ : q≤β) (t g : ℝ) :
    ‖q*softplus ((t-g)/(q/β))‖ ≤ β*hinge t g+β*exp (t-g) := by
  have hl : 0<q/β := div_pos hq hβ
  have hl1 : q/β≤1 := (div_le_one₀ hβ).mpr hqβ
  rw [soft_hinge hβ hq]
  have hnon : 0≤β*hinge t g+q*log (1+exp (-|(t-g)/(q/β)|)) :=
    add_nonneg (mul_nonneg hβ.le (le_max_right _ _)) (mul_nonneg hq.le (residual_bounds _).1)
  rw [Real.norm_of_nonneg hnon]
  apply add_le_add_right
  apply (mul_le_mul_of_nonneg_left (residual_bounds _).2 hq.le).trans
  apply mul_le_mul hqβ _ (exp_pos _).le hβ.le
  apply exp_le_exp.mpr
  rcases le_total 0 (t-g) with h|h
  · exact (neg_nonpos.mpr (abs_nonneg _)).trans h
  · rw [abs_of_nonpos (div_nonpos_of_nonpos_of_nonneg h hl.le),neg_neg]
    apply (div_le_iff₀ hl).mpr
    nlinarith only [mul_nonneg (neg_nonneg.mpr h) (sub_nonneg.mpr hl1)]

theorem kink_face {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {β : ℝ} (hβ : 0<β) (t : ℝ) :
    Tendsto (fun q : ℝ ↦ smooth x (q/β) (t/(q/β)) q) (𝓝[>] 0)
      (𝓝 (criterion x β t)) := by
  obtain ⟨J,hJ⟩ := gap_eventually_ge hx hg t
  have hH : Summable (fun i ↦ β*hinge t (gap x i)) := by
    apply summable_of_ne_finset_zero (s:=Finset.range J)
    intro i hi
    unfold hinge
    rw [max_eq_right (sub_nonpos.mpr (hJ i (by simpa using hi))),mul_zero]
  have hE : Summable (fun i ↦ β*exp (t-gap x i)) := by
    have h := (gap_summable x hx hg (show 0<(1:ℝ) by norm_num)).mul_left (β*exp t)
    apply h.congr
    intro i
    rw [div_one,exp_sub,exp_neg]
    ring
  have hT := tendsto_tsum_of_dominated_convergence (hH.add hE)
    (fun i ↦ soft_hinge_limit hβ t (gap x i)) (by
      filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hβ)] with q hq hqβ i
      exact soft_hinge_bound hβ hq hqβ.le t (gap x i))
  have hn := psi_small.div_const β
  have h := ((hn.const_add t).sub (soft_hinge_limit hβ t 0)).sub hT
  rw [tsum_mul_left] at h
  have hlim : t+(-1)/β-β*hinge t 0-β*(∑' i,hinge t (gap x i))=criterion x β t := by
    unfold criterion excess
    ring
  rw [hlim] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with q hq
  have hq0 : 0<q := hq
  have hl : 0<q/β := div_pos hq0 hβ
  unfold smooth transformedLimit Burr.L
  simp only [max_eq_left (exp_pos _).le,heat,if_neg hl.ne']
  have he (i : ℕ) : exp (t/(q/β))*exp (-gap x i/(q/β))=exp ((t-gap x i)/(q/β)) := by
    rw [← exp_add]; congr 1; ring
  simp_rw [he,max_eq_left (exp_pos _).le]
  unfold softplus
  rw [tsum_mul_left]
  field_simp [hβ.ne',hq0.ne']
  ring

#print axioms kink_face
#print axioms psi_small
#print axioms gamma_face
end Asymptotics.LeftGB2LimitFaces
