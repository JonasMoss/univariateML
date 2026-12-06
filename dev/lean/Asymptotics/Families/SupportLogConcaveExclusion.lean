module

public import Asymptotics.Families.SupportIntervalUniform
public import Asymptotics.Families.SupportLogConvexSeparation
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SupportLogConcaveExclusion

theorem tail_small (ν : Measure ℝ) (hpos : ∀ᵐ x ∂ν,0<x)
    {W : ℝ→ℝ} (hW : Measurable W) (hi : Integrable W ν) (hW0 : ∀ x,0≤W x)
    {ε : ℝ} (hε : 0<ε) :
    ∃ l u : ℝ,0<l ∧ l≤u ∧ (∫ x,(Icc l u)ᶜ.indicator W x ∂ν)<ε := by
  let K (n : ℕ) := Icc (1/((n:ℝ)+1)) ((n:ℝ)+1)
  have hlim : Tendsto (fun n ↦ ∫ x,(K n)ᶜ.indicator W x ∂ν) atTop (𝓝 0) := by
    rw [← integral_zero (μ:=ν) (α:=ℝ) (G:=ℝ)]
    apply tendsto_integral_filter_of_dominated_convergence W
    · exact Eventually.of_forall fun n ↦ (hW.indicator measurableSet_Icc.compl).aestronglyMeasurable
    · exact Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦ by
        by_cases hx : x∈K n
        · simp [indicator_of_notMem (show x∉(K n)ᶜ from not_not.mpr hx),hW0 x]
        · simp [indicator_of_mem (show x∈(K n)ᶜ from hx),Real.norm_eq_abs,abs_of_nonneg (hW0 x)]
    · exact hi
    · filter_upwards [hpos] with x hx
      have hT : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop := tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop
      have hL := hT.inv_tendsto_atTop
      apply tendsto_const_nhds.congr'
      filter_upwards [hL.eventually (Iio_mem_nhds hx),hT.eventually (eventually_gt_atTop x)] with n hn hn'
      have hm : x∈K n := ⟨by simpa [one_div] using hn.le,hn'.le⟩
      simp [indicator_of_notMem (show x∉(K n)ᶜ from not_not.mpr hm)]
  obtain ⟨n,hn⟩ := (hlim.eventually (Iio_mem_nhds hε)).exists
  refine ⟨1/((n:ℝ)+1),(n:ℝ)+1,by positivity,?_,hn⟩
  apply (div_le_iff₀ (by positivity : 0<(n:ℝ)+1)).mpr
  nlinarith [Nat.cast_nonneg (α:=ℝ) n]

/-- The uniform affinity gap transfers to empirical log likelihoods
with a common peak bound. Only a compact interval is used in the ratio
comparison; outside it the integrable true log-density controls the loss. -/
theorem uniform_comparison (ν : Measure ℝ) [IsProbabilityMeasure ν] [NullSingletonClass ν]
    (hpos : ∀ᵐ x ∂ν,0<x) {f : ℝ→ℝ} (hf : Measurable f) (hfi : Integrable f ν)
    (hfc : ContinuousOn f (Ioi 0)) (hcv : ConvexOn ℝ (Ioi 0) f)
    {B η : ℝ} (hB : 0<B) (hη : 0<η) :
    ∃ W : ℝ→ℝ,Measurable W ∧ Integrable W ν ∧ (∫ x,W x ∂ν)<η/4 ∧
      ∃ k>0,∀ (μ : Measure ℝ) [IsProbabilityMeasure μ],
        (∀ᵐ x ∂μ,0<x) → Integrable f μ → Integrable W μ →
        (∫ x,W x ∂μ)<η/2 → kolmogorovSmirnovDist μ ν<k →
        ∀ g : ℝ→ℝ,Measurable g → Integrable g μ → ConcaveOn ℝ (Ioi 0) g →
          (∀ x>0,exp (g x)≤B) →
          Integrable (fun x ↦ exp ((g x-f x)/2)) ν →
          (∫ x,exp ((g x-f x)/2) ∂ν)≤1-η →
          (∫ x,g x ∂μ)≤(∫ x,f x ∂μ)-η := by
  let W₀ (x : ℝ) := 2+|log B|+|f x|
  have hW₀ : Measurable W₀ := measurable_const.add (continuous_abs.measurable.comp hf)
  have hi₀ : Integrable W₀ ν := (integrable_const _).add hfi.abs
  have hW₀pos (x : ℝ) : 0≤W₀ x := by unfold W₀; positivity
  obtain ⟨l,u,hl,hlu,hTail⟩ := tail_small ν hpos hW₀ hi₀ hW₀pos (show 0<η/4 by positivity)
  let K := Icc l u
  let W := Kᶜ.indicator W₀
  have hK : K⊆Ioi 0 := fun x hx ↦ hl.trans_le hx.1
  obtain ⟨x₀,hx₀,hxmin⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr hlu) (hfc.mono hK)
  let C := exp ((log B-f x₀)/2)
  have hC : 0<C := exp_pos _
  refine ⟨W,hW₀.indicator measurableSet_Icc.compl,hi₀.indicator measurableSet_Icc.compl,
    hTail,η/(8*C),by positivity,?_⟩
  intro μ _ hμ hif hiW hμW hKS g hg hig hgc hpeak hiR hRgap
  let R (x : ℝ) := exp ((g x-f x)/2)
  let Rk := K.indicator R
  have hRke (x : ℝ) : Rk x=K.indicator R x := rfl
  have hWe (x : ℝ) : W x=Kᶜ.indicator W₀ x := rfl
  have hRm : Measurable Rk := (((hg.sub hf).div_const 2).exp).indicator measurableSet_Icc
  have hR0 (x : ℝ) : 0≤Rk x := by unfold Rk; exact indicator_nonneg (fun _ _ ↦ (exp_pos _).le) x
  have hRb (x : ℝ) : Rk x≤C := by
    by_cases hx : x∈K
    · rw [hRke,indicator_of_mem hx]
      have hlog : g x≤log B := by
        have H := log_le_log (exp_pos _) (hpeak x (hK hx))
        rwa [log_exp] at H
      exact exp_le_exp.mpr (by have H : f x₀≤f x := hxmin hx; change (g x-f x)/2≤(log B-f x₀)/2; linarith)
    · rw [hRke,indicator_of_notMem hx]; exact hC.le
  have hconv (t : ℝ) (ht : 0<t) :
      Convex ℝ {x | t<Rk x} ∧ BddBelow {x | t<Rk x} ∧ BddAbove {x | t<Rk x} := by
    have hsub : {x | t<Rk x}⊆K := by
      intro x hx
      by_contra h
      change t<Rk x at hx
      rw [hRke,indicator_of_notMem h] at hx
      linarith
    refine ⟨?_,⟨l,fun x hx ↦ (hsub hx).1⟩,⟨u,fun x hx ↦ (hsub hx).2⟩⟩
    intro x hx y hy a b ha hb hab
    have hxK := hsub hx
    have hyK := hsub hy
    have hzK := (convex_Icc l u) hxK hyK ha hb hab
    change t<Rk (a*x+b*y)
    rw [hRke,indicator_of_mem (show a*x+b*y∈K from hzK)]
    have hx' : t<R x := by have H : t<Rk x := hx; rwa [hRke,indicator_of_mem hxK] at H
    have hy' : t<R y := by have H : t<Rk y := hy; rwa [hRke,indicator_of_mem hyK] at H
    have h1 := log_lt_log ht hx'
    have h2 := log_lt_log ht hy'
    change log t<log (exp ((g x-f x)/2)) at h1
    change log t<log (exp ((g y-f y)/2)) at h2
    rw [log_exp] at h1 h2
    have h3 := hgc.2 (hK hxK) (hK hyK) ha hb hab
    have h4 := hcv.2 (hK hxK) (hK hyK) ha hb hab
    simp only [smul_eq_mul] at h3 h4
    have H : log t < a*((g x-f x)/2)+b*((g y-f y)/2) := by
      have he : a*log t+b*log t=log t := by rw [←add_mul,hab,one_mul]
      rcases eq_or_lt_of_le ha with h|h
      · have hb' : b=1 := by linarith
        simpa [← h,hb'] using h2
      · linarith [mul_lt_mul_of_pos_left h1 h,mul_le_mul_of_nonneg_left h2.le hb]
    change t<exp ((g (a*x+b*y)-f (a*x+b*y))/2)
    rw [← exp_log ht]
    exact exp_lt_exp.mpr (by linarith)
  have H := SupportIntervalUniform.bounded_upper μ ν hRm hC hR0 hRb hconv
  have hRi : Integrable Rk μ := (integrable_const C).mono' hRm.aestronglyMeasurable
    (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs,abs_of_nonneg (hR0 x)]; exact hRb x)
  have hRkν : Integrable Rk ν := hiR.indicator measurableSet_Icc
  have hRle : (∫ x,Rk x ∂ν)≤∫ x,R x ∂ν := by
    rw [integral_indicator measurableSet_Icc]
    exact setIntegral_le_integral hiR (ae_of_all _ fun _ ↦ (exp_pos _).le)
  have hpoint : ∀ᵐ x ∂μ,g x-f x≤2*(Rk x-1)+W x := by
    filter_upwards [hμ] with x hx
    by_cases h : x∈K
    · rw [hRke,hWe,indicator_of_mem h,indicator_of_notMem (show x∉Kᶜ from not_not.mpr h)]
      have H := log_le_sub_one_of_pos (show 0<R x from exp_pos _)
      change log (exp ((g x-f x)/2))≤R x-1 at H
      rw [log_exp] at H
      linarith
    · rw [hRke,hWe,indicator_of_notMem h,indicator_of_mem (show x∈Kᶜ from h)]
      have H := log_le_log (exp_pos _) (hpeak x hx)
      rw [log_exp] at H
      dsimp [W₀]
      linarith [le_abs_self (log B),neg_abs_le (f x)]
  have hI := integral_mono_ae (hig.sub hif)
    (((hRi.sub (integrable_const 1)).const_mul 2).add hiW) hpoint
  have hI' : (∫ x,g x-f x ∂μ)≤∫ x,2*(Rk x-1)+W x ∂μ := hI
  rw [integral_sub hig hif] at hI'
  have hA := integral_add ((hRi.sub (integrable_const 1)).const_mul 2) hiW
  change (∫ x,2*(Rk x-1)+W x ∂μ)=_ at hA
  rw [hA] at hI'
  have hS := integral_sub hRi (integrable_const (1:ℝ))
  change (∫ x,Rk x-1 ∂μ)=_ at hS
  change (∫ x,g x ∂μ)-(∫ x,f x ∂μ)≤(∫ x,2*(Rk x-1) ∂μ)+(∫ x,W x ∂μ) at hI'
  rw [integral_const_mul,hS] at hI'
  simp only [integral_const,probReal_univ,one_smul] at hI'
  have hK' := (lt_div_iff₀ (show 0<8*C by positivity)).mp hKS
  linarith [H,hRle,hRgap,hμW,hK']

end Asymptotics.SupportLogConcaveExclusion
