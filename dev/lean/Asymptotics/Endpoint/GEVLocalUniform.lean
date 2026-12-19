module

public import Asymptotics.Endpoint.GEVLocal

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

set_option maxHeartbeats 400000 in
/-- Uniform positivity of the negative directional Hessian on a fixed feasible box,
given the endpoint inputs of the regime: inverse-square growth faster than any
multiple of `n`, and an inverse cross sum negligible against it. The shape may
range up to 3, which covers both the fractional and the critical endpoint. -/
theorem uniform_lineCurvature_mixed_of {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 3)
    (s : IIDSample P (distanceLaw a α))
    (hsq : ∀ B : ℝ, ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2)
    (hcross : ∀ η : ℝ, 0 < η → ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∑ i ∈ Finset.range n,(e+s.obs i ω)⁻¹)^2 ≤
        η*(n:ℝ)*(∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2)) :
    ∃ δ > 0, δ < (α-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧
      ∀ q p : Param, dist q (0,Real.log a,α) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      (c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) ∧
      (c*((∑ i ∈ Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) := by
  let := distanceLaw_probability (α := α) ha
  let ν := distanceLaw a α
  let γ := (α-1)/2
  have hγ : 0 < γ := by dsimp [γ]; linarith
  let W := |Real.log a|+1
  have hW : 0 ≤ W := by dsimp [W]; positivity
  let l := distanceQuantile a α (1/4)
  let u := distanceQuantile a α (3/4)
  have hα : 0 < α := by linarith
  have hl : 0 < l := mul_pos ha (Real.rpow_pos_of_pos
    (neg_pos.mpr (Real.log_neg (by norm_num) (by norm_num))) _)
  have hlu : l < u := distanceQuantile_strictMono ha hα (by norm_num) (by norm_num) (by norm_num)
  let M := |Real.log (l/2)|+|Real.log (u+1)|+W
  have hM : 0 ≤ M := by dsimp [M]; positivity
  let k := Real.exp (-3*M)
  have hk : 0 < k := Real.exp_pos _
  let lam := min (k/8) (1/(18*M^2+9))
  have hlam : 0 < lam := lt_min (by positivity) (by positivity)
  have hlam1 : lam ≤ 1 := (min_le_right _ _).trans (by
    apply (div_le_iff₀ (show 0 < 18*M^2+9 by positivity)).mpr
    nlinarith only [sq_nonneg M])
  let c := min 1 (min (γ/2) (lam/4))
  have hc : 0 < c := lt_min one_pos (lt_min (by positivity) (by positivity))
  let f : ℝ → ℝ := (Ioc l u).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ioc
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Ioc
  have hfm : (∫ d,f d ∂ν) = 1/2 := by
    unfold f ν
    rw [integral_indicator measurableSet_Ioc,setIntegral_const,smul_eq_mul,mul_one,
      ← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hlu.le) measurableSet_Iic,
      show (distanceLaw a α).real (Iic u)=3/4 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num),
      show (distanceLaw a α).real (Iic l)=1/4 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num)]
    norm_num
  let E (d : ℝ) := Real.exp (3*W)*(1/γ+(|d|+1)^3+(W+1)*(|d|+1)^2)
  have hEm : Measurable E := by unfold E; fun_prop
  have hEi : Integrable E ν := by
    have hi1 := distance_power_integrable (β := 1) ha h1 (by linarith)
    have hi2 := distance_power_integrable (β := 2) ha h1 (by linarith)
    rw [show (fun d : ℝ ↦ d^(1:ℝ)) = id by funext d; simp] at hi1
    have hi2' : Integrable (fun d : ℝ ↦ d^2) ν := by simpa only [Real.rpow_two] using hi2
    have hi3 := distance_power_integrable (β := 3) ha h1 (by linarith)
    have hi3' : Integrable (fun d : ℝ ↦ d^3) ν := by
      simpa only [show (3:ℝ)=(3:ℕ) by norm_num,Real.rpow_natCast] using hi3
    have hh := (((integrable_const (1/γ+W+2)).add (hi1.abs.const_mul (2*W+5))).add
      (hi2'.const_mul (W+4))).add hi3'.abs
    apply (hh.const_mul (Real.exp (3*W))).congr
    exact ae_of_all _ fun d ↦ by
      unfold E
      simp only [Pi.add_apply,id_eq,abs_pow]
      congr 1
      nlinarith only [sq_abs d,congrArg (fun z : ℝ ↦ z*W) (sq_abs d)]
  let C := (∫ d,E d ∂ν)+1
  have hC : 0 ≤ C := by
    have hh : 0 ≤ ∫ d,E d ∂ν := integral_nonneg fun d ↦ by unfold E; positivity
    dsimp [C]; linarith
  obtain ⟨δ1,hδ1,hQ⟩ := hsq ((228*C^2+1)/(γ*lam/16))
  obtain ⟨δ2,hδ2,hV⟩ := hcross (γ*lam/32) (by positivity)
  obtain ⟨δ3,hδ3,hT⟩ := uniform_localPower_mean ha h1 h2 s (ε:=lam/2) (by positivity)
  let δ := min (min (min δ1 δ2) δ3) (min 1 (min (γ/2) (min ((3-α)/2) (l/2))))
  have hδ : 0 < δ := by
    dsimp [δ]
    exact lt_min (lt_min (lt_min hδ1 hδ2) hδ3)
      (lt_min one_pos (lt_min (by positivity) (lt_min (by linarith) (by positivity))))
  have hδa : δ ≤ δ1 := (min_le_left _ _).trans ((min_le_left _ _).trans (min_le_left _ _))
  have hδb : δ ≤ δ2 := (min_le_left _ _).trans ((min_le_left _ _).trans (min_le_right _ _))
  have hδc : δ ≤ δ3 := (min_le_left _ _).trans (min_le_right _ _)
  have hδd : δ ≤ 1 := (min_le_right _ _).trans (min_le_left _ _)
  have hδe : δ ≤ γ/2 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hδf : δ ≤ (3-α)/2 := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _)))
  have hδg : δ ≤ l/2 := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _)))
  refine ⟨δ,hδ,by dsimp [γ] at hδe; linarith,c,hc,?_⟩
  filter_upwards [hQ,hV,hT,s.empiricalMean_tendsto_ae hf hfi,s.empiricalMean_tendsto_ae hEm hEi] with ω hq hv ht hff hee
  rw [hfm] at hff
  filter_upwards [hq,hv,ht,hff.eventually (Ioi_mem_nhds (show (1:ℝ)/4 < 1/2 by norm_num)),
    hee.eventually (Iio_mem_nhds (show (∫ d,E d ∂ν) < C by dsimp [C]; linarith)),
    eventually_gt_atTop (0:ℕ)] with n hqn hvn htn hfn hen hn
  refine ⟨hn,?_⟩
  intro q p hq hf
  by_cases hpn : p = 0
  · subst p
    simp [lineCurvature]
  have hqdist := hq
  let e := q.1
  let w := q.2.1
  let β := q.2.2
  let D (i : ℕ) := e+s.obs i ω
  let A (i : ℕ) := Real.log (D i)-w
  let T (i : ℕ) := Real.exp (β*A i)
  have hD : ∀ i < n, 0 < D i := hf
  have hT0 : ∀ i < n, 0 ≤ T i := fun _ _ ↦ (Real.exp_pos _).le
  rw [Prod.dist_eq,Prod.dist_eq] at hq
  have h0 := (le_max_left _ _).trans hq
  have hW0 := (le_max_left _ _).trans ((le_max_right _ _).trans hq)
  have hb0 := (le_max_right _ _).trans ((le_max_right _ _).trans hq)
  change dist e 0 ≤ δ at h0
  change dist w (Real.log a) ≤ δ at hW0
  change dist β α ≤ δ at hb0
  rw [Real.dist_eq,sub_zero] at h0
  rw [Real.dist_eq] at hW0 hb0
  have hw : |w| ≤ W := by
    have hh := abs_add_le (w-Real.log a) (Real.log a)
    rw [sub_add_cancel] at hh
    dsimp [W]; linarith
  have hb : 1+γ ≤ β := by
    have hγeq : γ = (α-1)/2 := rfl
    linarith only [hγeq,hδe,hγ,(abs_le.mp hb0).1]
  have hb2 : β ≤ 3 := by linarith only [hδf,h2,(abs_le.mp hb0).2]
  let S := (Finset.range n).filter (fun i ↦ s.obs i ω ∈ Ioc l u)
  have hband : ∀ i ∈ S, k ≤ T i ∧ |A i| ≤ M := by
    intro i hi
    have hi' := (Finset.mem_filter.mp hi).2
    have hdl : l/2 ≤ D i := by dsimp [D]; linarith [hi'.1,(abs_le.mp h0).1]
    have hdu : D i ≤ u+1 := by dsimp [D]; linarith [hi'.2,(abs_le.mp h0).2]
    have hlogl := Real.log_le_log (show 0 < l/2 by positivity) hdl
    have hlogu := Real.log_le_log (hD i (Finset.mem_range.mp (Finset.mem_filter.mp hi).1)) hdu
    have hA : |A i| ≤ M := by
      apply abs_le.mpr
      dsimp [A,M]
      constructor <;> linarith [neg_abs_le (Real.log (l/2)),le_abs_self (Real.log (u+1)),(abs_le.mp hw).1,(abs_le.mp hw).2,
        abs_nonneg (Real.log (l/2)),abs_nonneg (Real.log (u+1))]
    refine ⟨Real.exp_le_exp.mpr ?_,hA⟩
    have h := mul_le_mul_of_nonneg_left (abs_le.mp hA).1 (show 0 ≤ β by linarith)
    have hh := mul_le_mul_of_nonneg_right hb2 hM
    change -3*M ≤ β*A i
    nlinarith only [h,hh]
  have hcount : (n:ℝ)/4 ≤ S.card := by
    have heq : ∑ i ∈ Finset.range n,f (s.obs i ω) = (S.card:ℝ) := by
      unfold f S
      classical
      rw [show (↑((Finset.range n).filter (fun i ↦ s.obs i ω ∈ Ioc l u)).card:ℝ) =
        ∑ i ∈ (Finset.range n).filter (fun i ↦ s.obs i ω ∈ Ioc l u),(1:ℝ) by simp,Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i hi
      by_cases hh : s.obs i ω ∈ Ioc l u <;> simp [Set.indicator,hh]
    change 1/4 < empiricalMean s f n ω at hfn
    unfold empiricalMean at hfn
    rw [smul_eq_mul,heq,← div_eq_inv_mul] at hfn
    have hh := ((lt_div_iff₀ (Nat.cast_pos.mpr hn)).mp hfn).le
    linarith only [hh]
  have hblock (y z : ℝ) := band_nuisance_bound (show 1 ≤ β by linarith) hb2 T A S
    (Finset.filter_subset _ _) hk hM hT0 hband hcount y z
  have hmean : |(n:ℝ)-∑ i ∈ Finset.range n,T i| ≤ lam*(n:ℝ)/2 := by
    have hh := htn q (hqdist.trans hδc)
    unfold empiricalMean at hh
    rw [smul_eq_mul] at hh
    have heq : (∑ i ∈ Finset.range n,localPower (s.obs i ω) q) = ∑ i ∈ Finset.range n,T i := by
      apply Finset.sum_congr rfl
      intro i hi
      exact localPower_eq (hf i (Finset.mem_range.mp hi))
    rw [heq,← div_eq_inv_mul,div_sub_one (Nat.cast_ne_zero.mpr hn.ne'),abs_div,
      abs_of_pos (show 0 < (n:ℝ) from Nat.cast_pos.mpr hn)] at hh
    have h := (div_lt_iff₀ (Nat.cast_pos.mpr hn)).mp hh
    rw [abs_sub_comm] at h
    linarith only [h]
  have hE : ∑ i ∈ Finset.range n,E (s.obs i ω) ≤ C*(n:ℝ) := by
    change empiricalMean s E n ω < C at hen
    unfold empiricalMean at hen
    rw [smul_eq_mul,← div_eq_inv_mul] at hen
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn)).mp hen).le
  have henv (i : ℕ) (hi : i < n) :
      T i/D i ≤ E (s.obs i ω) ∧ T i/D i*|A i| ≤ E (s.obs i ω) := by
    have hL : 1 ≤ |s.obs i ω|+1 := by linarith [abs_nonneg (s.obs i ω)]
    have hDL : D i ≤ |s.obs i ω|+1 := by dsimp [D]; linarith [le_abs_self (s.obs i ω),le_abs_self e]
    have hh := smooth_cross_envelope (hD i hi) hγ hb hb2 hw hL hDL
    obtain ⟨hh1,hh2⟩ := hh
    have hp : 0 ≤ Real.exp (3*W) := (Real.exp_pos _).le
    have hg : 0 ≤ 1/γ := by positivity
    refine ⟨hh1.trans ?_,hh2.trans ?_⟩ <;> unfold E <;>
      apply mul_le_mul_of_nonneg_left _ hp <;>
        nlinarith only [hg,hL,sq_nonneg (|s.obs i ω|+1),
          show 0≤(|s.obs i ω|+1)^3 by positivity, mul_nonneg hW (sq_nonneg (|s.obs i ω|+1))]
  have hS := (Finset.sum_le_sum (s:=Finset.range n) (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).1)).trans hE
  have hSA := (Finset.sum_le_sum (s:=Finset.range n) (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).2)).trans hE
  have hQ := hqn e (h0.trans hδa) hf
  have hQ' : (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*∑ i ∈ Finset.range n,(D i)⁻¹^2 := by
    have hp : 0 < γ*lam/16 := by positivity
    have hh := mul_le_mul_of_nonneg_left hQ hp.le
    calc
      _ = (γ*lam/16)*((228*C^2+1)/(γ*lam/16)*(n:ℝ)) := by
        field_simp [hp.ne']
      _ ≤ _ := hh
  have hV := hvn e (h0.trans hδb) hf
  have hp' : p.1 ≠ 0 ∨ p.2.1 ≠ 0 ∨ p.2.2 ≠ 0 := by
    by_contra! h
    exact hpn (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
  have hh := curvature_of_blocks D T A hn hγ hb hb2 hlam hC hD hT0 hblock hmean hS hSA hQ' hV _ _ _ hp'
  let Q := ∑ i ∈ Finset.range n,(D i)⁻¹^2
  have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hQn : (n:ℝ) ≤ γ*Q/2 := by
    have hn' : 0 ≤ (n:ℝ) := Nat.cast_nonneg _
    have ha' := mul_le_mul_of_nonneg_right (show 1 ≤ 228*C^2+1 by nlinarith only [sq_nonneg C]) hn'
    have hb' := mul_le_mul_of_nonneg_left hlam1 (mul_nonneg hγ.le hQ0)
    change (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*Q at hQ'
    have h0 : (n:ℝ)≤γ*lam/16*Q := (by simpa only [one_mul] using ha' : (n:ℝ)≤_).trans hQ'
    have h1 : γ*lam/16*Q≤γ*Q/16 := by
      convert div_le_div_of_nonneg_right hb' (by norm_num : (0:ℝ)≤16) using 1 <;> ring
    have h2 : γ*Q/16≤γ*Q/2 :=
      div_le_div_of_nonneg_left (mul_nonneg hγ.le hQ0) (by norm_num) (by norm_num)
    exact h0.trans (h1.trans h2)
  have hc1 : c ≤ 1 := min_le_left _ _
  have hc2 : c ≤ lam/4 := (min_le_right _ _).trans (min_le_right _ _)
  have hcx : c ≤ γ/2 := (min_le_right _ _).trans (min_le_left _ _)
  have he := mul_le_mul_of_nonneg_right hc1 (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
  have hnx := mul_le_mul_of_nonneg_right (show c*(n:ℝ) ≤ γ*Q/2 by linarith only [he,hQn]) (sq_nonneg p.1)
  have hnyz := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right hc2 (Nat.cast_nonneg n : 0 ≤ (n:ℝ)))
    (show 0 ≤ p.2.1^2+p.2.2^2 by positivity)
  change γ*Q/2*p.1^2+lam*(n:ℝ)/4*(p.2.1^2+p.2.2^2) <
    ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p at hh
  refine ⟨by nlinarith only [hh,hnx,hnyz],?_⟩
  have hxx := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right hcx hQ0) (sq_nonneg p.1)
  change c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤ _
  nlinarith only [hh,hxx,hnyz]

/-- Uniform positivity of the negative directional Hessian on a fixed feasible box. -/
theorem uniform_lineCurvature_mixed {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, δ < (α-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧
      ∀ q p : Param, dist q (0,Real.log a,α) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      (c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) ∧
      (c*((∑ i ∈ Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) :=
  uniform_lineCurvature_mixed_of ha h1 (by linarith) s (uniform_inverse_square ha h1 h2 s)
    (fun _ hη ↦ uniform_inverse_cross ha h1 h2 s hη)

/-- Ordinary uniform quantitative bound. -/
theorem uniform_lineCurvature_lower {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, δ < (α-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧ ∀ q p : Param, dist q (0,Real.log a,α) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p := by
  obtain ⟨δ,hδ,hδ',c,hc,h⟩ := uniform_lineCurvature_mixed ha h1 h2 s
  refine ⟨δ,hδ,hδ',c,hc,?_⟩
  filter_upwards [h] with ω hw
  filter_upwards [hw] with n hn
  exact ⟨hn.1,fun q p hq hf ↦ (hn.2 q p hq hf).1⟩

/-- Uniform strictly positive curvature in every nonzero direction. -/
theorem uniform_lineCurvature_positive {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, δ < (α-1)/2 ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∀ q p : Param, dist q (0,Real.log a,α) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) → p ≠ 0 →
      0 < ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p := by
  obtain ⟨δ,hδ,hδ',c,hc,h⟩ := uniform_lineCurvature_lower ha h1 h2 s
  refine ⟨δ,hδ,hδ',?_⟩
  filter_upwards [h] with ω hw
  filter_upwards [hw] with n hn
  intro q p hq hf hp
  have hp2 : 0 < p.1^2+p.2.1^2+p.2.2^2 := by
    by_contra! h
    have h0 : p.1 = 0 := by nlinarith [sq_nonneg p.2.1,sq_nonneg p.2.2]
    have h1 : p.2.1 = 0 := by nlinarith [sq_nonneg p.1,sq_nonneg p.2.2]
    have h2 : p.2.2 = 0 := by nlinarith [sq_nonneg p.1,sq_nonneg p.2.1]
    exact hp (Prod.ext h0 (Prod.ext h1 h2))
  exact (mul_pos (mul_pos hc (Nat.cast_pos.mpr hn.1)) hp2).trans_le (hn.2 q p hq hf)

end Asymptotics.Endpoint.GEV

end
