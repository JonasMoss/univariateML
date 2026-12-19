module

public import Asymptotics.Endpoint.GEVConfine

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

/-- Parameterization for local concavity uses log scale, not physical scale. -/
@[expose] noncomputable def localLog (d : ℝ) (q : Param) : ℝ :=
  endpointLog d (q.1, Real.exp q.2.1, q.2.2)

/-- Algebraic Schur-complement criterion in the endpoint/nuisance block
coordinates. A strict lower bound on the nuisance quadratic and an upper
bound on the squared cross term suffice. -/
theorem schur_positive {A B C D E F Lam : ℝ}
    (hA : 0 < A) (hLam : 0 < Lam) (hcross : B^2+C^2 < A*Lam)
    (hblock : ∀ y z : ℝ, Lam*(y^2+z^2) ≤ D*y^2+2*E*y*z+F*z^2)
    (x y z : ℝ) (hnz : x ≠ 0 ∨ y ≠ 0 ∨ z ≠ 0) :
    0 < A*x^2+2*x*(B*y+C*z)+D*y^2+2*E*y*z+F*z^2 := by
  by_cases hyz : y^2+z^2 = 0
  · have hy : y = 0 := by nlinarith [sq_nonneg y,sq_nonneg z]
    have hz : z = 0 := by nlinarith [sq_nonneg y,sq_nonneg z]
    subst y; subst z
    simp only [ne_eq,not_true_eq_false,or_false] at hnz
    simpa using mul_pos hA (sq_pos_of_ne_zero hnz)
  · have hp : 0 < y^2+z^2 := lt_of_le_of_ne (by positivity) (Ne.symm hyz)
    have hstrict := mul_lt_mul_of_pos_right hcross hp
    have hc : (B*y+C*z)^2 ≤ (B^2+C^2)*(y^2+z^2) := by
      nlinarith [sq_nonneg (B*z-C*y)]
    have hb := mul_le_mul_of_nonneg_left (hblock y z) hA.le
    have ht : 0 < A*(A*x^2+2*x*(B*y+C*z)+D*y^2+2*E*y*z+F*z^2) := by
      nlinarith [sq_nonneg (A*x+B*y+C*z)]
    exact pos_of_mul_pos_right ht hA.le

/-- Fixed-band curvature blow-up for the actual GEV distance law. -/
theorem uniform_inverse_square {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (B : ℝ) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2 := by
  let := distanceLaw_probability (α := α) ha
  let ν := distanceLaw a α
  let c := coefficient a α
  have hα : 0 < α := by linarith
  have hc : 0 < c := Real.rpow_pos_of_pos (inv_pos.mpr ha) α
  have htail := (edgeLaw ha hα).tail
  have h2d : Tendsto (fun δ : ℝ ↦ 2*δ) (𝓝[>] 0) (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
    · simpa using ((tendsto_id.const_mul (2:ℝ)).mono_left nhdsWithin_le_nhds : Tendsto (fun x : ℝ ↦ 2*x) (𝓝[>] 0) (𝓝 (2*0)))
    · filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with d hd
      exact mul_pos (by norm_num) hd
  have hband : Tendsto (fun δ : ℝ ↦ ν.real (Ioc δ (2*δ))/δ^α) (𝓝[>] 0)
      (𝓝 (c*((2:ℝ)^α-1))) := by
    have hh := ((htail.comp h2d).const_mul ((2:ℝ)^α)).sub htail
    rw [show (2:ℝ)^α*c-c=c*((2:ℝ)^α-1) by ring] at hh
    refine hh.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with d hd
    have hdp : 0 < d := hd
    dsimp only [Function.comp_apply]
    rw [← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr (by linarith)) measurableSet_Iic,
      Real.mul_rpow (by norm_num : 0 ≤ (2:ℝ)) hdp.le]
    field_simp [(Real.rpow_pos_of_pos hdp α).ne',(Real.rpow_pos_of_pos (by norm_num : 0 < (2:ℝ)) α).ne'] <;> rfl
  let L := c*((2:ℝ)^α-1)/2
  have hL : 0 < L := div_pos (mul_pos hc (sub_pos.mpr (Real.one_lt_rpow (by norm_num) hα))) (by norm_num)
  have hinf := tendsto_rpow_neg_nhdsGT_zero (show α-2 < 0 by linarith)
  obtain ⟨δ,hδ,hδband,hδbig⟩ := ((show ∀ᶠ d : ℝ in 𝓝[>] 0, d ∈ Ioi 0 from self_mem_nhdsWithin).and
    ((hband.eventually (Ioi_mem_nhds (show L < c*((2:ℝ)^α-1) by dsimp [L] at *; linarith))).and
      (hinf.eventually (eventually_gt_atTop (9*B/L))))).exists
  have hδp : 0 < δ := hδ
  have hb : B < ν.real (Ioc δ (2*δ))/(9*δ^2) := by
    have he : δ^(α-2) = δ^α/δ^2 := by rw [Real.rpow_sub hδp,Real.rpow_two]
    rw [he] at hδbig
    have hmass := (lt_div_iff₀ (Real.rpow_pos_of_pos hδp α)).mp hδband
    have hbig := (div_lt_iff₀ hL).mp hδbig
    apply (lt_div_iff₀ (by positivity : 0 < 9*δ^2)).mpr
    have hh := (lt_div_iff₀ (sq_pos_of_pos hδp)).mp (show 9*B/L < δ^α/δ^2 from hδbig)
    have hh' := mul_lt_mul_of_pos_right hh hL
    field_simp [hL.ne'] at hh'
    nlinarith
  let f : ℝ → ℝ := (Ioc δ (2*δ)).indicator (fun _ ↦ (9*δ^2)⁻¹)
  have hfm : Measurable f := measurable_const.indicator measurableSet_Ioc
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Ioc
  have hmean : (∫ d,f d ∂ν)=ν.real (Ioc δ (2*δ))/(9*δ^2) := by
    rw [show f = (Ioc δ (2*δ)).indicator (fun _ ↦ (9*δ^2)⁻¹) from rfl,
      integral_indicator measurableSet_Ioc,setIntegral_const,smul_eq_mul,div_eq_mul_inv]
  refine ⟨δ,hδp,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hfm hfi] with ω hw
  rw [hmean] at hw
  filter_upwards [hw.eventually (Ioi_mem_nhds hb),eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro e he hf
  have hsum : (∑ i ∈ Finset.range n, f (s.obs i ω)) ≤
      ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2 := by
    apply Finset.sum_le_sum
    intro i hi
    by_cases hdi : s.obs i ω ∈ Ioc δ (2*δ)
    · have hdp : 0 < e+s.obs i ω := hf i (Finset.mem_range.mp hi)
      have hdu : e+s.obs i ω ≤ 3*δ := by linarith [(abs_le.mp he).2,hdi.2]
      have hh := inv_le_inv₀ (by positivity : 0 < 3*δ) hdp |>.mpr hdu
      rw [show f (s.obs i ω) = (9*δ^2)⁻¹ from Set.indicator_of_mem hdi _]
      have hh' := pow_le_pow_left₀ (inv_nonneg.mpr (by positivity : 0 ≤ 3*δ)) hh 2
      exact (by convert hh' using 1 <;> field_simp <;> ring)
    · rw [show f (s.obs i ω) = 0 from Set.indicator_of_notMem hdi _]
      positivity
  have hn' : B < empiricalMean s f n ω := hn
  unfold empiricalMean at hn'
  have hnn : 0 < (n:ℝ) := by exact_mod_cast hn0
  rw [smul_eq_mul,← div_eq_inv_mul] at hn'
  exact ((lt_div_iff₀ hnn).mp hn').le.trans hsum

theorem inverse_cross_split {n : ℕ} (d : ℕ → ℝ) {e δ : ℝ}
    (hδ : 0 < δ) (he : |e| ≤ δ/2) (hf : ∀ i < n, 0 < e+d i) :
    let m := ((Finset.range n).filter (fun i ↦ d i < δ)).card
    (∑ i ∈ Finset.range n,(e+d i)⁻¹)^2 ≤
      2*(m:ℝ)*(∑ i ∈ Finset.range n,((e+d i)⁻¹)^2)+8*(n:ℝ)^2/δ^2 := by
  classical
  dsimp only
  let S := (Finset.range n).filter (fun i ↦ d i < δ)
  let T := (Finset.range n).filter (fun i ↦ ¬d i < δ)
  let y (i : ℕ) := (e+d i)⁻¹
  let Q := ∑ i ∈ Finset.range n,(y i)^2
  let A := ∑ i ∈ S,y i
  let B := ∑ i ∈ T,y i
  have hA : A^2 ≤ (S.card:ℝ)*Q := by
    exact (sq_sum_le_card_mul_sum_sq (s:=S) (f:=y)).trans
      (mul_le_mul_of_nonneg_left
        (Finset.sum_le_sum_of_subset_of_nonneg (Finset.filter_subset _ _) (fun i _ _ ↦ sq_nonneg _))
        (Nat.cast_nonneg _))
  have hB0 : 0 ≤ B := Finset.sum_nonneg fun i hi ↦ inv_nonneg.mpr
    (hf i (Finset.mem_range.mp (Finset.mem_filter.mp hi).1)).le
  have hB : B ≤ 2*(n:ℝ)/δ := by
    calc
      _ ≤ ∑ i ∈ T,2/δ := by
        apply Finset.sum_le_sum
        intro i hi
        have hh : δ/2 ≤ e+d i := by linarith [(abs_le.mp he).1,le_of_not_gt (Finset.mem_filter.mp hi).2]
        have hb := (inv_le_inv₀ (hf i (Finset.mem_range.mp (Finset.mem_filter.mp hi).1)) (by positivity : 0 < δ/2)).mpr hh
        simpa [y,div_eq_mul_inv,mul_comm] using hb
      _ = (T.card:ℝ)*(2/δ) := by simp
      _ ≤ _ := by
        have hcard : (T.card:ℝ) ≤ n := by
          exact_mod_cast (show T.card ≤ n from (Finset.card_le_card (Finset.filter_subset _ _)).trans_eq (Finset.card_range n))
        have hh := mul_le_mul_of_nonneg_right hcard (by positivity : 0 ≤ 2/δ)
        convert hh using 1 <;> ring
  have hV : ∑ i ∈ Finset.range n,y i = A+B := (Finset.sum_filter_add_sum_filter_not _ (fun i ↦ d i<δ) y).symm
  change (∑ i ∈ Finset.range n,y i)^2 ≤ _
  rw [hV]
  have hBs := pow_le_pow_left₀ hB0 hB 2
  change _ ≤ 2*(S.card:ℝ)*Q+8*(n:ℝ)^2/δ^2
  calc
    _ ≤ 2*A^2+2*B^2 := by nlinarith [sq_nonneg (A-B)]
    _ ≤ 2*((S.card:ℝ)*Q)+2*(2*(n:ℝ)/δ)^2 := by linarith
    _ = _ := by ring

theorem uniform_inverse_cross {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∑ i ∈ Finset.range n,(e+s.obs i ω)⁻¹)^2 ≤
        η*(n:ℝ)*(∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2) := by
  let := distanceLaw_probability (α := α) ha
  let ν := distanceLaw a α
  have hα : 0 < α := by linarith
  have hcdf : Tendsto (fun d : ℝ ↦ ν.real (Iic d)) (𝓝[>] 0) (𝓝 0) := by
    have hh := (Real.continuousAt_rpow_const 0 α (Or.inr hα.le)).tendsto.mono_left
      (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
    rw [Real.zero_rpow hα.ne'] at hh
    have ht := (edgeLaw ha hα).tail.mul hh
    rw [mul_zero] at ht
    refine ht.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
    rw [div_mul_cancel₀ _ (Real.rpow_pos_of_pos hd α).ne']
  obtain ⟨D,hD,hsmall⟩ := ((show ∀ᶠ d : ℝ in 𝓝[>] 0, d ∈ Ioi 0 from self_mem_nhdsWithin).and
    (hcdf.eventually (Iio_mem_nhds (show 0 < η/4 by linarith)))).exists
  have hDp : 0 < D := hD
  let f : ℝ → ℝ := (Iio D).indicator (fun _ ↦ 1)
  have hfm : Measurable f := measurable_const.indicator measurableSet_Iio
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Iio
  have hmean : (∫ d,f d ∂ν) < η/4 := by
    rw [show f = (Iio D).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Iio,
      setIntegral_const,smul_eq_mul,mul_one]
    exact (measureReal_mono Iio_subset_Iic_self).trans_lt hsmall
  let B := 16/(η*D^2)
  obtain ⟨δ,hδ,hcurv⟩ := uniform_inverse_square ha h1 h2 s B
  let δ' := min δ (D/2)
  refine ⟨δ',lt_min hδ (by positivity),?_⟩
  filter_upwards [hcurv,s.empiricalMean_tendsto_ae hfm hfi] with ω hw hlln
  filter_upwards [hw,hlln.eventually (Iio_mem_nhds hmean),eventually_gt_atTop (0:ℕ)] with n hn hm hn0
  intro e he hf
  have hsplit := inverse_cross_split (fun i ↦ s.obs i ω) hDp (he.trans (min_le_right _ _)) hf
  let m := ((Finset.range n).filter (fun i ↦ s.obs i ω<D)).card
  let Q := ∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2
  have hmc : (m:ℝ) ≤ η/4*(n:ℝ) := by
    have heq : ∑ i ∈ Finset.range n, f (s.obs i ω) = (m:ℝ) := by
      unfold f m
      classical
      have hh : (↑((Finset.range n).filter (fun i ↦ s.obs i ω < D)).card : ℝ) = ∑ i ∈ (Finset.range n).filter (fun i ↦ s.obs i ω < D), (1:ℝ) := by simp
      rw [hh,Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : s.obs i ω < D <;> simp [Set.indicator,hi]
    have hmp : empiricalMean s f n ω < η/4 := hm
    unfold empiricalMean at hmp
    rw [smul_eq_mul,heq,← div_eq_inv_mul] at hmp
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hmp).le
  have hQ : B*(n:ℝ) ≤ Q := hn e (he.trans (min_le_left _ _)) hf
  have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn0
  have hfirst := mul_le_mul_of_nonneg_right hmc (show 0 ≤ 2*Q by positivity)
  have hsecond : 8*(n:ℝ)^2/D^2 ≤ η/2*(n:ℝ)*Q := by
    have hh := mul_le_mul_of_nonneg_left hQ (show 0 ≤ η/2*(n:ℝ) by positivity)
    unfold B at hh
    field_simp [hη.ne',hDp.ne'] at hh ⊢
    nlinarith
  change _ ≤ η*(n:ℝ)*Q
  exact hsplit.trans (by change 2*(m:ℝ)*Q+8*(n:ℝ)^2/D^2 ≤ _; nlinarith)

/-- Feasible log-scale likelihood in its exponential form. -/
theorem localLog_eq {d e w α : ℝ} (hd : 0 < e+d) :
    localLog d (e,w,α) = Real.log α - Real.log (e+d) +
      α*(Real.log (e+d)-w)-Real.exp (α*(Real.log (e+d)-w)) := by
  unfold localLog endpointLog
  dsimp only
  rw [Real.log_exp,Real.rpow_def_of_pos (div_pos hd (Real.exp_pos _)),
    Real.log_div hd.ne' (Real.exp_ne_zero _),Real.log_exp,mul_comm (Real.log (e+d)-w) α]
  ring

@[expose] noncomputable def lineScore (d : ℝ) (q p : Param) (t : ℝ) : ℝ :=
  let e := q.1+t*p.1
  let w := q.2.1+t*p.2.1
  let α := q.2.2+t*p.2.2
  let D := e+d
  let A := Real.log D-w
  let T := Real.exp (α*A)
  p.2.2/α-p.1/D+(1-T)*(p.2.2*A+α*(p.1/D-p.2.1))

@[expose] noncomputable def lineCurvature (d : ℝ) (q p : Param) : ℝ :=
  let D := q.1+d
  let w := q.2.1
  let α := q.2.2
  let A := Real.log D-w
  let T := Real.exp (α*A)
  let x := p.1
  let y := p.2.1
  let z := p.2.2
  z^2/α^2+((α-1)+α*(α-1)*T)*(x/D)^2+
    T*(-α*y+z*A)^2+
    2*(x/D)*(T*α*(-α*y+z*A)-(1-T)*z)+2*(1-T)*z*y

theorem lineScore_deriv {d : ℝ} {q p : Param} {t : ℝ}
    (hD : 0 < q.1+t*p.1+d) (hα : 0 < q.2.2+t*p.2.2) :
    HasDerivAt (fun t ↦ localLog d (q.1+t*p.1,q.2.1+t*p.2.1,q.2.2+t*p.2.2))
      (lineScore d q p t) t := by
  let D (t : ℝ) := q.1+t*p.1+d
  let w (t : ℝ) := q.2.1+t*p.2.1
  let α (t : ℝ) := q.2.2+t*p.2.2
  have hD' : HasDerivAt D p.1 t := by
    convert (((hasDerivAt_id t).const_mul p.1).const_add q.1).add_const d using 1 <;> simp [D,mul_comm]
  have hw' : HasDerivAt w p.2.1 t := by
    convert ((hasDerivAt_id t).const_mul p.2.1).const_add q.2.1 using 1 <;> simp [w,mul_comm]
  have hα' : HasDerivAt α p.2.2 t := by
    convert ((hasDerivAt_id t).const_mul p.2.2).const_add q.2.2 using 1 <;> simp [α,mul_comm]
  have hA := (hD'.log hD.ne').sub hw'
  have hg := hα'.mul hA
  have h := ((hα'.log hα.ne').sub (hD'.log hD.ne')).add hg |>.sub hg.exp
  have hEq : (fun t ↦ localLog d (q.1+t*p.1,q.2.1+t*p.2.1,q.2.2+t*p.2.2)) =ᶠ[𝓝 t]
      (fun t ↦ Real.log (α t)-Real.log (D t)+α t*(Real.log (D t)-w t)-
        Real.exp (α t*(Real.log (D t)-w t))) := by
    filter_upwards [hD'.continuousAt.eventually (Ioi_mem_nhds hD)] with u hu
    exact localLog_eq hu
  convert h.congr_of_eventuallyEq hEq using 1
  change p.2.2/α t-p.1/D t+(1-Real.exp (α t*(Real.log (D t)-w t)))*
    (p.2.2*(Real.log (D t)-w t)+α t*(p.1/D t-p.2.1)) = _
  simp only [Pi.mul_apply,Pi.sub_apply]
  ring

theorem lineCurvature_deriv {d : ℝ} {q p : Param} {t : ℝ}
    (hD : 0 < q.1+t*p.1+d) (hα : 0 < q.2.2+t*p.2.2) :
    HasDerivAt (lineScore d q p)
      (-lineCurvature d (q.1+t*p.1,q.2.1+t*p.2.1,q.2.2+t*p.2.2) p) t := by
  let D (t : ℝ) := q.1+t*p.1+d
  let w (t : ℝ) := q.2.1+t*p.2.1
  let α (t : ℝ) := q.2.2+t*p.2.2
  have hD' : HasDerivAt D p.1 t := by
    convert (((hasDerivAt_id t).const_mul p.1).const_add q.1).add_const d using 1 <;> simp [D,mul_comm]
  have hw' : HasDerivAt w p.2.1 t := by
    convert ((hasDerivAt_id t).const_mul p.2.1).const_add q.2.1 using 1 <;> simp [w,mul_comm]
  have hα' : HasDerivAt α p.2.2 t := by
    convert ((hasDerivAt_id t).const_mul p.2.2).const_add q.2.2 using 1 <;> simp [α,mul_comm]
  have hA := (hD'.log hD.ne').sub hw'
  have hg := hα'.mul hA
  have hT := hg.exp
  have hInv := (hD'.inv hD.ne').const_mul p.1
  have hG := (hA.const_mul p.2.2).add (hα'.mul (hInv.sub_const p.2.1))
  have h := ((hα'.inv hα.ne').const_mul p.2.2).sub hInv |>.add ((hT.const_sub 1).mul hG)
  convert h using 1
  · funext u
    unfold lineScore D w α
    simp [div_eq_mul_inv]
  · change -(p.2.2^2/(α t)^2+((α t-1)+α t*(α t-1)*Real.exp (α t*(Real.log (D t)-w t)))*(p.1/D t)^2+
      Real.exp (α t*(Real.log (D t)-w t))*(-α t*p.2.1+p.2.2*(Real.log (D t)-w t))^2+
      2*(p.1/D t)*(Real.exp (α t*(Real.log (D t)-w t))*α t*(-α t*p.2.1+p.2.2*(Real.log (D t)-w t))-
        (1-Real.exp (α t*(Real.log (D t)-w t)))*p.2.2)+
      2*(1-Real.exp (α t*(Real.log (D t)-w t)))*p.2.2*p.2.1) = _
    simp only [Pi.mul_apply,Pi.sub_apply,Pi.add_apply,Pi.inv_apply]
    have hDt : D t ≠ 0 := hD.ne'
    have hαt : α t ≠ 0 := hα.ne'
    generalize hDval : D t = D0 at *
    generalize hαval : α t = A0 at *
    generalize hwval : w t = w0 at *
    field_simp [hDt,hαt] <;> ring

@[expose] noncomputable def localPower (d : ℝ) (q : Param) : ℝ :=
  Real.exp (-q.2.2*q.2.1)*(max (q.1+d) 0)^q.2.2

theorem localPower_eq {d : ℝ} {q : Param} (hd : 0 < q.1+d) :
    localPower d q = Real.exp (q.2.2*(Real.log (q.1+d)-q.2.1)) := by
  unfold localPower
  rw [max_eq_left hd.le,Real.rpow_def_of_pos hd,← Real.exp_add]
  congr 1
  ring

theorem localPower_mean {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    (∫ d,localPower d (0,Real.log a,α) ∂distanceLaw a α) = 1 := by
  have he : ∀ᵐ d ∂distanceLaw a α, localPower d (0,Real.log a,α) = coefficient a α*d^α := by
    filter_upwards [(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd
    unfold localPower coefficient
    simp only [zero_add,max_eq_left hd.le]
    congr 1
    rw [Real.rpow_def_of_pos (inv_pos.mpr ha),Real.log_inv]
    congr 1
    ring
  rw [integral_congr_ae he,integral_const_mul,distance_moment ha h1 (by linarith : -α < α)]
  rw [show -α/α = (-1:ℝ) by field_simp,show (α+α)/α=2 by field_simp <;> ring,
    Real.rpow_neg_one,show (2:ℝ)=1+1 by norm_num,Real.Gamma_add_one (show (1:ℝ)≠0 by norm_num),
    Real.Gamma_one,mul_one,mul_one]
  unfold coefficient
  exact mul_inv_cancel₀ (Real.rpow_pos_of_pos (inv_pos.mpr ha) α).ne'

theorem uniform_localPower_mean {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 3)
    (s : IIDSample P (distanceLaw a α)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,α) ≤ δ →
      |empiricalMean s (fun d ↦ localPower d q) n ω-1| < ε := by
  let t : Param := (0,Real.log a,α)
  let ρ := min 1 (min ((α-1)/2) ((3-α)/2))
  have hρ : 0 < ρ := lt_min one_pos (lt_min (by linarith) (by linarith))
  let K := Metric.closedBall t ρ
  have hK : IsCompact K := isCompact_closedBall _ _
  letI : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let tK : K := ⟨t,Metric.mem_closedBall_self hρ.le⟩
  letI : Nonempty K := ⟨tK⟩
  have hcoord (q : K) : |q.val.1| ≤ 1 ∧ |q.val.2.1-Real.log a| ≤ 1 ∧ 1 ≤ q.val.2.2 ∧ q.val.2.2 ≤ 3 := by
    have h := q.prop
    change dist q.val t ≤ ρ at h
    rw [Prod.dist_eq,Prod.dist_eq] at h
    have h₀ := (le_max_left _ _).trans h
    have h₁ := (le_max_left _ _).trans ((le_max_right _ _).trans h)
    have h₂ := (le_max_right _ _).trans ((le_max_right _ _).trans h)
    change dist q.val.1 0 ≤ ρ at h₀
    change dist q.val.2.1 (Real.log a) ≤ ρ at h₁
    change dist q.val.2.2 α ≤ ρ at h₂
    rw [Real.dist_eq,sub_zero] at h₀
    rw [Real.dist_eq] at h₁ h₂
    have hρ0 : ρ ≤ 1 := min_le_left _ _
    have hρ1 : ρ ≤ (α-1)/2 := (min_le_right _ _).trans (min_le_left _ _)
    have hρ2 : ρ ≤ (3-α)/2 := (min_le_right _ _).trans (min_le_right _ _)
    exact ⟨h₀.trans hρ0,h₁.trans hρ0,by linarith [(abs_le.mp h₂).1],by linarith [(abs_le.mp h₂).2]⟩
  have hcont (d : ℝ) : Continuous (fun q : K ↦ localPower d q.val) := by
    unfold localPower
    apply Continuous.mul (by fun_prop)
    apply Continuous.rpow (by fun_prop) (by fun_prop)
    intro q
    exact Or.inr (lt_of_lt_of_le zero_lt_one (hcoord q).2.2.1)
  have hm (q : K) : Measurable (fun d ↦ localPower d q.val) := by unfold localPower; fun_prop
  let C := Real.exp (3*(|Real.log a|+1))
  let E (d : ℝ) := C*(1+(|d|+1)^3)
  have hE : Integrable E (distanceLaw a α) := by
    let := distanceLaw_probability (α := α) ha
    have hi1 := distance_power_integrable (β := 1) ha h1 (by linarith)
    have hi2 := distance_power_integrable (β := 2) ha h1 (by linarith)
    rw [show (fun d : ℝ ↦ d^(1:ℝ)) = id by funext d; simp] at hi1
    have hi2' : Integrable (fun d : ℝ ↦ d^2) (distanceLaw a α) := by simpa only [Real.rpow_two] using hi2
    have hi3 := distance_power_integrable (β := 3) ha h1 (by linarith)
    have hi3' : Integrable (fun d : ℝ ↦ d^3) (distanceLaw a α) := by
      simpa only [show (3:ℝ)=(3:ℕ) by norm_num, Real.rpow_natCast] using hi3
    have hh := (((integrable_const (2:ℝ)).add (hi1.abs.const_mul 3)).add
      (hi2'.const_mul 3)).add hi3'.abs
    apply (hh.const_mul C).congr
    exact ae_of_all _ fun d ↦ by
      unfold E
      simp only [Pi.add_apply,id_eq,abs_pow]
      congr 1
      nlinarith only [sq_abs d,congrArg (fun z : ℝ ↦ z*|d|) (sq_abs d)]
  have hbound (d : ℝ) (q : K) : ‖localPower d q.val‖ ≤ E d := by
    obtain ⟨he,hw,hαl,hαu⟩ := hcoord q
    have hw' : |q.val.2.1| ≤ |Real.log a|+1 := by
      have h := abs_add_le (q.val.2.1-Real.log a) (Real.log a)
      rw [sub_add_cancel] at h
      linarith
    have hC : Real.exp (-q.val.2.2*q.val.2.1) ≤ C := by
      apply Real.exp_le_exp.mpr
      have hh := mul_le_mul hαu hw' (abs_nonneg _) (by norm_num : 0 ≤ (3:ℝ))
      have h := mul_le_mul_of_nonneg_left (neg_le_abs q.val.2.1) (show 0 ≤ q.val.2.2 by linarith)
      nlinarith
    have hD : max (q.val.1+d) 0 ≤ |d|+1 := by
      apply max_le
      · linarith [le_abs_self d,le_abs_self q.val.1]
      · positivity
    have hpow : (max (q.val.1+d) 0)^q.val.2.2 ≤ 1+(|d|+1)^3 := by
      by_cases h : max (q.val.1+d) 0 ≤ 1
      · exact (Real.rpow_le_one (le_max_right _ _) h (by linarith)).trans (by linarith [show 0≤(|d|+1)^3 by positivity])
      · have hh := Real.rpow_le_rpow_of_exponent_le (le_of_not_ge h) hαu
        rw [show (3:ℝ)=(3:ℕ) by norm_num, Real.rpow_natCast] at hh
        exact hh.trans ((pow_le_pow_left₀ (le_max_right _ _) hD 3).trans (by linarith))
    unfold localPower E
    rw [Real.norm_of_nonneg (by positivity)]
    exact mul_le_mul hC hpow (Real.rpow_nonneg (le_max_right _ _) _) (Real.exp_pos _).le
  have hu := s.uniform_strong_law hcont hm hE hbound
  let v (d : ℝ) : C(K,ℝ) := ⟨fun q ↦ localPower d q.val,hcont d⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr hm
  have hvi : Integrable v (distanceLaw a α) := hE.mono' hv.aestronglyMeasurable (ae_of_all _ fun d ↦
    (ContinuousMap.norm_le (v d) ((norm_nonneg _).trans (hbound d tK))).mpr (hbound d))
  let pop : C(K,ℝ) := ∫ d,v d ∂distanceLaw a α
  have hpop (q : K) : pop q = ∫ d,localPower d q.val ∂distanceLaw a α := by
    exact ((ContinuousMap.evalCLM ℝ q).integral_comp_comm hvi).symm
  have htpop : pop tK = 1 := by rw [hpop]; exact localPower_mean ha h1
  have hnear := pop.continuous.continuousAt.eventually (Metric.ball_mem_nhds (pop tK) (show 0 < ε/2 by linarith))
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hnear
  let δ := min ρ (r/2)
  refine ⟨δ,lt_min hρ (by linarith),?_⟩
  filter_upwards [hu] with ω hw
  filter_upwards [hw (ε/2) (by linarith)] with n hn
  intro q hq
  let qK : K := ⟨q,hq.trans (min_le_left _ _)⟩
  have hq' : qK ∈ Metric.ball tK r := by
    change dist q t < r
    have hh := hq.trans (min_le_right _ _)
    linarith
  have hpop' := hsub hq'
  change dist (pop qK) (pop tK) < ε/2 at hpop'
  rw [htpop,Real.dist_eq,hpop] at hpop'
  have hl := hn qK
  rw [Real.norm_eq_abs] at hl
  have he : |empiricalMean s (fun d ↦ localPower d q) n ω-1| ≤
      |empiricalMean s (fun d ↦ localPower d q) n ω-(∫ d,localPower d q ∂distanceLaw a α)|+
      |(∫ d,localPower d q ∂distanceLaw a α)-1| := by
    rw [← sub_add_sub_cancel (empiricalMean s (fun d ↦ localPower d q) n ω) (∫ d,localPower d q ∂distanceLaw a α) 1]
    exact abs_add_le _ _
  linarith

/-- Bounds on the nuisance directions from a fixed interior distance band. -/
theorem band_nuisance_bound {β : ℝ} (hβ : 1 ≤ β) (hβ2 : β ≤ 3)
    {n : ℕ} (T A : ℕ → ℝ) (S : Finset ℕ) (hS : S ⊆ Finset.range n)
    {k M : ℝ} (hk : 0 < k) (hM : 0 ≤ M) (hT : ∀ i < n, 0 ≤ T i)
    (hband : ∀ i ∈ S, k ≤ T i ∧ |A i| ≤ M)
    (hcount : (n:ℝ)/4 ≤ S.card) (y z : ℝ) :
    let lam0 := min (k/8) (1/(18*M^2+9))
    lam0*(n:ℝ)*(y^2+z^2) ≤
      (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2 := by
  let lam0 := min (k/8) (1/(18*M^2+9))
  have hLam : 0 < lam0 := lt_min (by linarith) (by positivity)
  have hLamk : lam0 ≤ k/8 := min_le_left _ _
  have hLamM : lam0*(2*M^2+1) ≤ 1/9 := by
    have hh := min_le_right (k/8) (1/(18*M^2+9))
    have h := (le_div_iff₀ (by positivity : 0 < 18*M^2+9)).mp hh
    linarith
  let R := ∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2
  have hR : 0 ≤ R := Finset.sum_nonneg fun i hi ↦ mul_nonneg (hT i (Finset.mem_range.mp hi)) (sq_nonneg _)
  have hpoint (i : ℕ) (hi : i ∈ S) : k*y^2 ≤ 2*T i*(-β*y+z*A i)^2+2*k*M^2*z^2 := by
    have h := hband i hi
    have hAz : (A i)^2 ≤ M^2 := by nlinarith [sq_abs (A i),abs_nonneg (A i)]
    have hy : y^2 ≤ (β*y)^2 := by
      rw [mul_pow]
      nlinarith [mul_le_mul_of_nonneg_right (show 1 ≤ β^2 by nlinarith) (sq_nonneg y)]
    have hsum : (β*y)^2 ≤ 2*(-β*y+z*A i)^2+2*M^2*z^2 := by
      have hh := mul_le_mul_of_nonneg_right hAz (sq_nonneg z)
      nlinarith [sq_nonneg (-β*y+2*z*A i)]
    have hh := mul_le_mul_of_nonneg_left (hy.trans hsum) hk.le
    have ht := mul_le_mul_of_nonneg_right h.1 (sq_nonneg (-β*y+z*A i))
    linarith
  have hsum := Finset.sum_le_sum (s:=S) (fun i hi ↦ hpoint i hi)
  simp only [Finset.sum_const, nsmul_eq_mul,Finset.sum_add_distrib,← Finset.mul_sum] at hsum
  have hRsub : (∑ i ∈ S,T i*(-β*y+z*A i)^2) ≤ R :=
    Finset.sum_le_sum_of_subset_of_nonneg hS (fun i hi _ ↦ mul_nonneg (hT i (Finset.mem_range.mp hi)) (sq_nonneg _))
  simp only [mul_assoc, ← Finset.mul_sum] at hsum
  have hcard0 : 0 ≤ (S.card:ℝ) := by positivity
  have hcard : (n:ℝ)/4 ≤ S.card := hcount
  have hβ' : 0 < β := by linarith
  have hbase : (n:ℝ)*z^2/9 ≤ (n:ℝ)*z^2/β^2 :=
    div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hβ') (by nlinarith)
  -- Multiply the band inequality by lam0/k, keeping the band count in the nuisance bound.
  have hband' : (S.card:ℝ)*y^2 ≤ 2*R/k+2*(S.card:ℝ)*M^2*z^2 := by
    by_contra! hc
    have hh := mul_lt_mul_of_pos_left hc hk
    have he : k*(2*R/k+2*(S.card:ℝ)*M^2*z^2) =
        2*R+2*k*(S.card:ℝ)*M^2*z^2 := by
      field_simp [hk.ne']
    rw [he] at hh
    nlinarith
  have hcardn : 0 ≤ (n:ℝ) := Nat.cast_nonneg n
  have hcase : y^2 ≤ 2*M^2*z^2 ∨ 2*M^2*z^2 < y^2 := le_or_gt _ _
  change lam0*(n:ℝ)*(y^2+z^2) ≤ (n:ℝ)*z^2/β^2+R
  rcases hcase with hcase|hcase
  · have h := mul_le_mul_of_nonneg_left hcase (mul_nonneg hLam.le hcardn)
    have hh := mul_le_mul_of_nonneg_right hLamM (mul_nonneg hcardn (sq_nonneg z))
    nlinarith
  · have h := mul_le_mul_of_nonneg_right hcount (sub_nonneg.mpr hcase.le)
    have h' : (n:ℝ)/4*(y^2-2*M^2*z^2) ≤ 2*R/k := by nlinarith
    have hh := mul_le_mul_of_nonneg_left h' (show 0 ≤ 4*lam0 by positivity)
    have hk' : 8*lam0/k ≤ 1 := (div_le_iff₀ hk).mpr (by linarith)
    have hRR := mul_le_mul_of_nonneg_right hk' hR
    have hh' : lam0*(n:ℝ)*(y^2-2*M^2*z^2) ≤ (8*lam0/k)*R := by
      convert hh using 1 <;> ring
    have hzz := mul_le_mul_of_nonneg_right hLamM (mul_nonneg hcardn (sq_nonneg z))
    nlinarith

/-- Smooth endpoint/nuisance cross terms have an integrable polynomial envelope. -/
theorem smooth_cross_envelope {D β w γ W L : ℝ}
    (hD : 0 < D) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 3)
    (hw : |w| ≤ W) (hL : 1 ≤ L) (hDL : D ≤ L) :
    let T := Real.exp (β*(Real.log D-w))
    T/D ≤ Real.exp (3*W)*L^2 ∧
    T/D*|Real.log D-w| ≤ Real.exp (3*W)*(1/γ+L^3+W*L^2) := by
  have hW : 0 ≤ W := (abs_nonneg _).trans hw
  have hb : 0 ≤ β := by linarith
  have hE : Real.exp (-β*w) ≤ Real.exp (3*W) := by
    apply Real.exp_le_exp.mpr
    have h := mul_le_mul_of_nonneg_left ((neg_le_abs w).trans hw) hb
    have h' := mul_le_mul_of_nonneg_right hβ2 hW
    nlinarith
  have hT : Real.exp (β*(Real.log D-w))/D =
      Real.exp (-β*w)*D^(β-1) := by
    rw [show β*(Real.log D-w) = -β*w+Real.log D*β by ring, Real.exp_add, ← Real.rpow_def_of_pos hD, mul_div_assoc, ← Real.rpow_sub_one hD.ne']
  have hpow : D^(β-1) ≤ L^2 := by
    by_cases h : D ≤ 1
    · exact (Real.rpow_le_one hD.le h (by linarith)).trans (by nlinarith)
    · exact (Real.rpow_le_rpow_of_exponent_le (le_of_not_ge h) (show β-1 ≤ 2 by linarith)).trans
        (by rw [Real.rpow_two]; exact pow_le_pow_left₀ hD.le hDL 2)
  have hlog : D^(β-1)*|Real.log D| ≤ 1/γ+L^3 := by
    by_cases h : D ≤ 1
    · have hh := Real.abs_log_mul_self_rpow_lt D γ hD h hγ
      rw [abs_mul,abs_of_pos (Real.rpow_pos_of_pos hD γ),mul_comm] at hh
      have hp := mul_le_mul_of_nonneg_right
        (Real.rpow_le_rpow_of_exponent_ge hD h (show γ ≤ β-1 by linarith)) (abs_nonneg (Real.log D))
      linarith [show 0≤L^3 by positivity]
    · have hl : |Real.log D| ≤ L := by
        rw [abs_of_nonneg (Real.log_nonneg (le_of_not_ge h))]
        linarith [Real.log_le_sub_one_of_pos hD]
      have hh := mul_le_mul hpow hl (abs_nonneg _) (sq_nonneg L)
      nlinarith [div_pos one_pos hγ]
  dsimp only
  rw [hT]
  refine ⟨mul_le_mul hE hpow (Real.rpow_nonneg hD.le _) (Real.exp_pos _).le,?_⟩
  have hA : |Real.log D-w| ≤ |Real.log D|+W :=
    (abs_sub _ _).trans (by linarith)
  have hpw := mul_le_mul_of_nonneg_right hpow hW
  have hh := mul_le_mul_of_nonneg_left hA (Real.rpow_nonneg hD.le (β-1))
  have hbound : D^(β-1)*|Real.log D-w| ≤ 1/γ+L^3+W*L^2 := by nlinarith
  rw [mul_assoc]
  exact mul_le_mul hE hbound (by positivity) (Real.exp_pos _).le

/-- Deterministic curvature criterion, retaining a positive nuisance-scale margin. -/
theorem curvature_of_blocks {n : ℕ} (D T A : ℕ → ℝ) {β γ lam C : ℝ}
    (hn : 0 < n) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 3)
    (hlam : 0 < lam) (hC : 0 ≤ C)
    (hD : ∀ i < n, 0 < D i) (hT : ∀ i < n, 0 ≤ T i)
    (hblock : ∀ y z : ℝ, lam*(n:ℝ)*(y^2+z^2) ≤
        (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2)
    (hmean : |(n:ℝ)-∑ i ∈ Finset.range n,T i| ≤ lam*(n:ℝ)/2)
    (hS : ∑ i ∈ Finset.range n,T i/D i ≤ C*(n:ℝ))
    (hSA : ∑ i ∈ Finset.range n,T i/D i*|A i| ≤ C*(n:ℝ))
    (hQ : (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (hV : (∑ i ∈ Finset.range n,(D i)⁻¹)^2 ≤
        γ*lam/32*(n:ℝ)*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (x y z : ℝ) (hnz : x ≠ 0 ∨ y ≠ 0 ∨ z ≠ 0) :
    (γ*(∑ i ∈ Finset.range n,(D i)⁻¹^2)/2)*x^2+lam*(n:ℝ)/4*(y^2+z^2) <
      ∑ i ∈ Finset.range n,
      (z^2/β^2+((β-1)+β*(β-1)*T i)*(x/D i)^2+
       T i*(-β*y+z*A i)^2+
       2*(x/D i)*(T i*β*(-β*y+z*A i)-(1-T i)*z)+2*(1-T i)*z*y) := by
  let Q := ∑ i ∈ Finset.range n,(D i)⁻¹^2
  let V := ∑ i ∈ Finset.range n,(D i)⁻¹
  let S := ∑ i ∈ Finset.range n,T i/D i
  let R := ∑ i ∈ Finset.range n,T i/D i*A i
  let B := -β^2*S
  let F := β*R+S-V
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hb : 0 ≤ β := by linarith
  have hs0 : 0 ≤ S := Finset.sum_nonneg fun i hi ↦ div_nonneg (hT i (Finset.mem_range.mp hi)) (hD i (Finset.mem_range.mp hi)).le
  have hR : |R| ≤ C*(n:ℝ) := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    convert hSA using 1
    apply Finset.sum_congr rfl
    intro i hi
    rw [abs_mul,abs_of_nonneg (div_nonneg (hT i (Finset.mem_range.mp hi)) (hD i (Finset.mem_range.mp hi)).le)]
  have hB : |B| ≤ 9*C*(n:ℝ) := by
    unfold B
    rw [abs_mul,abs_neg,abs_of_nonneg (sq_nonneg β),abs_of_nonneg hs0]
    have h := mul_le_mul (show β^2 ≤ 9 by nlinarith) hS hs0 (by norm_num : 0 ≤ (9:ℝ))
    linarith
  have hF0 : |β*R+S| ≤ 4*C*(n:ℝ) := by
    have h := abs_add_le (β*R) S
    rw [abs_mul,abs_of_nonneg hb,abs_of_nonneg hs0] at h
    have hh := mul_le_mul hβ2 hR (abs_nonneg R) (by norm_num : 0 ≤ (3:ℝ))
    linarith
  have hB2 := pow_le_pow_left₀ (abs_nonneg B) hB 2
  have hF2 := pow_le_pow_left₀ (abs_nonneg (β*R+S)) hF0 2
  rw [sq_abs] at hB2 hF2
  have hcross : B^2+F^2 < (γ*Q/2)*(lam*(n:ℝ)/4) := by
    have hF : F^2 ≤ 2*(β*R+S)^2+2*V^2 := by unfold F; nlinarith [sq_nonneg (β*R+S+V)]
    have hq := mul_le_mul_of_nonneg_right hQ hn'.le
    change V^2 ≤ γ*lam/32*(n:ℝ)*Q at hV
    nlinarith
  let N := ∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2
  let M := (n:ℝ)-∑ i ∈ Finset.range n,T i
  have hM : |2*M*z*y| ≤ lam*(n:ℝ)/2*(y^2+z^2) := by
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg (by norm_num : 0 ≤ (2:ℝ))]
    have h := mul_le_mul_of_nonneg_right hmean (show 0 ≤ 2*|z| * |y| by positivity)
    have hh := mul_le_mul_of_nonneg_left
      (show 2*|z| * |y| ≤ y^2+z^2 by nlinarith [sq_nonneg (|z|-|y|),sq_abs y,sq_abs z])
      (show 0 ≤ lam*(n:ℝ)/2 by positivity)
    change |M| ≤ _ at hmean
    change 2*|M| * |z| * |y| ≤ _
    nlinarith
  have hN : lam*(n:ℝ)/2*(y^2+z^2) ≤ (n:ℝ)*z^2/β^2+N+2*M*z*y := by
    have h := hblock y z
    have hh := (neg_abs_le (2*M*z*y)).trans' (neg_le_neg hM)
    change lam*(n:ℝ)*(y^2+z^2) ≤ (n:ℝ)*z^2/β^2+N at h
    linarith
  let K := ∑ i ∈ Finset.range n, ((β-1)+β*(β-1)*T i)*(D i)⁻¹^2
  have hK : γ*Q ≤ K := by
    unfold Q K
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i hi
    apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
    have hh : 0 ≤ β*(β-1)*T i := by
      exact mul_nonneg (mul_nonneg hb (by linarith)) (hT i (Finset.mem_range.mp hi))
    linarith
  have hQpos : 0 < γ*Q := by
    change (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*Q at hQ
    have hh : 0 < (228*C^2+1)*(n:ℝ) := by positivity
    by_contra! h
    have hh' := mul_nonpos_of_nonpos_of_nonneg h (show 0 ≤ lam/16 by positivity)
    nlinarith
  have hpos : 0 < γ*Q/2*x^2+2*x*(B*y+F*z)+lam*(n:ℝ)/4*(y^2+z^2) := by
    have hh := schur_positive (show 0 < γ*Q/2 by positivity) (show 0 < lam*(n:ℝ)/4 by positivity) hcross
      (D:=lam*(n:ℝ)/4) (E:=0) (F:=lam*(n:ℝ)/4)
      (fun y z ↦ by ring_nf; rfl) x y z hnz
    linear_combination hh
  have hKx := mul_le_mul_of_nonneg_right hK (sq_nonneg x)
  have heq : ∑ i ∈ Finset.range n,
      (z^2/β^2+((β-1)+β*(β-1)*T i)*(x/D i)^2+
       T i*(-β*y+z*A i)^2+
       2*(x/D i)*(T i*β*(-β*y+z*A i)-(1-T i)*z)+2*(1-T i)*z*y) =
      K*x^2+2*x*(B*y+F*z)+(n:ℝ)*z^2/β^2+N+2*M*z*y := by
    unfold K B F S R V N M
    have hnSum : (n:ℝ) = ∑ i ∈ Finset.range n,(1:ℝ) := by simp
    rw [hnSum]
    simp only [div_eq_mul_inv, Finset.mul_sum, Finset.sum_mul,
      ← Finset.sum_add_distrib, ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    ring
  rw [heq]
  linarith

end Asymptotics.Endpoint.GEV

end
