module

public import Asymptotics.Families.RateupSnHeldMagnitude
public import Asymptotics.Uniform.Mapping
import all Asymptotics.Singular.SkewNormalMoments
import Asymptotics.Families.EmpiricalLinear
import all Asymptotics.Singular.SkewNormalTaylor
import all Asymptotics.Singular.SkewNormalRegularity
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory Metric ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.RateupSnOddExpansion
open Singular.SkewNormal
open UnivariateML.SkewLSGaussian (Φ)

noncomputable def g (x : ℝ) := log (2*Φ x)
noncomputable def jet (j : ℕ) := iteratedDeriv j g 0/(j.factorial:ℝ)

theorem g_smooth (n : ℕ) : ContDiff ℝ n g := by
  exact logCDF_smooth n

theorem jet_remainder : ∃ C>0, ∀ x : ℝ, |x|≤1 →
    |g x-(jet 0+jet 1*x+jet 2*x^2+jet 3*x^3+jet 4*x^4+jet 5*x^5)|≤C*|x|^6 := by
  have hc : Continuous (iteratedDeriv 6 g) := (g_smooth 6).continuous_iteratedDeriv 6 (by norm_num)
  obtain ⟨C,hC⟩ := (isCompact_Icc (a:=(-1:ℝ)) (b:=1)).exists_bound_of_continuousOn hc.continuousOn
  refine ⟨max 1 C,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  intro x hx
  by_cases h0 : x=0
  · subst x
    simp [jet,iteratedDeriv_zero]
  obtain ⟨s,hs,he⟩ := taylor_mean_remainder_lagrange_iteratedDeriv (n:=5) (x:=x) (x₀:=0) (Ne.symm h0)
    (g_smooth 6).contDiffOn
  have huniq := uniqueDiffOn_uIcc (Ne.symm h0)
  have hz := left_mem_uIcc (a:=(0:ℝ)) (b:=x)
  have hiter (n : ℕ) (hn : n≤5) : iteratedDerivWithin n g (uIcc 0 x) 0=iteratedDeriv n g 0 :=
    iteratedDerivWithin_eq_iteratedDeriv huniq ((g_smooth n).contDiffAt) hz
  simp only [taylorWithinEval_succ,taylor_within_zero_eval, hiter 1 (by decide),hiter 2 (by decide),
    hiter 3 (by decide),hiter 4 (by decide),hiter 5 (by decide),smul_eq_mul] at he
  have he' : g x-(jet 0+jet 1*x+jet 2*x^2+jet 3*x^3+jet 4*x^4+jet 5*x^5)=iteratedDeriv 6 g s*x^6/720 := by
    unfold jet
    norm_num [iteratedDeriv_zero] at he ⊢
    linarith only [he]
  rw [he',abs_div,abs_mul,abs_pow,abs_of_nonneg (by norm_num : (0:ℝ)≤720)]
  have hs' : s ∈ Icc (-1:ℝ) 1 := by
    have hs' := uIoo_subset_uIcc_self hs
    have ha := abs_le.mp hx
    rw [mem_uIcc] at hs'
    rcases hs' with h|h <;> constructor <;> linarith [ha.1,ha.2,h.1,h.2]
  have hB : |iteratedDeriv 6 g s|≤max 1 C := by
    have H : |iteratedDeriv 6 g s|≤C := by simpa [Real.norm_eq_abs] using hC s hs'
    exact H.trans (le_max_right _ _)
  have := mul_le_mul_of_nonneg_right hB (pow_nonneg (abs_nonneg x) 6)
  nlinarith only [this, mul_nonneg (show 0≤max 1 C by positivity) (pow_nonneg (abs_nonneg x) 6)]

noncomputable def A (t : ℝ) := alphaOfT t/sqrt (1+t^2)
noncomputable def coeff1 (t : ℝ) :=
  (-2*t/(1+t^2)+2*jet 1*A t+4*jet 2*(A t)^2*t+6*jet 3*(A t)^3*t^2+
    8*jet 4*(A t)^4*t^3+10*jet 5*(A t)^5*t^4)/t^3
noncomputable def coeff3 (t : ℝ) :=
  (2*jet 3*(A t)^3+8*jet 4*(A t)^4*t+20*jet 5*(A t)^5*t^2)/t^3
noncomputable def coeff5 (t : ℝ) := 2*jet 5*(A t)^5/t^3
noncomputable def poly (y t : ℝ) := coeff1 t*y+coeff3 t*y^3+coeff5 t*y^5

theorem correction_odd_exact (y t : ℝ) :
    correction y t-correction y (-t) =
      -2*y*t/(1+t^2)+g (A t*(t+y))-g (A t*(t-y)) := by
  have h₁ : uAux y t=A t*(t+y) := by unfold uAux zAux A; ring
  have h₂ : uAux y (-t)=A t*(t-y) := by
    unfold uAux zAux A alphaOfT
    rw [neg_sq]
    ring
  unfold correction g
  rw [h₁,h₂]
  unfold zAux
  rw [neg_sq,div_pow,div_pow,sq_sqrt (by positivity)]
  field_simp
  ring

theorem odd_poly_identity (y t : ℝ) (ht : t≠0) :
   -2*y*t/(1+t^2)+
    (jet 0+jet 1*(A t*(t+y))+jet 2*(A t*(t+y))^2+jet 3*(A t*(t+y))^3+jet 4*(A t*(t+y))^4+jet 5*(A t*(t+y))^5)-
    (jet 0+jet 1*(A t*(t-y))+jet 2*(A t*(t-y))^2+jet 3*(A t*(t-y))^3+jet 4*(A t*(t-y))^4+jet 5*(A t*(t-y))^5)=
      t^3*poly y t := by
  unfold poly coeff1 coeff3 coeff5
  field_simp [ht,show (1+t^2)≠0 by positivity]
  ring

theorem A_local_bound : ∃ C>0, ∃ r>0, ∀ t, |t| ≤r → |A t|≤C*|t| := by
  let F (t : ℝ) := (sqrt (b^2-c*t^2)*sqrt (1+t^2))⁻¹
  have hF : ContinuousAt F 0 := by
    unfold F
    apply ContinuousAt.inv₀
    · fun_prop
    · simp [sqrt_sq_eq_abs,abs_of_pos b_pos,b_pos.ne']
  obtain ⟨r,hr,h⟩ := Metric.mem_nhds_iff.mp (hF.abs.eventually (Iio_mem_nhds (lt_add_one (|F 0|))))
  refine ⟨|F 0|+1,by positivity,r/2,half_pos hr,fun t ht ↦ ?_⟩
  have ht' : dist t 0<r := by rw [Real.dist_eq,sub_zero]; linarith
  have hh := h ht'
  have he : A t=t*F t := by unfold A alphaOfT F; ring
  rw [he,abs_mul,mul_comm]
  exact mul_le_mul_of_nonneg_right hh.le (abs_nonneg _)

theorem odd_remainder_local : ∃ C>0, ∃ r>0, ∀ y t : ℝ, 0 < |t| → |t| ≤r →
    |A t*(t+y)|≤1 → |A t*(t-y)|≤1 →
    |(correction y t-correction y (-t))/t^3-poly y t|≤C*|t| ^3*(1+|y|)^6 := by
  obtain ⟨C,hC,hrem⟩ := jet_remainder
  obtain ⟨B,hB,r,hr,hA⟩ := A_local_bound
  refine ⟨2*C*B^6,by positivity,min r 1,lt_min hr zero_lt_one,?_⟩
  intro y t ht htr hp hm
  have htn : t≠0 := abs_pos.mp ht
  let P (x : ℝ) := jet 0+jet 1*x+jet 2*x^2+jet 3*x^3+jet 4*x^4+jet 5*x^5
  have he : correction y t-correction y (-t)-t^3*poly y t =
      (g (A t*(t+y))-P (A t*(t+y)))-(g (A t*(t-y))-P (A t*(t-y))) := by
    rw [correction_odd_exact,← odd_poly_identity y t htn]
    unfold P
    ring
  have hbound : ∀ x : ℝ, |x|≤1+|y| → |A t*x|^6≤B^6*|t| ^6*(1+|y|)^6 := by
    intro x hx
    rw [abs_mul,mul_pow]
    have h := pow_le_pow_left₀ (abs_nonneg _) (hA t (htr.trans (min_le_left _ _))) 6
    rw [mul_pow] at h
    exact (mul_le_mul h (pow_le_pow_left₀ (abs_nonneg _) hx _) (by positivity) (by positivity)).trans_eq (by ring)
  have hplus : |t+y|≤1+|y| := (abs_add_le _ _).trans (add_le_add_left (htr.trans (min_le_right _ _)) _)
  have hminus : |t-y|≤1+|y| := (abs_sub _ _).trans (add_le_add_left (htr.trans (min_le_right _ _)) _)
  have hh : |correction y t-correction y (-t)-t^3*poly y t|≤
      2*C*B^6*|t| ^6*(1+|y|)^6 := by
    rw [he]
    refine (abs_sub _ _).trans ?_
    have h1 := (hrem _ hp).trans (mul_le_mul_of_nonneg_left (hbound _ hplus) hC.le)
    have h2 := (hrem _ hm).trans (mul_le_mul_of_nonneg_left (hbound _ hminus) hC.le)
    dsimp [P]
    linarith only [h1,h2]
  have he' : (correction y t-correction y (-t))/t^3-poly y t =
      (correction y t-correction y (-t)-t^3*poly y t)/t^3 := by field_simp
  rw [he',abs_div,abs_pow]
  apply (div_le_iff₀ (by positivity : 0 < |t| ^3)).mpr
  exact hh.trans_eq (by ring)

theorem poly_limit (y : ℝ) :
    Tendsto (poly y) (𝓝[≠] 0) (𝓝 (k*(y^3-3*y)/3)) := by
  have hq : ContinuousAt (fun t ↦ correctionQuotient y t) 0 := by
    have hh := correctionQuotient_continuousOn.continuousAt
      ((tDomain_open.preimage continuous_snd).mem_nhds (show (y,(0:ℝ)) ∈ {p : ℝ×ℝ | p.2∈tDomain} from zero_mem_tDomain))
    exact hh.comp (continuous_const.prodMk continuous_id).continuousAt
  have hpos := hq.tendsto.mono_left (nhdsWithin_le_nhds : 𝓝[≠] (0:ℝ) ≤ 𝓝 0)
  have hn : Tendsto (fun t : ℝ ↦ -t) (𝓝 0) (𝓝 0) := by simpa using (continuous_neg.continuousAt (x:=(0:ℝ))).tendsto
  have hneg' : Tendsto (fun t ↦ correctionQuotient y (-t)) (𝓝[≠] 0) (𝓝 (correctionQuotient y 0)) :=
    (hq.tendsto.comp hn).mono_left nhdsWithin_le_nhds
  have H : Tendsto (fun t ↦ (correction y t-correction y (-t))/t^3) (𝓝[≠] 0)
      (𝓝 (k*(y^3-3*y)/3)) := by
    have hh := hpos.add hneg'
    have he : correctionQuotient y 0+correctionQuotient y 0=k*(y^3-3*y)/3 := by simp [correctionQuotient]; ring
    rw [he] at hh
    apply hh.congr'
    filter_upwards [self_mem_nhdsWithin] with t ht
    have ht' : t≠0 := ht
    rw [correction_factor y t,correction_factor y (-t)]
    field_simp
    ring
  obtain ⟨C,hC,r,hr,hrem⟩ := odd_remainder_local
  have hA : ContinuousAt A 0 := by
    unfold A alphaOfT
    apply ContinuousAt.div
    · apply ContinuousAt.div continuous_id.continuousAt
      · fun_prop
      · simp [sqrt_sq_eq_abs,abs_of_pos b_pos,b_pos.ne']
    · fun_prop
    · simp
  have hAp : ∀ᶠ t : ℝ in 𝓝[≠] 0, |A t*(t+y)|≤1 := by
    have h := (hA.mul (continuous_id.add (continuous_const (y:=y))).continuousAt).abs.tendsto
    have h' : Tendsto (fun t ↦ |A t*(t+y)|) (𝓝 0) (𝓝 0) := by
      simpa [A,alphaOfT] using h
    exact ((h'.mono_left (nhdsWithin_le_nhds : 𝓝[≠] (0:ℝ)≤𝓝 0)).eventually (Iio_mem_nhds zero_lt_one)) |>.mono fun _ hx ↦ hx.le
  have hAm : ∀ᶠ t : ℝ in 𝓝[≠] 0, |A t*(t-y)|≤1 := by
    have h := (hA.mul (continuous_id.sub (continuous_const (y:=y))).continuousAt).abs.tendsto
    have h' : Tendsto (fun t ↦ |A t*(t-y)|) (𝓝 0) (𝓝 0) := by
      simpa [A,alphaOfT] using h
    exact ((h'.mono_left (nhdsWithin_le_nhds : 𝓝[≠] (0:ℝ)≤𝓝 0)).eventually (Iio_mem_nhds zero_lt_one)) |>.mono fun _ hx ↦ hx.le
  have hr' : ∀ᶠ t : ℝ in 𝓝[≠] 0, |t|≤r := by
    have h := continuous_abs.continuousAt (x:=(0:ℝ))
    have hh : Tendsto (fun t : ℝ ↦ |t|) (𝓝 0) (𝓝 0) := by simpa using h.tendsto
    exact ((hh.mono_left (nhdsWithin_le_nhds : 𝓝[≠] (0:ℝ)≤𝓝 0)).eventually (Iio_mem_nhds hr)) |>.mono fun _ hx ↦ hx.le
  have he : Tendsto (fun t ↦ (correction y t-correction y (-t))/t^3-poly y t)
      (𝓝[≠] 0) (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    have hb : Tendsto (fun t : ℝ ↦ C*|t|^3*(1+|y|)^6) (𝓝[≠] 0) (𝓝 0) := by
      have h : Tendsto (fun t : ℝ ↦ |t|) (𝓝[≠] 0) (𝓝 0) := by
        have H : Tendsto (fun t : ℝ ↦ |t|) (𝓝 0) (𝓝 0) := by simpa using (continuous_abs.continuousAt (x:=(0:ℝ))).tendsto
        exact H.mono_left nhdsWithin_le_nhds
      simpa using ((h.pow 3).const_mul C).mul_const ((1+|y|)^6)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hb (Eventually.of_forall fun _ ↦ norm_nonneg _)
    filter_upwards [self_mem_nhdsWithin,hr',hAp,hAm] with t ht htr hp hm
    rw [Real.norm_eq_abs]
    exact hrem y t (abs_pos.mpr ht) htr hp hm
  have h := H.sub he
  simpa only [sub_sub_cancel,sub_zero] using h

theorem coefficient_limits :
    Tendsto coeff1 (𝓝[≠] 0) (𝓝 (-k)) ∧
    Tendsto coeff3 (𝓝[≠] 0) (𝓝 (k/3)) ∧
    Tendsto coeff5 (𝓝[≠] 0) (𝓝 0) := by
  have h1 := poly_limit 1
  have h2 := poly_limit 2
  have h3 := poly_limit 3
  have h5 : Tendsto coeff5 (𝓝[≠] 0) (𝓝 0) := by
    have h := ((h3.sub (h2.const_mul 4)).add (h1.const_mul 5)).div_const 120
    have he : (k*((3:ℝ)^3-3*3)/3-4*(k*(2^3-3*2)/3)+5*(k*(1^3-3*1)/3))/120=0 := by ring
    rw [he] at h
    apply h.congr
    intro t
    unfold poly
    ring
  have h3' : Tendsto coeff3 (𝓝[≠] 0) (𝓝 (k/3)) := by
    have h := ((h2.sub (h1.const_mul 2)).sub (h5.const_mul 30)).div_const 6
    have he : (k*((2:ℝ)^3-3*2)/3-2*(k*(1^3-3*1)/3)-30*0)/6=k/3 := by ring
    rw [he] at h
    apply h.congr
    intro t
    unfold poly
    ring
  have h1' : Tendsto coeff1 (𝓝[≠] 0) (𝓝 (-k)) := by
    have h := (h1.sub h3').sub h5
    have he : k*((1:ℝ)^3-3*1)/3-k/3-0= -k := by ring
    rw [he] at h
    apply h.congr
    intro t
    unfold poly
    ring
  exact ⟨h1',h3',h5⟩

theorem jet_remainder_global : ∃ C>0, ∀ x : ℝ,
    |g x-(jet 0+jet 1*x+jet 2*x^2+jet 3*x^3+jet 4*x^4+jet 5*x^5)|≤C*|x|^6 := by
  obtain ⟨C,hC,hrem⟩ := jet_remainder
  obtain ⟨B,hB,hg⟩ := logCDFKernel_deriv_bounds
  let D := |g 0|+2*B+|jet 0|+|jet 1|+|jet 2|+|jet 3|+|jet 4|+|jet 5|
  have hD : 0≤D := by dsimp [D]; positivity
  refine ⟨max C D,hC.trans_le (le_max_left _ _),fun x ↦ ?_⟩
  by_cases hx : |x|≤1
  · exact (hrem x hx).trans (mul_le_mul_of_nonneg_right (le_max_left _ _) (by positivity))
  have hx' : 1≤|x| := (not_le.mp hx).le
  have he (u : ℝ) (hu : u∈uIcc 0 x) : |u|≤|x| := by
    rw [mem_uIcc] at hu
    rcases hu with h|h
    · rw [abs_of_nonneg h.1,abs_of_nonneg (h.1.trans h.2)]; exact h.2
    · rw [abs_of_nonpos h.2,abs_of_nonpos (h.1.trans h.2)]; linarith [h.1]
  have hdiff : |g x-g 0|≤B*(1+|x|)*|x| := by
    have h := (convex_uIcc (0:ℝ) x).norm_image_sub_le_of_norm_deriv_le (C:=B*(1+|x|))
      (f:=g) (fun u _ ↦ (g_smooth 1).differentiable (by norm_num) u)
      (fun u hu ↦ by
        rw [Real.norm_eq_abs]
        exact ((hg u).1).trans (mul_le_mul_of_nonneg_left (by linarith [he u hu]) (by linarith)))
      left_mem_uIcc right_mem_uIcc
    simpa [Real.norm_eq_abs] using h
  have hG : |g x|≤(|g 0|+2*B)*|x|^6 := by
    have ht : |g x|≤|g 0|+|g x-g 0| := by
      have h := abs_add_le (g 0) (g x-g 0)
      rw [show g 0+(g x-g 0)=g x by ring] at h
      exact h
    have h1 := pow_le_pow_right₀ hx' (show 1≤6 by decide : (1:ℕ)≤6)
    have h2 := pow_le_pow_right₀ hx' (show 2≤6 by decide : (2:ℕ)≤6)
    have h0 := one_le_pow₀ hx' (n:=6)
    norm_num at h1
    nlinarith only [ht,hdiff,mul_le_mul_of_nonneg_left h0 (abs_nonneg (g 0)),
      mul_le_mul_of_nonneg_left h1 (show 0≤B by linarith),mul_le_mul_of_nonneg_left h2 (show 0≤B by linarith)]
  let P := jet 0+jet 1*x+jet 2*x^2+jet 3*x^3+jet 4*x^4+jet 5*x^5
  have hP : |P|≤(|jet 0|+|jet 1|+|jet 2|+|jet 3|+|jet 4|+|jet 5|)*|x|^6 := by
    have h (j : ℕ) (hj : j≤6) : |jet j*x^j|≤|jet j| *|x|^6 := by
      rw [abs_mul,abs_pow]
      exact mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hx' hj) (abs_nonneg _)
    have h0 := h 0 (by decide)
    have h1 := h 1 (by decide)
    have h2 := h 2 (by decide)
    have h3 := h 3 (by decide)
    have h4 := h 4 (by decide)
    have h5 := h 5 (by decide)
    norm_num only [pow_zero,mul_one,pow_one] at h0 h1
    unfold P
    refine (abs_add_le _ _).trans ?_
    have hA := abs_add_le (jet 0+jet 1*x+jet 2*x^2+jet 3*x^3) (jet 4*x^4)
    have hB := abs_add_le (jet 0+jet 1*x+jet 2*x^2) (jet 3*x^3)
    have hC := abs_add_le (jet 0+jet 1*x) (jet 2*x^2)
    have hD := abs_add_le (jet 0) (jet 1*x)
    linarith only [h0,h1,h2,h3,h4,h5,hA,hB,hC,hD]
  refine (abs_sub _ _).trans ?_
  change |g x|+|P|≤_
  exact (add_le_add hG hP).trans (by
    rw [← add_mul]
    exact mul_le_mul_of_nonneg_right (by dsimp [D]; linarith [le_max_right C D]) (by positivity))

theorem odd_remainder_global : ∃ C>0, ∃ r>0, ∀ y t : ℝ, 0 < |t| → |t| ≤r →
    |(correction y t-correction y (-t))/t^3-poly y t|≤C*|t| ^3*(1+|y|)^6 := by
  obtain ⟨C,hC,hrem⟩ := jet_remainder_global
  obtain ⟨B,hB,r,hr,hA⟩ := A_local_bound
  refine ⟨2*C*B^6,by positivity,min r 1,lt_min hr zero_lt_one,?_⟩
  intro y t ht htr
  have htn : t≠0 := abs_pos.mp ht
  let P (x : ℝ) := jet 0+jet 1*x+jet 2*x^2+jet 3*x^3+jet 4*x^4+jet 5*x^5
  have he : correction y t-correction y (-t)-t^3*poly y t =
      (g (A t*(t+y))-P (A t*(t+y)))-(g (A t*(t-y))-P (A t*(t-y))) := by
    rw [correction_odd_exact,← odd_poly_identity y t htn]
    unfold P
    ring
  have hbound : ∀ x : ℝ, |x|≤1+|y| → |A t*x|^6≤B^6*|t| ^6*(1+|y|)^6 := by
    intro x hx
    rw [abs_mul,mul_pow]
    have h := pow_le_pow_left₀ (abs_nonneg _) (hA t (htr.trans (min_le_left _ _))) 6
    rw [mul_pow] at h
    exact (mul_le_mul h (pow_le_pow_left₀ (abs_nonneg _) hx _) (by positivity) (by positivity)).trans_eq (by ring)
  have hplus : |t+y|≤1+|y| := (abs_add_le _ _).trans (add_le_add_left (htr.trans (min_le_right _ _)) _)
  have hminus : |t-y|≤1+|y| := (abs_sub _ _).trans (add_le_add_left (htr.trans (min_le_right _ _)) _)
  have hh : |correction y t-correction y (-t)-t^3*poly y t|≤
      2*C*B^6*|t| ^6*(1+|y|)^6 := by
    rw [he]
    refine (abs_sub _ _).trans ?_
    have h1 := (hrem _).trans (mul_le_mul_of_nonneg_left (hbound _ hplus) hC.le)
    have h2 := (hrem _).trans (mul_le_mul_of_nonneg_left (hbound _ hminus) hC.le)
    dsimp [P]
    linarith only [h1,h2]
  have he' : (correction y t-correction y (-t))/t^3-poly y t =
      (correction y t-correction y (-t)-t^3*poly y t)/t^3 := by field_simp
  rw [he',abs_div,abs_pow]
  apply (div_le_iff₀ (by positivity : 0 < |t| ^3)).mpr
  exact hh.trans_eq (by ring)


noncomputable def extCoeff1 (t : ℝ) := if t=0 then -k else coeff1 t
noncomputable def extCoeff3 (t : ℝ) := if t=0 then k/3 else coeff3 t
noncomputable def extCoeff5 (t : ℝ) := if t=0 then 0 else coeff5 t

theorem extCoeff_continuousAt :
    ContinuousAt extCoeff1 0 ∧ ContinuousAt extCoeff3 0 ∧ ContinuousAt extCoeff5 0 := by
  have aux (f : ℝ→ℝ) (c : ℝ) (h : Tendsto f (𝓝[≠] 0) (𝓝 c)) :
      ContinuousAt (fun t ↦ if t=0 then c else f t) 0 := by
    unfold ContinuousAt
    simp only [ite_true]
    have hh : 𝓝 (0:ℝ)=𝓝[≠] 0 ⊔ 𝓝[{0}] 0 := by rw [← nhdsWithin_union,compl_union_self,nhdsWithin_univ]
    rw [hh,tendsto_sup]
    constructor
    · apply h.congr'
      filter_upwards [self_mem_nhdsWithin] with t ht
      exact (ite_eq_right ht).symm
    · rw [nhdsWithin_singleton]
      rw [tendsto_pure_left]
      simpa using fun s hs ↦ mem_of_mem_nhds hs
  exact ⟨aux _ _ coefficient_limits.1,aux _ _ coefficient_limits.2.1,aux _ _ coefficient_limits.2.2⟩

local notation "W" => EuclideanSpace ℝ (Fin 7)

/-- Dimensionless standardization of the first, third and fifth
normalized odd sample moments. The state holds normalized centered
raw moments 1 through 5 and normalized mean and scale errors. -/
noncomputable def m1 (d : ℝ) (u : W) :=
  (u 0-u 5)/(1+d*u 6)
noncomputable def m3 (d : ℝ) (u : W) :=
  (u 2-3*u 5*(1+d*u 1)+3*(d*u 5)^2*u 0-d^2*(u 5)^3)/(1+d*u 6)^3
noncomputable def m5 (d : ℝ) (u : W) :=
  (u 4-5*u 5*(3+d*u 3)+10*(d*u 5)^2*u 2-10*d^2*(u 5)^3*(1+d*u 1)+
    5*(d*u 5)^4*u 0-d^4*(u 5)^5)/(1+d*u 6)^5
noncomputable def oddApprox (dt : ℝ×ℝ) (u : W) :=
  extCoeff1 dt.2*m1 dt.1 u+extCoeff3 dt.2*m3 dt.1 u+extCoeff5 dt.2*m5 dt.1 u

theorem oddApprox_zero (u : W) : oddApprox (0,0) u=k*(u 2-3*u 0)/3 := by
  unfold oddApprox m1 m3 m5 extCoeff1 extCoeff3 extCoeff5
  norm_num
  ring

theorem oddApprox_continuousAt (u : W) :
    ContinuousAt (fun p : (ℝ×ℝ)×W ↦ oddApprox p.1 p.2) ((0,0),u) := by
  have h1 : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ extCoeff1 p.1.2) ((0,0),u) :=
    by
    have h : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ p.1.2) ((0,0),u) := (continuous_snd.comp continuous_fst).continuousAt
    have h0 : ContinuousAt extCoeff1 ((fun p : (ℝ×ℝ)×W ↦ p.1.2) ((0,0),u)) := extCoeff_continuousAt.1
    exact ContinuousAt.comp (f:=fun p : (ℝ×ℝ)×W ↦ p.1.2) h0 h
  have h3 : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ extCoeff3 p.1.2) ((0,0),u) :=
    by
    have h : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ p.1.2) ((0,0),u) := (continuous_snd.comp continuous_fst).continuousAt
    have h0 : ContinuousAt extCoeff3 ((fun p : (ℝ×ℝ)×W ↦ p.1.2) ((0,0),u)) := extCoeff_continuousAt.2.1
    exact ContinuousAt.comp (f:=fun p : (ℝ×ℝ)×W ↦ p.1.2) h0 h
  have h5 : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ extCoeff5 p.1.2) ((0,0),u) :=
    by
    have h : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ p.1.2) ((0,0),u) := (continuous_snd.comp continuous_fst).continuousAt
    have h0 : ContinuousAt extCoeff5 ((fun p : (ℝ×ℝ)×W ↦ p.1.2) ((0,0),u)) := extCoeff_continuousAt.2.2
    exact ContinuousAt.comp (f:=fun p : (ℝ×ℝ)×W ↦ p.1.2) h0 h
  have hc (i : Fin 7) : Continuous (fun p : (ℝ×ℝ)×W ↦ p.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  have hd : Continuous (fun p : (ℝ×ℝ)×W ↦ p.1.1) := continuous_fst.comp continuous_fst
  have hden : Continuous (fun p : (ℝ×ℝ)×W ↦ 1+p.1.1*p.2 6) :=
    continuous_const.add (hd.mul (hc 6))
  have hden0 : (1+(0:ℝ)*u 6)≠0 := by simp
  have hM1 : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ m1 p.1.1 p.2) ((0,0),u) := by
    unfold m1
    exact ((hc 0).sub (hc 5)).continuousAt.div hden.continuousAt hden0
  have hM3 : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ m3 p.1.1 p.2) ((0,0),u) := by
    unfold m3
    apply ContinuousAt.div (by fun_prop) (hden.pow 3).continuousAt
    simp
  have hM5 : ContinuousAt (fun p : (ℝ×ℝ)×W ↦ m5 p.1.1 p.2) ((0,0),u) := by
    unfold m5
    apply ContinuousAt.div (by fun_prop) (hden.pow 5).continuousAt
    simp
  exact ((h1.mul hM1).add (h3.mul hM3)).add (h5.mul hM5)

theorem oddApprox_uniform (R : ℝ) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ dt : ℝ×ℝ, ‖dt‖<δ → ∀ u : W, ‖u‖≤R →
      |oddApprox dt u-k*(u 2-3*u 0)/3|<ε := by
  have hK := isCompact_closedBall (0:W) R
  have hU := ((isCompact_singleton (x:=(0:ℝ×ℝ))).prod hK).uniformContinuousAt_of_continuousAt
    (fun p : (ℝ×ℝ)×W ↦ oddApprox p.1 p.2) (fun ⟨dt,u⟩ hu ↦ by
      obtain rfl := mem_singleton_iff.mp hu.1
      exact oddApprox_continuousAt u) (Metric.dist_mem_uniformity hε)
  obtain ⟨δ,hδ,h⟩ := Metric.mem_uniformity_dist.mp hU
  refine ⟨δ,hδ,fun dt hdt u hu ↦ ?_⟩
  have H := h (a:=((0:ℝ×ℝ),u)) (b:=(dt,u))
    (by simpa [Prod.dist_eq,dist_eq_norm,dist_comm] using hdt)
    ⟨mem_singleton _,by simpa [mem_closedBall,dist_eq_norm] using hu⟩
  change dist (oddApprox (0,0) u) (oddApprox dt u)<ε at H
  rwa [oddApprox_zero,Real.dist_eq,abs_sub_comm] at H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

theorem gaussianMoment_memLp (j : ℕ) : MemLp (fun x : ℝ ↦ x^j) 2 N0 := by
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  simp_rw [← pow_mul]
  exact Asymptotics.Face.StudentT.gaussian_power_integrable (j*2)

noncomputable def raw (sample : IIDSample P N0) (j n : ℕ) (w : Ω) :=
  (sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n,(sample.obs i w)^j)-(n:ℝ)*(∫ x:ℝ,x^j ∂N0))

theorem raw_tight (sample : IIDSample P N0) (j : ℕ) : BoundedInProbability P (raw sample j) := by
  let f : ℝ→ℝ := fun x ↦ x^j
  have hf : Measurable f := by unfold f; fun_prop
  have hLp : MemLp f 2 N0 := gaussianMoment_memLp j
  let X := fun n w ↦ f (sample.obs n w)
  have hLp' := (sample.law 0).memLp_comp hLp
  have hmean : (∫ w,X 0 w ∂P)=(∫ x,f x ∂N0) :=
    (sample.law 0).integral_comp hLp.aestronglyMeasurable
  let Q := gaussianReal 0 Var[X 0;P].toNNReal
  have hg : HasLaw (id : ℝ→ℝ) Q Q := ⟨aemeasurable_id,by simp⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg hLp'
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (sample.identDistrib i 0).comp hf)
  rw [hmean] at hc
  exact boundedInProbability_of_limit (hc.congr (fun n ↦ ae_of_all _ fun w ↦ by simp [raw,X,f]) (ae_of_all _ fun _ ↦ rfl))

theorem vector_tight_of_coords {d : ℕ} (h : 0<d) (X : ℕ→Ω→EuclideanSpace ℝ (Fin d))
    (hX : ∀ i,BoundedInProbability P (fun n w ↦ X n w i)) : BoundedInProbability P X := by
  classical
  intro η hη
  let ζ := min 1 η/(d+1:ℝ≥0∞)
  have hζ : 0<ζ := ENNReal.div_pos (lt_min one_pos hη).ne' (by finiteness)
  choose R hR hRt using fun i ↦ hX i ζ hζ
  let M := ∑ i : Fin d,R i
  have hM : 0≤M := Finset.sum_nonneg fun i _ ↦ hR i
  refine ⟨M,hM,?_⟩
  have htail : ∀ᶠ n in atTop, ∀ i : Fin d, P {w | R i<‖X n w i‖}<ζ := by
    exact Filter.eventually_all.mpr hRt
  filter_upwards [htail] with n hn
  have hsub : {w | M<‖X n w‖}⊆⋃ i : Fin d,{w | R i<‖X n w i‖} := by
    intro w hw
    by_contra hh
    have hle (i : Fin d) : ‖X n w i‖≤R i := not_lt.mp fun h ↦ hh (mem_iUnion.mpr ⟨i,h⟩)
    have hnorm : ‖X n w‖≤∑ i : Fin d,‖X n w i‖ := by
      rw [EuclideanSpace.norm_eq]
      apply sqrt_le_iff.mpr
      exact ⟨Finset.sum_nonneg fun _ _ ↦ norm_nonneg _,Finset.sum_sq_le_sq_sum_of_nonneg fun _ _ ↦ norm_nonneg _⟩
    exact hw.not_ge (hnorm.trans (Finset.sum_le_sum fun i _ ↦ hle i))
  refine (measure_mono hsub).trans_lt ((measure_iUnion_le _).trans_lt ?_)
  rw [tsum_fintype]
  have hsum : (∑ i : Fin d,P {w | R i<‖X n w i‖})≤(d:ℝ≥0∞)*ζ := by
    simpa using Finset.sum_le_sum (fun i (_ : i∈(Finset.univ : Finset (Fin d))) ↦ (hn i).le)
  refine hsum.trans_lt ?_
  have he : (d:ℝ≥0∞)*ζ<min 1 η := by
    have hz : ζ*((d:ℝ≥0∞)+1)=min 1 η := ENNReal.div_mul_cancel (by positivity) (by finiteness)
    have hfin : (d:ℝ≥0∞)*ζ≠∞ := ENNReal.mul_ne_top (by finiteness)
      (ENNReal.div_ne_top ((min_le_left (1:ℝ≥0∞) η).trans_lt (by norm_num)).ne (by positivity))
    rw [← hz,mul_add,mul_one,mul_comm ζ (d:ℝ≥0∞)]
    exact ENNReal.lt_add_right hfin hζ.ne'
  exact he.trans_le (min_le_right _ _)

noncomputable def state (sample : IIDSample P N0) (m : EstimatorSequence Ω V) (n : ℕ) (w : Ω) : W :=
  WithLp.toLp 2 ![raw sample 1 n w,raw sample 2 n w,raw sample 3 n w,raw sample 4 n w,raw sample 5 n w,
    (rootNError m.estimate truth n w) 0,(rootNError m.estimate truth n w) 1]

theorem state_tight (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (SkewNormalHeldScaleRate.heldDomain 1) m) :
    BoundedInProbability P (state sample m) := by
  apply vector_tight_of_coords (by decide)
  have h := SkewNormalHeldScaleRate.competitive_rootN sample m (RateupSnHeldMagnitude.held_competitive sample m hm)
  have hc (i : Fin 3) : BoundedInProbability P (fun n w ↦ rootNError m.estimate truth n w i) := by
    intro η hη
    obtain ⟨R,hR,hR'⟩ := h η hη
    refine ⟨R,hR,?_⟩
    filter_upwards [hR'] with n hn
    exact (measure_mono (s:={w | R<‖rootNError m.estimate truth n w i‖}) (t:={w | R<‖rootNError m.estimate truth n w‖}) (fun w hw ↦ hw.trans_le (PiLp.norm_apply_le _ i))).trans_lt hn
  intro i
  fin_cases i
  · exact raw_tight sample 1
  · exact raw_tight sample 2
  · exact raw_tight sample 3
  · exact raw_tight sample 4
  · exact raw_tight sample 5
  · exact hc 0
  · exact hc 1

theorem oddApprox_eq (sample : IIDSample P N0) (m : EstimatorSequence Ω V) {n : ℕ} (hn : 0<n)
    (w : Ω) (t : ℝ) (ht : t≠0) (_hσ : 0<m.estimate n w 1) :
    oddApprox ((sqrt (n:ℝ))⁻¹,t) (state sample m n w) =
      (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n,poly ((sample.obs i w-m.estimate n w 0)/m.estimate n w 1) t := by
  let N := sqrt (n:ℝ)
  have hN : 0<N := sqrt_pos.2 (Nat.cast_pos.mpr hn)
  have hN2 : N^2=n := sq_sqrt (Nat.cast_nonneg _)
  let μ := m.estimate n w 0
  let σ := m.estimate n w 1
  let S (j : ℕ) := ∑ i ∈ Finset.range n,(sample.obs i w)^j
  have h1 : raw sample 1 n w=N⁻¹*S 1 := by
    unfold raw
    rw [gaussian_odd_moment 1 (by decide),mul_zero,sub_zero]
  have h2 : raw sample 2 n w=N⁻¹*(S 2-n) := by
    unfold raw
    rw [Asymptotics.Face.StudentT.gaussian_even_moments.1,mul_one]
  have h3 : raw sample 3 n w=N⁻¹*S 3 := by
    unfold raw; rw [gaussian_odd_moment 3 (by decide),mul_zero,sub_zero]
  have h4 : raw sample 4 n w=N⁻¹*(S 4-3*n) := by
    unfold raw; rw [Asymptotics.Face.StudentT.gaussian_even_moments.2.1]; ring
  have h5 : raw sample 5 n w=N⁻¹*S 5 := by
    unfold raw; rw [gaussian_odd_moment 5 (by decide),mul_zero,sub_zero]
  have hμ : rootNError m.estimate truth n w 0=N*μ := by simp [rootNError,truth,N,μ]
  have hσ' : rootNError m.estimate truth n w 1=N*(σ-1) := by simp [rootNError,truth,N,σ]
  have hden : 1+N⁻¹*(N*(σ-1))=σ := by rw [← mul_assoc,inv_mul_cancel₀ hN.ne',one_mul]; ring
  have hM1 : m1 N⁻¹ (state sample m n w)=N⁻¹*∑ i ∈ Finset.range n,((sample.obs i w-μ)/σ) := by
    unfold m1 state
    change (raw sample 1 n w-rootNError m.estimate truth n w 0)/(1+N⁻¹*rootNError m.estimate truth n w 1)=_
    rw [h1,hμ,hσ',hden]
    have he : (∑ i ∈ Finset.range n, (sample.obs i w-μ)/σ)=(S 1-(n:ℝ)*μ)/σ := by
      rw [← Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      simp [S]
    rw [he,← hN2]
    field_simp [hN.ne',_hσ.ne']
  have hM3 : m3 N⁻¹ (state sample m n w)=N⁻¹*∑ i ∈ Finset.range n,((sample.obs i w-μ)/σ)^3 := by
    unfold m3 state
    change (raw sample 3 n w-3*rootNError m.estimate truth n w 0*(1+N⁻¹*raw sample 2 n w)+
      3*(N⁻¹*rootNError m.estimate truth n w 0)^2*raw sample 1 n w-N⁻¹^2*(rootNError m.estimate truth n w 0)^3)/
        (1+N⁻¹*rootNError m.estimate truth n w 1)^3=_
    rw [h1,h2,h3,hμ,hσ',hden]
    have he (x : ℝ) : (x-μ)^3=x^3-3*μ*x^2+3*μ^2*x-μ^3 := by ring
    simp_rw [div_pow,he]
    rw [← Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_sub_distrib]
    simp only [← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    simp only [S,pow_one]
    rw [← hN2]
    field_simp [hN.ne',_hσ.ne']
    ring
  have hM5 : m5 N⁻¹ (state sample m n w)=N⁻¹*∑ i ∈ Finset.range n,((sample.obs i w-μ)/σ)^5 := by
    unfold m5 state
    change (raw sample 5 n w-5*rootNError m.estimate truth n w 0*(3+N⁻¹*raw sample 4 n w)+
      10*(N⁻¹*rootNError m.estimate truth n w 0)^2*raw sample 3 n w-
      10*N⁻¹^2*(rootNError m.estimate truth n w 0)^3*(1+N⁻¹*raw sample 2 n w)+
      5*(N⁻¹*rootNError m.estimate truth n w 0)^4*raw sample 1 n w-
      N⁻¹^4*(rootNError m.estimate truth n w 0)^5)/(1+N⁻¹*rootNError m.estimate truth n w 1)^5=_
    rw [h1,h2,h3,h4,h5,hμ,hσ',hden]
    have he (x : ℝ) : (x-μ)^5=x^5-5*μ*x^4+10*μ^2*x^3-10*μ^3*x^2+5*μ^4*x-μ^5 := by ring
    simp_rw [div_pow,he]
    rw [← Finset.sum_div]
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    simp only [S,pow_one]
    rw [← hN2]
    field_simp [hN.ne',_hσ.ne']
    ring
  unfold oddApprox extCoeff1 extCoeff3 extCoeff5
  simp only [ht,ite_false]
  change coeff1 t*m1 N⁻¹ (state sample m n w)+coeff3 t*m3 N⁻¹ (state sample m n w)+
      coeff5 t*m5 N⁻¹ (state sample m n w)=_
  rw [hM1,hM3,hM5]
  simp_rw [poly,Finset.sum_add_distrib,← Finset.mul_sum]
  ring

theorem held_t_bound {p : V} (hp : p∈SkewNormalHeldScaleRate.heldDomain 1) (hσ : 1/2≤p 1)
    {N R : ℝ} (hN : 0<N) (hR : 0≤R) (h : N*|p 1-1|≤R) :
    |tOfGamma (p 2)|≤sqrt (8*R)/sqrt N := by
  let t := tOfGamma (p 2)
  have he : p 1*sqrt (1+t^2)=1 := hp.2
  have he2 := congrArg (fun x : ℝ ↦ x^2) he
  rw [mul_pow,sq_sqrt (by positivity),one_pow] at he2
  have hs : p 1≤1 := RateupSnHeldMagnitude.held_scale_le_one hp
  have hrel : (p 1)^2*t^2=1-(p 1)^2 := by nlinarith only [he2]
  have h1 : (1/4:ℝ)*t^2≤(p 1)^2*t^2 :=
    mul_le_mul_of_nonneg_right (by nlinarith [hσ]) (sq_nonneg _)
  have h2 : 1-(p 1)^2≤2*|p 1-1| := by
    rw [abs_of_nonpos (sub_nonpos.mpr hs)]
    nlinarith [sq_nonneg (p 1-1)]
  have hs' : |p 1-1|≤R/N := (le_div_iff₀ hN).mpr (by simpa [mul_comm] using h)
  rw [← sqrt_sq_eq_abs,← sqrt_div (by positivity : 0≤8*R)]
  apply sqrt_le_sqrt
  change t^2≤8*R/N
  calc
    t^2 ≤ 4*((p 1)^2*t^2) := by linarith only [h1]
    _ = 4*(1-(p 1)^2) := by rw [hrel]
    _ ≤ 8*|p 1-1| := by linarith only [h2]
    _ ≤ 8*R/N := by simpa [mul_div_assoc] using mul_le_mul_of_nonneg_left hs' (by norm_num : (0:ℝ)≤8)

theorem oddScore_identity (sample : IIDSample P N0) (m : EstimatorSequence Ω V) (n : ℕ) (w : Ω) :
    k*(state sample m n w 2-3*state sample m n w 0)/3=2*k*(normalizedScore sample score n w) 2 := by
  change k*(raw sample 3 n w-3*raw sample 1 n w)/3=_
  unfold raw normalizedScore score symmetryScore H3
  rw [gaussian_odd_moment 3 (by decide),gaussian_odd_moment 1 (by decide)]
  simp only [mul_zero,sub_zero,PiLp.smul_apply,WithLp.ofLp_sum,Finset.sum_apply,smul_eq_mul,div_one,sub_zero]
  have he (i : ℕ) : (sample.obs i w)^3-3*sample.obs i w=6*((sample.obs i w)^3-3*sample.obs i w)/6 := by ring
  simp only [Matrix.cons_val_two, pow_one]
  change k*( (√(n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, sample.obs i w ^ 3 - 3*((√(n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, sample.obs i w))/3 = _
  change _ = 2*k*((√(n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, (sample.obs i w ^ 3 - 3*sample.obs i w)/6)
  rw [← Finset.sum_div,Finset.sum_sub_distrib,← Finset.mul_sum]
  ring

/-- Odd branch contrast divided by the signed cubic parameter and
root sample size. At zero we extend it by the ordinary skew score;
the extension makes no assertion about sign at the boundary. -/
noncomputable def oddScore (sample : IIDSample P N0) (m : EstimatorSequence Ω V) (n : ℕ) (w : Ω) :=
  let p := m.estimate n w
  let t := tOfGamma (p 2)
  if t=0 then 2*k*(normalizedScore sample score n w) 2
  else (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n,
    (correction ((sample.obs i w-p 0)/p 1) t-correction ((sample.obs i w-p 0)/p 1) (-t))/t^3

theorem envelope_bound {μ σ : ℝ} (hμ : |μ|≤1) (hσ : 1/2≤σ) (x : ℝ) :
    (1+|(x-μ)/σ|)^6≤(6:ℝ)^6*(1+|x|^6) := by
  have hs : 0<σ := by linarith
  have h : |(x-μ)/σ|≤2*(|x|+1) := by
    rw [abs_div,abs_of_pos hs]
    apply (div_le_iff₀ hs).mpr
    have ht := abs_sub x μ
    nlinarith [mul_le_mul_of_nonneg_right hσ (show 0≤2*(|x|+1) by positivity)]
  have he : 1+|(x-μ)/σ|≤6*max 1 |x| := by
    have h₁ := le_max_left (1:ℝ) |x|
    have h₂ := le_max_right (1:ℝ) |x|
    linarith
  have hP := pow_le_pow_left₀ (by positivity : 0≤1+|(x-μ)/σ|) he 6
  rw [mul_pow] at hP
  refine hP.trans (mul_le_mul_of_nonneg_left ?_ (by positivity))
  rcases le_or_gt |x| 1 with hx|hx
  · rw [max_eq_left hx,one_pow]; exact le_add_of_nonneg_right (by positivity)
  · rw [max_eq_right hx.le]; exact le_add_of_nonneg_left zero_le_one

theorem odd_score_linearization (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (SkewNormalHeldScaleRate.heldDomain 1) m) :
    TendstoInMeasure P (fun n w ↦ oddScore sample m n w-2*k*(normalizedScore sample score n w) 2)
      atTop (fun _ ↦ 0) := by
  let X := state sample m
  have htight := state_tight sample m hm
  let M : ℝ := 1+(∫ x:ℝ,x^6 ∂N0)
  have hM : 0<M := by dsimp [M]; positivity
  let E (n : ℕ) : Set Ω := {w | (n:ℝ)⁻¹*∑ i ∈ Finset.range n,|sample.obs i w|^6≤M}
  have hEa : ∀ᵐ w ∂P, ∀ᶠ n in atTop,w∈E n := by
    have ht := sample.empiricalMean_tendsto_ae (f:=fun x : ℝ ↦ x^6) (by fun_prop) (Asymptotics.Face.StudentT.gaussian_power_integrable 6)
    filter_upwards [ht] with w hw
    filter_upwards [hw.eventually (Iio_mem_nhds (show (∫ x:ℝ,x^6 ∂N0)<M by dsimp [M]; linarith))] with n hn
    change (n:ℝ)⁻¹*∑ i ∈ Finset.range n,|sample.obs i w|^6≤M
    simp_rw [show ∀ x : ℝ, |x|^6=x^6 from fun x ↦ (show Even (6:ℕ) by decide).pow_abs x]
    exact hn.le
  have hEm (n : ℕ) : NullMeasurableSet (E n) P := by
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦ ((continuous_abs.measurable.comp_aemeasurable (sample.law i).aemeasurable).pow_const 6)).const_mul _).nullMeasurableSet_preimage measurableSet_Iic
  have hE := nullEvent_failure hEm hEa
  obtain ⟨C,hC,r,hr,hrem⟩ := odd_remainder_global
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let ζ := min 1 η/4
  have hζ : 0<ζ := ENNReal.div_pos (lt_min one_pos hη).ne' (by norm_num)
  obtain ⟨R,hR,hRt⟩ := htight ζ hζ
  obtain ⟨δ,hδ,huni⟩ := oddApprox_uniform R (half_pos hε)
  let N (n : ℕ) := sqrt (n:ℝ)
  let K := sqrt (8*R)
  have hN : Tendsto N atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hK : 0≤K := sqrt_nonneg _
  have hnear : Tendsto (fun n ↦ R/N n) atTop (𝓝 0) := tendsto_const_nhds.div_atTop hN
  have ht : Tendsto (fun n ↦ K/sqrt (N n)) atTop (𝓝 0) := tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp hN)
  have hd : Tendsto (fun n ↦ (N n)⁻¹) atTop (𝓝 0) := hN.inv_tendsto_atTop
  have hsmall : Tendsto (fun n ↦ C*K^3*6^6*(1+M)/sqrt (N n)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp hN)
  filter_upwards [hRt,hm.eventually (Iio_mem_nhds hζ),hE.eventually (Iio_mem_nhds hζ),
    hnear.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2)),ht.eventually (Iio_mem_nhds (lt_min hr hδ)),
    hd.eventually (Iio_mem_nhds hδ),hsmall.eventually (Iio_mem_nhds (half_pos hε)),
    eventually_gt_atTop (0:ℕ)] with n hnR hnfit hnE hnnear hnt hnd hns hn
  let B := {w | R<‖X n w‖}
  let F := {w | ¬ (m.estimate n w∈SkewNormalHeldScaleRate.heldDomain 1 ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) (SkewNormalHeldScaleRate.heldDomain 1) (m.estimate n w))}
  have hsub : {w | ε≤‖(oddScore sample m n w-2*k*(normalizedScore sample score n w) 2)-0‖}
      ⊆ B∪F∪(E n)ᶜ := by
    intro w hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    let p := m.estimate n w
    let t := tOfGamma (p 2)
    let u := X n w
    have hu : ‖u‖≤R := not_lt.mp hh.1.1
    have hf : p∈SkewNormalHeldScaleRate.heldDomain 1 := (not_not.mp hh.1.2).1
    have hE' : w∈E n := not_not.mp hh.2
    have hNpos : 0<N n := sqrt_pos.2 (Nat.cast_pos.mpr hn)
    have h5 : |N n*p 0|≤R := (by simpa [u,X,state,rootNError,truth,N,Real.norm_eq_abs] using PiLp.norm_apply_le u 5 : |N n*p 0|≤‖u‖).trans hu
    have h6 : |N n*(p 1-1)|≤R := (by simpa [u,X,state,rootNError,truth,N,Real.norm_eq_abs] using PiLp.norm_apply_le u 6 : |N n*(p 1-1)|≤‖u‖).trans hu
    rw [abs_mul,abs_of_pos hNpos] at h5 h6
    have hμ : |p 0|≤1 := ((le_div_iff₀ hNpos).mpr (by simpa [mul_comm] using h5)).trans (by linarith)
    have hs : 1/2≤p 1 := by
      have h := (le_div_iff₀ hNpos).mpr (by simpa [mul_comm] using h6 : |p 1-1| *N n≤R)
      linarith [(abs_le.mp h).1]
    have htb : |t|≤K/sqrt (N n) := held_t_bound hf hs hNpos hR h6
    by_cases ht0 : t=0
    · exact hε.not_ge (by simpa [oddScore,t,p,ht0] using hw)
    have hdt : ‖((N n)⁻¹,t)‖<δ := by
      rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_nonneg (inv_nonneg.mpr hNpos.le),max_lt_iff]
      exact ⟨hnd,htb.trans_lt (hnt.trans_le (min_le_right _ _))⟩
    have hup := huni _ hdt u hu
    have hA := oddApprox_eq sample m hn w t ht0 (by linarith : 0<p 1)
    have hp : |t|≤r := htb.trans (hnt.le.trans (min_le_left _ _))
    let y (i : ℕ) := (sample.obs i w-p 0)/p 1
    let D (i : ℕ) := (correction (y i) t-correction (y i) (-t))/t^3-poly (y i) t
    have hsum : |(N n)⁻¹*∑ i ∈ Finset.range n,D i|<ε/2 := by
      rw [abs_mul,abs_of_nonneg (inv_nonneg.mpr hNpos.le)]
      refine (mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) (inv_nonneg.mpr hNpos.le)).trans_lt ?_
      have hb : ∑ i ∈ Finset.range n,|D i|≤∑ i ∈ Finset.range n,C*|t|^3*(6^6*(1+|sample.obs i w|^6)) := by
        apply Finset.sum_le_sum
        intro i _
        exact (hrem (y i) t (abs_pos.mpr ht0) hp).trans
          (mul_le_mul_of_nonneg_left (envelope_bound hμ hs _) (by positivity))
      refine (mul_le_mul_of_nonneg_left hb (inv_nonneg.mpr hNpos.le)).trans_lt ?_
      simp_rw [← mul_assoc,← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
      have hE'' : ∑ i ∈ Finset.range n,|sample.obs i w|^6≤(n:ℝ)*M := by
        have h : (n:ℝ)⁻¹*∑ i ∈ Finset.range n,|sample.obs i w|^6≤M := hE'
        rwa [← div_eq_inv_mul,div_le_iff₀ hn0,mul_comm] at h
      have hB : (N n)⁻¹*(C*|t|^3*6^6*((n:ℝ)+∑ i ∈ Finset.range n,|sample.obs i w|^6))≤
          (N n)⁻¹*(C*(K/sqrt (N n))^3*6^6*((n:ℝ)*(1+M))) := by
        apply mul_le_mul_of_nonneg_left _ (inv_nonneg.mpr hNpos.le)
        gcongr
        linarith
      simp only [mul_one]
      refine hB.trans_lt ?_
      have he : (N n)⁻¹*(C*(K/sqrt (N n))^3*6^6*((n:ℝ)*(1+M)))=
          C*K^3*6^6*(1+M)/sqrt (N n) := by
        have hn2 : (N n)^2=n := sq_sqrt (Nat.cast_nonneg _)
        rw [← hn2,div_pow]
        field_simp [hNpos.ne',(sqrt_pos.2 hNpos).ne']
        rw [sq_sqrt hNpos.le]
        ring
      rwa [he]
    have hdiff : oddScore sample m n w-oddApprox ((N n)⁻¹,t) u=(N n)⁻¹*∑ i ∈ Finset.range n,D i := by
      rw [show oddScore sample m n w=(N n)⁻¹*∑ i ∈ Finset.range n,(correction (y i) t-correction (y i) (-t))/t^3 by simp [oddScore,t,p,N,y,ht0]]
      rw [show oddApprox ((N n)⁻¹,t) u=(N n)⁻¹*∑ i ∈ Finset.range n,poly (y i) t from hA]
      simp [D,Finset.sum_sub_distrib,mul_sub]
    have hu' : |oddApprox ((N n)⁻¹,t) u-2*k*(normalizedScore sample score n w) 2|<ε/2 := by
      rw [← oddScore_identity sample m n w]
      exact hup
    have hfinal := abs_add_le (oddScore sample m n w-oddApprox ((N n)⁻¹,t) u)
      (oddApprox ((N n)⁻¹,t) u-2*k*(normalizedScore sample score n w) 2)
    rw [sub_add_sub_cancel,hdiff] at hfinal
    have hw' : ε≤|oddScore sample m n w-2*k*(normalizedScore sample score n w) 2| := by
      simpa [Real.norm_eq_abs] using hw
    linarith only [hfinal,hsum,hu',hw']
  calc
    _ ≤ P (B∪F∪(E n)ᶜ) := measure_mono hsub
    _ ≤ P B+P F+P (E n)ᶜ := (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)
    _ < η := by
      have H := ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnfit) hnE
      have hζ' : ζ+ζ+ζ≤η := by
        calc _ = ζ*3 := by ring
          _ ≤ ζ*4 := by gcongr; norm_num
          _ = min 1 η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
          _ ≤ η := min_le_right _ _
      exact H.trans_le hζ'

/-- Reflection in the signed cubic coordinate preserves the held-scale slice. -/
theorem t_neg (g : ℝ) : tOfGamma (-g) = -tOfGamma g := by
  apply (show Odd (3:ℕ) by decide).strictMono_pow.injective
  change (tOfGamma (-g))^3 = (-tOfGamma g)^3
  rw [tOfGamma_cube,neg_pow,tOfGamma_cube]
  ring

theorem reflected_maximum_sign (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (n : ℕ) (w : Ω) (hn : 0<n)
    (hp : m.estimate n w∈SkewNormalHeldScaleRate.heldDomain 1)
    (hm : IsMaxOn (sampleLogLikelihood sample logDensity n w)
      (SkewNormalHeldScaleRate.heldDomain 1) (m.estimate n w)) :
    tOfGamma (m.estimate n w 2) * oddScore sample m n w ≥ 0 := by
  let p := m.estimate n w
  let t := tOfGamma (p 2)
  let q : V := WithLp.toLp 2 ![p 0,p 1,-p 2]
  have hq : q∈SkewNormalHeldScaleRate.heldDomain 1 := by
    refine ⟨⟨hp.1.1,?_⟩,?_⟩
    change |-p 2|<gstar
    rw [abs_neg]; exact hp.1.2
    change p 1*sqrt (1+(tOfGamma (-p 2))^2)=1
    rw [t_neg,neg_sq]
    exact hp.2
  have hmax := hm hq
  have hd : 0≤∑ i ∈ Finset.range n,
      (correction ((sample.obs i w-p 0)/p 1) t-correction ((sample.obs i w-p 0)/p 1) (-t)) := by
    have he : (sampleLogLikelihood sample logDensity n w p)-
        sampleLogLikelihood sample logDensity n w q = ∑ i ∈ Finset.range n,
          (correction ((sample.obs i w-p 0)/p 1) t-correction ((sample.obs i w-p 0)/p 1) (-t)) := by
      unfold sampleLogLikelihood
      rw [← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro i _
      rw [logDensity_kernel _ hp.1,logDensity_kernel _ hq.1]
      change _ + centeredCorrection (_,p 2) - (_ + centeredCorrection (_,-p 2)) = _
      simp only [centeredCorrection,t_neg,t]
      rw [show q 0=p 0 from rfl,show q 1=p 1 from rfl]
      ring
    rw [← he]
    exact sub_nonneg.mpr hmax
  by_cases hz : t=0
  · change 0≤t*_
    rw [hz,zero_mul]
  change 0≤t*oddScore sample m n w
  have hf : oddScore sample m n w =
      (sqrt (n:ℝ))⁻¹ * ((∑ i ∈ Finset.range n,
      (correction ((sample.obs i w-p 0)/p 1) t-correction ((sample.obs i w-p 0)/p 1) (-t)))/t^3) := by
    have hz' : tOfGamma (m.estimate n w 2) ≠ 0 := hz
    simp only [oddScore,hz',ite_false,← Finset.sum_div]
    rfl
  rw [hf]
  have he : t*((sqrt (n:ℝ))⁻¹ * ((∑ i ∈ Finset.range n,
      (correction ((sample.obs i w-p 0)/p 1) t-correction ((sample.obs i w-p 0)/p 1) (-t)))/t^3)) =
      (sqrt (n:ℝ))⁻¹ * ((∑ i ∈ Finset.range n,
      (correction ((sample.obs i w-p 0)/p 1) t-correction ((sample.obs i w-p 0)/p 1) (-t)))/t^2) := by
    field_simp
  rw [he]
  positivity

end Asymptotics.RateupSnOddExpansion
end
