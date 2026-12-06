module

public import Asymptotics.Families.NIGBoundaryBesselSecond
public import UnivariateML.Family.NIGCollapse
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.NIGBoundaryNormalSeam
open UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel

/-- The standardized normal chart: A is the skewness divided by 3,
B is the remaining positive shape direction, and T=A²+B. -/
noncomputable def T (a b : ℝ) := a^2+b
noncomputable def D (a b x : ℝ) := (1+a*x)^2+b*x^2
noncomputable def alpha (a b : ℝ) := sqrt (T a b)/b
noncomputable def beta (a b : ℝ) := a/b
noncomputable def delta (a b : ℝ) := sqrt b/T a b
noncomputable def y (a b x : ℝ) := x+a/T a b

theorem D_pos {a b x : ℝ} (hb : 0<b) : 0<D a b x := by
  unfold D
  by_cases hx : x=0
  · simp [hx]
  · exact add_pos_of_nonneg_of_pos (sq_nonneg _) (mul_pos hb (sq_pos_of_ne_zero hx))

theorem denominator_pos {a b x : ℝ} (hb : 0<b) : 0<sqrt (D a b x)+1+a*x := by
  by_cases hx : x=0
  · simp [hx,D]
  · have H : |1+a*x|<sqrt (D a b x) := by
      apply (sq_lt_sq₀ (abs_nonneg _) (sqrt_nonneg _)).mp
      rw [sq_abs,sq_sqrt (D_pos hb).le]
      unfold D
      exact lt_add_of_pos_right _ (mul_pos hb (sq_pos_of_ne_zero hx))
    linarith [neg_abs_le (1+a*x)]

/-- Exact rationalized standardized NIG natural exponent in the moment
chart; the expression has an ordinary normal limit at (0,0). -/
theorem exponent_chart {a b x : ℝ} (hb : 0<b) :
    exponent (alpha a b) (beta a b) (delta a b) (y a b x) =
      x^2/(sqrt (D a b x)+1+a*x) := by
  let t := T a b
  have ht : 0<t := by unfold t T; positivity
  have hst : 0<sqrt t := sqrt_pos.mpr ht
  have hs : (sqrt t)^2=t := sq_sqrt ht.le
  have hsb : (sqrt b)^2=b := sq_sqrt hb.le
  have hQ : q (delta a b) (y a b x)=sqrt (D a b x)/sqrt t := by
    apply (sq_eq_sq₀ (sqrt_nonneg _) (by positivity)).mp
    unfold delta y
    rw [sq_sqrt (by positivity),div_pow,hsb,div_pow,sq_sqrt (D_pos hb).le,hs]
    change b/t^2+(x+a/t)^2=D a b x/t
    field_simp
    unfold D
    dsimp [t,T]
    ring
  have hγ : sqrt ((alpha a b)^2-(beta a b)^2)=1/sqrt b := by
    apply (sq_eq_sq₀ (sqrt_nonneg _) (by positivity)).mp
    unfold alpha beta
    have H : (sqrt (T a b)/b)^2-(a/b)^2=1/b := by
      rw [div_pow,sq_sqrt ht.le,div_pow]
      dsimp [t,T]
      field_simp
      ring
    rw [H,div_pow,hsb,one_pow]
    rw [sq_sqrt (by positivity)]
  unfold exponent
  rw [hQ,hγ]
  change sqrt t/b*(sqrt (D a b x)/sqrt t)-a/b*(x+a/t)-
      (sqrt b/t)*(1/sqrt b)=_
  have hD := sq_sqrt (D_pos (a:=a) (x:=x) hb).le
  have hden := denominator_pos (a:=a) (x:=x) hb
  have he : sqrt t/b*(sqrt (D a b x)/sqrt t)-a/b*(x+a/t)-
      (sqrt b/t)*(1/sqrt b)=(sqrt (D a b x)-1-a*x)/b := by
    field_simp [hst.ne',hb.ne',ht.ne',sqrt_ne_zero'.mpr hb]
    dsimp [t,T]
    ring
  rw [he]
  apply (div_eq_div_iff hb.ne' hden.ne').mpr
  unfold D at hD ⊢
  nlinarith

theorem q_chart {a b x : ℝ} (hb : 0<b) :
    q (delta a b) (y a b x)=sqrt (D a b x)/sqrt (T a b) := by
  have ht : 0<T a b := by unfold T; positivity
  apply (sq_eq_sq₀ (sqrt_nonneg _) (by positivity)).mp
  unfold delta y
  rw [sq_sqrt (by positivity),div_pow,sq_sqrt hb.le,div_pow,
    sq_sqrt (D_pos hb).le,sq_sqrt ht.le]
  field_simp
  unfold T D
  ring

/-- Exact standardized log-density formula in nonsingular polynomial
shape coordinates. The only Bessel term has argument sqrt(D)/B. -/
theorem log_density_chart {a b x : ℝ} (hb : 0<b) :
    log (density (alpha a b) (beta a b) (delta a b) (y a b x)) =
      -log (2*π)/2-3*log (D a b x)/4 -
      x^2/(sqrt (D a b x)+1+a*x)+log (normalized (sqrt (D a b x)/b)) := by
  have ht : 0<T a b := by unfold T; positivity
  have hD := D_pos (a:=a) (x:=x) hb
  have ha : 0<alpha a b := by unfold alpha; positivity
  have hd : 0<delta a b := by unfold delta; positivity
  have hq : 0<q (delta a b) (y a b x) := by rw [q_chart hb]; positivity
  have hz : 0<sqrt (D a b x)/b := by positivity
  have harg : alpha a b*q (delta a b) (y a b x)=sqrt (D a b x)/b := by
    rw [q_chart hb]
    unfold alpha
    field_simp
  rw [density_eq_normalized ha hd,harg,
    log_mul (by positivity) (zero_lt_one.trans_le (normalized_bounds hz).1).ne',
    log_mul (by positivity) (exp_pos _).ne',log_exp,exponent_chart hb]
  have he : log (sqrt (alpha a b*(delta a b)^2/
        (2*π*(q (delta a b) (y a b x))^3))) =
      -log (2*π)/2-3*log (D a b x)/4 := by
    rw [log_sqrt (by positivity),log_div (by positivity) (by positivity),
      log_mul ha.ne' (by positivity),log_pow,
      log_mul (by positivity) (by positivity),log_pow,q_chart hb]
    unfold alpha delta
    rw [log_div (by positivity) hb.ne',log_div (by positivity) ht.ne',
      log_div (by positivity) (by positivity),log_sqrt ht.le,log_sqrt hb.le,log_sqrt hD.le]
    ring
  rw [he]
  ring

/-- Smooth first-order replacement of the exact apex log density. -/
noncomputable def smoothLog (a b x : ℝ) :=
  -log (2*π)/2-3*log (D a b x)/4 -
    x^2/(sqrt (D a b x)+1+a*x)+3*b/(8*sqrt (D a b x))

/-- Pointwise error bound for the smooth normal seam; valid on the
whole open shape chart, with a data-dependent denominator. -/
theorem log_density_error {a b x : ℝ} (hb : 0<b) :
    smoothLog a b x - 33*b^2/(128*D a b x) ≤
      log (density (alpha a b) (beta a b) (delta a b) (y a b x)) ∧
    log (density (alpha a b) (beta a b) (delta a b) (y a b x)) ≤ smoothLog a b x := by
  have hD := D_pos (a:=a) (x:=x) hb
  have hz : 0<sqrt (D a b x)/b := by positivity
  have h := NIGBoundaryBessel.log_normalized_first_order hz
  have he : 3/(8*(sqrt (D a b x)/b))=3*b/(8*sqrt (D a b x)) := by field_simp
  have he' : 33/(128*(sqrt (D a b x)/b)^2)=33*b^2/(128*D a b x) := by
    rw [div_pow,sq_sqrt hD.le]
    field_simp
  rw [he,he'] at h
  rw [log_density_chart hb]
  unfold smoothLog
  exact ⟨by linarith [h.1],by linarith [h.2]⟩

/-- The exact first derivative of the smooth seam along every local
shape ray. The two coefficients are H3/2 and H4/8. -/
theorem smooth_ray_derivative (p q x : ℝ) :
    HasDerivAt (fun r : ℝ ↦ smoothLog (p*r) (q*r) x)
      (p*(x^3-3*x)/2+q*(x^4-6*x^2+3)/8) 0 := by
  have hD : HasDerivAt (fun r : ℝ ↦ D (p*r) (q*r) x)
      (2*p*x+q*x^2) 0 := by
    unfold D
    convert ((((hasDerivAt_id (0:ℝ)).const_mul p).mul_const x).const_add 1).pow 2 |>.add
      (((hasDerivAt_id (0:ℝ)).const_mul q).mul_const (x^2)) using 1 <;>
      simp <;> try ring
    funext r
    simp [Pi.add_apply,Pi.pow_apply]
    ring
  have hD0 : D (p*0) (q*0) x=1 := by simp [D]
  have hs := hD.sqrt (by rw [hD0]; norm_num)
  have hl := hD.log (by rw [hD0]; norm_num)
  have hden := ((hs.add_const 1).add (((hasDerivAt_id (0:ℝ)).const_mul p).mul_const x))
  have hd0 : sqrt (D (p*0) (q*0) x)+1+p*0*x=2 := by norm_num [D]
  have hR := (hasDerivAt_const (0:ℝ) (x^2)).div hden (by norm_num [Pi.add_apply,D])
  have hB := (((hasDerivAt_id (0:ℝ)).const_mul q).const_mul 3).div
      (hs.const_mul 8) (by simp [D])
  have h := (((hasDerivAt_const (0:ℝ) (-log (2*π)/2)).sub
    ((hl.const_mul 3).div_const 4)).sub hR).add hB
  convert h using 1
  · rfl
  · simp [Pi.add_apply,D]
    ring

/-- Actual NIG log-density derivative through the normal face along
every strictly inward linear shape ray. -/
theorem ray_score_limit (p q x : ℝ) (hq : 0<q) :
    Tendsto (fun r : ℝ ↦
      (log (density (alpha (p*r) (q*r)) (beta (p*r) (q*r))
        (delta (p*r) (q*r)) (y (p*r) (q*r) x)) -
        (-log (2*π)/2-x^2/2))/r) (𝓝[>] 0)
      (𝓝 (p*(x^3-3*x)/2+q*(x^4-6*x^2+3)/8)) := by
  let F (r : ℝ) := smoothLog (p*r) (q*r) x
  have hF0 : F 0 = -log (2*π)/2-x^2/2 := by
    norm_num [F,smoothLog,D]
  have hdiff := (smooth_ray_derivative p q x).hasDerivWithinAt (s:=Ioi (0:ℝ))
  have hlim := (hasDerivWithinAt_iff_tendsto_slope' (by simp : (0:ℝ)∉Ioi 0)).mp hdiff
  have hupper : Tendsto (fun r : ℝ ↦ (F r-F 0)/r) (𝓝[>] 0)
      (𝓝 (p*(x^3-3*x)/2+q*(x^4-6*x^2+3)/8)) := by
    apply hlim.congr
    intro r
    rw [slope_def_field,sub_zero]
  have hD : Tendsto (fun r : ℝ ↦ D (p*r) (q*r) x) (𝓝[>] 0) (𝓝 1) := by
    have hc : Continuous (fun r : ℝ ↦ D (p*r) (q*r) x) := by unfold D; fun_prop
    have h := hc.continuousAt (x:=(0:ℝ)) |>.continuousWithinAt (s:=Ioi (0:ℝ))
    change Tendsto _ (𝓝[>] 0) (𝓝 (D (p*0) (q*0) x)) at h
    simpa [D] using h
  have hrem : Tendsto (fun r : ℝ ↦ 33*q^2*r/(128*D (p*r) (q*r) x))
      (𝓝[>] 0) (𝓝 0) := by
    have hr : Tendsto (fun r : ℝ ↦ r) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    have h := (hr.const_mul (33*q^2)).div (hD.const_mul 128) (by norm_num)
    simp only [mul_zero,mul_one,zero_div] at h
    apply h.congr
    intro r
    rfl
  have hlower := hupper.sub hrem
  rw [sub_zero] at hlower
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlower hupper
  · filter_upwards [self_mem_nhdsWithin] with r hr
    have hrp : 0<r := hr
    have he := (log_density_error (a:=p*r) (x:=x) (mul_pos hq hrp)).1
    rw [← hF0]
    apply (le_div_iff₀ hrp).mpr
    have hcancel : ((F r-F 0)/r-33*q^2*r/(128*D (p*r) (q*r) x))*r =
        F r-F 0-33*(q*r)^2/(128*D (p*r) (q*r) x) := by
      field_simp [hrp.ne', (D_pos (a:=p*r) (x:=x) (mul_pos hq hrp)).ne']
    rw [hcancel]
    dsimp [F] at *
    linarith
  · filter_upwards [self_mem_nhdsWithin] with r hr
    have hrp : 0<r := hr
    rw [← hF0]
    apply div_le_div_of_nonneg_right _ hrp.le
    exact sub_le_sub_right (log_density_error (a:=p*r) (x:=x) (mul_pos hq hrp)).2 _

/-- Completing the square gives a global Bessel-argument lower bound,
independent of the observation. This is particularly important at
unbounded Gaussian samples. -/
theorem bessel_argument_lower {a b x : ℝ} (hb : 0<b) :
    1/T a b≤sqrt (D a b x)/b := by
  have ht : 0<T a b := by unfold T; positivity
  have hbt : b≤T a b := by unfold T; linarith [sq_nonneg a]
  have hd : b/T a b≤D a b x := by
    apply (div_le_iff₀ ht).mpr
    unfold D T
    nlinarith only [sq_nonneg ((a^2+b)*x+a)]
  have hb1 : b/T a b≤1 := (div_le_one₀ ht).mpr hbt
  have hb0 : 0≤b/T a b := by positivity
  have hsq : (b/T a b)^2≤b/T a b := by nlinarith only [mul_nonneg hb0 (sub_nonneg.mpr hb1)]
  have hroot : b/T a b≤sqrt (D a b x) := by
    apply (sq_le_sq₀ hb0 (sqrt_nonneg _)).mp
    rw [sq_sqrt (D_pos hb).le]
    exact hsq.trans hd
  apply (le_div_iff₀ hb).mpr
  convert hroot using 1
  ring

/-- Uniform cubic log-Bessel error for every observation, without a
bounded sample assumption. Only the remaining elementary smooth
terms still need stochastic Taylor control. -/
theorem bessel_uniform_cubic {a b x : ℝ} (hb : 0<b) (ht1 : T a b≤1) :
    |log (normalized (sqrt (D a b x)/b)) -
      (3*b/(8*sqrt (D a b x))-3*b^2/(16*D a b x))|≤(T a b)^3 := by
  have ht : 0<T a b := by unfold T; positivity
  have hz : 0<sqrt (D a b x)/b := by positivity [D_pos (a:=a) (x:=x) hb]
  have hzi : 1≤sqrt (D a b x)/b :=
    ((one_le_div₀ ht).mpr ht1).trans (bessel_argument_lower hb)
  have H := NIGBoundaryBesselSecond.log_normalized_second_order hzi
  have h1 : 3/(8*(sqrt (D a b x)/b))=3*b/(8*sqrt (D a b x)) := by field_simp
  have h2 : 3/(16*(sqrt (D a b x)/b)^2)=3*b^2/(16*D a b x) := by
    rw [div_pow,sq_sqrt (D_pos hb).le]
    field_simp
  rw [h1,h2] at H
  apply H.trans
  rw [one_div,← inv_pow]
  apply pow_le_pow_left₀ (inv_nonneg.mpr hz.le)
  rw [inv_le_comm₀ hz ht]
  simpa only [one_div] using (bessel_argument_lower (a:=a) (x:=x) hb)
  
/-- The second-order smooth extension of the actual NIG log density. -/
noncomputable def smoothSecond (a b x : ℝ) :=
  smoothLog a b x-3*b^2/(16*D a b x)

theorem log_density_cubic {a b x : ℝ} (hb : 0<b) (ht1 : T a b≤1) :
    |log (density (alpha a b) (beta a b) (delta a b) (y a b x)) -
      smoothSecond a b x|≤(T a b)^3 := by
  rw [log_density_chart hb]
  unfold smoothSecond smoothLog
  have he : -log (2*π)/2-3*log (D a b x)/4-
      x^2/(sqrt (D a b x)+1+a*x)+log (normalized (sqrt (D a b x)/b))-
      (-log (2*π)/2-3*log (D a b x)/4-
      x^2/(sqrt (D a b x)+1+a*x)+3*b/(8*sqrt (D a b x))-3*b^2/(16*D a b x)) =
      log (normalized (sqrt (D a b x)/b))-
      (3*b/(8*sqrt (D a b x))-3*b^2/(16*D a b x)) := by ring
  rw [he]
  exact bessel_uniform_cubic hb ht1

/-- Summed Bessel remainder, uniformly in *all* sample vectors.
On a root-n bounded shape window n*T³ tends to zero. -/
theorem sample_log_cubic {n : ℕ} {a b : ℝ} (hb : 0<b) (ht1 : T a b≤1)
    (x : Fin n → ℝ) :
    |(∑ i,log (density (alpha a b) (beta a b) (delta a b) (y a b (x i))))-
      (∑ i,smoothSecond a b (x i))|≤(n:ℝ)*(T a b)^3 := by
  rw [← Finset.sum_sub_distrib]
  calc
    _≤∑ i,|log (density (alpha a b) (beta a b) (delta a b) (y a b (x i)))-
      smoothSecond a b (x i)| := Finset.abs_sum_le_sum_abs _ _
    _≤∑ _i : Fin n,(T a b)^3 := Finset.sum_le_sum fun _ _ ↦ log_density_cubic hb ht1
    _=_ := by simp

#print axioms log_density_cubic
#print axioms sample_log_cubic
#print axioms bessel_argument_lower
#print axioms bessel_uniform_cubic
#print axioms ray_score_limit
#print axioms log_density_error
#print axioms smooth_ray_derivative
#print axioms q_chart
#print axioms log_density_chart
#print axioms D_pos
#print axioms denominator_pos
#print axioms exponent_chart
end Asymptotics.NIGBoundaryNormalSeam
end
