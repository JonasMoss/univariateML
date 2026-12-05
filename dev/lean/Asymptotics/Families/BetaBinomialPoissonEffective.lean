module

public import Asymptotics.Families.BetaBinomialGrowingRecovery
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.BetaBinomialPoissonEffective
noncomputable section

/-- The exact successive mass ratio in the mean/inverse-shape/inverse-size
chart, after removing the factor j+1. -/
def scaledRatio (m u k j : ℝ) : ℝ :=
  m*(1-k*j)*(1+u*j)/(1+m*(u-k)-m*u*k*(j+1))

theorem ratio_eq {m u k : ℝ} (hm : 0<m) (hu : 0<u) (hk : 0<k)
    (j : ℝ) :
    BetaBinomialGrowingRecovery.ratio k⁻¹ u⁻¹ (u⁻¹*(k⁻¹/m-1)) j=
      scaledRatio m u k j := by
  unfold BetaBinomialGrowingRecovery.ratio scaledRatio
  have he : u⁻¹*(k⁻¹/m-1)+k⁻¹-j-1=
      (1+m*(u-k)-m*u*k*(j+1))/(m*u*k) := by
    field_simp [hm.ne',hu.ne',hk.ne']
    ring
  rw [he,div_div_eq_mul_div]
  congr 1
  field_simp [hu.ne',hk.ne']

def effectiveDispersion (m u k : ℝ) := u-k-(m+1)*k^2

def denominator (m u k j : ℝ) := 1+m*(u-k)-m*u*k*(j+1)

def quadraticScoreDifference (m j : ℝ) := j-m
def cubicScoreDifference (m j : ℝ) := -j^2+(2*m+1)*j-m^2

/-- Exact second-order decomposition, before any asymptotic approximation.
The last numerator term is the mixed cubic remainder. -/
theorem scaledRatio_increment {m u k j : ℝ} (hD : denominator m u k j≠0) :
    scaledRatio m u k j-m =
      m*(effectiveDispersion m u k*quadraticScoreDifference m j+
        k^2*cubicScoreDifference m j+
        k*(u-k)*(m*(j+1)-j^2))/denominator m u k j := by
  apply (eq_div_iff hD).mpr
  change (m*(1-k*j)*(1+u*j)/denominator m u k j-m)*denominator m u k j=_
  rw [sub_mul,div_mul_cancel₀ _ hD]
  unfold denominator effectiveDispersion quadraticScoreDifference cubicScoreDifference
  ring

/-- The linear and squared-size effective coordinates have independent
signatures already in cells zero and one. -/
theorem score_differences_independent {m : ℝ} (hm : 0<m) {d s : ℝ}
    (h0 : d*quadraticScoreDifference m 0+s*cubicScoreDifference m 0=0)
    (h1 : d*quadraticScoreDifference m 1+s*cubicScoreDifference m 1=0) :
    d=0 ∧ s=0 := by
  unfold quadraticScoreDifference cubicScoreDifference at *
  have hd : d=-m*s := by
    have hh : m*(d+m*s)=0 := by nlinarith only [h0]
    have hh' := (mul_eq_zero.mp hh).resolve_left hm.ne'
    linarith
  rw [hd] at h1
  have hs : m*s=0 := by nlinarith only [h1]
  have hsz := (mul_eq_zero.mp hs).resolve_left hm.ne'
  exact ⟨by simp [hd,hsz],hsz⟩

open MeasureTheory ProbabilityTheory
open scoped NNReal

/-- Unnormalised Poisson-Charlier nuisance and transverse scores. -/
def C1 (m : ℝ) (x : ℕ) := (x:ℝ)-m
def C2 (m : ℝ) (x : ℕ) := (x:ℝ)^2-(2*m+1)*x+m^2
def C3 (m : ℝ) (x : ℕ) :=
  (x:ℝ)^3-3*(m+1)*(x:ℝ)^2+(3*m^2+3*m+2)*x-m^3

theorem C2_difference (m : ℝ) (x : ℕ) :
    (C2 m (x+1)-C2 m x)/2=quadraticScoreDifference m x := by
  unfold C2 quadraticScoreDifference
  rw [Nat.cast_succ]
  ring

theorem C3_difference (m : ℝ) (x : ℕ) :
    -(C3 m (x+1)-C3 m x)/3=cubicScoreDifference m x := by
  unfold C3 cubicScoreDifference
  rw [Nat.cast_succ]
  ring

private theorem factorial_five (n : ℕ) :
    (n.descFactorial 5:ℝ)=(n:ℝ)^5-10*(n:ℝ)^4+35*(n:ℝ)^3-50*(n:ℝ)^2+24*n := by
  rw [show (5:ℕ)=4+1 by rfl,Face.NBinom.factorial_succ_real,Face.NBinom.factorial_four]
  ring

private theorem factorial_six (n : ℕ) :
    (n.descFactorial 6:ℝ)=(n:ℝ)^6-15*(n:ℝ)^5+85*(n:ℝ)^4-225*(n:ℝ)^3+274*(n:ℝ)^2-120*n := by
  rw [show (6:ℕ)=5+1 by rfl,Face.NBinom.factorial_succ_real,factorial_five]
  ring

private theorem poly_integral6 (r : ℝ≥0) (a b c d e f g : ℝ) :
    (∫ n : ℕ, a*(n:ℝ)^6+b*(n:ℝ)^5+c*(n:ℝ)^4+d*(n:ℝ)^3+e*(n:ℝ)^2+f*n+g ∂poissonMeasure r)=
      a*(∫ n : ℕ,(n:ℝ)^6 ∂poissonMeasure r)+b*(∫ n : ℕ,(n:ℝ)^5 ∂poissonMeasure r)+
      c*(∫ n : ℕ,(n:ℝ)^4 ∂poissonMeasure r)+d*(∫ n : ℕ,(n:ℝ)^3 ∂poissonMeasure r)+
      e*(∫ n : ℕ,(n:ℝ)^2 ∂poissonMeasure r)+f*(∫ n : ℕ,(n:ℝ) ∂poissonMeasure r)+g := by
  have h6 := (Face.NBinom.integrable_power r 6).const_mul a
  have h5 := (Face.NBinom.integrable_power r 5).const_mul b
  have h4 := (Face.NBinom.integrable_power r 4).const_mul c
  have h3 := (Face.NBinom.integrable_power r 3).const_mul d
  have h2 := (Face.NBinom.integrable_power r 2).const_mul e
  have h1 : Integrable (fun n : ℕ ↦ (n:ℝ)) (poissonMeasure r) := by
    simpa using Face.NBinom.integrable_power r 1
  have h1 := h1.const_mul f
  rw [integral_add (f:=fun n : ℕ ↦ a*(n:ℝ)^6+b*(n:ℝ)^5+c*(n:ℝ)^4+d*(n:ℝ)^3+e*(n:ℝ)^2+f*n)
      (((((h6.add h5).add h4).add h3).add h2).add h1) (integrable_const g),
    integral_add (f:=fun n : ℕ ↦ a*(n:ℝ)^6+b*(n:ℝ)^5+c*(n:ℝ)^4+d*(n:ℝ)^3+e*(n:ℝ)^2)
      ((((h6.add h5).add h4).add h3).add h2) h1,
    integral_add (f:=fun n : ℕ ↦ a*(n:ℝ)^6+b*(n:ℝ)^5+c*(n:ℝ)^4+d*(n:ℝ)^3)
      (((h6.add h5).add h4).add h3) h2,
    integral_add (f:=fun n : ℕ ↦ a*(n:ℝ)^6+b*(n:ℝ)^5+c*(n:ℝ)^4)
      ((h6.add h5).add h4) h3,
    integral_add (f:=fun n : ℕ ↦ a*(n:ℝ)^6+b*(n:ℝ)^5) (h6.add h5) h4,
    integral_add h6 h5]
  simp [integral_const_mul]

theorem fifth_sixth_moments (r : ℝ≥0) :
    (∫ n : ℕ,(n:ℝ)^5 ∂poissonMeasure r)=(r:ℝ)^5+10*(r:ℝ)^4+25*(r:ℝ)^3+15*(r:ℝ)^2+r ∧
    (∫ n : ℕ,(n:ℝ)^6 ∂poissonMeasure r)=(r:ℝ)^6+15*(r:ℝ)^5+65*(r:ℝ)^4+90*(r:ℝ)^3+31*(r:ℝ)^2+r := by
  obtain ⟨h1,h2,h3,h4⟩ := Face.NBinom.poisson_raw_moments r
  have e5 := Face.NBinom.poisson_factorial_moment r 5
  have e6 := Face.NBinom.poisson_factorial_moment r 6
  have he5 : (fun n : ℕ ↦ (n.descFactorial 5:ℝ))=
      fun n : ℕ ↦ 0*(n:ℝ)^6+1*(n:ℝ)^5+(-10)*(n:ℝ)^4+35*(n:ℝ)^3+(-50)*(n:ℝ)^2+24*n+0 := by
    funext n; rw [factorial_five]; ring
  have he6 : (fun n : ℕ ↦ (n.descFactorial 6:ℝ))=
      fun n : ℕ ↦ 1*(n:ℝ)^6+(-15)*(n:ℝ)^5+85*(n:ℝ)^4+(-225)*(n:ℝ)^3+274*(n:ℝ)^2+(-120)*n+0 := by
    funext n; rw [factorial_six]; ring
  rw [he5,poly_integral6,h1,h2,h3,h4] at e5
  rw [he6,poly_integral6,h1,h2,h3,h4] at e6
  constructor <;> linarith only [e5,e6]

private theorem polynomial_integral (r : ℝ≥0) (a b c d e f g : ℝ) :
    (∫ n : ℕ, a*(n:ℝ)^6+b*(n:ℝ)^5+c*(n:ℝ)^4+d*(n:ℝ)^3+e*(n:ℝ)^2+f*n+g ∂poissonMeasure r)=
      a*((r:ℝ)^6+15*(r:ℝ)^5+65*(r:ℝ)^4+90*(r:ℝ)^3+31*(r:ℝ)^2+r)+
      b*((r:ℝ)^5+10*(r:ℝ)^4+25*(r:ℝ)^3+15*(r:ℝ)^2+r)+
      c*((r:ℝ)^4+6*(r:ℝ)^3+7*(r:ℝ)^2+r)+
      d*((r:ℝ)^3+3*(r:ℝ)^2+r)+e*((r:ℝ)^2+r)+f*r+g := by
  obtain ⟨h1,h2,h3,h4⟩ := Face.NBinom.poisson_raw_moments r
  obtain ⟨h5,h6⟩ := fifth_sixth_moments r
  rw [poly_integral6,h1,h2,h3,h4,h5,h6]

theorem C1_mean (r : ℝ≥0) : (∫ x : ℕ,C1 r x ∂poissonMeasure r)=0 := by
  convert polynomial_integral r (0) (0) (0) (0) (0) (1) (-(r:ℝ)) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C1; ring
  · ring

theorem C2_mean (r : ℝ≥0) : (∫ x : ℕ,C2 r x ∂poissonMeasure r)=0 := by
  convert polynomial_integral r (0) (0) (0) (0) (1) (-2*(r:ℝ) - 1) ((r:ℝ)^2) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C2; ring
  · ring

theorem C3_mean (r : ℝ≥0) : (∫ x : ℕ,C3 r x ∂poissonMeasure r)=0 := by
  convert polynomial_integral r (0) (0) (0) (1) (-3*((r:ℝ) + 1)) (3*(r:ℝ)^2 + 3*(r:ℝ) + 2) (-(r:ℝ)^3) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C3; ring
  · ring

theorem C1_C1_moment (r : ℝ≥0) :
    (∫ x : ℕ,C1 r x*C1 r x ∂poissonMeasure r)=1*(r:ℝ)^1 := by
  convert polynomial_integral r (0) (0) (0) (0) (1) (-2*(r:ℝ)) ((r:ℝ)^2) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C1; ring
  · ring

theorem C1_C2_moment (r : ℝ≥0) :
    (∫ x : ℕ,C1 r x*C2 r x ∂poissonMeasure r)=0 := by
  convert polynomial_integral r (0) (0) (0) (1) (-3*(r:ℝ) - 1) ((r:ℝ)*(3*(r:ℝ) + 1)) (-(r:ℝ)^3) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C1 C2; ring
  · ring

theorem C1_C3_moment (r : ℝ≥0) :
    (∫ x : ℕ,C1 r x*C3 r x ∂poissonMeasure r)=0 := by
  convert polynomial_integral r (0) (0) (1) (-4*(r:ℝ) - 3) (2*(3*(r:ℝ)^2 + 3*(r:ℝ) + 1)) (-(r:ℝ)*(4*(r:ℝ)^2 + 3*(r:ℝ) + 2)) ((r:ℝ)^4) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C1 C3; ring
  · ring

theorem C2_C2_moment (r : ℝ≥0) :
    (∫ x : ℕ,C2 r x*C2 r x ∂poissonMeasure r)=2*(r:ℝ)^2 := by
  convert polynomial_integral r (0) (0) (1) (-2*(2*(r:ℝ) + 1)) (6*(r:ℝ)^2 + 4*(r:ℝ) + 1) (-2*(r:ℝ)^2*(2*(r:ℝ) + 1)) ((r:ℝ)^4) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C2; ring
  · ring

theorem C2_C3_moment (r : ℝ≥0) :
    (∫ x : ℕ,C2 r x*C3 r x ∂poissonMeasure r)=0 := by
  convert polynomial_integral r (0) (1) (-5*(r:ℝ) - 4) (10*(r:ℝ)^2 + 12*(r:ℝ) + 5) (-10*(r:ℝ)^3 - 12*(r:ℝ)^2 - 7*(r:ℝ) - 2) ((r:ℝ)^2*(5*(r:ℝ)^2 + 4*(r:ℝ) + 2)) (-(r:ℝ)^5) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C2 C3; ring
  · ring

theorem C3_C3_moment (r : ℝ≥0) :
    (∫ x : ℕ,C3 r x*C3 r x ∂poissonMeasure r)=6*(r:ℝ)^3 := by
  convert polynomial_integral r (1) (-6*((r:ℝ) + 1)) (15*(r:ℝ)^2 + 24*(r:ℝ) + 13) (-2*(10*(r:ℝ)^3 + 18*(r:ℝ)^2 + 15*(r:ℝ) + 6)) (15*(r:ℝ)^4 + 24*(r:ℝ)^3 + 21*(r:ℝ)^2 + 12*(r:ℝ) + 4) (-2*(r:ℝ)^3*(3*(r:ℝ)^2 + 3*(r:ℝ) + 2)) ((r:ℝ)^6) using 1
  · apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by unfold C3; ring
  · ring

/-- An exactly smooth equivalent of the effective-dispersion coordinate:
using u*k instead of k² introduces only the third-order term k*(u-k).
In these coordinates the adjacent ratios are rational, with no square root. -/
def effectiveChart (m u k : ℝ) : ℝ×ℝ×ℝ :=
  (m,u-k-(m+1)*(u*k),u*k)

def coeff (m u k : ℝ) : ℝ×ℝ×ℝ :=
  let D := denominator m u k 0
  (m/D,m*(u-k)/D,m*u*k/D)

def ratioTriple (m u k : ℝ) : ℝ×ℝ×ℝ :=
  (scaledRatio m u k 0,scaledRatio m u k 1,scaledRatio m u k 2)

def ratioQ (v : ℝ×ℝ×ℝ) : ℝ :=
  (v.2.2-2*v.2.1+v.1)/(2*(v.2.2-v.2.1-1))

def ratioL (v : ℝ×ℝ×ℝ) : ℝ := v.2.1-v.1-ratioQ v*(v.2.1-1)

def effectiveRecover (v : ℝ×ℝ×ℝ) : ℝ×ℝ×ℝ :=
  let q := ratioQ v
  let l := ratioL v
  let m := v.1/(1-l+q)
  (m,(l-(m+1)*q)/v.1,q/v.1)

theorem ratio_rational {m u k : ℝ} (hD : denominator m u k 0≠0) (j : ℝ) :
    scaledRatio m u k j =
      ((coeff m u k).1+(coeff m u k).2.1*j-(coeff m u k).2.2*j^2)/
      (1-(coeff m u k).2.2*j) := by
  unfold scaledRatio coeff
  dsimp only
  rw [show 1-m*u*k/denominator m u k 0*j=
    denominator m u k j/denominator m u k 0 by
      unfold denominator at *
      field_simp [hD]; ring]
  rw [show m/denominator m u k 0+m*(u-k)/denominator m u k 0*j-
      m*u*k/denominator m u k 0*j^2 =
      m*(1-k*j)*(1+u*j)/denominator m u k 0 by
    field_simp [hD]; ring]
  rw [div_div_div_cancel_right₀ hD]
  rfl

theorem effectiveRecover_eq {m u k : ℝ} (hm : 0<m)
    (hD : denominator m u k 0≠0)
    (h1 : denominator m u k 1≠0) (h2 : denominator m u k 2≠0)
    (he : (ratioTriple m u k).2.2-(ratioTriple m u k).2.1-1≠0) :
    effectiveRecover (ratioTriple m u k)=effectiveChart m u k := by
  let v := ratioTriple m u k
  let c := coeff m u k
  have h0 : v.1=c.1 := by
    have h := ratio_rational hD (0:ℝ)
    simpa [v,ratioTriple,c] using h
  have he1 : 1-c.2.2≠0 := by
    change 1-m*u*k/denominator m u k 0≠0
    rw [show 1-m*u*k/denominator m u k 0=
      denominator m u k 1/denominator m u k 0 by unfold denominator at *; field_simp [hD]; ring]
    exact div_ne_zero h1 hD
  have he2 : 1-2*c.2.2≠0 := by
    change 1-2*(m*u*k/denominator m u k 0)≠0
    rw [show 1-2*(m*u*k/denominator m u k 0)=
      denominator m u k 2/denominator m u k 0 by unfold denominator at *; field_simp [hD]; ring]
    exact div_ne_zero h2 hD
  have hR : v.2.1*(1-c.2.2)=c.1+c.2.1-c.2.2 := by
    apply (eq_div_iff he1).mp
    simpa [v,c,ratioTriple] using ratio_rational hD (1:ℝ)
  have hT : v.2.2*(1-2*c.2.2)=c.1+2*c.2.1-4*c.2.2 := by
    apply (eq_div_iff he2).mp
    have hh := ratio_rational hD (2:ℝ)
    norm_num [v,c,ratioTriple,mul_comm (coeff m u k).2.1 2,mul_comm (coeff m u k).2.2 2,
      mul_comm (coeff m u k).2.2 4] at hh ⊢
    exact hh
  have hQ : ratioQ v=c.2.2 := by
    unfold ratioQ
    apply (div_eq_iff (mul_ne_zero (by norm_num) he)).mpr
    nlinarith only [h0,hR,hT]
  have hL : ratioL v=c.2.1 := by
    unfold ratioL
    rw [hQ]
    nlinarith only [h0,hR]
  change effectiveRecover v=effectiveChart m u k
  unfold effectiveRecover
  dsimp only
  rw [hQ,hL,h0]
  have hd : 1-c.2.1+c.2.2=1/denominator m u k 0 := by
    unfold c coeff denominator at *
    field_simp [hD]
    ring
  rw [hd]
  have hm' : c.1/(1/denominator m u k 0)=m := by
    unfold c coeff
    dsimp only
    field_simp [hD]
  rw [hm']
  unfold c coeff effectiveChart
  dsimp only
  congr 1
  apply Prod.ext
  · field_simp [hm.ne',hD]
  · field_simp [hm.ne',hD]

theorem effectiveRecover_poisson (m : ℝ) :
    effectiveRecover (m,m,m)=(m,0,0) := by
  unfold effectiveRecover ratioL ratioQ
  simp only
  rw [show m-2*m+m=0 by ring]
  simp

theorem effectiveRecover_continuous {m : ℝ} (hm : 0<m) : ContinuousAt effectiveRecover (m,m,m) := by
  have hQ : ratioQ (m,m,m)=0 := by unfold ratioQ; dsimp; rw [show m-2*m+m=0 by ring,zero_div]
  have hL : ratioL (m,m,m)=0 := by unfold ratioL; rw [hQ]; simp
  have hD : 1-ratioL (m,m,m)+ratioQ (m,m,m)≠0 := by rw [hQ,hL]; norm_num
  have he : 2*(m-m-1)≠0 := by ring_nf; norm_num
  unfold effectiveRecover ratioL ratioQ at *
  fun_prop (disch := first | exact hD | exact he | exact hm.ne')

/-- If the effective coordinates are root-n bounded, the original
cancelling coordinates are n^{-1/4} bounded. This deterministic inequality
does not require any likelihood expansion. -/
theorem cancelling_size_bound {u k : ℝ} (hu : 0≤u) (hk : 0≤k) :
    k≤|u-k|+sqrt (u*k) ∧ u≤|u-k|+sqrt (u*k) := by
  have hprod : 0≤u*k := mul_nonneg hu hk
  have hs : sqrt (u*k)^2=u*k := sq_sqrt hprod
  rcases le_total u k with h|h
  · rw [abs_of_nonpos (sub_nonpos.mpr h)]
    have hu' : u≤sqrt (u*k) := by
      by_contra! hn
      have hp : 0<(u-sqrt (u*k))*(u+sqrt (u*k)) :=
        mul_pos (sub_pos.mpr hn) (add_pos_of_pos_of_nonneg ((sqrt_nonneg _).trans_lt hn) (sqrt_nonneg _))
      nlinarith only [hs,mul_nonneg hu (sub_nonneg.mpr h),hp]
    constructor <;> linarith
  · rw [abs_of_nonneg (sub_nonneg.mpr h)]
    have hk' : k≤sqrt (u*k) := by
      by_contra! hn
      have hp : 0<(k-sqrt (u*k))*(k+sqrt (u*k)) :=
        mul_pos (sub_pos.mpr hn) (add_pos_of_pos_of_nonneg ((sqrt_nonneg _).trans_lt hn) (sqrt_nonneg _))
      nlinarith only [hs,mul_nonneg hk (sub_nonneg.mpr h),hp]
    constructor <;> linarith

end
end Asymptotics.BetaBinomialPoissonEffective
end
