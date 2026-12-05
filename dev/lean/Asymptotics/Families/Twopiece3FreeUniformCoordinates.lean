module
public import Asymptotics.Families.Twopiece3FreeUniformProfile
public import Asymptotics.Families.Twopiece2MovingUniformBounds
public import Asymptotics.Families.Twopiece2HeldUniformDepth
import all UnivariateML.Family.TwoPieceGED
import Mathlib.Analysis.Complex.Exponential

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3FreeUniformCoordinates
open Threshold UnivariateML.TwoPieceGED

/-- The exact width score equation says the total penalty equals n/v. -/
theorem penalty_at_width_max {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {v m b : ℝ} (hv : 0<v) (hb : 0<b)
    (hm : ∀ a>0,kernelLogLik v x m a≤kernelLogLik v x m b) :
    (∑ i,(|x i-m|/b)^v)=(n:ℝ)/v := by
  have hmax : IsMaxOn (fun a ↦ finLogLikelihood Ged.logDensity x (m,a,v)) (Ioi 0) b := by
    intro a ha
    change finLogLikelihood Ged.logDensity x (m,a,v)≤finLogLikelihood Ged.logDensity x (m,b,v)
    rw [Ged.finLogLikelihood_eq,Ged.finLogLikelihood_eq]
    exact hm a ha
  have h := GedSubunit.width_power_at_max hn x hv hb hmax
  simp_rw [div_rpow (abs_nonneg _) hb.le]
  rw [← Finset.sum_div,h]
  have hS : (∑ i,|x i-m|^v)≠0 := by
    intro hz
    rw [hz,mul_zero,zero_div] at h
    exact (rpow_pos_of_pos hb v).ne' h
  field_simp [hv.ne',hS,show (n:ℝ)≠0 by exact_mod_cast hn.ne']

/-- Every competitive fit that maximizes in width and has a bounded
inverse-shape coordinate has bounded n-rate location and log-width
coordinates, provided the two sample endpoints have n-rate gaps.
No assumed location confinement enters the comparison. -/
theorem coordinate_bounds {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {μ ρ B R m b v : ℝ} (hρ : 0<ρ) (hB : 1≤B) (hR : 0≤R)
    (hnR : 2*R/ρ<(n:ℝ)) (hnB : B+B*log B≤(n:ℝ))
    (hb : 0<b) (hv : 0<v) (hτ : (n:ℝ)/v≤B)
    (hL : ∃ i, x i≤μ-ρ+R/n) (hH : ∃ i, μ+ρ-R/n≤x i)
    (hcomp : 0≤kernelLogLik v x m b+(n:ℝ)*log (2*ρ))
    (hmax : ∀ a>0,kernelLogLik v x m a≤kernelLogLik v x m b) :
    (n:ℝ)*|m-μ|≤R+2*ρ*(B+B*log B) ∧
      (n:ℝ)*|log (b/ρ)|≤max B (2*R/ρ+B*log B) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hBp : 0<B := zero_lt_one.trans_le hB
  let τ := (n:ℝ)/v
  have hτp : 0<τ := div_pos hn' hv
  let J := B*log B
  have hJ : 0≤J := mul_nonneg hBp.le (log_nonneg hB)
  have hG := logGamma_tangent (div_pos one_pos hv)
  have hgamma : (n:ℝ)*(-eulerMascheroniConstant*(1/v))= -eulerMascheroniConstant*τ := by dsimp [τ]; ring
  have hnorm : (n:ℝ)*log (b/ρ)≤B := by
    have h := mul_le_mul_of_nonneg_left hG hn'.le
    rw [hgamma] at h
    rw [kernelLogLik,log_mul (mul_pos (by norm_num) hb).ne' (Gamma_pos_of_pos (by positivity)).ne',
      log_mul (by norm_num : (2:ℝ)≠0) hb.ne',log_mul (by norm_num : (2:ℝ)≠0) hρ.ne',
      penalty_at_width_max hn x hv hb hmax] at hcomp
    rw [log_div hb.ne' hρ.ne']
    change τ≤B at hτ
    have hg := mul_le_mul_of_nonneg_right (show eulerMascheroniConstant≤1 by
      linarith [eulerMascheroniConstant_lt_two_thirds]) hτp.le
    change 0≤ -(n:ℝ)*(log 2+log b+log (Gamma (1+1/v)))-τ+(n:ℝ)*(log 2+log ρ) at hcomp
    linarith only [h,hcomp,hτ,hg,hτp]
  have hbn : b≤ρ*exp (B/n) := by
    have h := (le_div_iff₀' hn').2 hnorm
    have he := exp_le_exp.mpr h
    rw [exp_log (div_pos hb hρ)] at he
    exact (div_le_iff₀ hρ).1 he |>.trans_eq (mul_comm _ _)
  have hpow (i : Fin n) : |x i-m|≤b*exp (J/n) := by
    have hpen := penalty_at_width_max hn x hv hb hmax
    have hcost : (|x i-m|/b)^v≤τ := by
      change (|x i-m|/b)^v≤(n:ℝ)/v
      rw [← hpen]
      exact Finset.single_le_sum (fun j _ ↦ rpow_nonneg (by positivity : 0≤|x j-m|/b) _) (Finset.mem_univ i)
    have hlt : (|x i-m|/b)^v≤B := hcost.trans hτ
    have he : B≤(exp (J/n))^v := by
      rw [← exp_mul,← exp_log hBp]
      apply exp_le_exp.mpr
      have h' := (div_le_iff₀ hv).mp hτ
      have h'' := mul_le_mul_of_nonneg_right h' (log_nonneg hB)
      have heq : (J/(n:ℝ))*v*(n:ℝ)=J*v := by field_simp [hn'.ne']
      apply (mul_le_mul_iff_of_pos_right hn').mp
      dsimp [J] at heq ⊢
      nlinarith only [h'',heq]
    have hh := (rpow_le_rpow_iff (by positivity : 0≤|x i-m|/b) (exp_pos _).le hv).mp (hlt.trans he)
    exact (div_le_iff₀ hb).mp hh |>.trans_eq (mul_comm _ _)
  obtain ⟨i,hi⟩ := hL
  obtain ⟨j,hj⟩ := hH
  have hrad (i : Fin n) : |x i-m|≤ρ*exp ((B+J)/n) := by
    calc
      _ ≤ b*exp (J/n) := hpow i
      _ ≤ ρ*exp (B/n)*exp (J/n) := mul_le_mul_of_nonneg_right hbn (exp_pos _).le
      _ = _ := by rw [mul_assoc,← exp_add]; congr 2; ring
  have hE : exp ((B+J)/n)≤1+2*((B+J)/n) := by
    have hp : 0≤(B+J)/(n:ℝ) := by positivity
    have h1 : (B+J)/(n:ℝ)≤1 := (div_le_one hn').2 hnB
    have h := abs_exp_sub_one_le (show |(B+J)/(n:ℝ)|≤1 by rwa [abs_of_nonneg hp])
    rw [abs_of_nonneg hp] at h
    linarith [le_abs_self (exp ((B+J)/n)-1)]
  have hd : |m-μ|≤R/n+2*ρ*((B+J)/n) := by
    have h := mul_le_mul_of_nonneg_left hE hρ.le
    have h1 := (hrad i).trans h
    have h2 := (hrad j).trans h
    exact abs_le.mpr ⟨by linarith [le_abs_self (x j-m)],by linarith [neg_abs_le (x i-m)]⟩
  have hradlow : ρ-R/n≤b*exp (J/n) := by
    have h1 := hpow i
    have h2 := hpow j
    linarith [neg_abs_le (x i-m),le_abs_self (x j-m)]
  have hra : 0≤R/ρ/(n:ℝ) := by positivity
  have hhalf : R/ρ/(n:ℝ)<1/2 := (div_lt_iff₀ hn').2 (by
    have he : 2*R/ρ=2*(R/ρ) := by ring
    rw [he] at hnR
    linarith only [hnR])
  have ha : 0<1-R/ρ/(n:ℝ) := by linarith
  have hlog := log_le_log ha (show 1-R/ρ/(n:ℝ)≤(b/ρ)*exp (J/n) by
    apply (mul_le_mul_iff_of_pos_right hρ).mp
    have h1 : (1-R/ρ/(n:ℝ))*ρ=ρ-R/n := by field_simp [hρ.ne',hn'.ne']
    have h2 : b/ρ*exp (J/n)*ρ=b*exp (J/n) := by field_simp [hρ.ne']
    rw [h1,h2]
    exact hradlow)
  rw [log_mul (div_pos hb hρ).ne' (exp_pos _).ne',log_exp] at hlog
  have hdepth := (Twopiece2MovingUniformBounds.log_depth_bound ha (by linarith)).2
  have hdepth' : -log (1-R/ρ/(n:ℝ))≤2*(R/ρ/(n:ℝ)) := hdepth.trans (by
    apply (div_le_iff₀ ha).2
    nlinarith only [hra,hhalf])
  have hlow : -(2*R/ρ+J)≤(n:ℝ)*log (b/ρ) := by
    have h := mul_le_mul_of_nonneg_left (show -(2*(R/ρ/(n:ℝ)))-J/n≤log (b/ρ) by linarith only [hlog,hdepth']) hn'.le
    convert h using 1
    field_simp [hn'.ne',hρ.ne'] <;> ring
  constructor
  · have h := mul_le_mul_of_nonneg_left hd hn'.le
    convert h using 1
    field_simp [hn'.ne'] <;> ring
  · rw [← abs_of_nonneg hn'.le,← abs_mul]
    exact abs_le.mpr ⟨by linarith only [hlow,le_max_right B (2*R/ρ+J)],hnorm.trans (le_max_left _ _)⟩

end Asymptotics.Twopiece3FreeUniformCoordinates
