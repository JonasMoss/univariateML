module
public import Asymptotics.Families.Twopiece3FreeUniformProfile
public import Asymptotics.Families.Twopiece3FreeUniformConfine
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3UniformPopulation
open Threshold UnivariateML.TwoPieceGED

noncomputable def relativeThreshold (v : ℝ) :=
  (1+1/v)*exp (-1-v*log (Gamma (1+1/v)))

/-- At each finite shape the required competitive empirical radial
moment is strictly below the uniform population radial moment.
The argument is the strict mass-leakage gap at the population-
profiled width, so it covers the Laplace endpoint v=1 as well. -/
theorem relativeThreshold_lt_one {v : ℝ} (hv : 1≤v) :
    relativeThreshold v<1 := by
  have hvp := zero_lt_one.trans_le hv
  let q := v/(v+1)
  have hq : 0<q := div_pos hvp (by positivity)
  let b := q^(1/v)
  have hb : 0<b := rpow_pos_of_pos hq _
  have hbpow : b^v=q := by
    dsimp [b]
    rw [← rpow_mul hq.le,one_div_mul_cancel hvp.ne',rpow_one]
  have hlogb : log b=log q/v := by
    dsimp [b]
    rw [log_rpow hq]
    ring
  let ν := uniformLaw (-1) 1
  let _ : IsProbabilityMeasure ν := uniformLaw_probability (by norm_num)
  have h := Twopiece3FreeUniformConfine.population_strict (μ:=0) (ρ:=1) (by norm_num)
    (p:=(0,b,v)) ⟨hb,hv⟩
  simp only [zero_sub,zero_add,mul_one] at h
  change (∫ x,Ged.logDensity x (0,b,v) ∂ν)< -log 2 at h
  have hpow : (∫ x,(|x|/b)^v ∂ν)=1/v := by
    have he : (∫ x,|x|^v ∂ν)=1/(v+1) := by
      have hh := Twopiece2HeldUniformPeel.radial_power_integral (μ:=0) (ρ:=1) (by norm_num) hvp.le
      simpa [ν,Twopiece2HeldUniformPeel.radial] using hh
    simp_rw [div_rpow (abs_nonneg _) hb.le]
    rw [integral_div,he,hbpow]
    dsimp [q]
    field_simp [hvp.ne',show v+1≠0 by positivity]
  have hi : Integrable (fun x : ℝ ↦ (|x|/b)^v) ν :=
    Twopiece2HeldUniformConfine.integrable_uniform_continuous (by norm_num)
      ((continuous_rpow_const hvp.le).comp (continuous_abs.div_const b))
  have he : (fun x ↦ Ged.logDensity x (0,b,v)) =
      (fun x ↦ -log (2*b*Gamma (1+1/v))-(|x|/b)^v) := by
    funext x
    simp [Ged.logDensity]
  rw [he,integral_sub (integrable_const _) hi,integral_const,hpow,
    log_mul (mul_pos (by norm_num) hb).ne' (Gamma_pos_of_pos (by positivity)).ne',
    log_mul (by norm_num : (2:ℝ)≠0) hb.ne',hlogb] at h
  simp only [probReal_univ,one_smul] at h
  have hlt : -1-v*log (Gamma (1+1/v))<log q := by
    have hh := mul_lt_mul_of_pos_left h hvp
    have heq : v*(log q/v)=log q := by field_simp [hvp.ne']
    have heq' : v*(1/v)=1 := by field_simp [hvp.ne']
    nlinarith only [hh,heq,heq']
  have hh := exp_lt_exp.mpr hlt
  rw [exp_log hq] at hh
  have hm := mul_lt_mul_of_pos_left hh (show 0<1+1/v by positivity)
  unfold relativeThreshold
  refine hm.trans_eq ?_
  dsimp [q]
  field_simp [hvp.ne',show v+1≠0 by positivity]

theorem relativeThreshold_continuousOn : ContinuousOn relativeThreshold (Ici (1:ℝ)) := by
  have hi : ContinuousOn (fun v : ℝ ↦ 1+1/v) (Ici 1) :=
    continuousOn_const.add (continuousOn_const.div continuousOn_id (fun v hv ↦ (zero_lt_one.trans_le hv).ne'))
  have hG : ContinuousOn Gamma (Ioi (0:ℝ)) := fun x hx ↦
    (hasDerivAt_Gamma_of_pos hx).continuousAt.continuousWithinAt
  have hΓ : ContinuousOn (fun v : ℝ ↦ Gamma (1+1/v)) (Ici 1) :=
    hG.comp hi (fun v hv ↦ show 0<1+1/v by have := zero_lt_one.trans_le hv; positivity)
  have hlog := hΓ.log (fun v hv ↦ (Gamma_pos_of_pos (show 0<1+1/v by have := zero_lt_one.trans_le hv; positivity)).ne')
  unfold relativeThreshold
  exact hi.mul ((continuousOn_const.sub (continuousOn_id.mul hlog)).rexp)

theorem relativeThreshold_large {v : ℝ} (hv : 20≤v) :
    relativeThreshold v≤4/5 := by
  have hvp : 0<v := by linarith
  have hG := logGamma_tangent (div_pos one_pos hvp)
  have hh := mul_le_mul_of_nonneg_left hG hvp.le
  have he : v*(-eulerMascheroniConstant*(1/v))= -eulerMascheroniConstant := by field_simp [hvp.ne']
  rw [he] at hh
  have hlog : log (4/3:ℝ)<1/3 := by
    have h := log_lt_sub_one_of_pos (by norm_num : 0<(4/3:ℝ)) (by norm_num : (4/3:ℝ)≠1)
    linarith
  have hlt : -1-v*log (Gamma (1+1/v))< -log (4/3:ℝ) := by
    linarith only [hh,hlog,eulerMascheroniConstant_lt_two_thirds]
  have hexp := exp_lt_exp.mpr hlt
  rw [exp_neg,exp_log (by norm_num : 0<(4/3:ℝ))] at hexp
  have hdiv : 1/v≤1/20 := one_div_le_one_div_of_le (by norm_num) hv
  unfold relativeThreshold
  have h := mul_le_mul (show 1+1/v≤21/20 by linarith) hexp.le (exp_pos _).le (by norm_num : (0:ℝ)≤21/20)
  norm_num at h
  exact (by simpa only [one_div] using h : (1+1/v)*exp (-1-v*log (Gamma (1+1/v)))≤63/80).trans (by norm_num)

/-- A single strict relative margin works for every admissible
finite shape, not only shapes tending to infinity. -/
theorem uniform_relative_gap :
    ∃ r∈Ioo (0:ℝ) 1,∀ v≥1,relativeThreshold v≤r := by
  obtain ⟨x,hx,hmax⟩ := isCompact_Icc.exists_isMaxOn
    (show (Icc (1:ℝ) 20).Nonempty from ⟨1,by norm_num,by norm_num⟩)
    (relativeThreshold_continuousOn.mono fun v hv ↦ hv.1)
  let r := max (4/5) (relativeThreshold x)
  have hr : r∈Ioo (0:ℝ) 1 :=
    ⟨(by norm_num : (0:ℝ)<4/5).trans_le (le_max_left _ _),
      max_lt (by norm_num) (relativeThreshold_lt_one hx.1)⟩
  refine ⟨r,hr,fun v hv ↦ ?_⟩
  by_cases hv' : v≤20
  · exact (hmax ⟨hv,hv'⟩).trans (le_max_right _ _)
  · exact (relativeThreshold_large (le_of_not_ge hv')).trans (le_max_left _ _)

/-- Any competitive finite fit has a strict uniform relative moment
gap after profiling the width. The original fit need not maximize
in width (important for held reported mean constraints). -/
theorem competitive_relative_upper {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {m ρ b v : ℝ} (hρ : 0<ρ) (hb : 0<b) (hv : 0<v)
    (hx : ∃ i,x i≠m)
    (hcomp : 0≤kernelLogLik v x m b+(n:ℝ)*log (2*ρ)) :
    Twopiece3FreeUniformProfile.powerSum x m ρ v≤
      relativeThreshold v*((n:ℝ)/(v+1)) := by
  obtain ⟨_,_,hmax⟩ := freeSdProfile_scales hn hv hx
  have h : 0≤freeSdProfile x (v,m)+(n:ℝ)*log (2*ρ) := by linarith [hmax b hb]
  rw [Twopiece3FreeUniformProfile.profile_eq hn x hρ hv hx] at h
  let S := Twopiece3FreeUniformProfile.powerSum x m ρ v
  let k := (n:ℝ)/v
  have hk : 0<k := div_pos (Nat.cast_pos.mpr hn) hv
  have hS : 0<S := by
    obtain ⟨i,hi⟩ := hx
    exact (rpow_pos_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) hρ) v).trans_le
      (Finset.single_le_sum (fun j _ ↦ rpow_nonneg (by positivity : 0≤|x j-m|/ρ) v) (Finset.mem_univ i))
  change 0≤ -(n:ℝ)*log (Gamma (1+1/v))+k*log (k/S)-k at h
  have hlog : log (S/k)≤ -1-v*log (Gamma (1+1/v)) := by
    rw [log_div hS.ne' hk.ne']
    rw [log_div hk.ne' hS.ne'] at h
    have he : k*v=n := by dsimp [k]; field_simp [hv.ne']
    have hh := congrArg (fun y : ℝ ↦ y*log (Gamma (1+1/v))) he
    apply (mul_le_mul_iff_of_pos_left hk).mp
    nlinarith only [h,hh]
  have hexp := exp_le_exp.mpr hlog
  rw [exp_log (div_pos hS hk)] at hexp
  have hh := (div_le_iff₀ hk).mp hexp
  change S≤_
  refine hh.trans_eq ?_
  unfold relativeThreshold
  dsimp [k]
  field_simp [hv.ne',show v+1≠0 by positivity]

#print axioms uniform_relative_gap
#print axioms competitive_relative_upper
end Asymptotics.Twopiece3UniformPopulation
