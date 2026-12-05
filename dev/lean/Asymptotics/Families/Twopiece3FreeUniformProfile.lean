module
public import Asymptotics.Families.Twopiece2MovingUniformGeometry
public import Asymptotics.Families.GedSubcriticalRate
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece3FreeUniformProfile
open UnivariateML.TwoPieceGED

noncomputable def powerSum {n : ℕ} (x : Fin n → ℝ) (m ρ v : ℝ) :=
  ∑ i, (|x i-m|/ρ)^v

noncomputable def contrast {n : ℕ} (x : Fin n → ℝ) (m ρ v : ℝ) :=
  -(n:ℝ)*log (Gamma (1+1/v)) + ((n:ℝ)/v)*log (((n:ℝ)/v)/powerSum x m ρ v) - (n:ℝ)/v

/-- Exact positive-width profiling in normalized coordinates. This
is the finite-sample soft-edge objective, including its log-shape term. -/
theorem profile_eq {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {m ρ v : ℝ} (hρ : 0<ρ) (hv : 0<v) (hx : ∃ i, x i≠m) :
    freeSdProfile x (v,m)+(n:ℝ)*log (2*ρ)=contrast x m ρ v := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let S := powerSum x m ρ v
  let k := (n:ℝ)/v
  have hk : 0<k := div_pos hn' hv
  let b := bestKernelScale x v m
  obtain ⟨hb,he,hmax⟩ := freeSdProfile_scales hn hv hx
  change 0<b at hb
  change freeSdProfile x (v,m)=kernelLogLik v x m b at he
  have hS : 0<S := by
    obtain ⟨i,hi⟩ := hx
    exact (rpow_pos_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) hρ) v).trans_le
      (Finset.single_le_sum (fun j _ ↦ rpow_nonneg (by positivity : 0≤|x j-m|/ρ) v) (Finset.mem_univ i))
  have hres : UnivariateML.Ged.residualSum v x m=S*ρ^v := by
    dsimp [S,powerSum,UnivariateML.Ged.residualSum]
    simp_rw [div_rpow (abs_nonneg _) hρ.le]
    rw [← Finset.sum_div]
    field_simp [(rpow_pos_of_pos hρ v).ne']
  have hbpower : b^v=ρ^v*S/k := by
    dsimp [b,bestKernelScale]
    have hpos : 0≤v*UnivariateML.Ged.residualSum v x m/n := by rw [hres]; positivity
    rw [← rpow_mul hpos]
    rw [inv_mul_cancel₀ hv.ne',rpow_one,hres]
    dsimp [k]
    field_simp [hv.ne',hn'.ne']
  have hlogb : log b=log ρ+log (S/k)/v := by
    have hh := congrArg log hbpower
    rw [log_rpow hb,show ρ^v*S/k=ρ^v*(S/k) by ring,
      log_mul (rpow_pos_of_pos hρ v).ne' (div_pos hS hk).ne',log_rpow hρ] at hh
    rw [log_div hS.ne' hk.ne'] at hh ⊢
    field_simp [hv.ne']
    nlinarith only [hh]
  have hpen : (∑ i,(|x i-m|/b)^v)=k := by
    simp_rw [div_rpow (abs_nonneg _) hb.le]
    rw [← Finset.sum_div]
    change UnivariateML.Ged.residualSum v x m / b^v=k
    rw [hres,hbpower]
    field_simp [(rpow_pos_of_pos hρ v).ne',hS.ne',hk.ne']
  rw [he,kernelLogLik,hpen,log_mul (mul_pos (by norm_num) hb).ne'
    (Gamma_pos_of_pos (by positivity)).ne',log_mul (by norm_num : (2:ℝ)≠0) hb.ne',
    log_mul (by norm_num : (2:ℝ)≠0) hρ.ne',hlogb]
  unfold contrast
  change _= -(n:ℝ)*log (Gamma (1+1/v))+k*log (k/S)-k
  rw [log_div hk.ne' hS.ne',log_div hS.ne' hk.ne']
  dsimp [k]
  ring

/-- A competitive width-profiled fit must have a radial power sum
strictly below three quarters of n/shape. The gamma tangent is
global, not merely an expansion at the face. -/
theorem competitive_power_bound {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {m ρ v : ℝ} (hρ : 0<ρ) (hv : 0<v) (hx : ∃ i, x i≠m)
    (hcomp : 0≤freeSdProfile x (v,m)+(n:ℝ)*log (2*ρ)) :
    powerSum x m ρ v < 3/4*((n:ℝ)/v) := by
  let S := powerSum x m ρ v
  let k := (n:ℝ)/v
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hk : 0<k := div_pos hn' hv
  have hS : 0<S := by
    obtain ⟨i,hi⟩ := hx
    exact (rpow_pos_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) hρ) v).trans_le
      (Finset.single_le_sum (fun j _ ↦ rpow_nonneg (by positivity : 0≤|x j-m|/ρ) v) (Finset.mem_univ i))
  rw [profile_eq hn x hρ hv hx] at hcomp
  change 0≤ -(n:ℝ)*log (Gamma (1+1/v))+k*log (k/S)-k at hcomp
  have hg := mul_le_mul_of_nonneg_left (logGamma_tangent (div_pos one_pos hv)) hn'.le
  have hge : (n:ℝ)*(-eulerMascheroniConstant*(1/v)) = -k*eulerMascheroniConstant := by dsimp [k]; ring
  rw [hge] at hg
  have hl : 1-eulerMascheroniConstant≤log (k/S) := by
    by_contra! h
    have hh := mul_lt_mul_of_pos_left h hk
    nlinarith only [hcomp,hg,hh]
  have hlog : log (4/3:ℝ)<1/3 := by
    have h := log_lt_sub_one_of_pos (by norm_num : 0<(4/3:ℝ)) (by norm_num : (4/3:ℝ)≠1)
    linarith
  have hratio : (4/3:ℝ)<k/S := (log_lt_log_iff (by norm_num) (div_pos hk hS)).1
    (hlog.trans (lt_of_lt_of_le (by linarith [eulerMascheroniConstant_lt_two_thirds]) hl))
  have hh := (lt_div_iff₀ hS).mp hratio
  linarith

/-- The existing existence cutoff supplies a deterministic lower
bound on n/shape for every finite global fit competitive with the
hard uniform trace at a positive unavoidable radius. -/
theorem finite_shape_cutoff {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {m ρ v b : ℝ} (hρ : 0<ρ) (hb : 0<b)
    (hx : ∃ i, ρ≤|x i-m|)
    (hcomp : -(n:ℝ)*log (2*ρ)≤kernelLogLik v x m b) :
    v≤uniformCutoff n := by
  by_contra! h
  exact (uniform_tail_excluded hn hρ hb h hx).not_ge hcomp

#print axioms profile_eq
#print axioms competitive_power_bound
end Asymptotics.Twopiece3FreeUniformProfile
