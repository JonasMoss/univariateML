module
public import Asymptotics.Families.LeftGB2LimitFaces
import all UnivariateML.Family.AE14TrGammaScale

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2NormalizerPaths
open UnivariateML.AE14TrGammaScale LeftGB2LimitFaces LeftGB2SmoothLimit GB2LayerCommon
local notation "ψ" => UnivariateML.Gamma.digamma

noncomputable def increment (p q : ℝ) := (log (Gamma (q+p))-log (Gamma q))/p

theorem increment_bounds {p q : ℝ} (hp : 0<p) (hq : 0<q) :
    ψ q ≤ increment p q ∧ increment p q ≤ ψ (q+p) := by
  have h1 := convexOn_log_Gamma.deriv_le_slope hq (add_pos hq hp) (lt_add_of_pos_right q hp)
    (logGamma_analytic hq).differentiableAt
  have h2 := convexOn_log_Gamma.slope_le_deriv hq (add_pos hq hp) (lt_add_of_pos_right q hp)
    (logGamma_analytic (add_pos hq hp)).differentiableAt
  simpa only [increment,UnivariateML.Gamma.digamma,slope_def_field,Function.comp_apply,add_sub_cancel_left] using And.intro h1 h2

theorem increment_limit {p q : ℕ→ℝ} {Q : ℝ} (hQ : 0<Q)
    (hp : Tendsto p atTop (𝓝 0)) (hq : Tendsto q atTop (𝓝 Q))
    (hp0 : ∀ᶠ n in atTop,0<p n) :
    Tendsto (fun n ↦ increment (p n) (q n)) atTop (𝓝 (ψ Q)) := by
  have H := (digamma_analytic hQ).continuousAt.tendsto
  have hplus : Tendsto (fun n ↦ q n+p n) atTop (𝓝 Q) := by simpa using hq.add hp
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (H.comp hq) (H.comp hplus)
  · filter_upwards [hp0,hq.eventually (Ioi_mem_nhds hQ)] with n hpn hqn
    exact (increment_bounds hpn hqn).1
  · filter_upwards [hp0,hq.eventually (Ioi_mem_nhds hQ)] with n hpn hqn
    exact (increment_bounds hpn hqn).2

theorem correction_decomp {p q : ℝ} (hp : 0<p) :
    oneSidedCorrection p q=p*(increment p q-increment p 1) := by
  unfold oneSidedCorrection increment
  rw [Gamma_one,log_one,show 1+p=1+p by rfl]
  field_simp [hp.ne']
  ring

theorem middle_normalizer {ell q : ℕ→ℝ} {L Q : ℝ} (hL : 0<L) (hQ : 0<Q)
    (he : Tendsto ell atTop (𝓝 L)) (hq : Tendsto q atTop (𝓝 Q)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*oneSidedCorrection (ell n/(n:ℝ)) (q n)) atTop (𝓝 (L*psiGap Q)) := by
  let p (n : ℕ) := ell n/(n:ℝ)
  have hp : Tendsto p atTop (𝓝 0) := by
    simpa [p,div_eq_mul_inv] using he.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have hp0 : ∀ᶠ n in atTop,0<p n := by
    filter_upwards [he.eventually (Ioi_mem_nhds hL),eventually_gt_atTop (0:ℕ)] with n hn hN
    exact div_pos hn (Nat.cast_pos.mpr hN)
  have H := he.mul ((increment_limit hQ hp hq hp0).sub (increment_limit one_pos hp tendsto_const_nhds hp0))
  have heq : ψ Q-ψ 1=psiGap Q := by
    rw [digamma_eq hQ,digamma_eq one_pos,Gamma_one,div_one]
    rfl
  rw [heq] at H
  apply H.congr'
  filter_upwards [hp0,eventually_gt_atTop (0:ℕ)] with n hpn hn
  rw [correction_decomp hpn]
  change _=(n:ℝ)*(p n*(increment (p n) (q n)-increment (p n) 1))
  unfold p
  field_simp [Nat.cast_ne_zero.mpr hn.ne']

theorem small_correction {ell q : ℕ→ℝ}
    (he : Tendsto ell atTop (𝓝 0)) (hq : Tendsto q atTop (𝓝 0))
    (he0 : ∀ᶠ n in atTop,0<ell n) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*GB2DoubleParetoEnvelope.correction (ell n/(n:ℝ)) (q n))
      atTop (𝓝 0) := by
  let p (n : ℕ) := ell n/(n:ℝ)
  have hp : Tendsto p atTop (𝓝 0) := by
    simpa [p,div_eq_mul_inv] using he.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have hp0 : ∀ᶠ n in atTop,0<p n := by
    filter_upwards [he0,eventually_gt_atTop (0:ℕ)] with n hn hN
    exact div_pos hn (Nat.cast_pos.mpr hN)
  have hq1 : Tendsto (fun n ↦ 1+q n) atTop (𝓝 1) := by simpa using hq.const_add 1
  have H := he.mul ((increment_limit one_pos hp hq1 hp0).sub (increment_limit one_pos hp tendsto_const_nhds hp0))
  rw [zero_mul] at H
  apply H.congr'
  filter_upwards [hp0,eventually_gt_atTop (0:ℕ)] with n hpn hn
  have hnR : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  have he' : GB2DoubleParetoEnvelope.correction (p n) (q n)=p n*(increment (p n) (1+q n)-increment (p n) 1) := by
    unfold GB2DoubleParetoEnvelope.correction increment
    rw [Gamma_one,log_one,show 1+p n+q n=1+q n+p n by ring]
    field_simp [hpn.ne']
    ring
  rw [he']
  unfold p
  field_simp [hnR]

theorem small_normalizer {q : ℕ→ℝ} (hq : Tendsto q atTop (𝓝 0)) (hq0 : ∀ᶠ n in atTop,0<q n)
    {β : ℝ} (hβ : 0<β) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*oneSidedCorrection ((q n/β)/(n:ℝ)) (q n))
      atTop (𝓝 (-β⁻¹)) := by
  have he : Tendsto (fun n ↦ q n/β) atTop (𝓝 0) := by simpa using hq.div_const β
  have he0 := hq0.mono fun n hn ↦ div_pos hn hβ
  have H := (small_correction he hq he0).sub (LeftGB2KinkLimit.normalizer_limit hβ)
  rw [zero_sub] at H
  apply H.congr'
  filter_upwards [hq0,eventually_gt_atTop (0:ℕ)] with n hn hN
  let p := (q n/β)/(n:ℝ)
  have hp : 0<p := div_pos (div_pos hn hβ) (Nat.cast_pos.mpr hN)
  have hnR : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hN.ne'
  have he : oneSidedCorrection p (q n)=GB2DoubleParetoEnvelope.correction p (q n)-log (1+p/q n) := by
    unfold oneSidedCorrection GB2DoubleParetoEnvelope.correction
    rw [show 1+p+q n=(p+q n)+1 by ring,show 1+q n=q n+1 by ring,
      Gamma_add_one (add_pos hp hn).ne',Gamma_add_one hn.ne',
      log_mul (add_pos hp hn).ne' (Gamma_pos_of_pos (add_pos hp hn)).ne',
      log_mul hn.ne' (Gamma_pos_of_pos hn).ne']
    have hlog : log (p+q n)-log (q n)=log (1+p/q n) := by
      rw [← log_div (add_pos hp hn).ne' hn.ne',show (p+q n)/q n=1+p/q n by field_simp [hn.ne']; ring]
    linarith only [hlog]
  rw [show p/q n=1/((n:ℝ)*β) by unfold p; field_simp [hn.ne',hnR,hβ.ne']] at he
  rw [he]
  ring

theorem large_increment {p q : ℕ→ℝ} (hp : Tendsto p atTop (𝓝 0)) (hq : Tendsto q atTop atTop)
    (hp0 : ∀ᶠ n in atTop,0<p n) :
    Tendsto (fun n ↦ increment (p n) (q n)-log (q n)) atTop (𝓝 0) := by
  have hInv := tendsto_inv_atTop_zero.comp hq
  have hLo := (hInv.const_sub 1).log (by norm_num)
  rw [sub_zero,log_one] at hLo
  have hHi := ((hp.mul hInv).const_add 1).log (by norm_num)
  rw [zero_mul,add_zero,log_one] at hHi
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hLo hHi
  · filter_upwards [hp0,hq.eventually (eventually_gt_atTop (1:ℝ))] with n hpn hqn
    have hqn0 := zero_lt_one.trans hqn
    change log (1-(q n)⁻¹)≤_
    rw [show 1-(q n)⁻¹=(q n-1)/(q n) by field_simp [hqn0.ne'],
      log_div (sub_pos.mpr hqn).ne' hqn0.ne']
    exact sub_le_sub_right ((digamma_lower hqn).trans ((increment_bounds hpn hqn0).1)) _
  · filter_upwards [hp0,hq.eventually (eventually_gt_atTop (0:ℝ))] with n hpn hqn
    change _≤log (1+p n*(q n)⁻¹)
    rw [show 1+p n*(q n)⁻¹=(q n+p n)/(q n) by field_simp [hqn.ne'],
      log_div (add_pos hqn hpn).ne' hqn.ne']
    exact sub_le_sub_right ((increment_bounds hpn hqn).2.trans (digamma_upper (add_pos hqn hpn))) _

theorem large_normalizer {ell q : ℕ→ℝ} {L : ℝ} (hL : 0<L)
    (he : Tendsto ell atTop (𝓝 L)) (hq : Tendsto q atTop atTop) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*oneSidedCorrection (ell n/(n:ℝ)) (q n)-ell n*log (q n))
      atTop (𝓝 (L*eulerMascheroniConstant)) := by
  let p (n : ℕ) := ell n/(n:ℝ)
  have hp : Tendsto p atTop (𝓝 0) := by
    simpa [p,div_eq_mul_inv] using he.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have hp0 : ∀ᶠ n in atTop,0<p n := by
    filter_upwards [he.eventually (Ioi_mem_nhds hL),eventually_gt_atTop (0:ℕ)] with n hn hN
    exact div_pos hn (Nat.cast_pos.mpr hN)
  have H := he.mul ((large_increment hp hq hp0).sub (increment_limit one_pos hp tendsto_const_nhds hp0))
  have h1 : ψ 1= -eulerMascheroniConstant := by rw [digamma_eq one_pos,Gamma_one,div_one,hasDerivAt_Gamma_one.deriv]
  rw [h1,sub_neg_eq_add,zero_add] at H
  apply H.congr'
  filter_upwards [hp0,eventually_gt_atTop (0:ℕ)] with n hpn hn
  rw [correction_decomp hpn]
  unfold p
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  ring

#print axioms large_normalizer
#print axioms middle_normalizer
#print axioms small_normalizer
end Asymptotics.LeftGB2NormalizerPaths
