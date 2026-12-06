module
public import Asymptotics.Families.LeftGB2NormalizerPaths
import all UnivariateML.Family.AE14TrGammaScale
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2SharpCorner
open LeftGB2NormalizerPaths LeftGB2LimitFaces LeftGB2SmoothLimit GB2LayerCommon
open UnivariateML.AE14TrGammaScale
local notation "ψ" => UnivariateML.Gamma.digamma

theorem increment_relative_bounds {p q : ℝ} (hp : 0<p) (hp1 : p≤1) (hq : 0<q) :
    -2/q ≤ increment p q-log (1+q) ∧ increment p q-log (1+q)≤0 := by
  have hl := digamma_lower (show 1<q+1 by linarith)
  rw [digamma_step hq,add_sub_cancel_right] at hl
  constructor
  · have H := (increment_bounds hp hq).1
    have hL : log (1+q)-log q≤q⁻¹ := by
      have h := log_le_sub_one_of_pos (show 0<1+q⁻¹ by positivity)
      have he : (1+q)/q=1+q⁻¹ := by field_simp [hq.ne']; ring
      rw [← he,log_div (by positivity) hq.ne'] at h
      rw [he] at h
      linarith
    rw [div_eq_mul_inv]
    linarith
  · have H := (increment_bounds hp hq).2.trans (digamma_upper (add_pos hq hp))
    have h := log_le_log (add_pos hq hp) (show q+p≤1+q by linarith)
    linarith

/-- Unified adjusted contact T=ell*(z+log(1+q)) has no hidden
normalizer at the doubly-sharp corner ell→0, ell/q→0, even when q
moves arbitrarily. -/
theorem sharp_normalizer {ell q : ℕ→ℝ}
    (he : Tendsto ell atTop (𝓝 0)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0))
    (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*oneSidedCorrection (ell n/(n:ℝ)) (q n)-ell n*log (1+q n))
      atTop (𝓝 0) := by
  let p (n : ℕ) := ell n/(n:ℝ)
  have hp : Tendsto p atTop (𝓝 0) := by
    simpa [p,div_eq_mul_inv] using he.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have hp0 : ∀ᶠ n in atTop,0<p n := by
    filter_upwards [he0,eventually_gt_atTop (0:ℕ)] with n hn hN
    exact div_pos hn (Nat.cast_pos.mpr hN)
  have hU : Tendsto (fun n ↦ ell n*(increment (p n) (q n)-log (1+q n))) atTop (𝓝 0) := by
    have H := hd.const_mul (-2)
    rw [mul_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' H tendsto_const_nhds
    · filter_upwards [hp0,hq0,he0,hp.eventually (Iio_mem_nhds zero_lt_one)] with n hn hqn hen hpn
      have H := mul_le_mul_of_nonneg_left (increment_relative_bounds hn hpn.le hqn).1 hen.le
      convert H using 1 <;> ring
    · filter_upwards [hp0,hq0,he0,hp.eventually (Iio_mem_nhds zero_lt_one)] with n hn hqn hen hpn
      exact mul_nonpos_of_nonneg_of_nonpos hen.le (increment_relative_bounds hn hpn.le hqn).2
  have h1 := he.mul (increment_limit one_pos hp tendsto_const_nhds hp0)
  rw [zero_mul] at h1
  have H := hU.sub h1
  rw [sub_zero] at H
  apply H.congr'
  filter_upwards [hp0,eventually_gt_atTop (0:ℕ)] with n hn hN
  rw [correction_decomp hn]
  unfold p
  field_simp [Nat.cast_ne_zero.mpr hN.ne']
  ring

open LeftLayerKernel LeftLayerRace Twopiece4GedRaceConvergence Twopiece4UniformSoftmin

noncomputable def adjRace (n : ℕ) (x : ℕ→ℝ) (ell T q : ℝ) :=
  raceSmooth n x ell (T/ell-log (1+q)) q

theorem adjRace_eq {n : ℕ} {ell q : ℝ} (he : 0<ell) (hq : 0<q) (T : ℝ) (x : ℕ→ℝ) :
    adjRace n x ell T q =
      T+((n:ℝ)*oneSidedCorrection (ell/(n:ℝ)) q-ell*log (1+q))-
      (ell/(n:ℝ)+q)*(Burr.L (exp (T/ell)/(1+q))+
        transformedTail Burr.L n x (ell,T/ell-log (1+q))) := by
  unfold adjRace raceSmooth
  rw [exp_sub,exp_log (by positivity)]
  field_simp [he.ne']
  ring

theorem log_power_lower {q u : ℝ} (hq : 1≤q) (hu : 0≤u) :
    log (1+u/2)≤q*log (1+u/(1+q)) := by
  have hq0 : 0<q := zero_lt_one.trans_le hq
  have hc := strictConcaveOn_log_Ioi.concaveOn.2
    (show 1+u/2∈Ioi (0:ℝ) from by change 0<1+u/2; positivity) (show (1:ℝ)∈Ioi (0:ℝ) from one_pos)
    (show 0≤q⁻¹ by positivity) (sub_nonneg.mpr ((inv_le_one₀ hq0).mpr hq))
    (show q⁻¹+(1-q⁻¹)=1 by ring)
  simp only [smul_eq_mul,log_one,mul_zero,add_zero] at hc
  have he : q⁻¹*(1+u/2)+(1-q⁻¹)*1=1+u/(2*q) := by field_simp [hq0.ne']; ring
  rw [he] at hc
  have hD : u/(2*q)≤u/(1+q) :=
    div_le_div_of_nonneg_left hu (by positivity) (by linarith)
  have H := mul_le_mul_of_nonneg_left (hc.trans (log_le_log (by positivity) (add_le_add le_rfl hD))) hq0.le
  calc
    log (1+u/2)=q*(q⁻¹*log (1+u/2)) := by field_simp [hq0.ne']
    _≤_ := H

theorem contact_lower {ell q T : ℝ} (he : 0<ell) (hq : 0<q) :
    min (T/(ell/q)-log 2) (log (1+exp (T/ell)/2))≤
      q*Burr.L (exp (T/ell)/(1+q)) := by
  have hu : 0<exp (T/ell)/(1+q) := by positivity
  unfold Burr.L
  rw [max_eq_left hu.le]
  by_cases h : q≤1
  · apply (min_le_left _ _).trans
    have H := log_le_log hu (show exp (T/ell)/(1+q)≤1+exp (T/ell)/(1+q) by linarith)
    rw [log_div (exp_pos _).ne' (by positivity),log_exp] at H
    have hlog : q*log (1+q)≤log 2 := by
      have H := log_le_log (show 0<1+q by positivity) (show 1+q≤2 by linarith)
      exact (mul_le_mul_of_nonneg_left H hq.le).trans (mul_le_of_le_one_left (log_nonneg (by norm_num : (1:ℝ)≤2)) h)
    have HL := mul_le_mul_of_nonneg_left H hq.le
    have he' : q*(T/ell)=T/(ell/q) := by field_simp [he.ne',hq.ne']
    rw [mul_sub,he'] at HL
    linarith
  · exact (min_le_right _ _).trans (log_power_lower (le_of_not_ge h) (exp_pos _).le)

theorem contact_diverges {ell q T : ℕ→ℝ} {t : ℝ} (ht : 0<t)
    (he : Tendsto ell atTop (𝓝 0)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0))
    (hT : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n)
    (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ q n*Burr.L (exp (T n/ell n)/(1+q n))) atTop atTop := by
  have he' : Tendsto ell atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨he,he0⟩
  have hd' : Tendsto (fun n ↦ ell n/q n) atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hd,(he0.and hq0).mono fun _ h ↦ div_pos h.1 h.2⟩
  have h1 := hT.pos_mul_atTop ht (tendsto_inv_nhdsGT_zero.comp hd')
  have h2 := hT.pos_mul_atTop ht (tendsto_inv_nhdsGT_zero.comp he')
  have h1' : Tendsto (fun n ↦ T n/(ell n/q n)-log 2) atTop atTop :=
    tendsto_atTop_add_const_right _ _ (by simpa [div_eq_mul_inv] using h1)
  have h2' : Tendsto (fun n ↦ T n/ell n) atTop atTop := by simpa [div_eq_mul_inv] using h2
  have h3 := tendsto_log_atTop.comp (tendsto_atTop_add_const_left _ 1
    ((tendsto_exp_atTop.comp h2').atTop_div_const (by norm_num : 0<(2:ℝ))))
  apply tendsto_atTop_mono' _ ((he0.and hq0).mono fun n h ↦ contact_lower (T:=T n) h.1 h.2)
  apply tendsto_atTop.2
  intro b
  filter_upwards [h1'.eventually_ge_atTop b,h3.eventually_ge_atTop b] with n h1 h3
  exact le_min h1 h3

theorem sharp_upper {ell q T : ℕ→ℝ} {t : ℝ}
    (he : Tendsto ell atTop (𝓝 0)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0))
    (hT : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n)
    (hq0 : ∀ᶠ n in atTop,0<q n) (x : ℕ→ℝ) :
    ∀ ε>0,∀ᶠ n in atTop,adjRace n x (ell n) (T n) (q n)≤t+ε := by
  intro ε hε
  have H := hT.add (sharp_normalizer he hd he0 hq0)
  rw [add_zero] at H
  filter_upwards [he0,hq0,H.eventually (Iio_mem_nhds (lt_add_of_pos_right t hε))] with n hn hqn h'
  rw [adjRace_eq hn hqn]
  have hL : 0≤Burr.L (exp (T n/ell n)/(1+q n)) := Burr.L_nonneg (by positivity)
  have hS : 0≤transformedTail Burr.L n x (ell n,T n/ell n-log (1+q n)) := by
    unfold transformedTail
    apply Finset.sum_nonneg
    intro i hi
    exact Burr.L_nonneg (mul_nonneg (exp_pos _).le (by unfold raceTerm heat; split_ifs <;> positivity))
  have h := mul_nonneg (show 0≤ell n/(n:ℝ)+q n by positivity) (add_nonneg hL hS)
  linarith only [h,show T n+((n:ℝ)*oneSidedCorrection (ell n/(n:ℝ)) (q n)-ell n*log (1+q n))<t+ε from h']

theorem sharp_positive_contact_excluded {ell q T : ℕ→ℝ} {t : ℝ} (ht : 0<t)
    (he : Tendsto ell atTop (𝓝 0)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0))
    (hT : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n)
    (hq0 : ∀ᶠ n in atTop,0<q n) (x : ℕ→ℝ) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop atBot := by
  have hD := contact_diverges ht he hd hT he0 hq0
  have hB := hT.add (sharp_normalizer he hd he0 hq0)
  rw [add_zero] at hB
  apply tendsto_atBot.2
  intro b
  filter_upwards [he0,hq0,hB.eventually (Iio_mem_nhds (show t<t+1 by linarith)),
      hD.eventually_ge_atTop (t+1-b)] with n hn hqn hB' hD'
  rw [adjRace_eq hn hqn]
  have hL : 0≤Burr.L (exp (T n/ell n)/(1+q n)) := Burr.L_nonneg (by positivity)
  have hS : 0≤transformedTail Burr.L n x (ell n,T n/ell n-log (1+q n)) := by
    unfold transformedTail
    apply Finset.sum_nonneg
    intro i hi
    exact Burr.L_nonneg (mul_nonneg (exp_pos _).le (by unfold raceTerm heat; split_ifs <;> positivity))
  have h := mul_le_mul (show q n≤ell n/(n:ℝ)+q n from le_add_of_nonneg_left (by positivity))
    (show Burr.L (exp (T n/ell n)/(1+q n))≤_ from le_add_of_nonneg_right hS) hL
    (show 0≤ell n/(n:ℝ)+q n by positivity)
  linarith only [h,hD',show T n+((n:ℝ)*oneSidedCorrection (ell n/(n:ℝ)) (q n)-ell n*log (1+q n))<t+1 from hB']

#print axioms sharp_positive_contact_excluded
#print axioms contact_diverges
#print axioms sharp_upper
#print axioms sharp_normalizer
end Asymptotics.LeftGB2SharpCorner
