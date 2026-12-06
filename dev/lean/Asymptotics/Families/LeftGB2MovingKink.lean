module
public import Asymptotics.Families.LeftGB2MovingMiddle
import Mathlib.Analysis.Normed.Group.Tannery
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2MovingKink
open LeftGB2KinkLimit LeftGB2SharpCorner LeftGB2NormalizerPaths LeftGB2SmoothLimit LeftGB2LimitFaces
open LeftLayerRace LeftLayerKernel Twopiece4GedRaceConvergence Twopiece4UniformSoftmin Twopiece4GedPathLaw
open GB2LayerCommon

theorem log_normalizer {d : ℕ→ℝ} {D : ℝ} (hD : 0<D) (hd : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*log (1+d n/(n:ℝ))) atTop (𝓝 D) := by
  have h0 : Tendsto (fun n ↦ d n/(n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using hd.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have H := hd.mul ((Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp h0)
  rw [Binet.logQuot_zero,mul_one] at H
  apply H.congr'
  filter_upwards [hd.eventually (Ioi_mem_nhds hD),eventually_gt_atTop (0:ℕ)] with n hn hN
  simp only [Function.comp_apply]
  rw [Binet.logQuot_formula (div_pos hn (Nat.cast_pos.mpr hN)).ne']
  field_simp [hn.ne',Nat.cast_ne_zero.mpr hN.ne']

theorem small_normalizer_moving {ell q : ℕ→ℝ} {D : ℝ} (hD : 0<D)
    (he : Tendsto ell atTop (𝓝 0)) (hq : Tendsto q atTop (𝓝 0))
    (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*oneSidedCorrection (ell n/(n:ℝ)) (q n)) atTop (𝓝 (-D)) := by
  have H := (small_correction he hq he0).sub (log_normalizer hD hd)
  rw [zero_sub] at H
  apply H.congr'
  filter_upwards [he0,hq0,eventually_gt_atTop (0:ℕ)] with n hen hqn hN
  let p := ell n/(n:ℝ)
  have hp : 0<p := div_pos hen (Nat.cast_pos.mpr hN)
  have he : oneSidedCorrection p (q n)=GB2DoubleParetoEnvelope.correction p (q n)-log (1+p/q n) := by
    unfold oneSidedCorrection GB2DoubleParetoEnvelope.correction
    rw [show 1+p+q n=(p+q n)+1 by ring,show 1+q n=q n+1 by ring,
      Gamma_add_one (add_pos hp hqn).ne',Gamma_add_one hqn.ne',
      log_mul (add_pos hp hqn).ne' (Gamma_pos_of_pos (add_pos hp hqn)).ne',
      log_mul hqn.ne' (Gamma_pos_of_pos hqn).ne']
    have hlog : log (p+q n)-log (q n)=log (1+p/q n) := by
      rw [← log_div (add_pos hp hqn).ne' hqn.ne',show (p+q n)/q n=1+p/q n by field_simp [hqn.ne']; ring]
    linarith only [hlog]
  change _=(n:ℝ)*oneSidedCorrection p (q n)
  rw [he,show p/q n=ell n/q n/(n:ℝ) by unfold p; ring]
  ring

theorem soft_moving {q β t g : ℕ→ℝ} {B T G : ℝ} (hB : 0<B)
    (hq : Tendsto q atTop (𝓝 0)) (hβ : Tendsto β atTop (𝓝 B))
    (ht : Tendsto t atTop (𝓝 T)) (hg : Tendsto g atTop (𝓝 G))
    (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ q n*softplus ((t n-g n)/(q n/β n))) atTop (𝓝 (B*hinge T G)) := by
  have hH : Tendsto (fun n ↦ β n*hinge (t n) (g n)) atTop (𝓝 (B*hinge T G)) := by
    exact hβ.mul ((ht.sub hg).max tendsto_const_nhds)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hH (by simpa using hH.add hq)
  · filter_upwards [hq0,hβ.eventually (Ioi_mem_nhds hB)] with n hqn hβn
    rw [soft_hinge hβn hqn]
    exact le_add_of_nonneg_right (mul_nonneg hqn.le (residual_bounds _).1)
  · filter_upwards [hq0,hβ.eventually (Ioi_mem_nhds hB)] with n hqn hβn
    rw [soft_hinge hβn hqn]
    exact add_le_add_right (mul_le_of_le_one_right hqn.le
      ((residual_bounds _).2.trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))))) _

/-- Joint finite-sample hard-face limit with moving width-rate ratio
and moving contact (not merely an iterated fixed-parameter limit). -/
theorem kink_moving {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {q β t : ℕ→ℝ} {B T : ℝ} (hB : 0<B)
    (hq : Tendsto q atTop (𝓝 0)) (hβ : Tendsto β atTop (𝓝 B))
    (ht : Tendsto t atTop (𝓝 T)) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ raceSmooth n x (q n/β n) (t n/(q n/β n)) (q n)) atTop
      (𝓝 (criterion x B T)) := by
  let R := T+1
  let C := B+1
  have hC : 0<C := by unfold C; positivity
  obtain ⟨J,hJ⟩ := gap_eventually_ge hx hg R
  have hH : Summable (fun i ↦ C*hinge R (gap x i)) := by
    apply summable_of_ne_finset_zero (s:=Finset.range J)
    intro i hi
    unfold hinge
    rw [max_eq_right (sub_nonpos.mpr (hJ i (by simpa using hi))),mul_zero]
  have hE : Summable (fun i ↦ C*exp (R-gap x i)) := by
    have h := (gap_summable x hx hg (show 0<(1:ℝ) by norm_num)).mul_left (C*exp R)
    apply h.congr
    intro i
    rw [div_one,exp_sub,exp_neg]; ring
  let f (n i : ℕ) := if i+1<n then q n*softplus ((t n-raceGap n x i)/(q n/β n)) else 0
  have hF (i : ℕ) : Tendsto (fun n ↦ f n i) atTop (𝓝 (B*hinge T (gap x i))) := by
    apply (soft_moving hB hq hβ ht (raceGap_tendsto x i) hq0).congr'
    filter_upwards [eventually_gt_atTop (i+1)] with n hn
    simp [f,hn]
  have hT := tendsto_tsum_of_dominated_convergence (hH.add hE) hF (by
    filter_upwards [hq0,hβ.eventually (Ioo_mem_nhds hB (show B<C by unfold C; linarith)),
      (hβ.sub hq).eventually (Ioi_mem_nhds (show 0<B-0 by simpa using hB)),
      ht.eventually (Iio_mem_nhds (show T<R by unfold R; linarith))] with n hqn hβn hbqt htn i
    by_cases hi : i+1<n
    · unfold f
      rw [if_pos hi]
      apply (soft_hinge_bound hβn.1 hqn (sub_nonneg.mp hbqt.le) _ _).trans
      have hgap := gap_le_raceGap hx hi
      have H : t n-raceGap n x i≤R-gap x i := by linarith
      exact add_le_add
        (mul_le_mul hβn.2.le (max_le_max H le_rfl) (le_max_right _ _) hC.le)
        (mul_le_mul hβn.2.le (exp_le_exp.mpr H) (exp_pos _).le hC.le)
    · unfold f
      rw [if_neg hi,norm_zero]
      exact add_nonneg (mul_nonneg hC.le (le_max_right _ _)) (mul_nonneg hC.le (exp_pos _).le))
  have hT' : Tendsto (fun n ↦ q n*transformedTail Burr.L n x (q n/β n,t n/(q n/β n))) atTop
      (𝓝 (B*∑' i,hinge T (gap x i))) := by
    rw [tsum_mul_left] at hT
    apply hT.congr'
    filter_upwards [hq0,hβ.eventually (Ioi_mem_nhds hB)] with n hqn hβn
    rw [tsum_eq_sum (s:=Finset.range (n-1))]
    · unfold transformedTail
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i hi
      have hi' : i+1<n := by have := Finset.mem_range.mp hi; omega
      unfold f raceTerm heat Burr.L softplus
      simp only [if_pos hi',if_neg (div_pos hqn hβn).ne',Prod.fst,Prod.snd]
      rw [← exp_add,max_eq_left (exp_pos _).le]
      congr 3
      ring
    · intro i hi
      have H : ¬i+1<n := by simp only [Finset.mem_range] at hi; omega
      simp [f,H]
  have hFirst := soft_moving hB hq hβ ht (tendsto_const_nhds (x:=(0:ℝ))) hq0
  have he := hq.div hβ hB.ne'
  rw [zero_div] at he
  have he0 := (hq0.and (hβ.eventually (Ioi_mem_nhds hB))).mono fun _ h ↦ div_pos h.1 h.2
  have hd : Tendsto (fun n ↦ (q n/β n)/q n) atTop (𝓝 B⁻¹) := by
    apply (hβ.inv₀ hB.ne').congr'
    filter_upwards [hq0] with n hn
    by_cases hb : β n=0
    · simp [hb]
    · field_simp [hn.ne',hb]
  have hc := small_normalizer_moving (inv_pos.mpr hB) he hq hd he0 hq0
  have hRate : Tendsto (fun n : ℕ ↦ 1+1/((n:ℝ)*β n)) atTop (𝓝 1) := by
    simpa [one_div,mul_inv_rev,mul_comm] using ((tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).mul (hβ.inv₀ hB.ne')).const_add 1
  have H := (ht.add hc).sub (hRate.mul (hFirst.add hT'))
  rw [one_mul] at H
  have heq : T+ -B⁻¹-(B*hinge T 0+B*(∑' i,hinge T (gap x i)))=criterion x B T := by unfold criterion excess; ring
  rw [heq] at H
  apply H.congr'
  filter_upwards [hq0,hβ.eventually (Ioi_mem_nhds hB),eventually_gt_atTop (0:ℕ)] with n hqn hβn hn
  unfold raceSmooth
  simp only [Function.comp_apply,sub_zero,Pi.div_apply]
  have hfirst : softplus (t n/(q n/β n))=Burr.L (exp (t n/(q n/β n))) := by
    unfold softplus Burr.L
    rw [max_eq_left (exp_pos _).le]
  rw [hfirst]
  field_simp [hβn.ne',hqn.ne',Nat.cast_ne_zero.mpr hn.ne']
  ring

#print axioms kink_moving
end Asymptotics.LeftGB2MovingKink
