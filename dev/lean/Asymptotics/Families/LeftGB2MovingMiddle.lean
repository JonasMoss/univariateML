module
public import Asymptotics.Families.LeftGB2SharpCorner
public import Asymptotics.Families.LeftGB2RaceFaces
import Mathlib.Analysis.Normed.Group.Tannery
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2MovingMiddle
open LeftGB2SharpCorner LeftGB2NormalizerPaths LeftGB2SmoothLimit LeftGB2LimitFaces LeftGB2RaceFaces
open LeftLayerRace LeftLayerKernel Twopiece4GedRaceConvergence Twopiece4UniformSoftmin Twopiece4GedPathLaw
open GB2LayerCommon

/-- Moving heat terms converge and are dominated by the heat kernel at
any eventually larger positive width. -/
theorem heat_seq {x : ℕ→ℝ} (hx : ∀ j,0<x j) {ell : ℕ→ℝ} {L : ℝ} (hL : 0<L)
    (he : Tendsto ell atTop (𝓝 L)) (i : ℕ) :
    Tendsto (fun n ↦ raceTerm n x i (ell n)) atTop (𝓝 (heat (gap x i) L)) := by
  have h0 : Tendsto (fun n ↦ exp (-raceGap n x i/ell n)) atTop (𝓝 (exp (-gap x i/L))) :=
    continuous_exp.continuousAt.tendsto.comp ((raceGap_tendsto x i).neg.div he hL.ne')
  rw [heat,if_neg hL.ne']
  apply h0.congr'
  filter_upwards [eventually_gt_atTop (i+1),he.eventually (Ioi_mem_nhds hL)] with n hi hn
  unfold raceTerm heat
  rw [if_pos hi,if_neg hn.ne']

theorem middle_moving {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell z q : ℕ→ℝ} {L Z Q : ℝ} (hL : 0<L) (hQ : 0<Q)
    (he : Tendsto ell atTop (𝓝 L)) (hz : Tendsto z atTop (𝓝 Z)) (hq : Tendsto q atTop (𝓝 Q)) :
    Tendsto (fun n ↦ raceSmooth n x (ell n) (z n) (q n)) atTop (𝓝 (smooth x L Z Q)) := by
  let R := L+1
  let M := Z+1
  have hR : 0<R := by unfold R; positivity
  have hR' : L<R := by unfold R; linarith
  let u (n i : ℕ) := exp (z n)*raceTerm n x i (ell n)
  let U (i : ℕ) := exp Z*heat (gap x i) L
  have hu (i : ℕ) : Tendsto (fun n ↦ u n i) atTop (𝓝 (U i)) :=
    (continuous_exp.continuousAt.tendsto.comp hz).mul (heat_seq hx hL he i)
  have hA : Summable (fun i ↦ exp M*exp (-gap x i/R)) :=
    (gap_summable x hx hg hR).mul_left _
  have hT := tendsto_tsum_of_dominated_convergence hA
    (fun i ↦ Burr.L_cont.continuousAt.tendsto.comp (hu i)) (by
      filter_upwards [he.eventually (Ioo_mem_nhds hL hR'),
        hz.eventually (Iio_mem_nhds (show Z<M by unfold M; linarith))] with n hn hz' i
      have H := raceTerm_bound hx hR n i (show ell n∈Icc 0 R from ⟨hn.1.le,hn.2.le⟩)
      apply (Burr.L_norm _ (mul_nonneg (exp_pos _).le H.1)).trans
      change exp (z n)*raceTerm n x i (ell n)≤_
      exact mul_le_mul (exp_le_exp.mpr hz'.le) (H.2.1.trans H.2.2) H.1 (exp_pos _).le)
  have hTail : Tendsto (fun n ↦ transformedTail Burr.L n x (ell n,z n)) atTop
      (𝓝 (transformedLimit Burr.L x (L,Z))) := by
    unfold transformedLimit
    apply hT.congr
    intro n
    rw [tsum_eq_sum (s:=Finset.range (n-1))]
    · rfl
    · intro i hi
      have H : ¬i+1<n := by simp only [Finset.mem_range] at hi; omega
      simp [u,raceTerm,H,Burr.L]
  have hRate := (he.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))).add hq
  rw [mul_zero,zero_add] at hRate
  have hRate' : Tendsto (fun n ↦ ell n/(n:ℝ)+q n) atTop (𝓝 Q) := by
    simpa [div_eq_mul_inv] using hRate
  unfold raceSmooth smooth
  exact ((he.mul hz).add (middle_normalizer hL hQ he hq)).sub
    (hRate'.mul ((Burr.L_cont.continuousAt.tendsto.comp (continuous_exp.continuousAt.tendsto.comp hz)).add hTail))

theorem gamma_moving {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell z q : ℕ→ℝ} {L Z : ℝ} (hL : 0<L)
    (he : Tendsto ell atTop (𝓝 L)) (hz : Tendsto z atTop (𝓝 Z)) (hq : Tendsto q atTop atTop) :
    Tendsto (fun n ↦ raceSmooth n x (ell n) (z n-log (q n)) (q n)) atTop (𝓝 (gammaFace x L Z)) := by
  let R := L+1
  let M := Z+1
  have hR : 0<R := by unfold R; positivity
  have hR' : L<R := by unfold R; linarith
  let u (n i : ℕ) := exp (z n)*raceTerm n x i (ell n)
  let U (i : ℕ) := exp Z*heat (gap x i) L
  have hu (i : ℕ) : Tendsto (fun n ↦ u n i) atTop (𝓝 (U i)) :=
    (continuous_exp.continuousAt.tendsto.comp hz).mul (heat_seq hx hL he i)
  have hu0 (n i : ℕ) : 0≤u n i := mul_nonneg (exp_pos _).le (by unfold raceTerm heat; split_ifs <;> positivity)
  have hA : Summable (fun i ↦ exp M*exp (-gap x i/R)) :=
    (gap_summable x hx hg hR).mul_left _
  have hT := tendsto_tsum_of_dominated_convergence hA
    (fun i ↦ scaled_log_seq hq (hu i) (Eventually.of_forall fun n ↦ hu0 n i))
    (by
      filter_upwards [he.eventually (Ioo_mem_nhds hL hR'),
        hz.eventually (Iio_mem_nhds (show Z<M by unfold M; linarith)),
        hq.eventually (eventually_gt_atTop (0:ℝ))] with n hn hz' hqn i
      rw [norm_mul,Real.norm_of_nonneg hqn.le]
      have H := raceTerm_bound hx hR n i (show ell n∈Icc 0 R from ⟨hn.1.le,hn.2.le⟩)
      apply ((mul_le_mul_of_nonneg_left (Burr.L_norm _ (div_nonneg (hu0 n i) hqn.le)) hqn.le).trans_eq
        (show q n*(u n i/q n)=u n i by field_simp [hqn.ne'])).trans
      change exp (z n)*raceTerm n x i (ell n)≤_
      exact mul_le_mul (exp_le_exp.mpr hz'.le) (H.2.1.trans H.2.2) H.1 (exp_pos _).le)
  have hTail : Tendsto (fun n ↦ q n*transformedTail Burr.L n x (ell n,z n-log (q n))) atTop
      (𝓝 (∑' i,U i)) := by
    apply hT.congr'
    filter_upwards [hq.eventually (eventually_gt_atTop (0:ℝ))] with n hqn
    rw [tsum_eq_sum (s:=Finset.range (n-1))]
    · unfold transformedTail
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      rw [exp_sub,exp_log hqn]
      have H : u n i/q n=exp (z n)/q n*raceTerm n x i (ell n) := by unfold u; ring
      rw [H]
    · intro i hi
      have H : ¬i+1<n := by simp only [Finset.mem_range] at hi; omega
      simp [u,raceTerm,H,Burr.L]
  have hContact := scaled_log_seq hq (continuous_exp.continuousAt.tendsto.comp hz)
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  have hC := large_normalizer hL he hq
  have hRate := he.mul ((tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).mul (tendsto_inv_atTop_zero.comp hq))
  simp only [mul_zero] at hRate
  have hRate' : Tendsto (fun n ↦ 1+(ell n/(n:ℝ))/q n) atTop (𝓝 1) := by
    simpa [div_eq_mul_inv,mul_assoc] using hRate.const_add 1
  have H := ((he.mul hz).add hC).sub (hRate'.mul (hContact.add hTail))
  rw [one_mul] at H
  have heq : L*Z+L*eulerMascheroniConstant-(exp Z+∑' i,U i)=gammaFace x L Z := by unfold gammaFace U; ring
  rw [heq] at H
  apply H.congr'
  filter_upwards [hq.eventually (eventually_gt_atTop (0:ℝ))] with n hqn
  unfold raceSmooth
  rw [exp_sub,exp_log hqn]
  simp only [Function.comp_apply]
  field_simp [hqn.ne']
  ring

#print axioms middle_moving
#print axioms gamma_moving
end Asymptotics.LeftGB2MovingMiddle
