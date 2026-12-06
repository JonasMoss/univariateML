module
public import Asymptotics.Families.LeftGB2NormalizerPaths
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2RaceFaces
open LeftGB2LimitFaces LeftGB2NormalizerPaths LeftGB2SmoothLimit LeftGB2KinkLimit
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftLayerRace LeftLayerKernel GB2LayerCommon

theorem scaled_log_seq {q u : ℕ→ℝ} {U : ℝ}
    (hq : Tendsto q atTop atTop) (hu : Tendsto u atTop (𝓝 U))
    (hu0 : ∀ᶠ n in atTop,0≤u n) :
    Tendsto (fun n ↦ q n*Burr.L (u n/q n)) atTop (𝓝 U) := by
  have h := hu.mul (tendsto_inv_atTop_zero.comp hq)
  have h0 : Tendsto (fun n ↦ u n/q n) atTop (𝓝 0) := by simpa [div_eq_mul_inv] using h
  have H := hu.mul ((Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp h0)
  rw [Binet.logQuot_zero,mul_one] at H
  apply H.congr'
  filter_upwards [hu0,hq.eventually (eventually_gt_atTop (0:ℝ))] with n hu' hq'
  change u n*Binet.logQuot (u n/q n)=_
  rcases eq_or_lt_of_le hu' with h|h
  · simp [← h,Burr.L]
  · rw [Burr.L,max_eq_left (div_nonneg hu' hq'.le),Binet.logQuot_formula (div_pos h hq').ne']
    field_simp [h.ne',hq'.ne']

theorem gamma_race_limit {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell : ℝ} (hell : 0<ell) (z : ℝ) {q : ℕ→ℝ} (hq : Tendsto q atTop atTop) :
    Tendsto (fun n ↦ raceSmooth n x ell (z-log (q n)) (q n)) atTop
      (𝓝 (gammaFace x ell z)) := by
  let u (n i : ℕ) := exp z*raceTerm n x i ell
  let U (i : ℕ) := exp z*heat (gap x i) ell
  have hu0 (n i : ℕ) : 0≤u n i := mul_nonneg (exp_pos _).le ((raceTerm_bound hx hell n i (show ell∈Icc 0 ell from ⟨hell.le,le_rfl⟩)).1)
  have hU0 (i : ℕ) : 0≤U i := mul_nonneg (exp_pos _).le (heat_nonneg _ _)
  have hle (n i : ℕ) : u n i≤U i := by
    unfold u U
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    exact (raceTerm_bound hx hell n i (show ell∈Icc 0 ell from ⟨hell.le,le_rfl⟩)).2.1
  have hU : Summable U := by
    unfold U heat
    simp only [if_neg hell.ne']
    exact (gap_summable x hx hg hell).mul_left _
  have hu (i : ℕ) : Tendsto (fun n ↦ u n i) atTop (𝓝 (U i)) := by
    have H := (raceTerm_uniform hx i ell).tendsto_at (show ell∈Icc 0 ell from ⟨hell.le,le_rfl⟩)
    exact H.const_mul _
  have hT := tendsto_tsum_of_dominated_convergence hU
    (fun i ↦ scaled_log_seq hq (hu i) (Eventually.of_forall fun n ↦ hu0 n i))
    (by
      filter_upwards [hq.eventually (eventually_gt_atTop (0:ℝ))] with n hq' i
      rw [norm_mul,Real.norm_of_nonneg hq'.le]
      exact ((mul_le_mul_of_nonneg_left (Burr.L_norm _ (div_nonneg (hu0 n i) hq'.le)) hq'.le).trans_eq
        (by field_simp [hq'.ne'])).trans (hle n i))
  have hT' : Tendsto (fun n ↦ q n*transformedTail Burr.L n x (ell,z-log (q n))) atTop
      (𝓝 (∑' i,U i)) := by
    apply hT.congr'
    filter_upwards [hq.eventually (eventually_gt_atTop (0:ℝ))] with n hq'
    rw [tsum_eq_sum (s:=Finset.range (n-1))]
    · unfold transformedTail
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      rw [exp_sub,exp_log hq']
      have H : u n i/q n=exp z/q n*raceTerm n x i ell := by unfold u; ring
      rw [H]
    · intro i hi
      have h : ¬i+1<n := by simp only [Finset.mem_range] at hi; omega
      simp [u,raceTerm,h,Burr.L]
  have hC := large_normalizer hell (tendsto_const_nhds (x:=ell) (f:=atTop)) hq
  have hR := (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).mul (tendsto_inv_atTop_zero.comp hq)
  have hr : Tendsto (fun n : ℕ ↦ 1+(ell/(n:ℝ))/q n) atTop (𝓝 1) := by
    simpa [div_eq_mul_inv,mul_assoc] using (hR.const_mul ell).const_add 1
  have H := (hC.const_add (ell*z)).sub (hr.mul ((scaled_log_seq hq (tendsto_const_nhds (x:=exp z))
    (Eventually.of_forall fun _ ↦ (exp_pos z).le)).add hT'))
  rw [one_mul] at H
  have hlim : ell*z+ell*eulerMascheroniConstant-(exp z+∑' i,U i)=gammaFace x ell z := by
    unfold gammaFace U
    ring
  rw [hlim] at H
  apply H.congr'
  filter_upwards [hq.eventually (eventually_gt_atTop (0:ℝ))] with n hq'
  unfold raceSmooth
  rw [exp_sub,exp_log hq']
  field_simp [hq'.ne']
  ring

theorem kink_race_limit {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {β : ℝ} (hβ : 0<β) (t : ℝ) {q : ℕ→ℝ}
    (hq : Tendsto q atTop (𝓝 0)) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ raceSmooth n x (q n/β) (t/(q n/β)) (q n)) atTop
      (𝓝 (criterion x β t)) := by
  obtain ⟨J,hJ⟩ := gap_eventually_ge hx hg t
  let U (i : ℕ) := β*hinge t (gap x i)+β*exp (t-gap x i)
  have hH : Summable (fun i ↦ β*hinge t (gap x i)) := by
    apply summable_of_ne_finset_zero (s:=Finset.range J)
    intro i hi
    unfold hinge
    rw [max_eq_right (sub_nonpos.mpr (hJ i (by simpa using hi))),mul_zero]
  have hE : Summable (fun i ↦ β*exp (t-gap x i)) := by
    have h := (gap_summable x hx hg (show 0<(1:ℝ) by norm_num)).mul_left (β*exp t)
    apply h.congr
    intro i
    rw [div_one,exp_sub,exp_neg]; ring
  have hU : Summable U := hH.add hE
  let f (n i : ℕ) := if i+1<n then q n*softplus ((t-raceGap n x i)/(q n/β)) else 0
  have hF (i : ℕ) : Tendsto (fun n ↦ f n i) atTop (𝓝 (β*hinge t (gap x i))) := by
    have hH' : Tendsto (fun n ↦ β*hinge t (raceGap n x i)) atTop (𝓝 (β*hinge t (gap x i))) :=
      (show Continuous (fun g : ℝ ↦ β*hinge t g) by unfold hinge; fun_prop).continuousAt.tendsto.comp (raceGap_tendsto x i)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hH' (by simpa using hH'.add hq)
    · filter_upwards [hq0,eventually_gt_atTop (i+1)] with n hqn hi
      unfold f
      rw [if_pos hi,soft_hinge hβ hqn]
      exact le_add_of_nonneg_right (mul_nonneg hqn.le (residual_bounds _).1)
    · filter_upwards [hq0,eventually_gt_atTop (i+1)] with n hqn hi
      unfold f
      rw [if_pos hi,soft_hinge hβ hqn]
      apply add_le_add_right
      exact mul_le_of_le_one_right hqn.le ((residual_bounds _).2.trans
        (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))))
  have hT := tendsto_tsum_of_dominated_convergence hU hF (by
    filter_upwards [hq0,hq.eventually (Iio_mem_nhds hβ)] with n hqn hqβ i
    by_cases hi : i+1<n
    · unfold f
      rw [if_pos hi]
      apply (soft_hinge_bound hβ hqn hqβ.le _ _).trans
      have hg' := gap_le_raceGap hx hi
      unfold U hinge
      exact add_le_add (mul_le_mul_of_nonneg_left (max_le_max (sub_le_sub_left hg' _) le_rfl) hβ.le)
        (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (sub_le_sub_left hg' _)) hβ.le)
    · unfold f U
      rw [if_neg hi,norm_zero]
      exact add_nonneg (mul_nonneg hβ.le (le_max_right _ _)) (mul_nonneg hβ.le (exp_pos _).le))
  have hT' : Tendsto (fun n ↦ q n*transformedTail Burr.L n x (q n/β,t/(q n/β))) atTop
      (𝓝 (β*∑' i,hinge t (gap x i))) := by
    rw [tsum_mul_left] at hT
    apply hT.congr'
    filter_upwards [hq0] with n hqn
    rw [tsum_eq_sum (s:=Finset.range (n-1))]
    · unfold transformedTail
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i hi
      have hi' : i+1<n := by have := Finset.mem_range.mp hi; omega
      unfold f raceTerm heat Burr.L softplus
      simp only [if_pos hi',if_neg (div_pos hqn hβ).ne',Prod.fst,Prod.snd]
      rw [← exp_add,max_eq_left (exp_pos _).le]
      congr 3
      ring
    · intro i hi
      have h : ¬i+1<n := by simp only [Finset.mem_range] at hi; omega
      simp [f,h]
  have hq' : Tendsto q (atTop:Filter ℕ) (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hq,hq0⟩
  have hFirst := (soft_hinge_limit hβ t 0).comp hq'
  have hr : Tendsto (fun n : ℕ ↦ 1+1/((n:ℝ)*β)) atTop (𝓝 1) := by
    simpa [div_eq_mul_inv,mul_inv_rev,one_div] using ((tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul β⁻¹).const_add 1
  have h := ((small_normalizer hq hq0 hβ).const_add t).sub (hr.mul (hFirst.add hT'))
  rw [one_mul] at h
  have hlim : t+ -β⁻¹-(β*hinge t 0+β*(∑' i,hinge t (gap x i)))=criterion x β t := by
    unfold criterion excess; ring
  rw [hlim] at h
  apply h.congr'
  filter_upwards [hq0,eventually_gt_atTop (0:ℕ)] with n hqn hn
  unfold raceSmooth
  simp only [Function.comp_apply,sub_zero]
  have hfirst : softplus (t/(q n/β))=Burr.L (exp (t/(q n/β))) := by
    unfold softplus Burr.L
    rw [max_eq_left (exp_pos _).le]
  rw [hfirst]
  field_simp [hβ.ne',hqn.ne',Nat.cast_ne_zero.mpr hn.ne']
  ring

#print axioms gamma_race_limit
#print axioms kink_race_limit
end Asymptotics.LeftGB2RaceFaces
