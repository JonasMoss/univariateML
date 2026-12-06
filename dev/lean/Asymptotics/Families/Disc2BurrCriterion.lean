module

public import Asymptotics.Families.Disc2BurrCompact
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrCriterion
open Disc2BurrPoissonPath Disc2BurrCompact Disc2BurrUnique
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4ExponentialRace LeftGammaJointRace
local notation "sp" => UnivariateML.BurrHeld.softplus

noncomputable def finiteValue {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (p : ℝ×ℝ) :=
  exp (p.1-sampleSoft hn x p)

noncomputable def limitValue (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  exp (p.1-sp (p.1/p.2)-limitSoft x p)

theorem finiteValue_cont {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (R : ℝ) :
    ContinuousOn (finiteValue hn x) (positiveDomain R) := by
  have hc : ContinuousOn (sampleSoft hn x) (positiveDomain R) := by
    unfold sampleSoft
    apply continuousOn_finsetSum
    intro i _
    unfold UnivariateML.BurrHeld.softplus
    have hq : ContinuousOn (fun p : ℝ×ℝ ↦ (p.1+Twopiece4GedProfilePath.first hn x-x i)/p.2) (positiveDomain R) :=
      ((continuous_fst.continuousOn.add continuousOn_const).sub continuousOn_const).div continuous_snd.continuousOn
        (fun p hp ↦ ne_of_gt ((by norm_num : (0:ℝ)<1/2).trans_le hp.2.1))
    exact ((continuous_exp.comp_continuousOn hq).const_add 1).log (fun p _ ↦ by
      change 1+exp _≠0; positivity)
  exact continuous_exp.comp_continuousOn (continuous_fst.continuousOn.sub hc)

theorem limitValue_cont {x : ℕ→ℝ} (hx : x∈good) {R : ℝ} (hR : 0<R) :
    ContinuousOn (limitValue x) (positiveDomain R) := by
  have hc : ContinuousOn (limitSoft x) (positiveDomain R) := by
    intro p hp
    let M := max (p.1+1) R
    have hM : 0<M := hR.trans_le (le_max_right _ _)
    have hpm : p∈box M := ⟨⟨hp.1,(by linarith : p.1≤p.1+1).trans (le_max_left _ _)⟩,
      hp.2.1,hp.2.2.trans (le_max_right _ _)⟩
    apply (limitSoft_continuous hx.1 hM (gap_summable x hx.1 hx.2 hM) p hpm).mono_of_mem_nhdsWithin
    have H : {q : ℝ×ℝ | q.1<M}∈𝓝 p := continuous_fst.continuousAt (Iio_mem_nhds (by dsimp [M]; linarith [le_max_left (p.1+1) R]))
    rw [mem_nhdsWithin_iff_exists_mem_nhds_inter]
    exact ⟨_,H,fun q hq ↦ ⟨⟨hq.2.1,hq.1.le⟩,hq.2.2.1,hq.2.2.2.trans (le_max_right _ _)⟩⟩
  have hq : ContinuousOn (fun p : ℝ×ℝ ↦ p.1/p.2) (positiveDomain R) :=
    continuous_fst.continuousOn.div continuous_snd.continuousOn
      (fun p hp ↦ ne_of_gt ((by norm_num : (0:ℝ)<1/2).trans_le hp.2.1))
  have hsp : ContinuousOn (fun p : ℝ×ℝ ↦ sp (p.1/p.2)) (positiveDomain R) := by
    unfold UnivariateML.BurrHeld.softplus
    exact ((continuous_exp.comp_continuousOn hq).const_add 1).log (fun _ _ ↦ by
      change 1+exp _≠0; positivity)
  exact continuous_exp.comp_continuousOn ((continuous_fst.continuousOn.sub hsp).sub hc)

theorem finiteValue_tail {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {R : ℝ}
    (hnR : 3*R≤(n:ℝ)) :
    ∀ ε>0,∃ L : ℝ,∀ p∈positiveDomain R,L≤p.1 → ‖finiteValue hn x p‖<ε := by
  intro ε hε
  let D := ∑ i,|x i-Twopiece4GedProfilePath.first hn x|
  refine ⟨max D (3*D-log ε+1),?_⟩
  intro p hp hL
  have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le hp.2.1
  have hD : D≤p.1 := (le_max_left _ _).trans hL
  have hlow := finite_loss_lower (fun i ↦ x i-Twopiece4GedProfilePath.first hn x) hv hp.2.2 hD Finset.univ
    (fun i _ ↦ (le_abs_self _).trans (Finset.single_le_sum (fun j _ ↦ abs_nonneg
      (x j-Twopiece4GedProfilePath.first hn x)) (Finset.mem_univ i)))
  have hlow' : (n:ℝ)*((p.1-D)/R)≤sampleSoft hn x p := by
    simpa [sampleSoft,Fintype.card_fin,show ∀ i, p.1-(x i-Twopiece4GedProfilePath.first hn x)=p.1+Twopiece4GedProfilePath.first hn x-x i from fun _ ↦ by ring] using hlow
  have H := exp_tail_bound (c:=1) (by norm_num) hp.1 hv hp.2.2 hD hnR hlow' (z:=1) le_rfl
  rw [Real.norm_of_nonneg (show 0≤finiteValue hn x p from (exp_pos _).le)]
  apply (by simpa [finiteValue] using H : finiteValue hn x p≤exp (3*D-p.1)).trans_lt
  rw [← exp_log hε,exp_lt_exp]
  linarith [(le_max_right D (3*D-log ε+1)).trans hL]

theorem limitSoft_eq {x : ℕ→ℝ} {p : ℝ×ℝ} (hv : 0<p.2) :
    limitSoft x p=tailLoss (gap x) p.1 p.2 := by
  unfold limitSoft tailLoss
  apply tsum_congr
  intro i
  unfold limitTermSoft term heat UnivariateML.BurrHeld.softplus
  rw [ite_eq_right hv.ne',← exp_add]
  congr 2
  ring

theorem limitValue_tail {x : ℕ→ℝ} (hx : x∈good) {R : ℝ} (hR : 0<R) :
    ∀ ε>0,∃ L : ℝ,∀ p∈positiveDomain R,L≤p.1 → ‖limitValue x p‖<ε := by
  obtain ⟨k,hk⟩ := exists_nat_gt (3*R)
  let D := ∑ i∈Finset.range k,|gap x i|
  intro ε hε
  refine ⟨max D (3*D-log ε+1),?_⟩
  intro p hp hL
  have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le hp.2.1
  have hD : D≤p.1 := (le_max_left _ _).trans hL
  have hlow := infinite_loss_lower hv hp.2.2 hD (gap_summable x hx.1 hx.2 hv)
    (k:=k) (fun i hi ↦ (le_abs_self _).trans (Finset.single_le_sum (f:=fun i ↦ |gap x i|) (fun _ _ ↦ abs_nonneg _)
      (Finset.mem_range.mpr hi)))
  rw [← limitSoft_eq hv] at hlow
  have H := exp_tail_bound (c:=1) (by norm_num) hp.1 hv hp.2.2 hD hk.le
    (hlow.trans (le_add_of_nonneg_left (BurrParetoEdge.softplus_nonneg (p.1/p.2)))) (z:=1) le_rfl
  rw [Real.norm_of_nonneg (show 0≤limitValue x p from (exp_pos _).le)]
  apply (by simpa [limitValue,sub_sub] using H : limitValue x p≤exp (3*D-p.1)).trans_lt
  rw [← exp_log hε,exp_lt_exp]
  linarith [(le_max_right D (3*D-log ε+1)).trans hL]

noncomputable def finitePath (R : ℝ) (n : ℕ) (x : Fin n→ℝ) : C(K R,ℝ) :=
  if hn : 0<n ∧ 3*R≤(n:ℝ) then
    ⟨fun q ↦ extended (finiteValue hn.1 x) q,
      (extended_continuous (finiteValue_cont hn.1 x R) (finiteValue_tail hn.1 x hn.2)).domRestrict⟩
  else 0

noncomputable def poissonPath (R : ℝ) (hR : 0<R) (x : ℕ→ℝ) : C(K R,ℝ) := by
  classical
  exact if hx : x∈good then
    ⟨fun q ↦ extended (limitValue x) q,
      (extended_continuous (limitValue_cont hx hR) (limitValue_tail hx hR)).domRestrict⟩
  else 0

theorem finitePath_eval {R : ℝ} {n : ℕ} (hn : 0<n ∧ 3*R≤(n:ℝ)) (x : Fin n→ℝ) (q : K R) :
    finitePath R n x q=extended (finiteValue hn.1 x) q := by simp [finitePath,hn]; rfl

theorem poissonPath_eval {R : ℝ} (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good) (q : K R) :
    poissonPath R hR x q=extended (limitValue x) q := by simp [poissonPath,hx]; rfl

theorem finitePath_meas (R : ℝ) (n : ℕ) : Measurable (finitePath R n) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro q
  by_cases hn : 0<n ∧ 3*R≤(n:ℝ)
  · simp_rw [finitePath_eval hn]
    by_cases hv : q.val.2=0
    · simp [extended,hv]
    by_cases hu : q.val.1=1
    · simp [extended,hv,hu]
    simp only [extended,hv,hu,if_false,finiteValue]
    unfold sampleSoft UnivariateML.BurrHeld.softplus
    have hm : Measurable (fun x : Fin n→ℝ ↦ ∑ i,
        log (1+exp ((decode q.val.1+Twopiece4GedProfilePath.first hn.1 x-x i)/q.val.2))) :=
      Finset.measurable_fun_sum _ (fun i _ ↦ ((measurable_const.add
        (Twopiece4GedProfilePath.first_continuous hn.1).measurable).sub
        (measurable_pi_apply i)).div_const _ |>.exp |>.const_add 1 |>.log)
    exact (hm.const_sub (decode q.val.1)).exp
  · simp [finitePath,hn]

theorem poissonPath_meas (R : ℝ) (hR : 0<R) : Measurable (poissonPath R hR) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro q
  have hm : Measurable (fun x ↦ extended (limitValue x) q.val) := by
    by_cases hv : q.val.2=0
    · simp [extended,hv]
    by_cases hu : q.val.1=1
    · simp [extended,hv,hu]
    simp only [extended,hv,hu,if_false,limitValue]
    have H : Measurable (fun x ↦ limitSoft x (decode q.val.1,q.val.2)) := by
      unfold limitSoft
      apply Measurable.tsum
      intro i
      unfold limitTermSoft term heat
      simp only [ite_eq_right hv]
      apply Measurable.log
      apply Measurable.const_add
      apply Measurable.const_mul
      apply Measurable.exp
      apply Measurable.div_const
      apply Measurable.neg
      unfold gap
      exact Finset.measurable_fun_sum _ (fun j _ ↦ measurable_pi_apply (j+1))
    exact (H.const_sub _).exp
  have H := hm.indicator good_measurable
  convert H using 1
  ext x
  by_cases hx : x∈good
  · rw [poissonPath_eval hR hx,indicator_of_mem hx]
  · simp [poissonPath,hx]

theorem finitePath_perm (R : ℝ) (n : ℕ) (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    finitePath R n (x ∘ e)=finitePath R n x := by
  by_cases hn : 0<n ∧ 3*R≤(n:ℝ)
  · ext q
    simp only [finitePath_eval hn,extended]
    split <;> try rfl
    split <;> try rfl
    unfold finiteValue sampleSoft
    rw [Twopiece4GedProfilePath.first_perm hn.1 e x]
    congr 2
    exact Equiv.sum_comp e (fun i ↦ sp ((decode q.val.1+Twopiece4GedProfilePath.first hn.1 x-x i)/q.val.2))
  · simp [finitePath,hn]

#print axioms poissonPath_meas
end Asymptotics.Disc2BurrCriterion
end
