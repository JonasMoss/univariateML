module

public import Asymptotics.Families.Disc2BurrBulk
public import Asymptotics.Families.LeftGammaJointRace
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrPoissonPath
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4ExponentialRace LeftGammaJointRace

local notation "sp" => UnivariateML.BurrHeld.softplus

/-- Relative endpoint and width coordinates after subtracting the
first arrival. A positive-width optimum is separated from zero width,
so the compact positive branch needs no artificial smoothing at zero. -/
noncomputable def box (R : ℝ) : Set (ℝ×ℝ) := Icc 0 R ×ˢ Icc (1/2) R

noncomputable def term (x : ℝ) (p : ℝ×ℝ) :=
  log (1+exp (p.1/p.2)*x)

noncomputable def raceTermSoft (n : ℕ) (x : ℕ→ℝ) (i : ℕ) (p : ℝ×ℝ) :=
  term (raceTerm n x i p.2) p

noncomputable def limitTermSoft (x : ℕ→ℝ) (i : ℕ) (p : ℝ×ℝ) :=
  term (heat (gap x i) p.2) p

noncomputable def raceSoft (n : ℕ) (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  ∑ i∈Finset.range (n-1),raceTermSoft n x i p

noncomputable def limitSoft (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  ∑' i,limitTermSoft x i p

theorem term_nonneg {u : ℝ} (hu : 0≤u) (p : ℝ×ℝ) : 0≤term u p := by
  unfold term
  exact log_nonneg (by linarith [mul_nonneg (exp_pos (p.1/p.2)).le hu])

theorem term_mono {u v : ℝ} (hu : 0≤u) (h : u≤v) (p : ℝ×ℝ) :
    term u p≤term v p := by
  unfold term
  exact log_le_log (by linarith [mul_nonneg (exp_pos (p.1/p.2)).le hu])
    (by linarith [mul_le_mul_of_nonneg_left h (exp_pos (p.1/p.2)).le])

theorem exp_factor {R : ℝ} {p : ℝ×ℝ} (hp : p∈box R) :
    exp (p.1/p.2)≤exp (2*R) := by
  apply exp_le_exp.mpr
  apply (div_le_iff₀ (show 0<p.2 from lt_of_lt_of_le (by norm_num) hp.2.1)).mpr
  have hR : 0≤R := hp.1.1.trans hp.1.2
  nlinarith only [hp.1.2,mul_le_mul_of_nonneg_left hp.2.1 hR]

theorem term_le {u : ℝ} (hu : 0≤u) {R : ℝ} {p : ℝ×ℝ} (hp : p∈box R) :
    term u p≤exp (2*R)*u := by
  unfold term
  have H := log_le_sub_one_of_pos (show 0<1+exp (p.1/p.2)*u by linarith [mul_nonneg (exp_pos (p.1/p.2)).le hu])
  linarith [mul_le_mul_of_nonneg_right (exp_factor hp) hu]

theorem term_lip {u v : ℝ} (hu : 0≤u) (hv : 0≤v) {R : ℝ} {p : ℝ×ℝ} (hp : p∈box R) :
    |term u p-term v p|≤exp (2*R)*|u-v| := by
  unfold term
  have H := normalized_log_lip (mul_nonneg (exp_pos (p.1/p.2)).le hu) (mul_nonneg (exp_pos (p.1/p.2)).le hv)
  rw [← mul_sub,abs_mul,abs_of_pos (exp_pos _)] at H
  exact H.trans (mul_le_mul_of_nonneg_right (exp_factor hp) (abs_nonneg _))

theorem race_soft_bound {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} (hR : 0<R)
    (n i : ℕ) {p : ℝ×ℝ} (hp : p∈box R) :
    0≤raceTermSoft n x i p ∧ raceTermSoft n x i p≤limitTermSoft x i p ∧
      limitTermSoft x i p≤exp (2*R)*exp (-gap x i/R) := by
  have H := raceTerm_bound hx hR n i ⟨(by norm_num : (0:ℝ)≤1/2).trans hp.2.1,hp.2.2⟩
  refine ⟨term_nonneg H.1 p,term_mono H.1 H.2.1 p,?_⟩
  exact (term_le (heat_nonneg _ _) hp).trans (mul_le_mul_of_nonneg_left H.2.2 (exp_pos _).le)

theorem race_soft_term_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j) (i : ℕ) (R : ℝ) :
    TendstoUniformlyOn (fun n p ↦ raceTermSoft n x i p) (limitTermSoft x i) atTop (box R) := by
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  have h := (Metric.tendstoUniformlyOn_iff.mp (raceTerm_uniform hx i R)) (ε/exp (2*R)) (by positivity)
  filter_upwards [h] with n hn p hp
  have hτ : p.2∈Icc (0:ℝ) R := ⟨(by norm_num : (0:ℝ)≤1/2).trans hp.2.1,hp.2.2⟩
  have H := (raceTerm_bound hx (show 0<R from (by norm_num : (0:ℝ)<1/2).trans_le (hp.2.1.trans hp.2.2)) n i hτ).1
  have H' := term_lip H (heat_nonneg (gap x i) p.2) hp
  have hE := mul_lt_mul_of_pos_left (show |raceTerm n x i p.2-heat (gap x i) p.2|<ε/exp (2*R) from by
    simpa [Real.dist_eq,abs_sub_comm] using hn p.2 hτ) (exp_pos (2*R))
  rw [show exp (2*R)*(ε/exp (2*R))=ε by field_simp] at hE
  simpa [Real.dist_eq,abs_sub_comm,raceTermSoft,limitTermSoft] using H'.trans_lt hE

theorem limit_soft_summable {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ}
    (hR : 0<R) (hs : Summable (fun i ↦ exp (-gap x i/R))) {p : ℝ×ℝ} (hp : p∈box R) :
    Summable (fun i ↦ limitTermSoft x i p) :=
  Summable.of_nonneg_of_le (fun _ ↦ term_nonneg (heat_nonneg _ _) _)
    (fun i ↦ (race_soft_bound hx hR 0 i hp).2.2) (hs.mul_left _)

/-- Uniform canonical Poisson path convergence of the positive branch:
all omitted softplus contacts are dominated by a summable heat tail. -/
theorem race_soft_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} (hR : 0<R)
    (hs : Summable (fun i ↦ exp (-gap x i/R))) :
    TendstoUniformlyOn (fun n p ↦ raceSoft n x p) (limitSoft x) atTop (box R) := by
  have hsum (τ : ℝ×ℝ) (hτ : τ∈box R) : Summable (fun i ↦ limitTermSoft x i τ) :=
    limit_soft_summable hx hR hs hτ
  have htrunc := tendstoUniformlyOn_tsum_nat (f:=fun i τ ↦ limitTermSoft x i τ) (hs.mul_left (exp (2*R)))
    (s:=box R) (fun i τ hτ ↦ by rw [Real.norm_of_nonneg (show 0≤limitTermSoft x i τ from term_nonneg (heat_nonneg _ _) _)]; exact (race_soft_bound hx hR 0 i hτ).2.2)
  rw [Metric.tendstoUniformlyOn_iff] at htrunc ⊢
  intro ε hε
  obtain ⟨M,hM⟩ := (htrunc (ε/2) (half_pos hε)).exists
  have hfinite : ∀ᶠ n : ℕ in atTop,∀ i∈Finset.range M,∀ τ∈box R,
      |raceTermSoft n x i τ-limitTermSoft x i τ|<ε/(2*(M+1)) := by
    rw [Filter.eventually_all_finset]
    intro i hi
    exact ((Metric.tendstoUniformlyOn_iff.mp (race_soft_term_uniform hx i R))
      (ε/(2*(M+1))) (by positivity)).mono fun n hn τ hτ ↦ by
        simpa [Real.dist_eq,abs_sub_comm] using hn τ hτ
  filter_upwards [hfinite,eventually_gt_atTop M] with n hn hMn τ ht
  have hle : raceSoft n x τ≤limitSoft x τ := by
    unfold raceSoft limitSoft
    exact (Finset.sum_le_sum fun i _ ↦ (race_soft_bound hx hR n i ht).2.1).trans
      ((hsum τ ht).sum_le_tsum _ (fun i _ ↦ term_nonneg (heat_nonneg _ _) _))
  have hsmall : limitSoft x τ-(∑ i∈Finset.range M,limitTermSoft x i τ)<ε/2 := by
    exact (le_abs_self _).trans_lt (by simpa [limitSoft,Real.dist_eq,abs_sub_comm] using hM τ ht)
  have hsum' : (∑ i∈Finset.range M,limitTermSoft x i τ)-
      (∑ i∈Finset.range M,raceTermSoft n x i τ)≤ε/2 := by
    rw [← Finset.sum_sub_distrib]
    calc
      _ ≤ ∑ i∈Finset.range M,ε/(2*(M+1)) := by
        apply Finset.sum_le_sum
        intro i hi
        exact (le_abs_self _).trans (by rw [abs_sub_comm]; exact (hn i hi τ ht).le)
      _ ≤ _ := by
        simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        have hd : 0<2*((M:ℝ)+1) := by positivity
        rw [← mul_div_assoc]
        apply (div_le_iff₀ hd).2
        nlinarith
  have hsub : (∑ i∈Finset.range M,raceTermSoft n x i τ)≤raceSoft n x τ :=
    Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr (by omega))
      (fun i _ _ ↦ (race_soft_bound hx hR n i ht).1)
  rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr hle)]
  linarith

theorem box_compact (R : ℝ) : IsCompact (box R) := isCompact_Icc.prod isCompact_Icc

instance boxCompact (R : ℝ) : CompactSpace (box R) := isCompact_iff_compactSpace.mp (box_compact R)

theorem limitSoft_continuous {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} (hR : 0<R)
    (hs : Summable (fun i ↦ exp (-gap x i/R))) : ContinuousOn (limitSoft x) (box R) := by
  have hc (n : ℕ) : ContinuousOn (fun p ↦ ∑ i∈Finset.range n,limitTermSoft x i p) (box R) := by
    apply continuousOn_finsetSum
    intro i _
    unfold limitTermSoft
    have hq : ContinuousOn (fun p : ℝ×ℝ ↦ (p.1-gap x i)/p.2) (box R) :=
      (continuous_fst.continuousOn.sub continuousOn_const).div continuous_snd.continuousOn
        (fun p hp ↦ ne_of_gt ((by norm_num : (0:ℝ)<1/2).trans_le hp.2.1))
    have hc' : ContinuousOn (fun p : ℝ×ℝ ↦ log (1+exp ((p.1-gap x i)/p.2))) (box R) :=
      ((continuous_exp.comp_continuousOn hq).const_add 1).log (fun p _ ↦ by
        change 1+exp _≠0
        positivity)
    apply hc'.congr
    intro p hp
    have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le hp.2.1
    unfold term heat
    dsimp only
    rw [ite_eq_right hv.ne',← exp_add]
    congr 2
    ring
  have H := tendstoUniformlyOn_tsum_nat (f:=limitTermSoft x)
    (hs.mul_left (exp (2*R))) (s:=box R)
    (fun i p hp ↦ by
      rw [Real.norm_of_nonneg (show 0≤limitTermSoft x i p from term_nonneg (heat_nonneg _ _) _)]
      exact (race_soft_bound hx hR 0 i hp).2.2)
  exact H.continuousOn (Frequently.of_forall hc)

noncomputable def sampleSoft {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (p : ℝ×ℝ) :=
  ∑ i,sp ((p.1+Twopiece4GedProfilePath.first hn x-x i)/p.2)

theorem sampleSoft_continuous {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (R : ℝ) :
    ContinuousOn (sampleSoft hn x) (box R) := by
  unfold sampleSoft
  apply continuousOn_finsetSum
  intro i _
  unfold UnivariateML.BurrHeld.softplus
  have hq : ContinuousOn (fun p : ℝ×ℝ ↦ (p.1+Twopiece4GedProfilePath.first hn x-x i)/p.2) (box R) :=
    ((continuous_fst.continuousOn.add continuousOn_const).sub continuousOn_const).div continuous_snd.continuousOn
      (fun p hp ↦ ne_of_gt ((by norm_num : (0:ℝ)<1/2).trans_le hp.2.1))
  exact ((continuous_exp.comp_continuousOn hq).const_add 1).log (fun p _ ↦ by
        change 1+exp _≠0
        positivity)

noncomputable def samplePath (R : ℝ) (n : ℕ) (x : Fin n→ℝ) : C(box R,ℝ) :=
  if hn : 0<n then ⟨fun p ↦ sampleSoft hn x p,(sampleSoft_continuous hn x R).domRestrict⟩ else 0

theorem samplePath_eval {R : ℝ} {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (p : box R) :
    samplePath R n x p=sampleSoft hn x p  := by simp [samplePath,hn]; rfl

theorem samplePath_measurable (R : ℝ) (n : ℕ) : Measurable (samplePath R n) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro p
  by_cases hn : 0<n
  · simp_rw [samplePath_eval hn]
    unfold sampleSoft UnivariateML.BurrHeld.softplus
    exact Finset.measurable_fun_sum _ (fun i _ ↦ ((measurable_const.add
      (Twopiece4GedProfilePath.first_continuous hn).measurable).sub
      (measurable_pi_apply i)).div_const _ |>.exp |>.const_add 1 |>.log)
  · simp [samplePath,hn]

theorem samplePath_perm (R : ℝ) (n : ℕ) (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    samplePath R n (x ∘ e)=samplePath R n x := by
  by_cases hn : 0<n
  · ext p
    simp only [samplePath_eval hn,sampleSoft,Twopiece4GedProfilePath.first_perm hn e x]
    exact Equiv.sum_comp e (fun i ↦ sp ((p.val.1+Twopiece4GedProfilePath.first hn x-x i)/p.val.2))
  · simp [samplePath,hn]

noncomputable def racePathSoft (R : ℝ) (n : ℕ) (x : ℕ→ℝ) :=
  samplePath R n (arrivals n (1/(n:ℝ)) (fun i ↦ x i.val))

theorem racePathSoft_measurable (R : ℝ) (n : ℕ) : Measurable (racePathSoft R n) :=
  (samplePath_measurable R n).comp ((arrivals_measurable _ _).comp (Measurable.of_eval fun i ↦ measurable_pi_apply i.val))

theorem racePathSoft_eval {n : ℕ} (hn : 0<n) {R : ℝ} (x : ℕ→ℝ)
    (hx : ∀ i,0<x i) (p : box R) :
    racePathSoft R n x p=sp (p.val.1/p.val.2)+raceSoft n x p := by
  cases n with
  | zero => omega
  | succ n =>
    rw [racePathSoft,samplePath_eval hn]
    unfold sampleSoft
    rw [Twopiece4GedProfilePath.first_race hn x hx,Fin.sum_univ_succ]
    have h0 : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0=x 0 := by
      simp only [arrivals,Fin.cons_zero,Fin.val_zero,show (↑(n+1):ℝ)*(1/(↑(n+1):ℝ))=1 by field_simp,div_one]
    rw [h0,show p.val.1+x 0-x 0=p.val.1 by ring]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    unfold raceSoft
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj']
    unfold raceTermSoft raceTerm heat term
    have hv : 0<p.val.2 := (by norm_num : (0:ℝ)<1/2).trans_le p.property.2.1
    rw [ite_eq_left (Nat.succ_lt_succ hj'),ite_eq_right hv.ne']
    change sp ((p.val.1+x 0-arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val)
      ⟨j+1,Nat.succ_lt_succ hj'⟩)/p.val.2)=_
    rw [actual_gap hn x j (Nat.succ_lt_succ hj')]
    unfold UnivariateML.BurrHeld.softplus
    rw [← exp_add]
    congr 2
    ring

def good : Set (ℕ→ℝ) := {x | (∀ j,0<x j) ∧ (headTail x).1∈goodTail}

theorem good_measurable : MeasurableSet good := by
  have h : {x : ℕ→ℝ | ∀ j,0<x j}=⋂ j : ℕ,{x | 0<x j} := by ext x; simp
  unfold good
  change MeasurableSet ({x : ℕ→ℝ | ∀ j,0<x j}∩{x | (headTail x).1∈goodTail})
  rw [h]
  exact (MeasurableSet.iInter fun j ↦ measurableSet_lt measurable_const (measurable_pi_apply j)).inter
    (goodTail_measurable.preimage (measurable_fst.comp headTail_measurable))

theorem good_ae : ∀ᵐ x ∂stdExpSpace,x∈good := by
  filter_upwards [raw_positive,tail_good] with x hx ht
  exact ⟨hx,ht⟩

noncomputable def limitPath (R : ℝ) (hR : 0<R) (x : ℕ→ℝ) : C(box R,ℝ) := by
  classical
  by_cases hx : x∈good
  · refine ⟨fun p ↦ sp (p.val.1/p.val.2)+limitSoft x p,?_⟩
    have hq : ContinuousOn (fun p : ℝ×ℝ ↦ p.1/p.2) (box R) :=
      continuous_fst.continuousOn.div continuous_snd.continuousOn
        (fun p hp ↦ ne_of_gt ((by norm_num : (0:ℝ)<1/2).trans_le hp.2.1))
    have hc : ContinuousOn (fun p : ℝ×ℝ ↦ sp (p.1/p.2)) (box R) := by
      unfold UnivariateML.BurrHeld.softplus
      exact ((continuous_exp.comp_continuousOn hq).const_add 1).log (fun _ _ ↦ by
        change 1+exp _≠0; positivity)
    exact (hc.add (limitSoft_continuous hx.1 hR (gap_summable x hx.1 hx.2 hR))).domRestrict
  · exact 0

theorem limitPath_eval {R : ℝ} (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good) (p : box R) :
    limitPath R hR x p=sp (p.val.1/p.val.2)+limitSoft x p := by
  simp [limitPath,hx]
  rfl

theorem limitPath_measurable (R : ℝ) (hR : 0<R) : Measurable (limitPath R hR) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro p
  have hv : 0<p.val.2 := (by norm_num : (0:ℝ)<1/2).trans_le p.property.2.1
  have hm : Measurable (fun x ↦ limitSoft x p) := by
    unfold limitSoft
    apply Measurable.tsum
    intro i
    unfold limitTermSoft term heat
    simp only [ite_eq_right hv.ne']
    apply Measurable.log
    apply Measurable.const_add
    apply Measurable.const_mul
    apply Measurable.exp
    apply Measurable.div_const
    apply Measurable.neg
    unfold gap
    exact Finset.measurable_fun_sum _ (fun j _ ↦ measurable_pi_apply (j+1))
  have H := (hm.const_add (sp (p.val.1/p.val.2))).indicator good_measurable
  convert H using 1
  ext x
  by_cases hx : x∈good
  · rw [limitPath_eval hR hx,indicator_of_mem hx]
  · simp [limitPath,hx]

theorem coupled_path_limit {R : ℝ} (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good) :
    Tendsto (fun n ↦ racePathSoft R n x) atTop (𝓝 (limitPath R hR x)) := by
  have H := Metric.tendstoUniformlyOn_iff.mp
    (race_soft_uniform hx.1 hR (gap_summable x hx.1 hx.2 hR))
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [H (ε/2) (half_pos hε),eventually_gt_atTop (0:ℕ)] with n hn hn0
  rw [dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro p
  rw [ContinuousMap.sub_apply,racePathSoft_eval hn0 x hx.1 p,limitPath_eval hR hx p,Real.norm_eq_abs]
  rw [add_sub_add_left_eq_sub]
  exact (by simpa [Real.dist_eq,abs_sub_comm] using (hn p.val p.property).le)

theorem splice_soft_diff {n : ℕ} {R : ℝ} (hR : 0<R) (x : ℕ→ℝ)
    (hx : ∀ j,0<x j) (hk : 2≤Nat.sqrt n) {p : ℝ×ℝ} (hp : p∈box R) :
    |raceSoft n (splice n x) p-raceSoft n (even x) p|≤
      (n:ℝ)*(exp (2*R)*exp (-gap (even x) (Nat.sqrt n-2)/R)) := by
  let k := Nat.sqrt n
  have heven : ∀ j,0<even x j := fun j ↦ hx _
  have hsplice : ∀ j,0<splice n x j := by intro j; unfold splice even odd; split <;> apply hx
  have he : gap (splice n x) (k-2)=gap (even x) (k-2) :=
    splice_prefix_gap n x _ (by omega)
  unfold raceSoft
  rw [← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  calc
    _ ≤ ∑ i∈Finset.range (n-1),exp (2*R)*exp (-gap (even x) (k-2)/R) := by
      apply Finset.sum_le_sum
      intro i hi
      by_cases H : i+1<k
      · have H' := splice_gap_eq n x i H
        simp [raceTermSoft,raceTerm,H',(exp_pos _).le]; positivity
      · have hb : k - 2 ≤ i := by omega
        have h₁ := race_soft_bound heven hR n i hp
        have h₂ := race_soft_bound hsplice hR n i hp
        have H1 : raceTermSoft n (even x) i p≤exp (2*R)*exp (-gap (even x) (k-2)/R) :=
          (h₁.2.1.trans h₁.2.2).trans (mul_le_mul_of_nonneg_left
            (exp_le_exp.mpr (div_le_div_of_nonneg_right (neg_le_neg (gap_mono heven hb)) hR.le)) (exp_pos _).le)
        have H2 : raceTermSoft n (splice n x) i p≤exp (2*R)*exp (-gap (even x) (k-2)/R) :=
          (h₂.2.1.trans h₂.2.2).trans (mul_le_mul_of_nonneg_left
            (exp_le_exp.mpr (div_le_div_of_nonneg_right (neg_le_neg (by rw [← he]; exact gap_mono hsplice hb)) hR.le)) (exp_pos _).le)
        exact abs_le.mpr ⟨by linarith [h₁.1,h₂.1],by linarith [h₁.1,h₂.1]⟩
    _ ≤ _ := by simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]; gcongr; exact Nat.sub_le _ _

theorem splice_path_soft_limit {R : ℝ} (hR : 0<R) :
    ∀ᵐ x ∂stdExpSpace,Tendsto (fun n ↦ racePathSoft R n (splice n x)) atTop
      (𝓝 (limitPath R hR (even x))) := by
  have hg : ∀ᵐ x ∂stdExpSpace,even x∈good :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ x∈good) even_meas.aemeasurable (by rw [even_law];exact good_ae)
  filter_upwards [raw_positive,hg] with x hx hgood
  apply (coupled_path_limit hR hgood).congr_dist
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hv := splice_tail_vanishes hR x hx hgood.2
  filter_upwards [sqrt_tends.eventually (eventually_ge_atTop 2),eventually_gt_atTop (0:ℕ),
    hv.eventually (Iio_mem_nhds (show 0<ε/(2*exp (2*R)) by positivity))] with n hk hn hvan
  rw [Real.dist_eq,sub_zero,abs_of_nonneg dist_nonneg,dist_comm,dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro p
  have heven : ∀ j,0<even x j := fun j ↦ hx _
  have hsplice : ∀ j,0<splice n x j := by intro j; unfold splice even odd; split <;> apply hx
  rw [ContinuousMap.sub_apply,racePathSoft_eval hn _ hsplice p,racePathSoft_eval hn _ heven p,
    Real.norm_eq_abs,add_sub_add_left_eq_sub]
  calc
    _≤_ := splice_soft_diff hR x hx hk p.property
    _ = exp (2*R)*((n:ℝ)*exp (-gap (even x) (Nat.sqrt n-2)/R)) := by ring
    _ ≤ ε/2 := by
      have H := mul_le_mul_of_nonneg_left hvan.le (exp_pos (2*R)).le
      convert H using 1
      field_simp

#print axioms splice_path_soft_limit
#print axioms race_soft_uniform
end Asymptotics.Disc2BurrPoissonPath
end
