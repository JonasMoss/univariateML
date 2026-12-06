module
public import Asymptotics.Families.Twopiece4GedRaceConvergence
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import all Asymptotics.Families.Gamma

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4GedProfilePath
open Twopiece4GedRaceConvergence Twopiece4UniformSoftmin Twopiece4ExponentialRace

noncomputable def first {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) :=
  Finset.univ.inf' (by exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩) x

theorem first_le {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (i : Fin n) :
    first hn x≤x i := Finset.inf'_le x (Finset.mem_univ i)

theorem first_eq {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {i : Fin n}
    (hi : ∀ j,x i≤x j) : first hn x=x i :=
  le_antisymm (first_le hn x i) (Finset.le_inf' _ _ (fun j _ ↦ hi j))

theorem first_witness {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) : ∃ i,first hn x=x i := by
  obtain ⟨i,hi,hmin⟩ := Finset.exists_min_image (Finset.univ:Finset (Fin n)) x
    (by exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩)
  exact ⟨i,first_eq hn x (fun j ↦ hmin j (Finset.mem_univ j))⟩

theorem first_continuous {n : ℕ} (hn : 0<n) : Continuous (first hn) := by
  unfold first
  exact Continuous.finset_inf'_apply _ (fun i _ ↦ continuous_apply i)

noncomputable def normalizedSum {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (τ : ℝ) :=
  ∑ i,exp ((first hn x-x i)/τ)

theorem normalizedSum_bounds {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {τ : ℝ} (hτ : 0≤τ) :
    1≤normalizedSum hn x τ ∧ normalizedSum hn x τ≤n := by
  obtain ⟨i,hi⟩ := first_witness hn x
  constructor
  · unfold normalizedSum
    rw [← exp_zero,← show (first hn x-x i)/τ=0 by rw [hi,sub_self,zero_div]]
    exact Finset.single_le_sum (f:=fun j ↦ exp ((first hn x-x j)/τ)) (fun j _ ↦ (exp_pos _).le) (Finset.mem_univ i)
  · unfold normalizedSum
    calc
      _ ≤ ∑ _ : Fin n,(1:ℝ) := Finset.sum_le_sum fun i _ ↦
        exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (first_le hn x i)) hτ)
      _ = _ := by simp

noncomputable def gammaTerm (n : ℕ) (τ : ℝ) := -(n:ℝ)*log (Gamma (1+τ/n))

noncomputable def criterion {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (τ : ℝ) :=
  first hn x+gammaTerm n τ+τ*log τ-τ-τ*log (normalizedSum hn x τ)

theorem criterion_zero {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) :
    criterion hn x 0=first hn x := by simp [criterion,gammaTerm,Gamma_one]

theorem gammaTerm_continuousOn (n : ℕ) {R : ℝ} :
    ContinuousOn (gammaTerm n) (Icc 0 R) := by
  unfold gammaTerm
  apply ContinuousOn.const_mul
  have hC : Continuous (fun τ : ℝ ↦ 1+τ/n) := by fun_prop
  exact (show ContinuousOn (log ∘ Gamma) (Ioi 0) from fun t ht ↦
    (Asymptotics.Gamma.analyticAt_logGamma ht).continuousAt.continuousWithinAt).comp hC.continuousOn
    (fun τ hτ ↦ show 0<1+τ/n by linarith [div_nonneg hτ.1 (Nat.cast_nonneg n)])

theorem normalizedLog_continuousOn {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {R : ℝ} :
    ContinuousOn (fun τ ↦ τ*log (normalizedSum hn x τ)) (Icc 0 R) := by
  intro τ hτ
  by_cases hz : τ=0
  · subst τ
    change Tendsto _ _ (𝓝 (0*log (normalizedSum hn x 0)))
    rw [zero_mul]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun u : ℝ ↦ u*log n) (𝓝[Icc 0 R] 0) (𝓝 0) by
        simpa using (continuousWithinAt_id (s:=Icc (0:ℝ) R) (x:=0)).tendsto.mul_const (log n))
    · filter_upwards [self_mem_nhdsWithin (s:=Icc (0:ℝ) R)] with u hu
      exact mul_nonneg hu.1 (log_nonneg (normalizedSum_bounds hn x hu.1).1)
    · filter_upwards [self_mem_nhdsWithin (s:=Icc (0:ℝ) R)] with u hu
      exact mul_le_mul_of_nonneg_left
        (log_le_log (zero_lt_one.trans_le (normalizedSum_bounds hn x hu.1).1)
          (normalizedSum_bounds hn x hu.1).2) hu.1
  · have hs : ContinuousAt (normalizedSum hn x) τ := by
      unfold normalizedSum
      exact tendsto_finsetSum _ (fun i _ ↦
        (continuous_exp.continuousAt.comp ((continuousAt_const.div continuousAt_id hz))).tendsto)
    exact (continuousAt_id.mul (hs.log (zero_lt_one.trans_le (normalizedSum_bounds hn x hτ.1).1).ne')).continuousWithinAt

theorem criterion_continuousOn {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {R : ℝ} :
    ContinuousOn (criterion hn x) (Icc 0 R) :=
  (((continuousOn_const.add (gammaTerm_continuousOn n)).add continuous_mul_log.continuousOn).sub
    continuousOn_id).sub (normalizedLog_continuousOn hn x)

noncomputable def path (R : ℝ) (n : ℕ) (x : Fin n→ℝ) : C(↑(Icc (0:ℝ) R),ℝ) := by
  by_cases hn : 0<n
  · exact ⟨fun τ ↦ criterion hn x τ,(criterion_continuousOn hn x (R:=R)).domRestrict⟩
  · exact 0

theorem path_eval {R : ℝ} {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (τ : Icc (0:ℝ) R) :
    path R n x τ=criterion hn x τ := by
  simp [path,hn]
  rfl

theorem path_measurable (R : ℝ) (n : ℕ) : Measurable (path R n) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro τ
  by_cases hn : 0<n
  · simp_rw [path_eval hn]
    have hS : Measurable (fun x : Fin n→ℝ ↦ normalizedSum hn x τ) :=
      Finset.measurable_fun_sum _ (fun i _ ↦ ((first_continuous hn).measurable.sub
        (measurable_pi_apply i)).div_const _ |>.exp)
    unfold criterion
    exact ((((first_continuous hn).measurable.add measurable_const).add measurable_const).sub measurable_const).sub
      (measurable_const.mul hS.log)
  · simp [path,hn]

theorem first_perm {n : ℕ} (hn : 0<n) (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    first hn (x ∘ e)=first hn x := by
  obtain ⟨i,hi⟩ := first_witness hn x
  have hmin (j : Fin n) : (x ∘ e) (e.symm i)≤(x ∘ e) j := by
    simp only [Function.comp_apply,Equiv.apply_symm_apply]
    rw [← hi]
    exact first_le hn x _
  rw [first_eq hn _ hmin]
  simp [hi]

theorem path_perm (R : ℝ) (n : ℕ) (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    path R n (x ∘ e)=path R n x := by
  by_cases hn : 0<n
  · ext τ
    simp only [path_eval hn,criterion,first_perm hn e x]
    congr 2
    unfold normalizedSum
    rw [first_perm hn e x]
    exact congrArg log (Equiv.sum_comp e (fun i ↦ exp ((first hn x-x i)/τ)))
  · simp [path,hn]


theorem gammaTerm_uniform {R : ℝ} (hR : 0<R) :
    TendstoUniformlyOn gammaTerm (fun τ ↦ eulerMascheroniConstant*τ) atTop (Icc 0 R) := by
  let f (t : ℝ) := log (Gamma (1+t))
  have hd : HasDerivAt f (-eulerMascheroniConstant) 0 := by
    have hG : HasDerivAt (fun t : ℝ ↦ log (Gamma t)) (-eulerMascheroniConstant) (1+(0:ℝ)) := by
      simpa using hasDerivAt_Gamma_one.log (by simp)
    simpa [f,Function.comp_def] using hG.comp 0 ((hasDerivAt_id (0:ℝ)).const_add 1)
  have h0 : f 0=0 := by simp [f]
  have hr : Tendsto (fun t : ℝ ↦ f t/t) (𝓝[>] 0) (𝓝 (-eulerMascheroniConstant)) := by
    simpa [h0,smul_eq_mul,div_eq_mul_inv,mul_comm] using hd.tendsto_slope_zero_right
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hr.eventually (Metric.ball_mem_nhds _ (show 0<ε/R by positivity)))
  filter_upwards [eventually_gt_atTop (0:ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (R/δ))] with n hn hN τ hτ
  by_cases hz : τ=0
  · simp [hz,gammaTerm,Gamma_one,hε]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have ht : 0<τ := lt_of_le_of_ne hτ.1 (Ne.symm hz)
  have hmem : τ/(n:ℝ)∈Ioc 0 δ := ⟨div_pos ht hn', (div_le_iff₀ hn').2
    (hτ.2.trans (by simpa [mul_comm] using ((div_lt_iff₀ hδ).mp hN).le))⟩
  have he := hδ' hmem
  change dist (f (τ/n)/(τ/n)) (-eulerMascheroniConstant)<ε/R at he
  rw [Real.dist_eq,sub_neg_eq_add] at he
  have heq : gammaTerm n τ-eulerMascheroniConstant*τ =
      -τ*(f (τ/n)/(τ/n)+eulerMascheroniConstant) := by
    unfold gammaTerm f
    field_simp [hn'.ne',ht.ne']
    ring
  rw [dist_comm,Real.dist_eq,heq,abs_mul,abs_neg,abs_of_pos ht]
  calc
    _ < τ*(ε/R) := mul_lt_mul_of_pos_left he ht
    _ ≤ ε := by
      calc
        _ ≤ R*(ε/R) := mul_le_mul_of_nonneg_right hτ.2 (by positivity)
        _ = ε := by field_simp [hR.ne']

theorem first_race {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (hx : ∀ i,0<x i) :
    first hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val))=x 0 := by
  cases n with
  | zero => omega
  | succ n =>
    have h0 : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0=x 0 := by
      simp only [arrivals,Fin.cons_zero,Fin.val_zero,show (↑(n+1):ℝ)*(1/(↑(n+1):ℝ))=1 by field_simp,div_one]
    have hm (j : Fin (n+1)) : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0≤
        arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) j := by
      cases j using Fin.cases with
      | zero => exact le_rfl
      | succ i =>
        rw [h0]
        change x 0≤arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) ⟨i.val+1,Nat.succ_lt_succ i.isLt⟩
        rw [actual_gap hn x i.val (Nat.succ_lt_succ i.isLt)]
        exact le_add_of_nonneg_right ((gap_pos hx i.val).le.trans (gap_le_raceGap hx (Nat.succ_lt_succ i.isLt)))
    rw [first_eq hn _ hm,h0]

/-- On positive temperatures the normalized sum is precisely the
unit earliest mark plus the padded survivor sum. At zero the two
conventions differ harmlessly, since both are multiplied by zero. -/
theorem race_normalized {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (hx : ∀ i,0<x i) {τ : ℝ} (hτ : 0<τ) :
    normalizedSum hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val)) τ=1+raceTail n x τ := by
  cases n with
  | zero => omega
  | succ n =>
    unfold normalizedSum
    rw [first_race hn x hx,Fin.sum_univ_succ]
    have h0 : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0=x 0 := by
      simp only [arrivals,Fin.cons_zero,Fin.val_zero,show (↑(n+1):ℝ)*(1/(↑(n+1):ℝ))=1 by field_simp,div_one]
    rw [h0,sub_self,zero_div,exp_zero]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    unfold raceTail
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj',raceTerm,ite_eq_left (Nat.succ_lt_succ hj'),heat,ite_eq_right hτ.ne']
    change exp ((x 0-arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) ⟨j+1,Nat.succ_lt_succ hj'⟩)/τ)=_
    rw [actual_gap hn x j (Nat.succ_lt_succ hj')]
    congr 1
    ring

/-- Uniform convergence of the actual width profile in the race
coupling, including the hard face. -/
theorem race_profile_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} (hR : 0<R)
    (hs : Summable (fun i ↦ exp (-gap x i/R))) :
    TendstoUniformlyOn
      (fun n τ ↦ if hn : 0<n then criterion hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val)) τ else 0)
      (fun τ ↦ x 0+(eulerMascheroniConstant-1)*τ+τ*log τ-τ*log (1+limitTail x τ)) atTop (Icc 0 R) := by
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  have hG := (Metric.tendstoUniformlyOn_iff.mp (gammaTerm_uniform hR)) (ε/2) (half_pos hε)
  have hT := (Metric.tendstoUniformlyOn_iff.mp (raceTail_uniform hx hR hs))
    (ε/(2*R)) (by positivity)
  filter_upwards [hG,hT,eventually_gt_atTop (0:ℕ)] with n hnG hnT hn τ hτ
  rw [dite_eq_left hn]
  by_cases hz : τ=0
  · subst τ
    rw [criterion_zero,first_race hn x hx]
    simp [hε]
  have ht : 0<τ := lt_of_le_of_ne hτ.1 (Ne.symm hz)
  rw [criterion,first_race hn x hx,race_normalized hn x hx ht]
  have ha : 0≤raceTail n x τ := Finset.sum_nonneg fun i _ ↦ (raceTerm_bound hx hR n i hτ).1
  have hb : 0≤limitTail x τ := tsum_nonneg fun _ ↦ heat_nonneg _ _
  have hlog := normalized_log_lip ha hb
  have herr : τ*|log (1+raceTail n x τ)-log (1+limitTail x τ)|<ε/2 := by
    have h := mul_lt_mul_of_pos_left (hlog.trans_lt (by simpa [Real.dist_eq,abs_sub_comm] using hnT τ hτ)) ht
    have h' : τ*(ε/(2*R))≤ε/2 := by
      calc
        _ ≤ R*(ε/(2*R)) := mul_le_mul_of_nonneg_right hτ.2 (by positivity)
        _ = _ := by field_simp [hR.ne']
    exact h.trans_le h'
  rw [dist_comm,Real.dist_eq]
  have he : x 0+gammaTerm n τ+τ*log τ-τ-τ*log (1+raceTail n x τ)-
      (x 0+(eulerMascheroniConstant-1)*τ+τ*log τ-τ*log (1+limitTail x τ)) =
      (gammaTerm n τ-eulerMascheroniConstant*τ)-
        τ*(log (1+raceTail n x τ)-log (1+limitTail x τ)) := by ring
  rw [he]
  refine (abs_sub_le (gammaTerm n τ-eulerMascheroniConstant*τ) 0
    (τ*(log (1+raceTail n x τ)-log (1+limitTail x τ)))).trans_lt ?_
  rw [sub_zero,zero_sub,abs_neg,abs_mul,abs_of_pos ht]
  have hγ : |gammaTerm n τ-eulerMascheroniConstant*τ|<ε/2 := by
    simpa [Real.dist_eq,abs_sub_comm] using hnG τ hτ
  linarith


open Twopiece4GedMarkProfile UnivariateML.TwoPieceGED in
theorem actual_profile {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {m ρ τ : ℝ}
    (hρ : 0<ρ) (hτ : 0<τ) (hx : ∀ i,x i≠m) :
    criterion hn (mark x m ρ) τ=freeSdProfile x ((n:ℝ)/τ,m)+(n:ℝ)*log (2*ρ) := by
  rw [exact_profile hn x hρ hτ hx]
  obtain ⟨j,hj⟩ := first_witness hn (mark x m ρ)
  have hS : 0<normalizedSum hn (mark x m ρ) τ :=
    zero_lt_one.trans_le (normalizedSum_bounds hn _ hτ.le).1
  have he : markSum x m ρ τ=exp (-first hn (mark x m ρ)/τ)*normalizedSum hn (mark x m ρ) τ := by
    rw [markSum_factor x m ρ τ j,normalizedSum,hj]
  rw [he,log_mul (exp_pos _).ne' hS.ne',log_exp,criterion,gammaTerm]
  field_simp [hτ.ne']
  ring

#print axioms actual_profile
#print axioms race_profile_uniform
#print axioms path_measurable
#print axioms path_perm
end Asymptotics.Twopiece4GedProfilePath
