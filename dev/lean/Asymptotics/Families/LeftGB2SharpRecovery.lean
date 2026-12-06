module
public import Asymptotics.Families.LeftGB2CompactExperiment
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2SharpRecovery
open LeftGB2SharpCorner LeftGB2CompactExperiment LeftGB2SmoothLimit LeftGB2KinkLimit
open LeftLayerRace LeftLayerKernel Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open GB2LayerCommon

theorem tail_bound {x : ℕ→ℝ} (hx : ∀ i,0<x i) (hg : (headTail x).1∈goodTail)
    {ell q : ℝ} (he : 0<ell) (he1 : ell≤1) (hq : 0<q) (T : ℝ) (n : ℕ) :
    0≤(ell/(n:ℝ)+q)*(Burr.L (exp (T/ell)/(1+q))+
        transformedTail Burr.L n x (ell,T/ell-log (1+q))) ∧
    (ell/(n:ℝ)+q)*(Burr.L (exp (T/ell)/(1+q))+
        transformedTail Burr.L n x (ell,T/ell-log (1+q)))≤
      (ell/(n:ℝ)+q)/(1+q)*exp (T/ell)*(1+∑' i,exp (-gap x i)) := by
  have hA : 0≤ell/(n:ℝ)+q := by positivity
  have hq1 : 0<1+q := by positivity
  have hP : 0≤exp (T/ell)/(1+q) := by positivity
  have hS (i : ℕ) : 0≤exp (T/ell-log (1+q))*raceTerm n x i ell :=
    mul_nonneg (exp_pos _).le (by unfold raceTerm heat; split_ifs <;> positivity)
  have h0 := Burr.L_nonneg hP
  have h0' : 0≤transformedTail Burr.L n x (ell,T/ell-log (1+q)) := by
    unfold transformedTail
    exact Finset.sum_nonneg fun i _ ↦ Burr.L_nonneg (hS i)
  refine ⟨mul_nonneg hA (add_nonneg h0 h0'),?_⟩
  have H := Burr.L_norm _ hP
  rw [Real.norm_of_nonneg h0] at H
  have hs : Summable (fun i ↦ exp (-gap x i)) := by simpa using gap_summable x hx hg (show 0<(1:ℝ) by norm_num)
  have hT : transformedTail Burr.L n x (ell,T/ell-log (1+q))≤exp (T/ell)/(1+q)*(∑' i,exp (-gap x i)) := by
    unfold transformedTail
    calc
      _ ≤ ∑ i∈Finset.range (n-1), exp (T/ell)/(1+q)*exp (-gap x i) := by
        apply Finset.sum_le_sum
        intro i hi
        have H := Burr.L_norm _ (hS i)
        rw [Real.norm_of_nonneg (Burr.L_nonneg (hS i)),exp_sub,exp_log hq1] at H
        have hB := raceTerm_bound hx (show 0<(1:ℝ) by norm_num) n i (show ell∈Icc 0 1 from ⟨he.le,he1⟩)
        simpa [exp_sub,exp_log hq1] using H.trans (mul_le_mul_of_nonneg_left (hB.2.1.trans hB.2.2) hP)
      _ = exp (T/ell)/(1+q)*(∑ i∈Finset.range (n-1),exp (-gap x i)) := by rw [Finset.mul_sum]
      _ ≤ _ := mul_le_mul_of_nonneg_left (hs.sum_le_tsum _ (fun _ _ ↦ (exp_pos _).le)) hP
  calc
    _ ≤ (ell/(n:ℝ)+q)*(exp (T/ell)/(1+q)+exp (T/ell)/(1+q)*(∑' i,exp (-gap x i))) :=
      mul_le_mul_of_nonneg_left (add_le_add H hT) hA
    _ = _ := by ring

theorem sharp_recovery {x : ℕ→ℝ} (hx : ∀ i,0<x i) (hg : (headTail x).1∈goodTail)
    {ell q T : ℕ→ℝ} {t : ℝ}
    (he : Tendsto ell atTop (𝓝 0)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0))
    (ht : Tendsto T atTop (𝓝 t)) (htop : Tendsto (fun n ↦ T n/ell n) atTop atBot)
    (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 t) := by
  have h0 := tendsto_exp_atBot.comp htop
  have hW : Tendsto (fun n ↦ 2*exp (T n/ell n)*(1+∑' i,exp (-gap x i))) atTop (𝓝 0) := by
    simpa using (h0.const_mul 2).mul_const (1+∑' i,exp (-gap x i))
  let Y (n : ℕ) :=
    (ell n/(n:ℝ)+q n)*(Burr.L (exp (T n/ell n)/(1+q n))+
        transformedTail Burr.L n x (ell n,T n/ell n-log (1+q n)))
  have hY : Tendsto Y atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hW
    · filter_upwards [he0,hq0,he.eventually (Iio_mem_nhds zero_lt_one)] with n hn hqn h1
      exact (tail_bound hx hg hn h1.le hqn (T n) n).1
    · filter_upwards [he0,hq0,he.eventually (Iio_mem_nhds zero_lt_one),eventually_ge_atTop (1:ℕ)] with n hn hqn h1 hN
      have H := (tail_bound hx hg hn h1.le hqn (T n) n).2
      apply H.trans
      have hN' : (1:ℝ)≤n := by exact_mod_cast hN
      have hp : ell n/(n:ℝ)≤1 := (div_le_one₀ (by linarith : 0<(n:ℝ))).mpr (h1.le.trans hN')
      have hR : (ell n/(n:ℝ)+q n)/(1+q n)≤2 := (div_le_iff₀ (by positivity)).mpr (by linarith)
      exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hR (exp_pos _).le)
        (add_nonneg zero_le_one (tsum_nonneg fun _ ↦ (exp_pos _).le))
  have H := (ht.add (sharp_normalizer he hd he0 hq0)).sub hY
  simp only [add_zero,sub_zero] at H
  apply H.congr'
  filter_upwards [he0,hq0] with n hn hqn
  exact (adjRace_eq hn hqn (T n) x).symm

/-- Explicit recovery at every admissible finite local coordinate,
including the sharp corner and the two competing closure faces. -/
theorem recover {x : ℕ→ℝ} (hx : ∀ i,0<x i) (hg : (headTail x).1∈goodTail)
    {L D t : ℝ} (hL : 0≤L) (hD : 0≤D) (h : 0<L∨0<D∨t≤0) :
    ∃ ell q T : ℕ→ℝ, (∀ n,0<ell n ∧ 0<q n) ∧
      Tendsto ell atTop (𝓝 L) ∧ Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D) ∧
      Tendsto T atTop (𝓝 t) ∧
      Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x L D t)) := by
  let e (n : ℕ) : ℝ := 1/((n:ℝ)+1)
  have he0 (n : ℕ) : 0<e n := by unfold e; positivity
  have he : Tendsto e atTop (𝓝 0) := by
    simpa [e,one_div,Function.comp_def] using tendsto_inv_atTop_zero.comp
      (tendsto_atTop_add_const_right _ 1 (tendsto_natCast_atTop_atTop (R:=ℝ)))
  let ell (n : ℕ) := L+e n
  let d (n : ℕ) := D+e n
  let q (n : ℕ) := ell n/d n
  have hell0 (n : ℕ) : 0<ell n := add_pos_of_nonneg_of_pos hL (he0 n)
  have hd0 (n : ℕ) : 0<d n := add_pos_of_nonneg_of_pos hD (he0 n)
  have hq0 (n : ℕ) : 0<q n := div_pos (hell0 n) (hd0 n)
  have hell : Tendsto ell atTop (𝓝 L) := by simpa [ell] using he.const_add L
  have hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D) := by
    have H : Tendsto d atTop (𝓝 D) := by simpa [d] using he.const_add D
    apply H.congr
    intro n
    unfold q
    field_simp [(hell0 n).ne',(hd0 n).ne']
  by_cases hc : 0<L∨0<D
  · refine ⟨ell,q,fun _ ↦ t,fun n ↦ ⟨hell0 n,hq0 n⟩,hell,hd,tendsto_const_nhds,?_⟩
    exact finite_coordinates hx hg hL hD hc hell hd tendsto_const_nhds
      (Eventually.of_forall hell0) (Eventually.of_forall hq0)
  · have hL0 : L=0 := le_antisymm (not_lt.mp (fun hp ↦ hc (Or.inl hp))) hL
    have hD0 : D=0 := le_antisymm (not_lt.mp (fun hp ↦ hc (Or.inr hp))) hD
    have ht0 : t≤0 := h.resolve_left (fun hp ↦ hc (Or.inl hp)) |>.resolve_left (fun hp ↦ hc (Or.inr hp))
    let T (n : ℕ) := t-sqrt (ell n)
    have hell' : Tendsto ell atTop (𝓝 0) := hL0 ▸ hell
    have hd' : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0) := hD0 ▸ hd
    have hT : Tendsto T atTop (𝓝 t) := by
      simpa [T] using (continuous_sqrt.continuousAt.tendsto.comp hell').const_sub t
    have hTop : Tendsto (fun n ↦ T n/ell n) atTop atBot := by
      have hSQ : Tendsto (fun n ↦ sqrt (ell n)) atTop (𝓝[>] 0) :=
        tendsto_nhdsWithin_iff.mpr ⟨by simpa [Function.comp_def] using continuous_sqrt.continuousAt.tendsto.comp hell',
          Eventually.of_forall fun n ↦ sqrt_pos.mpr (hell0 n)⟩
      have H := tendsto_neg_atTop_atBot.comp (tendsto_inv_nhdsGT_zero.comp hSQ)
      apply tendsto_atBot_mono' _ (Eventually.of_forall fun n ↦ ?_) H
      unfold T
      have hs := sqrt_pos.mpr (hell0 n)
      have he : -(sqrt (ell n))⁻¹ = -sqrt (ell n)/ell n := by
        apply (eq_div_iff (hell0 n).ne').mpr
        field_simp [hs.ne']
        nlinarith [sq_sqrt (hell0 n).le]
      change (t-sqrt (ell n))/ell n ≤ -(sqrt (ell n))⁻¹
      rw [he]
      exact div_le_div_of_nonneg_right (by linarith) (hell0 n).le
    refine ⟨ell,q,T,fun n ↦ ⟨hell0 n,hq0 n⟩,hell,hd,hT,?_⟩
    rw [hL0,hD0]
    simp only [localGain,lt_irrefl,if_false]
    exact sharp_recovery hx hg hell' hd' hT hTop (Eventually.of_forall hell0) (Eventually.of_forall hq0)

#print axioms recover
end Asymptotics.LeftGB2SharpRecovery
