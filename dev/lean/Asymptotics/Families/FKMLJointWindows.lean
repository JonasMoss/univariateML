module

public import Asymptotics.Edge.RareWindow
import Mathlib.Probability.Independence.Integration
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Tactic

set_option linter.style.header false

/-! # Mixed score transforms on simultaneous rare-window tests

The prefix-product argument of RareWindow extends to arbitrary measurable
tests of a sum of rare marks. Taking a pair of marks handles simultaneous
threshold crossings. The centered error vanishes even when the probability
of the joint event has no limit.

## Deviations

The score obeys a marginal CLT and has a second moment. The rare set has
convergent expected hit count.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

section
variable {V : Type*} [AddCommMonoid V] [MeasurableSpace V] [MeasurableAdd₂ V]

/-- The product of bounded complex marks from the first k observations,
with a measurable test on the sum over all n observations. -/
private noncomputable def eventProduct (s : IIDSample P ν) (w : ℝ → V) (g : ℝ → ℂ)
    (n k : ℕ) (t : Set V) (ω : Ω) : ℂ :=
  {ω | (∑ i ∈ Finset.range n, w (s.obs i ω)) ∈ t}.indicator
    (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
private theorem eventProduct_aemeasurable (s : IIDSample P ν) {w : ℝ → V} {g : ℝ → ℂ}
    (hw : Measurable w) (hg : Measurable g) (n k : ℕ) (t : Set V) (ht : MeasurableSet t) :
    AEMeasurable (eventProduct s w g n k t) P := by
  unfold eventProduct
  apply (Finset.aemeasurable_fun_prod _
    fun i _ ↦ hg.comp_aemeasurable (s.law i).aemeasurable).indicator₀
  exact (Finset.aemeasurable_fun_sum _
    fun i _ ↦ hw.comp_aemeasurable (s.law i).aemeasurable).nullMeasurableSet_preimage ht

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] [MeasurableSpace V] [MeasurableAdd₂ V] in
private theorem eventProduct_norm (s : IIDSample P ν) (w : ℝ → V) (g : ℝ → ℂ)
    (hg : ∀ x, ‖g x‖ ≤ 1) (n k : ℕ) (t : Set V) (ω : Ω) :
    ‖eventProduct s w g n k t ω‖ ≤ 1 := by
  unfold eventProduct
  by_cases h : ω ∈ {ω | (∑ i ∈ Finset.range n,w (s.obs i ω)) ∈ t}
  · rw [indicator_of_mem h,norm_prod]
    exact Finset.prod_le_one₀ (fun _ _ ↦ norm_nonneg _) (fun i _ ↦ hg _)
  · rw [indicator_of_notMem h,norm_zero]; norm_num

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Removing coordinate k from the test event yields a function
independent of observation k, since the product uses only the prefix. -/
private theorem removed_event_indep (s : IIDSample P ν) {w : ℝ → V} {g : ℝ → ℂ}
    (hw : Measurable w) (hg : Measurable g) {n k : ℕ} (hk : k < n) (t : Set V)
    (ht : MeasurableSet t) (a : ℂ) :
    IndepFun (fun ω ↦ g (s.obs k ω)-a)
      (fun ω ↦ {ω | (∑ i ∈ (Finset.range n).erase k, w (s.obs i ω)) ∈ t}.indicator
        (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω) P := by
  classical
  let S : Finset ℕ := {k}
  let T := (Finset.range n).erase k
  have hST : Disjoint S T := by simp [S,T]
  have hind := iIndepFun.indepFun_finset₀ S T hST s.independent
    (fun i ↦ (s.law i).aemeasurable)
  let j : S := ⟨k,Finset.mem_singleton_self k⟩
  let f : (S → ℝ) → ℂ := fun z ↦ g (z j)-a
  let h : (T → ℝ) → ℂ := fun z ↦
    if (∑ i : T, w (z i)) ∈ t then ∏ i : T, if (i:ℕ)<k then g (z i) else 1 else 0
  have hf : Measurable f := (hg.comp (measurable_pi_apply j)).sub_const _
  have hh : Measurable h := by
    unfold h
    apply Measurable.ite
    · exact (Finset.measurable_fun_sum _ fun i _ ↦ hw.comp (measurable_pi_apply i)) ht
    · apply Finset.measurable_fun_prod
      intro i _
      split_ifs <;> fun_prop
    · exact measurable_const
  have hcomp := hind.comp hf hh
  have he : (fun ω ↦ h (fun i : T ↦ s.obs i ω)) =
      fun ω ↦ {ω | (∑ i ∈ T, w (s.obs i ω)) ∈ t}.indicator
        (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω := by
    funext ω
    unfold h
    have hs : (∑ i : T, w (s.obs i ω)) = ∑ i ∈ T,w (s.obs i ω) :=
      Finset.sum_coe_sort T (fun i : ℕ ↦ w (s.obs i ω))
    have hp : (∏ i : T, if (i:ℕ)<k then g (s.obs i ω) else 1) =
        ∏ i ∈ T, if i<k then g (s.obs i ω) else 1 :=
      Finset.prod_coe_sort T (fun i : ℕ ↦ if i<k then g (s.obs i ω) else 1)
    dsimp only
    rw [hs,hp,← Finset.prod_filter]
    have he' : T.filter (fun i ↦ i<k) = Finset.range k := by
      ext i
      simp only [T,Finset.mem_filter,Finset.mem_erase,Finset.mem_range]
      omega
    rw [he']
    by_cases htest : (∑ i ∈ T, w (s.obs i ω)) ∈ t
    · rw [ite_eq_left htest,
        indicator_of_mem (show ω ∈ {ω | (∑ i ∈ T,w (s.obs i ω)) ∈ t} from htest)]
    · rw [ite_eq_right htest,
        indicator_of_notMem (show ω ∉ {ω | (∑ i ∈ T,w (s.obs i ω)) ∈ t} from htest)]
  exact he ▸ hcomp

/-- A finite-window event can be asymptotically independent of an iid
score product even when the event depends on all locations in the
window. Telescoping the prefix product gives the exact finite-n bound.
Only the single-observation discrepancy on the rare set enters. -/
theorem rare_event_mixed_bound (s : IIDSample P ν) (w : ℝ → V) (g : ℝ → ℂ)
    (hw : Measurable w) (hg : Measurable g) (hg1 : ∀ x, ‖g x‖ ≤ 1)
    (B : Set ℝ) (hB : MeasurableSet B) (hzero : ∀ x ∉ B, w x = 0)
    (n : ℕ) (t : Set V) (ht : MeasurableSet t) :
    ‖(∫ ω in {ω | (∑ i ∈ Finset.range n, w (s.obs i ω)) ∈ t},
        ∏ i ∈ Finset.range n, g (s.obs i ω) ∂P) -
      (P.real {ω | (∑ i ∈ Finset.range n, w (s.obs i ω)) ∈ t} : ℂ) *
        (∫ x, g x ∂ν)^n‖ ≤
      (n:ℝ) * (∫ x in B, ‖g x-∫ y, g y ∂ν‖ ∂ν) := by
  classical
  let a := ∫ x, g x ∂ν
  let E : Set Ω := {ω | (∑ i ∈ Finset.range n, w (s.obs i ω)) ∈ t}
  let F (k : ℕ) := eventProduct s w g n k t
  let I (k : ℕ) := ∫ ω, F k ω ∂P
  let δ := ∫ x in B, ‖g x-a‖ ∂ν
  have ha : ‖a‖ ≤ 1 := by
    have hh := norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ hg1)
    simpa [a] using hh
  have hgi : Integrable g ν :=
    ⟨hg.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hg1)⟩
  have hδ : 0 ≤ δ := integral_nonneg fun _ ↦ norm_nonneg _
  have hE : NullMeasurableSet E P :=
    (Finset.aemeasurable_fun_sum _
      fun i _ ↦ hw.comp_aemeasurable (s.law i).aemeasurable).nullMeasurableSet_preimage ht
  have hF (k : ℕ) : Integrable (F k) P :=
    ⟨(eventProduct_aemeasurable s hw hg n k t ht).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (ae_of_all _ (eventProduct_norm s w g hg1 n k t))⟩
  have hstep (k : ℕ) (hk : k < n) : ‖I (k+1)-a*I k‖ ≤ δ := by
    let G (ω : Ω) := g (s.obs k ω)-a
    let E₀ : Set Ω := {ω | (∑ i ∈ (Finset.range n).erase k, w (s.obs i ω)) ∈ t}
    let F₀ (ω : Ω) := E₀.indicator (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω
    have hGmeas : AEMeasurable G P :=
      (hg.comp_aemeasurable (s.law k).aemeasurable).sub_const _
    have hGi : Integrable G P :=
      ((s.law k).integrable_comp hgi).sub (integrable_const _)
    have hGbound (ω : Ω) : ‖G ω‖ ≤ 2 := (norm_sub_le _ _).trans (by linarith [hg1 (s.obs k ω)])
    have hE₀ : NullMeasurableSet E₀ P :=
      (Finset.aemeasurable_fun_sum _
        fun i _ ↦ hw.comp_aemeasurable (s.law i).aemeasurable).nullMeasurableSet_preimage ht
    have hF₀m : AEMeasurable F₀ P :=
      (Finset.aemeasurable_fun_prod _
        fun i _ ↦ hg.comp_aemeasurable (s.law i).aemeasurable).indicator₀ hE₀
    have hF₀bound (ω : Ω) : ‖F₀ ω‖ ≤ 1 := by
      unfold F₀
      by_cases hω : ω ∈ E₀
      · rw [indicator_of_mem hω,norm_prod]
        exact Finset.prod_le_one₀ (fun _ _ ↦ norm_nonneg _) (fun _ _ ↦ hg1 _)
      · rw [indicator_of_notMem hω,norm_zero]; norm_num
    have hF₀i : Integrable F₀ P :=
      ⟨hF₀m.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hF₀bound)⟩
    have hGzero : (∫ ω, G ω ∂P) = 0 := by
      change (∫ ω, (g ∘ s.obs k) ω - a ∂P) = 0
      rw [integral_sub ((s.law k).integrable_comp hgi) (integrable_const _),
        (s.law k).integral_comp hg.aestronglyMeasurable]
      simp [a]
    have hInd : IndepFun G F₀ P := removed_event_indep s hw hg hk t ht a
    have hzero' : (∫ ω, G ω*F₀ ω ∂P) = 0 := by
      rw [hInd.integral_fun_mul_eq_mul_integral hGmeas.aestronglyMeasurable
        hF₀m.aestronglyMeasurable,
        hGzero,zero_mul]
    have hGFin (l : ℕ) : Integrable (fun ω ↦ G ω*F l ω) P :=
      ⟨(hGmeas.mul (eventProduct_aemeasurable s hw hg n l t ht)).aestronglyMeasurable,
        HasFiniteIntegral.of_bounded (C:=2) (ae_of_all _ fun ω ↦ by
          rw [norm_mul]
          exact (mul_le_mul (hGbound ω) (eventProduct_norm s w g hg1 n l t ω)
            (norm_nonneg _) (by norm_num)).trans_eq (by ring))⟩
    have hGF₀i : Integrable (fun ω ↦ G ω*F₀ ω) P :=
      ⟨(hGmeas.mul hF₀m).aestronglyMeasurable,
        HasFiniteIntegral.of_bounded (C:=2) (ae_of_all _ fun ω ↦ by
          rw [norm_mul]
          exact (mul_le_mul (hGbound ω) (hF₀bound ω) (norm_nonneg _)
            (by norm_num)).trans_eq (by ring))⟩
    have hprod (ω : Ω) : F (k+1) ω = g (s.obs k ω)*F k ω := by
      change E.indicator (fun ω ↦ ∏ i ∈ Finset.range (k+1), g (s.obs i ω)) ω =
        g (s.obs k ω)*E.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω
      by_cases hω : ω ∈ E
      · rw [indicator_of_mem hω,indicator_of_mem hω,Finset.prod_range_succ,mul_comm]
      · rw [indicator_of_notMem hω,indicator_of_notMem hω,mul_zero]
    have he : I (k+1)-a*I k = ∫ ω, G ω*(F k ω-F₀ ω) ∂P := by
      simp only [mul_sub]
      rw [integral_sub (hGFin k) hGF₀i,hzero',sub_zero]
      have hh : (fun ω ↦ G ω*F k ω) =
          fun ω ↦ F (k+1) ω-a*F k ω := by
        funext ω
        rw [hprod]
        dsimp [G]
        ring
      rw [hh,integral_sub (hF (k+1)) ((hF k).const_mul a),integral_const_mul]
    rw [he]
    have hdiff (ω : Ω) : ‖F k ω-F₀ ω‖ ≤ 1 := by
      change ‖E.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω -
        E₀.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω‖ ≤ 1
      have hp : ∏ i ∈ Finset.range k, ‖g (s.obs i ω)‖ ≤ 1 :=
        Finset.prod_le_one₀ (fun _ _ ↦ norm_nonneg _) (fun _ _ ↦ hg1 _)
      by_cases h₁ : ω ∈ E <;> by_cases h₂ : ω ∈ E₀ <;> simp [h₁, h₂, hp]
    have hdiff0 (ω : Ω) (hω : s.obs k ω ∉ B) : F k ω=F₀ ω := by
      have hsum : ∑ i ∈ Finset.range n, w (s.obs i ω) =
          ∑ i ∈ (Finset.range n).erase k, w (s.obs i ω) := by
        have hh := Finset.sum_erase_add (Finset.range n) (fun i ↦ w (s.obs i ω))
          (Finset.mem_range.mpr hk)
        rw [hzero _ hω,add_zero] at hh
        exact hh.symm
      change E.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω =
        E₀.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω
      have heq : ω ∈ E ↔ ω ∈ E₀ := by
        change (∑ i ∈ Finset.range n,w (s.obs i ω)) ∈ t ↔
          (∑ i ∈ (Finset.range n).erase k,w (s.obs i ω)) ∈ t
        rw [hsum]
      by_cases h : ω ∈ E
      · rw [indicator_of_mem h,indicator_of_mem (heq.mp h)]
      · rw [indicator_of_notMem h,indicator_of_notMem (fun h' ↦ h (heq.mpr h'))]
    have hbound (ω : Ω) : ‖G ω*(F k ω-F₀ ω)‖ ≤
        (s.obs k ⁻¹' B).indicator (fun ω ↦ ‖G ω‖) ω := by
      by_cases hω : s.obs k ω ∈ B
      · rw [indicator_of_mem (show ω ∈ s.obs k ⁻¹' B from hω),norm_mul]
        calc _ ≤ ‖G ω‖*1 := mul_le_mul_of_nonneg_left (hdiff ω) (norm_nonneg _)
             _ = _ := mul_one _
      · rw [indicator_of_notMem (show ω ∉ s.obs k ⁻¹' B from hω),
          hdiff0 ω hω,sub_self,mul_zero,norm_zero]
    calc
      _ ≤ ∫ ω, ‖G ω*(F k ω-F₀ ω)‖ ∂P := norm_integral_le_integral_norm _
      _ ≤ ∫ ω, (s.obs k ⁻¹' B).indicator (fun ω ↦ ‖G ω‖) ω ∂P := by
        apply integral_mono
        · have h := (hGFin k).sub hGF₀i
          simpa only [Pi.sub_apply,← mul_sub] using h.norm
        · exact hGi.norm.indicator₀ ((s.law k).aemeasurable.nullMeasurableSet_preimage hB)
        · exact hbound
      _ = δ := by
        have hh : (fun ω ↦ (s.obs k ⁻¹' B).indicator (fun ω ↦ ‖G ω‖) ω) =
            fun ω ↦ B.indicator (fun x ↦ ‖g x-a‖) (s.obs k ω) := by
          funext ω
          by_cases hω : s.obs k ω ∈ B <;> simp [G,hω]
        rw [hh]
        change (∫ ω, ((B.indicator (fun x ↦ ‖g x-a‖)) ∘ s.obs k) ω ∂P) = δ
        rw [(s.law k).integral_comp (((hg.sub_const a).norm.indicator hB).aestronglyMeasurable),
          integral_indicator hB]
  have hrec (k : ℕ) (hk : k ≤ n) : ‖I k-a^k*I 0‖ ≤ (k:ℝ)*δ := by
    induction k with
    | zero => simp
    | succ k ih =>
      have hkl : k < n := Nat.lt_of_succ_le hk
      have hp := ih hkl.le
      have h := hstep k hkl
      rw [pow_succ]
      calc
        _ = ‖(I (k+1)-a*I k)+a*(I k-a^k*I 0)‖ := by congr 1; ring
        _ ≤ ‖I (k+1)-a*I k‖+‖a*(I k-a^k*I 0)‖ := norm_add_le _ _
        _ ≤ δ+1*((k:ℝ)*δ) := by
          rw [norm_mul]
          exact add_le_add h (mul_le_mul ha hp (norm_nonneg _) (by norm_num))
        _ = _ := by push_cast; ring
  have hI0 : I 0 = (P.real E : ℂ) := by
    unfold I F eventProduct
    simp only [Finset.range_zero,Finset.prod_empty]
    rw [integral_indicator₀ hE,integral_const]
    simp [measureReal_def]
  have hn := hrec n le_rfl
  rw [hI0] at hn
  unfold I F eventProduct at hn
  rw [integral_indicator₀ hE,mul_comm (a^n)] at hn
  exact hn


end

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- A moving acceptance region does not require convergence of its probability. -/
theorem score_window_event {V : Type*} [AddCommMonoid V] [MeasurableSpace V] [MeasurableAdd₂ V]
    (s : IIDSample P ν) {S : ℝ → E} (hS : Measurable S)
    (h2 : MemLp S 2 ν) {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    {B : ℕ → Set ℝ} (hB : ∀ n, MeasurableSet (B n)) {k : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n)) atTop (𝓝 k))
    {w : ℕ → ℝ → V} (hw : ∀ n, Measurable (w n))
    (hzero : ∀ᶠ n in atTop, ∀ x ∉ B n, w n x = 0)
    (A : ℕ → Set V) (hA : ∀ n, MeasurableSet (A n)) (u : E) :
    Tendsto (fun n ↦ (∫ ω in {ω | (∑ i ∈ Finset.range n, w n (s.obs i ω)) ∈ A n},
      Complex.exp ((↑⟪normalizedScore s S n ω, u⟫ : ℂ) * Complex.I) ∂P) -
      (P.real {ω | (∑ i ∈ Finset.range n, w n (s.obs i ω)) ∈ A n} : ℂ) * charFun Q u)
      atTop (𝓝 0) := by
  have hc := hclt.tendsto_charFun u
  rw [Measure.map_id] at hc
  let g := Threshold.scoreChar u S
  have hpow : Tendsto (fun n ↦ (∫ x, g n x ∂ν)^n) atTop (𝓝 (charFun Q u)) := by
    refine hc.congr fun n ↦ ?_
    rw [charFun_apply, integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    exact (Threshold.scoreChar_unrestricted s u hS n).symm
  have hh := (scoreChar_oscillation hS h2 hp u).add
    (tendsto_iff_norm_sub_tendsto_zero.mp hpow)
  rw [add_zero] at hh
  rw [tendsto_iff_norm_sub_tendsto_zero]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
  filter_upwards [hzero] with n hn
  have he : (fun ω ↦ Complex.exp ((↑⟪normalizedScore s S n ω, u⟫ : ℂ) * Complex.I)) =
      fun ω ↦ ∏ i ∈ Finset.range n, g n (s.obs i ω) := by
    funext ω
    rw [← Fin.prod_univ_eq_prod_range (fun i ↦ g n (s.obs i ω))]
    exact (Threshold.scoreChar_prod s u S n ω).symm
  rw [sub_zero,he]
  have hr := rare_event_mixed_bound s (w n) (g n) (hw n)
    (Threshold.scoreChar_measurable u hS n) (fun x ↦ (Threshold.scoreChar_norm u S n x).le)
    (B n) (hB n) hn n (A n) (hA n)
  refine (norm_sub_le_norm_sub_add_norm_sub _ _ _).trans (add_le_add hr ?_)
  rw [← mul_sub,norm_mul,Complex.norm_real,Real.norm_eq_abs,abs_of_nonneg measureReal_nonneg]
  exact mul_le_of_le_one_left (norm_nonneg _) measureReal_le_one

/-- Simultaneous thresholds on two sums supported by a common rare window. -/
theorem score_window_pair (s : IIDSample P ν) {S : ℝ → E} (hS : Measurable S)
    (h2 : MemLp S 2 ν) {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    {B : ℕ → Set ℝ} (hB : ∀ n, MeasurableSet (B n)) {k : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n)) atTop (𝓝 k))
    {w z : ℕ → ℝ → ℝ} (hw : ∀ n, Measurable (w n)) (hz : ∀ n, Measurable (z n))
    (hzero : ∀ᶠ n in atTop, ∀ x ∉ B n, w n x = 0)
    (hzero' : ∀ᶠ n in atTop, ∀ x ∉ B n, z n x = 0)
    (t a : ℕ → ℝ) (u : E) :
    Tendsto (fun n ↦ (∫ ω in {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)} ∩
      {ω | a n < ∑ i ∈ Finset.range n, z n (s.obs i ω)},
      Complex.exp ((↑⟪normalizedScore s S n ω, u⟫ : ℂ) * Complex.I) ∂P) -
      (P.real ({ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)} ∩
        {ω | a n < ∑ i ∈ Finset.range n, z n (s.obs i ω)}) : ℂ) * charFun Q u)
      atTop (𝓝 0) := by
  have hzero₂ : ∀ᶠ n in atTop, ∀ x ∉ B n, (w n x,z n x) = (0 : ℝ × ℝ) := by
    filter_upwards [hzero,hzero'] with n h h'
    exact fun x hx ↦ Prod.ext (h x hx) (h' x hx)
  have h := score_window_event s hS h2 hclt hB hp
    (fun n ↦ (hw n).prodMk (hz n)) hzero₂
    (fun n ↦ Ioi (t n) ×ˢ Ioi (a n)) (fun _ ↦ measurableSet_Ioi.prod measurableSet_Ioi) u
  simpa only [mem_prod,Prod.fst_sum,Prod.snd_sum,mem_Ioi,ofPred_and] using h

end Asymptotics.Endpoint
